# =============================================================================
#  mc_agt.R -- Monte Carlo of the time-horizon fits (layer agt_;
#              cells AGT-1 to AGT-5)
#  Rscript mc_agt.R [reps] [cores] [outdir] [cells]
#
#  Estimator agt_horizon_fit(): the 50% horizon h of a success curve fitted on
#  log human time (METR's logistic estimator by default), with the Fieller
#  interval (default) and the delta interval exp(ln h +- crit se(ln h)), under
#  the variances HC1 (task level), "model" (frequency weights) and "cluster".
#  DGP: agt_sim("horizon") (task-level success shares out of n_runs runs) and
#  agt_sim("trend"). Truth: agt_truth(): h (and the shape), g_year.
#  The cluster-robust interval is studied in two ways: (i) runs as rows,
#  clustered by task (valid with or without within-task dependence), and
#  (ii) families of tasks that share a difficulty shift: family g draws its
#  tasks from agt_sim() with horizon h exp(0.5 z_g), z_g ~ N(0, 1). The marginal
#  success curve then crosses 0.5 exactly at h (the shift is symmetric), so h is
#  still agt_truth()'s value; the marginal curve is logistic only approximately.
#  Its logistic fit therefore targets a flatter, population-averaged slope.
#  Revision (4 Dec 2026, after the full run): the family
#  cell also reports `nu_L_pa`, whose truth is that pseudo-true slope: the
#  probability limit of the logistic fit under the mixture and the uniform
#  ln-time design, computed by quadrature (agt_family_pseudotrue()). `nu_L_pa`
#  is gated; `nu_L` (truth: the within-family 0.8) is reported, not gated.
#  Every number is a simulation output.
# =============================================================================

if (!exists("MC_DIR", inherits = FALSE)) MC_DIR <- local({
  f <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(f)) dirname(normalizePath(sub("^--file=", "", f[1]))) else getwd()
})
if (!exists("mc_args", mode = "function")) source(file.path(MC_DIR, "mc_common.R"))

## Pseudo-true logistic fit under the family mixture: the marginal success curve
## p(x) = E_z[S(e^x; h e^{sd z})] on a fine grid of x = ln t, uniform on the design range
## (as in agt_sim("horizon")), fitted by the logistic quasi-likelihood. Returns the slope (shape)
## and the 50% point. Deterministic: no random numbers are drawn.
agt_family_pseudotrue <- function(par = list(), sd_family = 0.5, nx = 20001L, nz = 4001L) {
  p <- utils::modifyList(list(model = "logistic", h = 2, shape = 0.8, t_min = 1 / 60, t_max = 32), par)
  zz <- seq(-8, 8, length.out = nz); wz <- stats::dnorm(zz); wz <- wz / sum(wz)
  x <- seq(log(p$t_min), log(p$t_max), length.out = nx)
  y <- vapply(x, function(xx) sum(wz * stats::plogis(p$shape * (log(p$h) + sd_family * zz - xx))), numeric(1))
  b <- stats::coef(suppressWarnings(stats::glm(y ~ x, family = stats::quasibinomial())))
  list(shape = unname(-b[2]), h = unname(exp(-b[1] / b[2])))
}

AGT_PA <- new.env()  # per-process cache of agt_family_pseudotrue()

## Rows of one horizon fit: ln h with the delta (Wald) interval, h with the Fieller interval, the shape.
## `pa`, when given, adds the slope against its population-averaged (pseudo-true) target as `nu_L_pa`.
agt_h_rows <- function(cap, name, tr, se_lab, pa = NULL) {
  if (!is.na(cap$error)) return(mc_error_rows(name, cap$error))
  f <- cap$value
  out <- list(mc_rows(name, "ln_h", truth = log(tr$h), estimate = log(f$h), se = f$se_ln_h, se_type = se_lab,
                      df = f$df))
  if (identical(f$model, "logistic")) {
    out[[2]] <- mc_rows(name, "h", truth = tr$h, estimate = f$h, se_type = paste0("fieller_", se_lab),
                        ci_type = "interval", lo = f$ci_h[1], hi = f$ci_h[2])
    if (identical(tr$model, "logistic")) {
      out[[3]] <- mc_rows(name, "nu_L", truth = tr$shape, estimate = f$shape, se = f$se_shape, se_type = se_lab, df = f$df)
      if (!is.null(pa)) out[[4]] <- mc_rows(name, "nu_L_pa", truth = pa$shape, estimate = f$shape, se = f$se_shape,
                                            se_type = se_lab, df = f$df)
    }
  } else if (identical(f$model, "weibull") && identical(tr$model, "weibull")) {
    out[[2]] <- mc_rows(name, "ln_nu_W", truth = log(tr$shape), estimate = log(f$shape), se = f$se_ln_shape,
                        se_type = se_lab, df = f$df)
  }
  out[[length(out) + 1L]] <- mc_diag(paste0(name, "_", se_lab), list(
    fieller_unbounded = identical(f$model, "logistic") && !is.finite(f$ci_h[2]),
    extrapolated = isTRUE(f$extrapolated), converged = !isFALSE(f$converged), n_warnings = length(cap$warnings)))
  do.call(rbind, out)
}

## Runs as rows (0/1), clustered by task.
agt_runs <- function(d) {
  k <- d$n_success
  m <- d$n_runs
  data.frame(task = rep(d$task, m), time = rep(d$time, m),
             y = unlist(lapply(seq_len(nrow(d)), function(i) c(rep(1, k[i]), rep(0, m[i] - k[i])))))
}

agt_fun <- function(cell, seed) {
  if (cell$design == "trend") {
    s <- agt_sim(cell$n, "trend", par = cell$par, seed = seed)
    tr <- agt_truth(s)
    g <- tr$g_year / 365.25
    rows <- lapply(c("classical", "HC1"), function(v) {
      cap <- mc_capture(agt_horizon_fit(s$data, what = "trend", h = "h", date = "date", vcov = v))
      if (!is.na(cap$error)) return(mc_error_rows("trend", cap$error))
      f <- cap$value
      mc_rows("trend", "g_day", truth = g, estimate = f$g_day, se = f$se_g, se_type = v, df = f$df,
              ci_type = "interval", lo = f$ci_g[1], hi = f$ci_g[2])
    })
    return(do.call(rbind, rows))
  }
  if (cell$design == "family") {
    tr <- agt_truth(design = "horizon", par = cell$par)
    z <- stats::rnorm(cell$n_families)
    d <- do.call(rbind, lapply(seq_len(cell$n_families), function(g) {
      a <- agt_sim(cell$n_per_family, "horizon", par = utils::modifyList(cell$par, list(h = tr$h * exp(cell$sd_family * z[g]))))
      a$data$family <- g
      a$data$task <- (g - 1L) * cell$n_per_family + a$data$task
      a$data
    }))
    if (is.null(AGT_PA$value)) AGT_PA$value <- agt_family_pseudotrue(cell$par, cell$sd_family)  # once per worker
    pa <- AGT_PA$value
    return(rbind(
      agt_h_rows(mc_capture(agt_horizon_fit(d, weight = "n_runs", weight_type = "frequency", vcov = "HC1")),
                 "logistic", tr, "HC1", pa = pa),
      agt_h_rows(mc_capture(agt_horizon_fit(d, weight = "n_runs", weight_type = "frequency", cluster = "family")),
                 "logistic", tr, "cluster_family", pa = pa),
      mc_diag("pseudotrue", list(nu_L_pa = pa$shape, h_pa = pa$h))))
  }
  s <- agt_sim(cell$n, "horizon", par = cell$par, seed = seed)
  tr <- agt_truth(s)
  d <- s$data
  rows <- list()
  for (m in cell$fit_models) {
    nm <- if (identical(m, tr$model)) m else paste0(m, "_misspec")
    rows[[length(rows) + 1L]] <- agt_h_rows(mc_capture(agt_horizon_fit(d, model = m, weight = "n_runs",
                                                                       weight_type = "frequency", vcov = "HC1")), nm, tr, "HC1")
    if (m == "logistic" && isTRUE(cell$all_variances)) {
      rows[[length(rows) + 1L]] <- agt_h_rows(mc_capture(agt_horizon_fit(d, weight = "n_runs", weight_type = "frequency",
                                                                         vcov = "model")), nm, tr, "model")
      rows[[length(rows) + 1L]] <- agt_h_rows(mc_capture(agt_horizon_fit(agt_runs(d), success = "y", cluster = "task")),
                                              nm, tr, "cluster_task")
    }
  }
  do.call(rbind, rows)
}

agt_cell <- function(id, code, label, design, n, par = list(), spec, g4, g4_fits = character(0), g4_se = character(0),
                     fit_models = "logistic", all_variances = FALSE, rec_reps = 1000L, expect = "", ...) {
  c(list(id = id, code = code, layer = "agt", label = label, design = design, n = n, par = par, spec = spec,
         g4 = g4, g4_fits = g4_fits, g4_se = g4_se, fit_models = fit_models, all_variances = all_variances,
         rec_reps = rec_reps, chunk = 1000L,
         estimator = if (design == "trend") "agt_horizon_fit(what = 'trend')" else
           paste0("agt_horizon_fit(model = ", paste(fit_models, collapse = " / "), ")"),
         dgp = if (design == "family") {
           sprintf("%d families x %d tasks, agt_sim('horizon') with h exp(0.5 z_g) per family", list(...)$n_families,
                   list(...)$n_per_family)
         } else sprintf("agt_sim(%d, '%s'%s)", n, design,
                        if (length(par)) paste0(", par = list(", paste(names(par), unlist(par), sep = " = ", collapse = ", "), ")") else ""),
         truth_source = if (design == "trend") "agt_truth(sim)$g_year / 365.25" else "agt_truth(): h (50% horizon), shape",
         metrics = "bias and RMSE of ln h; SE/SD of se(ln h); coverage of the delta (Wald on ln h) and Fieller intervals",
         expect = expect, fun = agt_fun), list(...))
}

MC_CELLS <- list(
  agt_horizon_n200 = agt_cell("agt_horizon_n200", 501L, "AGT-1 logistic horizon, 200 tasks x 8 runs (correct)",
    "horizon", 200L, spec = "correct", g4 = TRUE, g4_fits = "logistic", all_variances = TRUE,
    g4_se = c("HC1", "model", "cluster_task", "fieller_HC1", "fieller_model", "fieller_cluster_task"),
    expect = "targets met for delta and Fieller under HC1, model and run-level cluster variances (reference values 0.946, 0.947)"),
  agt_horizon_n50 = agt_cell("agt_horizon_n50", 502L, "AGT-2 logistic horizon, 50 tasks x 8 runs (small-sample stress)",
    "horizon", 50L, spec = "correct (stress: small n)", g4 = FALSE, all_variances = TRUE,
    expect = "Fieller closer to 0.95 than the delta interval; some unbounded Fieller sets"),
  agt_horizon_family = agt_cell("agt_horizon_family", 503L,
    "AGT-3 40 task families x 5 tasks with a shared difficulty shift (sd 0.5 in ln h)", "family", 200L,
    spec = "correct (cluster) + misspecified variance (HC1)", g4 = TRUE, g4_fits = "logistic",
    g4_se = c("cluster_family", "fieller_cluster_family"), g4_skip_params = "nu_L",
    n_families = 40L, n_per_family = 5L, sd_family = 0.5,
    expect = "HC1 ignores the family dependence and under-covers; family clusters (t with 39 df) near 0.95"),
  agt_horizon_weibull = agt_cell("agt_horizon_weibull", 504L,
    "AGT-4 Weibull success curve (shape 0.6), 200 tasks: logistic fit (misspecified) vs Weibull fit (correct)",
    "horizon", 200L, par = list(model = "weibull", shape = 0.6), spec = "correct (Weibull) + misspecified (logistic)",
    g4 = TRUE, g4_fits = "weibull", g4_se = "HC1", fit_models = c("logistic", "weibull"),
    expect = "Weibull fit meets the targets; the logistic 50% horizon has a design-dependent bias"),
  agt_trend_n15 = agt_cell("agt_trend_n15", 505L, "AGT-5 horizon trend, 15 record models (correct)", "trend", 15L,
    spec = "correct", g4 = TRUE, g4_fits = "trend", g4_se = c("classical", "HC1"),
    expect = "classical interval near 0.95 (reference value 0.94); HC1 with 15 points may under-cover")
)

if (sys.nframe() == 0L) {
  args <- mc_args()
  mc_run_layer(MC_CELLS, "agt", file.path(MC_DIR, "mc_agt.R"), args)
  source(file.path(MC_DIR, "mc_summarise.R"))
  mc_summarise(args$outdir)
}

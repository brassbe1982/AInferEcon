# =============================================================================
#  mc_dem.R -- Monte Carlo of the copula two-part demand estimator dem_twopart()
#              (layer dem_; cells DEM-1 to DEM-7)
#  Rscript mc_dem.R [reps] [cores] [outdir] [cells]
#     reps   "rec" (recommended count of each cell) or a whole number
#     cores  PSOCK workers (1 = sequential)
#     outdir run folder; raw files in <outdir>/raw, CSVs written by mc_summarise.R
#     cells  optional comma-separated cell ids
#
#  DGP and truth: dem_sim() with its defaults (beta = (13, -0.8, 0.5) on
#  (1, ln_P, x1), gamma = (0.3, -0.6, 0.4, 0.8) on (1, ln_P, x1, z1),
#  sigma_u = 1.2, probit / lognormal margins), Kendall's tau 0.4 (the tau of the
#  reference truth-recovery designs); truths from dem_truth(sim): the natural
#  parameters and the aggregate price elasticity of E[T] at the sample rows
#  (a design truth conditional on the covariates, which is what the delta-method
#  standard error of dem_elasticity() refers to).
#  Each fit: dem_twopart() with its defaults (8 starts, regular-maximum rule),
#  seed = the replication seed. Standard errors: sandwich (default), Hessian,
#  OPG and, with the random intercept, cluster; elasticity with the sandwich and
#  the Hessian variance. Every number is a simulation output.
#
#  Elasticity rows (from a pilot run). For a non-Gaussian copula,
#  dem_elasticity() and dem_truth() run one adaptive quadrature (rel.tol 1e-10)
#  per row and per perturbation, and the delta-method SE takes about 80
#  evaluations of the aggregate (numDeriv::jacobian): at n = 2000 one call with
#  se = TRUE took about 490 s on one idle thread and 929 s under load, against
#  0.4 s for the Gaussian closed form. In the Clayton, Frank and Gumbel cells the
#  aggregate elasticity is therefore evaluated, and its truth computed, at the
#  first el_rows = 50 rows of each sample (rows are i.i.d., so these are a
#  random subsample, and the estimand is the aggregate over those rows), and the
#  Hessian-based elasticity SE is computed in the first 250 replications only.
#  The Gaussian cells use every row and both SEs in every replication.
# =============================================================================

if (!exists("MC_DIR", inherits = FALSE)) MC_DIR <- local({
  f <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(f)) dirname(normalizePath(sub("^--file=", "", f[1]))) else getwd()
})
if (!exists("mc_args", mode = "function")) source(file.path(MC_DIR, "mc_common.R"))

DEM_INT <- T ~ ln_P + x1                   # intensity equation of every fit
DEM_PART_EX <- ~ ln_P + x1 + z1            # participation with the exclusion restriction (z1)
DEM_PART_NX <- ~ ln_P + x1                 # no excluded variable: identification by functional form

dem_fit_spec <- function(name, family, participation = DEM_PART_EX, random = FALSE) {
  list(name = name, family = family, participation = participation, random = random)
}

## One fit: rows for every natural parameter and SE type, the elasticity, diagnostics.
dem_fit_rows <- function(sim, tr, ft, seed, el_data = NULL, el_types = c("sandwich", "hessian")) {
  t0 <- proc.time()[["elapsed"]]
  cap <- mc_capture(dem_twopart(DEM_INT, ft$participation, data = sim$data, family = ft$family,
                                cluster = if (isTRUE(ft$random)) "cluster" else NULL,
                                random = isTRUE(ft$random), seed = seed))
  if (!is.na(cap$error)) return(mc_error_rows(ft$name, cap$error))
  fit <- cap$value
  sec <- proc.time()[["elapsed"]] - t0
  est <- stats::coef(fit)
  truth <- stats::setNames(tr$par[names(est)], names(est))
  if (!identical(fit$family$name, tr$family)) truth["theta"] <- NA_real_   # theta: other family's scale
  reg <- isTRUE(fit$regular)
  rows <- list()
  for (st in intersect(c("sandwich", "hessian", "opg", "cluster"), names(fit$vcov_natural))) {
    se <- mc_sqrt_diag(fit$vcov_natural[[st]])[names(est)]
    rows[[length(rows) + 1L]] <- mc_rows(ft$name, names(est), truth = truth, estimate = est, se = se,
                                         se_type = st, df = Inf, ok = reg)
  }
  for (st in intersect(el_types, names(fit$vcov_internal))) {
    f2 <- fit
    f2$vcov_type <- st
    el <- mc_capture(dem_elasticity(f2, "ln_P", newdata = el_data))
    if (!is.na(el$error)) {
      rows[[length(rows) + 1L]] <- mc_error_rows(ft$name, paste("dem_elasticity:", el$error))
      next
    }
    ag <- attr(el$value, "aggregate")
    rows[[length(rows) + 1L]] <- mc_rows(ft$name, "elasticity", truth = tr$elasticity, estimate = ag[["estimate"]],
                                         se = if ("se" %in% names(ag)) ag[["se"]] else NA_real_, se_type = st,
                                         df = Inf, ok = reg)
  }
  fl <- fit$flags
  rows[[length(rows) + 1L]] <- mc_diag(ft$name, list(
    regular = reg, boundary = isTRUE(fl$boundary), several_maxima = isTRUE(fl$several_maxima),
    distinct_maxima = isTRUE(fl$distinct_maxima), top_irregular = isTRUE(fl$top_irregular),
    re_boundary = isTRUE(fl$re_boundary), n_regular_runs = sum(fit$runs$regular),
    n_runs = nrow(fit$runs), w_excl = any(grepl("functional form", cap$warnings)),
    n_warnings = length(cap$warnings), quad_delta = if (is.null(fl$quad_delta)) NA_real_ else fl$quad_delta,
    n_fallback = if (is.null(fl$n_fallback)) NA_real_ else fl$n_fallback, fit_seconds = sec))
  out <- do.call(rbind, rows)
  out$note[out$kind == "diag"][1] <- mc_warn_note(cap$warnings)
  out
}

dem_fun <- function(cell, seed) {
  sim <- dem_sim(cell$n, family = cell$family, tau = cell$tau, exclusion = cell$exclusion,
                 n_clusters = cell$n_clusters, seed = seed)
  el_data <- if (is.null(cell$el_rows)) NULL else sim$data[seq_len(cell$el_rows), , drop = FALSE]
  tr <- dem_truth(sim, newdata = el_data)                   # parameters; elasticity at the elasticity rows
  el_types <- if (is.null(cell$el_hess_reps) || cell$rep <= cell$el_hess_reps) c("sandwich", "hessian") else "sandwich"
  rows <- list(mc_diag("data", list(share_participants = mean(sim$data$d), tau_K_true = sim$tau_K)))
  for (ft in cell$fits) rows[[length(rows) + 1L]] <- dem_fit_rows(sim, tr, ft, seed, el_data, el_types)
  do.call(rbind, rows)
}

dem_cell <- function(id, code, label, family, n = 2000L, tau = 0.4, exclusion = TRUE, n_clusters = NULL,
                     fits, spec, g4, g4_fits = character(0), rec_reps = 1000L, chunk = 100L, expect = "",
                     el_rows = NULL, el_hess_reps = NULL) {
  list(id = id, code = code, layer = "dem", label = label, family = family, n = n, tau = tau,
       exclusion = exclusion, n_clusters = n_clusters, el_rows = el_rows, el_hess_reps = el_hess_reps, fits = fits, spec = spec, g4 = g4, g4_fits = g4_fits,
       g4_se = c("sandwich", "hessian"), rec_reps = rec_reps, chunk = chunk,
       estimator = "dem_twopart (8 starts) + dem_elasticity",
       dgp = sprintf("dem_sim(n = %d, family = '%s', tau = %.2f, exclusion = %s%s), probit / lognormal, defaults",
                     n, family, tau, exclusion, if (is.null(n_clusters)) "" else sprintf(", n_clusters = %d", n_clusters)),
       truth_source = paste0("dem_truth(sim): $par (natural parameters), $elasticity (aggregate, at ",
                             if (is.null(el_rows)) "all sample rows)" else sprintf("the first %d sample rows)", el_rows)),
       metrics = "bias, RMSE, SE/SD and Wald coverage (z) for sandwich / Hessian / OPG SEs; elasticity; share of regular fits",
       expect = expect, fun = dem_fun)
}

MC_CELLS <- list(
  dem_gauss_n2000 = dem_cell("dem_gauss_n2000", 101L, "DEM-1 Gaussian copula, n = 2000 (correct)", "gaussian",
    fits = list(dem_fit_spec("gaussian", "gaussian")), spec = "correct", g4 = TRUE, g4_fits = "gaussian",
    expect = "unbiased; coverage 0.92-0.98 and SE/SD 0.9-1.1 for sandwich and Hessian (the targets)"),
  dem_clayton_n2000 = dem_cell("dem_clayton_n2000", 102L,
    "DEM-2 Clayton copula, n = 2000: Clayton fit (correct) and Gaussian fit (wrong family)", "clayton",
    fits = list(dem_fit_spec("clayton", "clayton"), dem_fit_spec("gaussian_wrongfamily", "gaussian")),
    el_rows = 50L, el_hess_reps = 250L, chunk = 40L,
    spec = "correct + misspecified", g4 = TRUE, g4_fits = "clayton",
    expect = "Clayton fit meets the targets; the Gaussian fit is biased in tau_K, gamma intercept and the elasticity, with coverage below 0.92 where the bias is large"),
  dem_frank_n2000 = dem_cell("dem_frank_n2000", 103L, "DEM-3 Frank copula, n = 2000 (correct)", "frank",
    fits = list(dem_fit_spec("frank", "frank")), el_rows = 50L, el_hess_reps = 250L, chunk = 40L, spec = "correct", g4 = TRUE, g4_fits = "frank",
    expect = "targets met"),
  dem_gumbel_n2000 = dem_cell("dem_gumbel_n2000", 104L, "DEM-4 Gumbel copula, n = 2000 (correct)", "gumbel",
    fits = list(dem_fit_spec("gumbel", "gumbel")), el_rows = 50L, el_hess_reps = 250L, chunk = 40L, spec = "correct", g4 = TRUE, g4_fits = "gumbel",
    expect = "targets met"),
  dem_gauss_n500 = dem_cell("dem_gauss_n500", 105L, "DEM-5 Gaussian copula, n = 500 (correct, small-sample stress)",
    "gaussian", n = 500L, fits = list(dem_fit_spec("gaussian", "gaussian")), spec = "correct (stress: small n)",
    g4 = FALSE, chunk = 200L,
    expect = "reported against the coverage and SE/SD bands but not gated: theta and tau_K may show SE/SD below 0.9 and some irregular fits"),
  dem_gauss_noexcl = dem_cell("dem_gauss_noexcl", 106L,
    "DEM-6 Gaussian copula without exclusion restriction, n = 2000 (identification by functional form)", "gaussian",
    exclusion = FALSE, fits = list(dem_fit_spec("gaussian_noexcl", "gaussian", participation = DEM_PART_NX)),
    spec = "identification failure (no exclusion)", g4 = FALSE,
    expect = "no-exclusion-restriction warning in every fit; distinct maxima; theta and the beta's poorly determined: SE/SD and coverage far from the coverage and SE/SD bands"),
  dem_gauss_re = dem_cell("dem_gauss_re", 107L,
    "DEM-7 Gaussian copula with a shared random intercept, 200 clusters of 10 (n = 2000; correct)", "gaussian",
    n_clusters = 200L, fits = list(dem_fit_spec("gaussian_re", "gaussian", random = TRUE)), spec = "correct",
    g4 = TRUE, g4_fits = "gaussian_re", rec_reps = 500L, chunk = 40L,
    expect = "targets met for beta, gamma, theta, sigma_mu and the elasticity; gamma_mu has the widest sampling distribution")
)

if (sys.nframe() == 0L) {
  args <- mc_args()
  mc_run_layer(MC_CELLS, "dem", file.path(MC_DIR, "mc_dem.R"), args)
  source(file.path(MC_DIR, "mc_summarise.R"))
  mc_summarise(args$outdir)
}

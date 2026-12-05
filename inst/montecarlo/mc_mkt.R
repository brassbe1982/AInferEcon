# =============================================================================
#  mc_mkt.R -- Monte Carlo of conduct estimation (layer mkt_;
#              cells MKT-1 to MKT-5)
#  Rscript mc_mkt.R [reps] [cores] [outdir] [cells]
#
#  Margins by provider are not observed for the token market, so mkt_conduct()
#  is tested on simulated data only and no conduct estimate from data is
#  reported. Estimator: mkt_conduct() NLS (default; consistent
#  with measurement error in the margins) with period clusters or HC1, and the
#  linear form (errors in variables: inconsistent with noisy margins). DGP:
#  mkt_sim() (homogeneous good, N = 3 strategic providers and a competitive
#  fringe). Truth: attr(sim, "truth"): kappa, epsilon_F. Wald intervals with
#  the normal reference (the package reports standard errors only). The
#  one-sided Wald test of kappa = 0 against kappa > 0 is studied for size
#  (kappa = 0) and power. Every number is a simulation output.
# =============================================================================

if (!exists("MC_DIR", inherits = FALSE)) MC_DIR <- local({
  f <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(f)) dirname(normalizePath(sub("^--file=", "", f[1]))) else getwd()
})
if (!exists("mc_args", mode = "function")) source(file.path(MC_DIR, "mc_common.R"))

mkt_fit_rows <- function(d, tr, name, method, cluster, se_type, eps_fit, test = FALSE) {
  cap <- mc_capture(mkt_conduct(d$L_obs, d$s, d$s_D, epsilon = eps_fit, method = method,
                                cluster = if (cluster) d$period else NULL))
  if (!is.na(cap$error)) return(mc_error_rows(name, cap$error))
  f <- cap$value
  truth <- c(kappa = tr$kappa, epsilon_F = tr$epsilon_F)
  est <- f$coefficients[names(truth)]
  se <- mc_sqrt_diag(f$vcov)[names(truth)]
  rows <- list(mc_rows(name, names(truth), truth = truth, estimate = est, se = se, se_type = se_type, df = Inf))
  if (test) {
    z <- unname(est["kappa"] / se["kappa"])
    rows[[2]] <- mc_rows(name, paste0("kappa_gt_0_", se_type), kind = "test",
                         estimate = stats::pnorm(z, lower.tail = FALSE), reject = is.finite(z) && z > stats::qnorm(0.95),
                         h0_true = tr$kappa == 0)
  }
  rows[[length(rows) + 1L]] <- mc_diag(paste0(name, "_", se_type), list(converged = isTRUE(f$converged),
    in_bounds = isTRUE(f$in_bounds), rcond = if (is.null(f$rcond)) NA_real_ else f$rcond,
    n_warnings = length(cap$warnings)))
  do.call(rbind, rows)
}

mkt_fun <- function(cell, seed) {
  sim <- mc_capture(do.call(mkt_sim, c(cell$sim_args, list(seed = seed))))
  if (!is.na(sim$error)) return(mc_error_rows("mkt_sim", sim$error))
  d <- sim$value
  tr <- attr(d, "truth")
  eps_fit <- if (is.null(cell$eps_fit)) tr$epsilon else cell$eps_fit
  rbind(mkt_fit_rows(d, tr, "nls", "nls", TRUE, "cluster_period", eps_fit, test = TRUE),
        mkt_fit_rows(d, tr, "nls", "nls", FALSE, "HC1", eps_fit, test = TRUE),
        mkt_fit_rows(d, tr, "linear", "linear", TRUE, "cluster_period", eps_fit))
}

mkt_cell <- function(id, code, label, sim_args = list(), eps_fit = NULL, spec, g4, rec_reps = 1000L,
                     test_targets = list(), expect = "") {
  np <- if (is.null(sim_args$n_periods)) 200L else sim_args$n_periods
  list(id = id, code = code, layer = "mkt", label = label, sim_args = sim_args, eps_fit = eps_fit, n = 3L * np,
       spec = spec, g4 = g4, g4_fits = "nls", g4_se = c("cluster_period", "HC1"), rec_reps = rec_reps, chunk = 1000L,
       test_targets = test_targets,
       estimator = paste0("mkt_conduct (NLS with period clusters and HC1; linear form)",
                          if (!is.null(eps_fit)) sprintf(", fitted with epsilon = %.2f", eps_fit) else ", known epsilon"),
       dgp = paste0("mkt_sim(", if (length(sim_args)) paste(names(sim_args), unlist(sim_args), sep = " = ", collapse = ", ")
                    else "defaults: 200 periods, N = 3, kappa = 0.3, epsilon_F = 2, epsilon = 1.2, sd_e = 0.01", ")"),
       truth_source = "attr(mkt_sim(...), 'truth'): kappa, epsilon_F",
       metrics = "bias, RMSE, SE/SD, normal Wald coverage; one-sided Wald test of kappa = 0",
       expect = expect, fun = mkt_fun)
}

MC_CELLS <- list(
  mkt_default = mkt_cell("mkt_default", 601L, "MKT-1 default design, 200 periods x 3 providers (correct)",
    spec = "correct (NLS) + errors in variables (linear)", g4 = TRUE,
    test_targets = list(kappa_gt_0_cluster_period = c(0.95, 1), kappa_gt_0_HC1 = c(0.95, 1)),
    expect = "NLS unbiased, targets met (reference sd 0.0039 and 0.040); linear form biased (errors in variables)"),
  mkt_short = mkt_cell("mkt_short", 602L, "MKT-2 short panel, 50 periods (correct, stress)", list(n_periods = 50L),
    spec = "correct (stress: 50 clusters)", g4 = FALSE, expect = "NLS unbiased; coverage near 0.95"),
  mkt_noisy = mkt_cell("mkt_noisy", 603L, "MKT-3 noisy margins, sd_e = 0.03 (correct)", list(sd_e = 0.03),
    spec = "correct (NLS) + errors in variables (linear)", g4 = TRUE,
    expect = "NLS unbiased, targets met; the linear form's bias grows with sd_e"),
  mkt_wrong_eps = mkt_cell("mkt_wrong_eps", 604L, "MKT-4 demand elasticity misspecified: fitted with epsilon = 1.0 (truth 1.2)",
    eps_fit = 1.0, spec = "misspecified (epsilon)", g4 = FALSE,
    expect = "kappa and epsilon_F biased (identification requirement 2: epsilon must be known); coverage collapses"),
  mkt_cournot = mkt_cell("mkt_cournot", 605L, "MKT-5 Cournot conduct, kappa = 0: size of the one-sided test of kappa = 0",
    list(kappa = 0), spec = "correct (boundary of the parameter space)", g4 = TRUE,
    test_targets = list(kappa_gt_0_cluster_period = c(0.03, 0.07), kappa_gt_0_HC1 = c(0.03, 0.07)),
    expect = "size of the one-sided 5% test 0.03-0.07; targets met (the estimator is unconstrained)")
)

if (sys.nframe() == 0L) {
  args <- mc_args()
  mc_run_layer(MC_CELLS, "mkt", file.path(MC_DIR, "mc_mkt.R"), args)
  source(file.path(MC_DIR, "mc_summarise.R"))
  mc_summarise(args$outdir)
}

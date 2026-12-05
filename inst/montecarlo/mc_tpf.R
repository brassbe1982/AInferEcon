# =============================================================================
#  mc_tpf.R -- Monte Carlo of the token production function estimators
#              (layer tpf_; cells TPF-1 to TPF-4)
#  Rscript mc_tpf.R [reps] [cores] [outdir] [cells]
#
#  Estimator tpf_fit(): "nls" (CES in logs), "relative_demand" (OLS of
#  ln(T_S/H) on ln(w/P_S)), "share" (token-share equation) and
#  "ttc" (thinking logit). DGP: tpf_sim() designs "cost_min" (cost minimisation
#  at exogenous relative prices: NLS and relative demand are consistent),
#  "hours_fixed" (hours fixed, heterogeneous productivity: NLS is inconsistent,
#  probability limit of sigma_HT about 0.80; the share equation is consistent
#  up to a bias of order Var(e_out)) and "ttc" (randomised thinking budgets).
#  Truth: tpf_truth(sim). Intervals: the package's (HC1, t with n - k df; the
#  NLS interval for sigma_HT is on the log scale, the share interval is the
#  image of the interval for r). Every number is a simulation output.
# =============================================================================

if (!exists("MC_DIR", inherits = FALSE)) MC_DIR <- local({
  f <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(f)) dirname(normalizePath(sub("^--file=", "", f[1]))) else getwd()
})
if (!exists("mc_args", mode = "function")) source(file.path(MC_DIR, "mc_common.R"))

tpf_fit_rows <- function(dat, name, method, truth, extra = list()) {
  cap <- mc_capture(do.call(tpf_fit, c(list(data = dat, method = method), extra)))
  if (!is.na(cap$error)) return(mc_error_rows(name, cap$error))
  f <- cap$value
  cf <- f$coef
  p <- intersect(names(truth), rownames(cf))
  rbind(mc_rows(name, p, truth = unlist(truth[p]), estimate = cf[p, "estimate"], se = cf[p, "se"],
                se_type = f$vcov_type, df = f$df, ci_type = "interval", lo = cf[p, "lower"], hi = cf[p, "upper"]),
        mc_diag(name, list(at_bound = isTRUE(f$at_bound), weak = isTRUE(f$weak),
                           n_warnings = length(cap$warnings))))
}

tpf_fun <- function(cell, seed) {
  x <- tpf_sim(cell$n, cell$design, par = cell$par, seed = seed)
  tr <- tpf_truth(x)
  truth <- switch(cell$design,
                  ttc = list(psi0 = tr$psi0, psi = tr$psi),
                  list(sigma_HT = tr$sigma, a = tr$a, r = tr$r))
  rows <- lapply(cell$fits, function(ft) tpf_fit_rows(x$data, ft$name, ft$method, truth, ft$extra))
  do.call(rbind, rows)
}

tpf_cell <- function(id, code, label, design, n, fits, spec, g4, g4_fits = character(0), par = list(),
                     rec_reps = 1000L, expect = "") {
  list(id = id, code = code, layer = "tpf", label = label, design = design, n = n, par = par, fits = fits,
       spec = spec, g4 = g4, g4_fits = g4_fits, g4_se = c("HC1", "model"), rec_reps = rec_reps, chunk = 1000L,
       estimator = paste("tpf_fit:", paste(vapply(fits, `[[`, "", "method"), collapse = ", ")),
       dgp = sprintf("tpf_sim(%d, '%s')%s", n, design,
                     if (length(par)) paste0(" with ", paste(names(par), unlist(par), sep = " = ", collapse = ", ")) else " (defaults)"),
       truth_source = "tpf_truth(sim): sigma, a, r (cost_min, hours_fixed); psi0, psi (ttc)",
       metrics = "bias, RMSE, SE/SD, coverage of the package interval",
       expect = expect, fun = tpf_fun)
}
ft <- function(name, method, extra = list()) list(name = name, method = method, extra = extra)

MC_CELLS <- list(
  tpf_costmin_n500 = tpf_cell("tpf_costmin_n500", 401L, "TPF-1 cost minimisation, n = 500: NLS and relative demand (both correct)",
    "cost_min", 500L, fits = list(ft("nls", "nls"), ft("relative_demand", "relative_demand", list(price_index = "matched"))),
    spec = "correct", g4 = TRUE, g4_fits = c("nls", "relative_demand"),
    expect = "both unbiased; targets met"),
  tpf_costmin_n150 = tpf_cell("tpf_costmin_n150", 402L, "TPF-2 cost minimisation, n = 150: NLS (small-sample stress)",
    "cost_min", 150L, fits = list(ft("nls", "nls"), ft("relative_demand", "relative_demand", list(price_index = "matched"))),
    spec = "correct (stress: small n)", g4 = FALSE,
    expect = "NLS sigma_HT skewed; log-scale interval should still cover near 0.95"),
  tpf_hoursfixed_n500 = tpf_cell("tpf_hoursfixed_n500", 403L,
    "TPF-3 hours fixed, heterogeneous productivity, n = 500: NLS (inconsistent) vs share equation (correct)",
    "hours_fixed", 500L, fits = list(ft("nls_misspec", "nls"), ft("share", "share", list(price_index = "matched"))),
    spec = "correct (share) + misspecified (NLS)", g4 = TRUE, g4_fits = "share",
    expect = "NLS sigma_HT near its probability limit 0.80 (truth 0.6), coverage near 0; share unbiased up to O(Var(e_out)), targets met"),
  tpf_ttc_n2000 = tpf_cell("tpf_ttc_n2000", 404L, "TPF-4 thinking logit with randomised budgets, n = 2000 attempts (correct)",
    "ttc", 2000L, fits = list(ft("ttc", "ttc")), spec = "correct", g4 = TRUE, g4_fits = "ttc",
    expect = "targets met")
)

if (sys.nframe() == 0L) {
  args <- mc_args()
  mc_run_layer(MC_CELLS, "tpf", file.path(MC_DIR, "mc_tpf.R"), args)
  source(file.path(MC_DIR, "mc_summarise.R"))
  mc_summarise(args$outdir)
}

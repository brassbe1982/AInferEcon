# =============================================================================
#  mc_reb.R -- Monte Carlo of the rebound layer (cells REB-*)
#  Rscript mc_reb.R [reps] [cores] [outdir] [cells]
#
#  Part A, elasticities (reb_elasticities, IV and OLS, two-way effects; reb_iv
#  diagnostics; reb_backfire tests). DGP: reb_sim() rebound cells (300 units x
#  20 periods, 4 providers; the posted price price_list is the instrument and
#  varies at the provider-period level). Truth: reb_truth(sim) epsilon, xi,
#  eta_E. Cells: recovery and test power (tokens_not_dollars), size at the knife
#  edge, no backfire, the clustering level with and without a common demand
#  shock within provider-period cells (with unit clusters the coverage can
#  fall far below the nominal level) and two weak-instrument cells, made weak
#  by shrinking the supply shock that moves the instrument (sd_supply), flagged
#  by the effective F and rank_F and studied with the Anderson-Rubin set.
#
#  Part B, inverted-U tests (reb_utest, Lind-Mehlum; reb_twolines, split sample).
#  The 18 designs of the reference run in section 9.3 of the REB specification,
#  re-run here with
#  the package functions and the lab's seeds. Panel designs P1-P10: reb_sim() TKC
#  cells; H0 (no inverted U in age) from reb_truth()$inverted_u_in_age. Cross-
#  section designs C1-C8: x ~ U(0, 10), y = f(x) + N(0, sd^2) as in the reference designs
#  (the package has no cross-section simulator); H0 is computed
#  from f (an inverted U needs f' > 0 at x = 0 and f' < 0 at x = 10).
#  Every number is a simulation output.
# =============================================================================

if (!exists("MC_DIR", inherits = FALSE)) MC_DIR <- local({
  f <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(f)) dirname(normalizePath(sub("^--file=", "", f[1]))) else getwd()
})
if (!exists("mc_args", mode = "function")) source(file.path(MC_DIR, "mc_common.R"))

## ---- Part A: elasticities -----------------------------------------------------------------------
reb_prep <- function(d) {
  d$ln_Plist <- log(d$price_list)
  d$cellid <- (d$provider - 1L) * max(d$time) + d$time          # provider x period cells of the instrument
  d
}

reb_h0 <- function(tr) c(token = tr$eta_E <= 0, spend_efficiency = tr$eta_E <= 0, spend_price = tr$epsilon <= 1,
                         spend_price_reverse = tr$epsilon >= 1,
                         tokens_not_dollars = (tr$eta_E <= 0) || (tr$epsilon >= 1))

reb_fit_rows <- function(d, tr, name, method = "iv", cluster = NULL, se_type = "cluster_unit", tests = TRUE) {
  cap <- mc_capture(reb_elasticities(d, tokens = "tokens", price = "price", efficiency = "efficiency",
                                     shifters = "shifter", id = "id", time = "time", fe = "twoway",
                                     method = method, instruments = if (method == "iv") "ln_Plist" else NULL,
                                     cluster = cluster))
  if (!is.na(cap$error)) return(mc_error_rows(name, cap$error))
  f <- cap$value
  truth <- c(epsilon = tr$epsilon, xi = tr$xi, eta_E = tr$eta_E)
  se <- mc_sqrt_diag(f$theta_vcov)[names(truth)]
  rows <- list(mc_rows(name, names(truth), truth = truth, estimate = f$theta[names(truth)], se = se,
                       se_type = se_type, df = f$df))
  if (tests) {
    bf <- reb_backfire(f, type = "all")
    rows[[2L]] <- mc_rows(name, bf$test, kind = "test", estimate = bf$p_value, reject = bf$reject,
                          h0_true = reb_h0(tr)[bf$test])
  }
  if (method == "iv") {
    a <- f$iv$AR
    if (!is.null(a)) {                       # AR set for beta_P = -epsilon, mapped to epsilon
      rows[[length(rows) + 1L]] <- switch(a$type,
        bounded = mc_rows(name, "epsilon", truth = tr$epsilon, estimate = f$theta[["epsilon"]], se_type = "AR",
                          ci_type = "interval", lo = -a$hi, hi = -a$lo),
        two_rays = mc_rows(name, "epsilon", truth = tr$epsilon, estimate = f$theta[["epsilon"]], se_type = "AR",
                           ci_type = "two_rays", lo = -a$hi, hi = -a$lo),
        mc_rows(name, "epsilon", truth = tr$epsilon, estimate = f$theta[["epsilon"]], se_type = "AR",
                ci_type = "whole_line"))
    }
    Fe <- unname(f$iv$F_eff[1])
    rows[[length(rows) + 1L]] <- mc_diag(name, list(F_eff = Fe, F_robust = unname(f$iv$F_robust[1]),
      rank_F = f$iv$rank$rank_F, weak_flag = Fe < 10, warned_weak = "reb_weak_instrument" %in% f$notes,
      AR_bounded = identical(a$type, "bounded"), n_clusters = f$n_clusters, df = f$df))
  }
  do.call(rbind, rows)
}

reb_el_fun <- function(cell, seed) {
  d <- reb_prep(do.call(reb_sim, c(list(cell = cell$sim_cell, seed = seed), cell$sim_args)))
  tr <- reb_truth(d)
  rows <- list()
  for (ft in cell$fits) {
    rows[[length(rows) + 1L]] <- reb_fit_rows(d, tr, ft$name, method = ft$method,
                                              cluster = if (identical(ft$cluster, "cell")) "cellid" else NULL,
                                              se_type = if (identical(ft$cluster, "cell")) "cluster_cell" else "cluster_unit",
                                              tests = isTRUE(ft$tests))
  }
  do.call(rbind, rows)
}

reb_el_cell <- function(id, code, label, sim_cell, sim_args = list(), fits, spec, g4, g4_fits = "iv",
                        g4_se = "cluster_unit", rec_reps = 1000L, test_targets = list(), expect = "") {
  list(id = id, code = code, layer = "reb", label = label, sim_cell = sim_cell, sim_args = sim_args, n = 6000L,
       fits = fits, spec = spec, g4 = g4, g4_fits = g4_fits, g4_se = g4_se, rec_reps = rec_reps, chunk = 1000L,
       test_targets = test_targets,
       estimator = "reb_elasticities (fe = twoway; IV with price_list, or OLS); reb_backfire; reb_iv diagnostics",
       dgp = paste0("reb_sim('", sim_cell, "', n_units = 300, n_periods = 20",
                    if (length(sim_args)) paste0(", ", paste(names(sim_args), unlist(sim_args), sep = " = ", collapse = ", ")),
                    ")"),
       truth_source = "reb_truth(sim): epsilon, xi, eta_E (and the null of each backfire test)",
       metrics = "bias, RMSE, SE/SD, t(G-1) Wald coverage; AR-set coverage; rejection rates; F_eff, rank_F",
       expect = expect, fun = reb_el_fun)
}
fit_iv <- function(name = "iv", cluster = "unit", tests = TRUE) list(name = name, method = "iv", cluster = cluster, tests = tests)
fit_ols <- list(name = "ols_endogenous", method = "ols", cluster = "unit", tests = FALSE)
T_SIZE_EDGE <- c(0.03, 0.07)    # one-sided tests with the null on the boundary
T_SIZE_INT <- c(0, 0.05)        # null in the interior, or the intersection-union test
T_POWER <- c(0.95, 1)

## ---- Part B: inverted-U tests -----------------------------------------------------------------------
tkc_h0_from_f <- function(f, lo = 0, hi = 10, h = 1e-6) {
  fp_lo <- (f(lo + h) - f(lo)) / h
  fp_hi <- (f(hi) - f(hi - h)) / h
  !(fp_lo > 1e-9 && fp_hi < -1e-9)
}

tkc_fun <- function(cell, seed) {
  if (cell$kind == "panel") {
    s <- do.call(reb_sim, c(list(cell = cell$sim_cell, seed = seed, par = cell$par), cell$sim_args))
    tr <- reb_truth(s)
    s$ln_T <- log(s$tokens)
    s$ln_P <- log(s$price)
    ctrl <- if (cell$fe == "unit") "ln_P" else NULL
    u <- mc_capture(reb_utest(s, y = "ln_T", x = "age", controls = ctrl, id = "id", time = "time", fe = cell$fe))
    tl <- mc_capture(reb_twolines(s, y = "ln_T", x = "age", controls = ctrl, id = "id", time = "time", fe = cell$fe))
    h0 <- !isTRUE(tr$inverted_u_in_age)
  } else {
    x <- stats::runif(cell$n, 0, 10)
    y <- cell$f(x) + stats::rnorm(cell$n, 0, cell$sd)
    dat <- data.frame(x = x, y = y)
    u <- mc_capture(reb_utest(dat, y = "y", x = "x", vcov = "HC3"))
    tl <- mc_capture(reb_twolines(dat, y = "y", x = "x", vcov = "HC3"))
    h0 <- tkc_h0_from_f(cell$f)
  }
  if (!is.na(u$error)) return(mc_error_rows("utest", u$error))
  if (!is.na(tl$error)) return(mc_error_rows("twolines", tl$error))
  u <- u$value
  tl <- tl$value
  tl_ok <- identical(tl$status, "ok")
  tl_rej <- tl_ok && isTRUE(tl$reject)
  rbind(
    mc_rows("tkc", c("utest", "twolines", "both"), kind = "test",
            estimate = c(u$p_value, if (tl_ok) tl$p_value else NA_real_, NA_real_),
            reject = c(isTRUE(u$reject), tl_rej, isTRUE(u$reject) && tl_rej), h0_true = h0),
    mc_diag("tkc", list(tl_not_testable_selection = !tl_ok && identical(tl$stage, "selection"),
                        tl_not_testable_test = !tl_ok && identical(tl$stage, "test"),
                        tl_break = if (!is.null(tl$selection$xc)) tl$selection$xc else NA_real_)))
}

tkc_panel <- function(id, code, label, sim_cell, par = NULL, sim_args = list(), fe = "unit", spec,
                      test_targets = list(), expect = "") {
  list(id = id, code = code, layer = "reb", label = label, kind = "panel", sim_cell = sim_cell, par = par,
       sim_args = sim_args, fe = fe, n = 3600L, spec = spec, g4 = FALSE, rec_reps = 4000L, chunk = 4000L,
       test_targets = test_targets,
       estimator = paste0("reb_utest and reb_twolines (x = age, fe = '", fe, "'", if (fe == "unit") ", control ln_P", "; unit clusters)"),
       dgp = paste0("reb_sim('", sim_cell, "', n_units = 300", if (!is.null(par)) paste0(", par = list(", paste(names(par), unlist(par), sep = " = ", collapse = ", "), ")"),
                    if (length(sim_args)) paste0(", ", paste(names(sim_args), unlist(sim_args), sep = " = ", collapse = ", ")), ")"),
       truth_source = "reb_truth(sim)$inverted_u_in_age (H0 true when FALSE)",
       metrics = "rejection rates at 0.05 of utest, twolines and both (the H-TKC rule); not-testable shares",
       expect = expect, fun = tkc_fun)
}
tkc_xsec <- function(id, code, label, f, sd, n, spec, test_targets = list(), expect = "", fdesc) {
  list(id = id, code = code, layer = "reb", label = label, kind = "xsec", f = f, sd = sd, n = n, spec = spec,
       g4 = FALSE, rec_reps = 4000L, chunk = 4000L, test_targets = test_targets,
       estimator = "reb_utest and reb_twolines (fe = 'none', HC3; rows are the split units)",
       dgp = sprintf("x ~ U(0, 10), y = %s + N(0, %.1f^2), n = %d (reference designs)", fdesc, sd, n),
       truth_source = "H0 computed from f: inverted U iff f'(0) > 0 and f'(10) < 0",
       metrics = "rejection rates at 0.05 of utest, twolines and both", expect = expect, fun = tkc_fun)
}
TL_NULL <- list(twolines = c(0, 0.07), both = c(0, 0.07))            # acceptance band, every null design
TL_FLAT <- list(twolines = c(0, 0.05), both = c(0, 0.05))            # rise-then-flat cells sit at alpha
TL_LIN <- list(twolines = c(0, 0.07), both = c(0, 0.07), utest = c(0, 0.05))   # quadratic correct, beta_2 = 0

MC_CELLS <- list(
  reb_tnd = reb_el_cell("reb_tnd", 301L, "REB-1 tokens_not_dollars: IV recovery and test power; OLS with the endogenous price",
    "tokens_not_dollars", fits = list(fit_iv(), fit_ols), spec = "correct (IV) + misspecified (OLS)", g4 = TRUE,
    rec_reps = 2000L,
    test_targets = list(token = T_POWER, spend_efficiency = T_POWER, spend_price = T_SIZE_INT,
                        spend_price_reverse = T_POWER, tokens_not_dollars = T_POWER),
    expect = "IV unbiased, targets met (reference: coverage 0.946-0.948, SE/SD 0.965-0.980); OLS biased towards zero"),
  reb_knife = reb_el_cell("reb_knife", 302L, "REB-2 knife_edge (epsilon = 1, eta_E = 0): size of the one-sided tests",
    "knife_edge", fits = list(fit_iv()), spec = "correct", g4 = TRUE, rec_reps = 2000L,
    test_targets = list(token = T_SIZE_EDGE, spend_efficiency = T_SIZE_EDGE, spend_price = T_SIZE_EDGE,
                        spend_price_reverse = T_SIZE_EDGE, tokens_not_dollars = T_SIZE_INT),
    expect = "each one-sided test rejects 0.03-0.07; the joint test is conservative (about 0.004)"),
  reb_nobf = reb_el_cell("reb_nobf", 303L, "REB-3 no_backfire (epsilon = 2/3, xi = 0.1)", "no_backfire",
    fits = list(fit_iv()), spec = "correct", g4 = TRUE, rec_reps = 2000L,
    test_targets = list(token = T_SIZE_INT, spend_efficiency = T_SIZE_INT, spend_price = T_SIZE_INT,
                        spend_price_reverse = T_POWER, tokens_not_dollars = T_SIZE_INT),
    expect = "targets met; backfire tests do not reject; epsilon < 1 detected"),
  reb_cl0 = reb_el_cell("reb_cl0", 304L, "REB-4 clustering level, no common shock (sd_common = 0): unit vs provider-period clusters",
    "tokens_not_dollars", sim_args = list(sd_common = 0),
    fits = list(fit_iv("iv_unit", "unit", tests = FALSE), fit_iv("iv_cell", "cell", tests = FALSE)),
    spec = "correct", g4 = TRUE, g4_fits = "iv_unit",
    expect = "unit clusters meet the targets (0.962); 80 provider-period clusters under-cover slightly (0.896, reported)"),
  reb_cl15 = reb_el_cell("reb_cl15", 305L, "REB-5 clustering level, common shock sd_common = 0.15 within provider-period cells",
    "tokens_not_dollars", sim_args = list(sd_common = 0.15),
    fits = list(fit_iv("iv_unit", "unit", tests = FALSE), fit_iv("iv_cell", "cell", tests = FALSE)),
    spec = "misspecified clustering (unit) vs instrument level (cell)", g4 = FALSE,
    expect = "unit clusters: coverage about 0.36 (reference run); provider-period clusters: about 0.88"),
  reb_weak10 = reb_el_cell("reb_weak10", 306L, "REB-6 weak instrument, sd_supply = 0.0026 (median effective F about 10)",
    "tokens_not_dollars", sim_args = list(sd_supply = 0.0026), fits = list(fit_iv("iv", "unit", tests = FALSE)),
    spec = "weak instrument", g4 = FALSE,
    expect = "Wald coverage below 0.95 and median bias towards OLS; AR set covers about 0.95; reb_weak_instrument raised in about half the draws"),
  reb_weak3 = reb_el_cell("reb_weak3", 307L, "REB-7 very weak instrument, sd_supply = 0.0015 (median effective F about 3-4)",
    "tokens_not_dollars", sim_args = list(sd_supply = 0.0015), fits = list(fit_iv("iv", "unit", tests = FALSE)),
    spec = "weak instrument", g4 = FALSE,
    expect = "Wald intervals unreliable; AR set covers about 0.95 and is often unbounded; flag raised in most draws"),
  ## Part B: designs of section 9.3 of the REB specification
  tkc_P1 = tkc_panel("tkc_P1", 311L, "P1 true inverted U (tkc_inverted_u, peak 5.02)", "tkc_inverted_u",
    spec = "power", test_targets = list(utest = T_POWER, twolines = T_POWER, both = T_POWER),
    expect = "both tests reject in at least 95% (reference 1.000)"),
  tkc_P2 = tkc_panel("tkc_P2", 312L, "P2 monotone concave (tkc_monotone)", "tkc_monotone", spec = "null",
    test_targets = TL_NULL, expect = "twolines about 0.001; Lind-Mehlum rejects (quadratic misspecified)"),
  tkc_P3 = tkc_panel("tkc_P3", 313L, "P3 monotone, slow plateau (eta_E = 0, x_0 = 3)", "tkc_plateau", par = list(x_0 = 3),
    spec = "null", test_targets = TL_NULL, expect = "twolines about 0.007"),
  tkc_P4 = tkc_panel("tkc_P4", 314L, "P4 late weak downturn (g_age = 0.05, peak 9.84)", "tkc_inverted_u",
    par = list(g_age = 0.05), spec = "power (weak alternative)",
    expect = "twolines power about 0.03 (OP-N3: the split halves the sample)"),
  tkc_P5 = tkc_panel("tkc_P5", 315L, "P5 calendar-driven, unit effects (age mechanism absent)", "tkc_calendar",
    spec = "misspecified (calendar trend not controlled)",
    expect = "both tests reject about 1.0: they see the calendar path, not an age mechanism (documented)"),
  tkc_P6 = tkc_panel("tkc_P6", 316L, "P6 calendar-driven, period effects (no control)", "tkc_calendar", fe = "time",
    spec = "null", test_targets = TL_NULL, expect = "twolines about 0.005"),
  tkc_P7 = tkc_panel("tkc_P7", 317L, "P7 rise then flat, x_0 = 1", "tkc_plateau", par = list(x_0 = 1), spec = "null (at alpha)",
    test_targets = TL_FLAT, expect = "twolines about 0.032"),
  tkc_P8 = tkc_panel("tkc_P8", 318L, "P8 rise then flat, x_0 = 0.5 (tkc_plateau)", "tkc_plateau", spec = "null (at alpha)",
    test_targets = TL_FLAT, expect = "twolines about 0.044"),
  tkc_P9 = tkc_panel("tkc_P9", 319L, "P9 linear null, rising (b_max = 0)", "tkc_monotone", sim_args = list(b_max = 0),
    spec = "null", test_targets = TL_LIN, expect = "twolines about 0.003; Lind-Mehlum 0"),
  tkc_P10 = tkc_panel("tkc_P10", 320L, "P10 linear null, flat (b_max = 0, eta_E = 0)", "tkc_plateau", sim_args = list(b_max = 0),
    spec = "null", test_targets = TL_LIN, expect = "twolines about 0.005; Lind-Mehlum about 0.03"),
  tkc_C1 = tkc_xsec("tkc_C1", 321L, "C1 rise then flat, n = 400", function(x) pmin(x, 4) / 4, 0.3, 400L,
    spec = "null (at alpha)", test_targets = TL_FLAT, expect = "twolines about 0.048", fdesc = "min(x, 4)/4"),
  tkc_C2 = tkc_xsec("tkc_C2", 322L, "C2 rise then flat, n = 2000", function(x) pmin(x, 4) / 4, 0.3, 2000L,
    spec = "null (at alpha)", test_targets = TL_FLAT, expect = "twolines about 0.045", fdesc = "min(x, 4)/4"),
  tkc_C3 = tkc_xsec("tkc_C3", 323L, "C3 linear null, rising, n = 400", function(x) 0.05 * x, 0.3, 400L,
    spec = "null", test_targets = TL_LIN, expect = "twolines about 0.027", fdesc = "0.05 x"),
  tkc_C4 = tkc_xsec("tkc_C4", 324L, "C4 linear null, rising, n = 2000", function(x) 0.05 * x, 0.3, 2000L,
    spec = "null", test_targets = TL_LIN, expect = "twolines about 0.016", fdesc = "0.05 x"),
  tkc_C5 = tkc_xsec("tkc_C5", 325L, "C5 linear null, flat, n = 400", function(x) 0 * x, 0.3, 400L,
    spec = "null", test_targets = TL_LIN, expect = "twolines about 0.002", fdesc = "0"),
  tkc_C6 = tkc_xsec("tkc_C6", 326L, "C6 linear null, flat, n = 2000", function(x) 0 * x, 0.3, 2000L,
    spec = "null", test_targets = TL_LIN, expect = "twolines about 0.004", fdesc = "0"),
  tkc_C7 = tkc_xsec("tkc_C7", 327L, "C7 saturating, n = 400", function(x) 1.2 * (1 - exp(-x / 3)), 0.3, 400L,
    spec = "null", test_targets = TL_NULL, expect = "twolines about 0.030", fdesc = "1.2 (1 - exp(-x/3))"),
  tkc_C8 = tkc_xsec("tkc_C8", 328L, "C8 inverted U, n = 400", function(x) -0.08 * (x - 6)^2, 0.8, 400L,
    spec = "power", test_targets = list(twolines = T_POWER, both = T_POWER, utest = T_POWER),
    expect = "twolines about 0.98", fdesc = "-0.08 (x - 6)^2")
)

if (sys.nframe() == 0L) {
  args <- mc_args()
  mc_run_layer(MC_CELLS, "reb", file.path(MC_DIR, "mc_reb.R"), args)
  source(file.path(MC_DIR, "mc_summarise.R"))
  mc_summarise(args$outdir)
}

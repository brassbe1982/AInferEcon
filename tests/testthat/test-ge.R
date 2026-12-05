# Tests of the ge_ layer against GE_v1.0.md (02_Monograph/specs/GE_v1.0.md):
# test points TP-G01 to TP-G39 (section 8.2) and the acceptance
# criterion (section 5.2): the 47 manifest entries of
# ge_truth() reproduced by package calls to 1e-8 in manifest units, with the
# unchanged stage-A iteration and path seeds 2027-2226.
# Labels: every ge_ number is calibration output or simulation output of the
# CompEcon calibration scenario of November 2026; none is an estimate. Inputs
# of TP-G06 to G10, G27, G29, G34, G35, G39 are arbitrary test points.
# Fixtures (tests/testthat/fixtures) are reference output of the unmodified
# engine (02_Monograph/audit/scripts_GE_spec).

## ---- shared objects ------------------------------------------------------------
cal <- ge_calibrate()
par0 <- ge_params()
prov0 <- ge_providers()
st <- prov0$strategic
eps <- cal$epsilon
fx <- function(f) testthat::test_path("fixtures", f)

ge_cache <- new.env()
cached <- function(name, expr) {
  if (!exists(name, envir = ge_cache, inherits = FALSE)) {
    assign(name, expr, envir = ge_cache)
  }
  get(name, envir = ge_cache)
}
p2027 <- function() cached("p2027", ge_path(seed = 2027))
p99 <- function() cached("p99", ge_path(seed = 99))
mc200 <- function() cached("mc200", ge_mc(R = 200, seed = 2026))
mc20 <- function() cached("mc20", ge_mc(R = 20, seed = 2026))

# Engine column names of the reference files -> package names (GE v1.0, 4.7).
macro_map <- c(run = "run", t = "quarter", year = "year", tokens = "tokens",
               price_index = "price_index", ces_price = "ces_price",
               spend = "spend", market_value_annual = "market_value_annual",
               software = "software", W = "W", CS = "CS", PS = "PS",
               W_FB = "W_FB", DWL_cournot = "DWL_cournot",
               DWL_compute = "DWL_compute", HHI = "HHI",
               lerner_avg = "lerner_avg", agentic_share = "agentic_share",
               agentic_multiplier = "agentic_multiplier",
               token_gini = "token_gini", tokens_per_dev = "tokens_per_dev",
               compute_use = "compute_use", theta = "chi", demand_scale = "B",
               capex_annual = "capex_annual", rationed = "rationed",
               utilisation_avg = "utilisation_avg")
firm_map <- c(run = "run", t = "quarter", provider = "provider",
              active = "active", price = "price",
              price_unconstrained = "price_unconstrained", mc = "mc",
              tokens = "tokens", demand = "demand", capacity = "capacity",
              utilisation = "utilisation",
              scarcity_premium = "scarcity_premium",
              share_spend = "share_spend", share_tokens = "share_tokens",
              lerner = "lerner", revenue = "revenue", profit = "profit",
              investment_rate = "investment_rate",
              gpu_stock = "compute_stock")
stageA_macro <- unname(macro_map)

rel_diff <- function(a, b) {
  a <- as.numeric(a)
  b <- as.numeric(b)
  both_na <- is.na(a) & is.na(b)
  d <- abs(a - b) / pmax(abs(b), 1e-300)
  d[both_na] <- 0
  d[a == b & !both_na] <- 0
  max(d)
}

# Scenario summary of TP-G31 (tokens q40, price index q9, W q20, HHI q40,
# present-value loss in percent, rationed quarters).
scen_summ <- function(m) {
  df <- 1.05^(-m$quarter / 4)
  c(tokens_q40 = m$tokens[41], price_index_q9 = m$price_index[10],
    W_q20 = m$W[21], HHI_q40 = m$HHI[41],
    pv_loss_pct = 100 * sum(df * (m$DWL_cournot + m$DWL_compute)) /
      sum(df * m$W_FB),
    rationed_quarters = sum(m$rationed))
}

# Test scenario of 4.5.1 (TP-G34, TP-G35): four near-symmetric strategic
# providers, no fringe (test point).
prov_ns <- data.frame(provider = paste0("S", 1:4), strategic = rep(TRUE, 4),
                      s = c(0.26, 0.25, 0.25, 0.24), P = rep(3, 4),
                      u0 = c(0.93, 0.92, 0.85, 0.88),
                      stringsAsFactors = FALSE)
w_ns <- c(0.26, 0.25, 0.25, 0.24)

## ---- inputs ---------------------------------------------------------------------

test_that("TP-G01: ge_providers, ge_params, ge_sources equal the engine's", {
  pr <- ge_providers()
  expect_equal(names(pr), c("provider", "strategic", "s", "P", "u0"))
  expect_identical(pr$provider, c("Anthropic", "OpenAI", "Google", "xAI",
                                  "Open-weight fringe"))
  expect_identical(pr$strategic, c(TRUE, TRUE, TRUE, TRUE, FALSE))
  expect_identical(pr$s, c(0.47, 0.27, 0.12, 0.04, 0.10))
  expect_identical(pr$P, c(6.00, 5.00, 2.50, 2.50, 0.60))
  expect_identical(pr$u0, c(0.93, 0.92, 0.85, 0.88, 0.80))
  # the engine's default_params(), values typed from ge_engine.R, names of 1.1
  eng <- list(40, 0.42, 3.0, 0.0, 100, 600, 0.10, 0.35, 3.0, 0.25, 0.02,
              0.30, 0.45, 0.20, 4.0, 0.20, 4, 1.00, 0.54, 0.18, 0.03, 0.90,
              0.35, 0.85, 0.70, 0.04, 1500, 0.60, 0.25, 0.90, 0.015, 0.20,
              0.6, 0.35, 0.60, 0.15, 4, c(0, 0, 0, 0, 0), c(0, 0, 0, 0, 0),
              0, 0, 0, 0, FALSE, 0.5, 0.08, NA, NA)
  names(eng) <- c("n_quarters", "alpha_T", "sigma_M", "kappa",
                  "spend0_annual", "capex0_annual", "g_J", "g_scope0",
                  "efold_scope", "g_chi", "sd_chi", "g_hw_cost", "g_Kc",
                  "g_Kc_floor", "efold_mature", "delta", "L_b", "iota_Psi",
                  "rho_I", "iota_pi", "sd_I", "g_power_max", "g_power_floor",
                  "u_target", "rho_B", "sd_B", "J", "sd_A", "adopt0",
                  "adopt_max", "bass_p", "bass_q", "adopt_sel", "b_bar",
                  "b_max", "g_b", "tau_policy", "subsidy", "P_cap",
                  "Kc_shock", "adopt_shock", "export_ctrl",
                  "openweight_gain", "entry", "entry_quality", "entry_cap",
                  "sigma_M_policy", "kappa_policy")
  expect_identical(ge_params(), eng)
  expect_length(ge_params(), 48)
  expect_identical(ge_params(sigma_M_policy = 6)$sigma_M_policy, 6)
  expect_error(ge_params(phi = 1), "Unknown")
  expect_error(ge_params(version = "other"), "compecon")
  so <- ge_sources()
  expect_equal(nrow(so), 11L)
  expect_identical(so$Item[c(1, 10)], c("API spend shares (enterprise)",
                                        "Token output elasticity alpha"))
  expect_identical(so$Value_used[3], "Blended $/M (3:1): 6.0, 5.0, 2.5, 2.5, 0.6")
  expect_identical(so$Source[11], "Manuscript calibration")
})

test_that("TP-G02: ge_calibrate (calibration; manifest eps_T, ge_L_*)", {
  expect_s3_class(cal, "ge_calibration_fit")
  ge_near(cal$epsilon, 1.724137931034483, 1e-14)
  ge_near(cal$L0, c(0.449266666666667, 0.399933333333333, 0.362933333333333,
                    0.3432, 0), 1e-14)
  ge_near(cal$c0, c(3.3044, 3.00033333333333, 1.59266666666667, 1.642, 0.6),
          1e-13)
  ge_near(cal$varpi0, c(0.684853881648183, 0.273212984700073,
                        0.0303569983000081, 0.010118999433336,
                        0.00145713591840039), 1e-14)
  ge_near(cal$tokens0, c(1.95833333333333, 1.35, 1.2, 0.4, 4.16666666666667),
          1e-13)
  ge_near(cal$K_c0, c(2.105734767025089, 1.467391304347826, 1.411764705882353,
                      0.454545454545455, 5.208333333333333), 1e-13)
  ge_near(cal$P0, 4.970513051989704, 1e-13)
  ge_near(cal$Q0, 5.029661875647316, 1e-13)
  ge_near(cal$B0, 79.841841706457203, 1e-11)
  expect_output(print(cal), "calibration")
  bad <- prov0
  bad$u0[1] <- 1.2
  expect_error(ge_calibrate(bad), "u0")
  expect_error(ge_calibrate(prov0[, 1:3]), "columns")
})

## ---- within-period equilibrium -----------------------------------------------------

test_that("TP-G03: equilibrium at the calibration (manifest ge_HHI0, ge_lerner0)", {
  eq <- ge_solve(cal$varpi0, cal$c0, cal$K_c0, cal$B0, eps, 3, st, 0)
  expect_s3_class(eq, "ge_eq")
  expect_equal(eq$iter, 23L)
  expect_true(eq$converged)
  expect_identical(eq$method, "iteration")
  expect_lt(max(abs(eq$P - c(6, 5, 2.5, 2.5, 0.6))), 1e-8)
  ge_near(sum(eq$s^2), 0.319799999908384, 1e-15)
  ge_near(sum(eq$s * eq$L), 0.376417333644883, 1e-15)
  expect_false(eq$rationed)
  expect_identical(eq$L_capped, rep(FALSE, 5))
  expect_output(print(eq), "converged")
})

test_that("TP-G04: Cournot loss share at quarter 0 (manifest ge_dwlc0, ge_cum_c)", {
  eqU <- ge_solve(cal$varpi0, cal$c0, rep(Inf, 5), cal$B0, eps, 3, st, 0)
  wU <- ge_welfare(eqU$T_s, eqU$P, cal$c0, cal$varpi0, cal$B0, eps, 3)
  PFB <- sum(cal$varpi0 * cal$c0^(1 - 3))^(1 / (1 - 3))
  TFB <- cal$B0 * PFB^(-eps) * cal$varpi0 * (cal$c0 / PFB)^(-3)
  wFB <- ge_welfare(TFB, cal$c0, cal$c0, cal$varpi0, cal$B0, eps, 3)
  ge_near(100 * (wFB["W"] - wU["W"]) / wFB["W"], 12.2053201718946, 1e-11)
  expect_named(wU, c("W", "CS", "PS", "Qc"))
})

test_that("TP-G06: ge_solve against root finding in six cases; identical to the engine", {
  cases <- list(list(cal$K_c0, 0, NULL, cal$B0),
                list(rep(Inf, 5), 0, NULL, cal$B0),
                list(cal$K_c0, 0, NULL, 1.6 * cal$B0),
                list(cal$K_c0, 0.5, NULL, 1.6 * cal$B0),
                list(cal$K_c0, 1, NULL, 1.6 * cal$B0),
                list(cal$K_c0, 0, c(6.5, 0, 0, 0, 0), 1.6 * cal$B0))
  iters <- c(23, 23, 47, 44, 34, 34)
  eng_names <- c("p", "q", "qs", "pU", "s", "P", "Q", "L", "iter", "rationed")
  pkg_names <- c("P", "T_d", "T_s", "P_U", "s", "P_ces", "Q", "L", "iter",
                 "rationed")
  for (i in seq_along(cases)) {
    z <- cases[[i]]
    e <- ge_solve(cal$varpi0, cal$c0, z[[1]], z[[4]], eps, 3, st, z[[2]],
                  z[[3]])
    r <- AInferEcon:::.ge_solve_roots(cal$varpi0, cal$c0, z[[1]], z[[4]],
                                      eps, 3, st, z[[2]], z[[3]])
    expect_lt(max(abs(log(e$P) - log(r))), 5e-9)
    expect_equal(e$iter, iters[i])
    expect_true(e$converged)
    expect_identical(e$L_capped, rep(FALSE, 5))
    e14 <- ge_solve(cal$varpi0, cal$c0, z[[1]], z[[4]], eps, 3, st, z[[2]],
                    z[[3]], tol = 1e-14, maxit = 20000)
    expect_lt(max(abs(log(e14$P) - log(r))), 1e-12)
    ref <- ref_solve_eq(cal$varpi0, cal$c0, z[[1]], z[[4]], eps, 3, st,
                        z[[2]], z[[3]])
    expect_identical(unname(unclass(e)[pkg_names]), unname(ref[eng_names]))
    bound <- which(log(e$P / e$P_U) > 1e-6)
    if (i %in% 3:4) expect_equal(bound, 1:5)
    if (i == 5) expect_equal(bound, c(1, 5))
    if (i == 6) {
      expect_equal(bound, 1:5)
      ge_near(e$T_d[1] / cal$K_c0[1], 1.36977104436259, 1e-9)
      expect_true(e$rationed)
      ge_near(e$P[1], 6.5, 1e-9)
    }
  }
})

test_that("TP-G07: case 3 at tol = 1e-14 (all providers capacity-bound)", {
  e <- ge_solve(cal$varpi0, cal$c0, cal$K_c0, 1.6 * cal$B0, eps, 3, st, 0,
                tol = 1e-14, maxit = 20000)
  ge_near(e$P, c(7.49641899670837, 6.22454435643014, 3.03124660743031,
                 3.06649682029723, 0.712945280890131), 1e-9)
  ge_near(e$P_U, c(5.97361804702295, 4.9922991798916, 2.50459939203033,
                   2.50059208192717, 0.6), 1e-9)
  ge_near(log(e$P / e$P_U), c(0.227072657548076, 0.220603682777043,
                              0.19084515809824, 0.204008272562842,
                              0.172475017358483), 1e-9)
  ge_near(e$T_d / cal$K_c0, rep(1, 5), 1e-10)
  expect_gt(min(e$P - e$P_U), 0)
  expect_lt(max(abs((e$P - e$P_U) * (cal$K_c0 - e$T_d))), 1e-10)
})

test_that("TP-G08: welfare identities at the unconstrained equilibrium (P-G4)", {
  e <- ge_solve(cal$varpi0, cal$c0, rep(Inf, 5), cal$B0, eps, 3, st, 0,
                tol = 1e-14, maxit = 20000)
  w <- ge_welfare(e$T_s, e$P, cal$c0, cal$varpi0, cal$B0, eps, 3)
  spend <- sum(e$P * e$T_s)
  Lbar <- sum(e$s * e$L)
  ge_near(spend, 25, 1e-10)
  ge_near(w["CS"], spend / (eps - 1), 1e-10)
  ge_near(w["CS"], 34.5238095238094, 1e-10)
  ge_near(w["PS"], spend * Lbar, 1e-10)
  ge_near(w["PS"], 9.41043333333337, 1e-10)
  ge_near(w["W"], w["CS"] + w["PS"], 1e-12)
  PFB <- sum(cal$varpi0 * cal$c0^(-2))^(-1 / 2)
  ge_near(PFB, 2.97693447080289, 1e-12)
  WFB <- cal$B0 * PFB^(1 - eps) / (eps - 1)
  ge_near(WFB, 50.0420332196717, 1e-10)
  ge_near(e$P_ces, 4.97051305198973, 1e-12)
  share_cf <- 1 - (e$P_ces / PFB)^(1 - eps) * (1 + (eps - 1) * Lbar)
  ge_near(share_cf, 0.122053201469998, 1e-10)
  ge_near((WFB - w["W"]) / WFB, 0.122053201469998, 1e-10)
  # the manifest's 12.2053201718946 carries the solver error (E-GE-12)
  expect_gt(abs(12.2053201718946 - 100 * share_cf), 1e-8)
})

test_that("TP-G09: conduct kappa = 0.3 and 1 (loss share and mean Lerner)", {
  PFB <- sum(cal$varpi0 * cal$c0^(-2))^(-1 / 2)
  WFB <- cal$B0 * PFB^(1 - eps) / (eps - 1)
  for (k in list(c(0.3, 0.146503026729844, 0.406812166604713),
                 c(1, 0.20756994571718, 0.460752645800989))) {
    e <- ge_solve(cal$varpi0, cal$c0, rep(Inf, 5), cal$B0, eps, 3, st, k[1],
                  tol = 1e-14, maxit = 20000)
    w <- ge_welfare(e$T_s, e$P, cal$c0, cal$varpi0, cal$B0, eps, 3)
    Lbar <- sum(e$s * e$L)
    ge_near((WFB - w["W"]) / WFB, k[2], 1e-10)
    ge_near(Lbar, k[3], 1e-10)
    ge_near(1 - (e$P_ces / PFB)^(1 - eps) * (1 + (eps - 1) * Lbar), k[2],
            1e-10)
  }
})

test_that("TP-G10: balanced growth leaves utilisation and premia unchanged (P-G7)", {
  gB <- 0.3
  gchi <- 0.25
  gK <- gB + (eps - 1) * gchi
  e1 <- ge_solve(cal$varpi0, cal$c0, cal$K_c0, 1.6 * cal$B0, eps, 3, st, 0,
                 tol = 1e-14, maxit = 20000)
  e2 <- ge_solve(cal$varpi0, cal$c0 * exp(-gchi), cal$K_c0 * exp(gchi + gK),
                 1.6 * cal$B0 * exp(gB), eps, 3, st, 0, tol = 1e-14,
                 maxit = 20000)
  ge_near(e2$T_d / (cal$K_c0 * exp(gchi + gK)), e1$T_d / cal$K_c0, 1e-12)
  ge_near(log(e2$P / e2$P_U), log(e1$P / e1$P_U), 1e-12)
  share <- function(cc, B) {
    e <- ge_solve(cal$varpi0, cc, rep(Inf, 5), B, eps, 3, st, 0, tol = 1e-14,
                  maxit = 20000)
    PFB <- sum(cal$varpi0 * cc^(-2))^(-1 / 2)
    WFB <- B * PFB^(1 - eps) / (eps - 1)
    (WFB - ge_welfare(e$T_s, e$P, cc, cal$varpi0, B, eps, 3)["W"]) / WFB
  }
  ge_near(share(cal$c0 / 1.9, 7 * cal$B0), 0.122053201469998, 1e-12)
})

test_that("TP-G27: failure modes of ge_solve and ge_welfare", {
  expect_error(ge_solve(cal$varpi0, cal$c0, c(0, cal$K_c0[-1]), cal$B0, eps,
                        3, st, 0), "row 1")
  expect_error(ge_solve(cal$varpi0, cal$c0, cal$K_c0, cal$B0, eps, 1, st, 0),
               "sigma_M")
  expect_warning(e13 <- ge_solve(cal$varpi0, cal$c0, rep(Inf, 5), cal$B0, eps,
                                 1.3, st, 0), "uniqueness")
  expect_equal(e13$iter, 25L)
  e13b <- suppressWarnings(ge_solve(cal$varpi0, cal$c0, rep(Inf, 5), cal$B0,
                                    eps, 1.3, st, 0, tol = 1e-12))
  expect_equal(e13b$iter, 36L)
  e19 <- ge_solve(w_ns, rep(1, 4), rep(Inf, 4), 1, eps, 19, rep(TRUE, 4), 0,
                  fallback = "none")
  expect_equal(e19$iter, 475L)
  expect_true(e19$converged)
  for (sg in c(19.5, 21)) {
    expect_warning(e <- ge_solve(w_ns, rep(1, 4), rep(Inf, 4), 1, eps, sg,
                                 rep(TRUE, 4), 0, fallback = "none"),
                   "did not meet the stop rule")
    expect_false(e$converged)
    expect_equal(e$iter, 2000L)
    expect_identical(e$method, "iteration")
  }
  expect_error(ge_welfare(cal$tokens0, prov0$P, cal$c0, cal$varpi0, cal$B0,
                          0.9, 3), "epsilon")
  expect_error(ge_solve(cal$varpi0, cal$c0[-1], cal$K_c0, cal$B0, eps, 3, st),
               "equal lengths")
  expect_error(ge_solve(rep(0, 5), cal$c0, cal$K_c0, cal$B0, eps, 3, st),
               "positive")
})

test_that("TP-G28: capacity-aware first best W_FBK (P-G5)", {
  e <- ge_solve(cal$varpi0, cal$c0, cal$K_c0, cal$B0, eps, 3, st, 0)
  W <- ge_welfare(e$T_s, e$P, cal$c0, cal$varpi0, cal$B0, eps, 3)["W"]
  eK <- ge_solve(cal$varpi0, cal$c0, cal$K_c0, cal$B0, eps, 3,
                 rep(FALSE, 5), 0)
  WK <- ge_welfare(eK$T_s, eK$P, cal$c0, cal$varpi0, cal$B0, eps, 3)["W"]
  ge_near(WK, 44.7490995475883, 1e-9)
  expect_equal(which(log(eK$P / eK$P_U) > 1e-6), 1:4)
  PFB <- sum(cal$varpi0 * cal$c0^(-2))^(-1 / 2)
  TFB <- cal$B0 * PFB^(-eps) * cal$varpi0 * (cal$c0 / PFB)^(-3)
  WFB <- ge_welfare(TFB, cal$c0, cal$c0, cal$varpi0, cal$B0, eps, 3)["W"]
  ge_near((WFB - WK) / WFB, 0.105769756573414, 1e-9)
  ge_near((WK - W) / WFB, 0.0162834451455324, 1e-9)
  ge_near((WFB - WK) / WFB + (WK - W) / WFB, 0.122053201718946, 1e-9)
  # all providers bound (case 3 of TP-G06): W_FBK = W
  e3 <- ge_solve(cal$varpi0, cal$c0, cal$K_c0, 1.6 * cal$B0, eps, 3, st, 0)
  k3 <- ge_solve(cal$varpi0, cal$c0, cal$K_c0, 1.6 * cal$B0, eps, 3,
                 rep(FALSE, 5), 0)
  W3 <- ge_welfare(e3$T_s, e3$P, cal$c0, cal$varpi0, 1.6 * cal$B0, eps, 3)
  K3 <- ge_welfare(k3$T_s, k3$P, cal$c0, cal$varpi0, 1.6 * cal$B0, eps, 3)
  ge_near(K3["W"], 64.1998799326513, 1e-9)
  ge_near(W3["W"], K3["W"], 1e-9)
})

test_that("TP-G29: DWL_compute is not signed (P-G6)", {
  e <- ge_solve(cal$varpi0, cal$c0, rep(Inf, 5), cal$B0, eps, 3, st, 0,
                tol = 1e-14, maxit = 20000)
  WU <- ge_welfare(e$T_s, e$P, cal$c0, cal$varpi0, cal$B0, eps, 3)["W"]
  dW <- vapply(c(5, 4, 1), function(i) {
    cp <- rep(Inf, 5)
    cp[i] <- 0.6 * e$T_s[i]
    e2 <- ge_solve(cal$varpi0, cal$c0, cp, cal$B0, eps, 3, st, 0,
                   tol = 1e-14, maxit = 20000)
    unname(ge_welfare(e2$T_s, e2$P, cal$c0, cal$varpi0, cal$B0, eps, 3)["W"] -
             WU)
  }, 0)
  ge_near(dW, c(0.0193945009442515, -0.133085574175112, -2.26192927524028),
          1e-8)
})

test_that("TP-G39: the converged flag and L_capped", {
  e23 <- ge_solve(cal$varpi0, cal$c0, cal$K_c0, cal$B0, eps, 3, st, 0,
                  maxit = 23)
  expect_equal(e23$iter, 23L)
  expect_true(e23$converged)
  expect_warning(e22 <- ge_solve(cal$varpi0, cal$c0, cal$K_c0, cal$B0, eps, 3,
                                 st, 0, maxit = 22, fallback = "none"),
                 "stop rule")
  expect_equal(e22$iter, 22L)
  expect_false(e22$converged)
  expect_warning(ec <- ge_solve(c(0.6, 0.4), c(1, 1), c(Inf, Inf), 1, 0.8, 3,
                                c(TRUE, TRUE), 1), "cap 0.95 binds")
  ge_near(ec$P, c(20, 20), 1e-12)
  expect_equal(ec$iter, 1L)
  expect_identical(ec$L_capped, c(TRUE, TRUE))
})

test_that("TP-G35: stage-B fallback of ge_solve (nested root finding)", {
  z <- ge_solve(w_ns, rep(1, 4), rep(Inf, 4), 1, eps, 21, rep(TRUE, 4), 0)
  expect_identical(z$method, "roots")
  expect_true(z$converged)
  expect_equal(z$iter, 2000L)
  ge_near(z$P, c(1.22242762627917, 1.22059360675128, 1.22059360675128,
                 1.21869253276606), 1e-12)
  expect_lt(z$residual, 1e-9)
  for (sg in c(19.5, 20, 25, 40)) {
    z <- ge_solve(w_ns, rep(1, 4), rep(Inf, 4), 1, eps, sg, rep(TRUE, 4), 0)
    expect_identical(z$method, "roots")
    expect_true(z$converged)
  }
  # converged iteration: the fallback is never called (stage-A result)
  a <- ge_solve(cal$varpi0, cal$c0, cal$K_c0, cal$B0, eps, 3, st, 0)
  b <- ge_solve(cal$varpi0, cal$c0, cal$K_c0, cal$B0, eps, 3, st, 0,
                fallback = "none")
  expect_identical(a, b)
})

## ---- paths ------------------------------------------------------------------------

test_that("TP-G05: quarter 0 of ge_path(seed = 2027)", {
  m <- p2027()$macro[1, ]
  ge_near(m$W, 43.934242844685, 1e-9)
  ge_near(m$CS, 34.523809507900, 1e-9)
  ge_near(m$PS, 9.410433336785, 1e-9)
  ge_near(m$W_FB, 50.042033219672, 1e-9)
  ge_near(m$DWL_cournot, 6.107790374987, 1e-9)
  ge_near(m$DWL_compute, 0, 1e-9)
  ge_near(m$W, m$CS + m$PS, 1e-12)
  ge_near(m$capex_annual, 600, 1e-9)
  ge_near(m$agentic_share, 0.242, 1e-15)
  ge_near(m$token_gini, 0.695278432579556, 1e-12)
})

test_that("TP-G11: ge_path is reproducible and equals the engine's reference path", {
  p <- p2027()
  p2 <- p99()
  expect_s3_class(p, "ge_path")
  expect_identical(p, ge_path(seed = 2027))
  expect_equal(ncol(p$firm), 19L)
  expect_equal(ncol(p$macro), 37L)
  expect_identical(names(p$macro)[1:27], stageA_macro)
  expect_identical(names(p$firm), unname(firm_map))
  f0 <- p$firm[p$firm$quarter == 0, ]
  f0b <- p2$firm[p2$firm$quarter == 0, ]
  expect_identical(f0[, -1], f0b[, -1])
  dev <- c("agentic_share", "agentic_multiplier", "token_gini")
  m0 <- p$macro[1, ]
  m0b <- p2$macro[1, ]
  expect_identical(m0[setdiff(names(m0), c("run", dev))],
                   m0b[setdiff(names(m0b), c("run", dev))])
  ge_near(unlist(m0[dev]), c(0.242, 1.20890271660458, 0.695278432579556),
          1e-13)
  ge_near(unlist(m0b[dev]), c(0.248666666666667, 1.20497697505472,
                              0.685549072775341), 1e-13)
  rm_ <- utils::read.csv(fx("ref_path_seed2027_macro.csv"), strip.white = TRUE)
  rf_ <- utils::read.csv(fx("ref_path_seed2027_firm.csv"), strip.white = TRUE,
                         stringsAsFactors = FALSE)
  expect_equal(dim(rm_), c(41L, 27L))
  expect_equal(dim(rf_), c(205L, 19L))
  for (k in setdiff(names(macro_map), "rationed")) {
    expect_lt(rel_diff(p$macro[[macro_map[[k]]]], rm_[[k]]), 1e-10)
  }
  expect_identical(p$macro$rationed, as.logical(rm_$rationed))
  for (k in setdiff(names(firm_map), c("provider", "active"))) {
    expect_lt(rel_diff(p$firm[[firm_map[[k]]]], rf_[[k]]), 1e-10)
  }
  expect_identical(p$firm$provider, rf_$provider)
  expect_identical(p$firm$active, as.logical(rf_$active))
  ge_near(p$macro$chi[2], 1.05587151450223, 1e-13)
  ge_near(p$macro$tokens[41], 6040.81799091382, 1e-9)
  ge_near(p$macro$price_index[10], 1.98996603648726, 1e-13)
  expect_output(print(p), "GE path")
  # seed = NULL leaves the generator alone
  set.seed(5)
  a <- stats::runif(1)
  set.seed(5)
  invisible(ge_path(par = modifyList(par0, list(n_quarters = 1)),
                    seed = NULL))
  expect_false(identical(stats::runif(1), a))
  expect_error(ge_path(seed = c(1, 2)), "seed")
  expect_error(ge_path(par = par0[-1]), "incomplete")
})

test_that("TP-G12: draw-order fingerprint of 4.7", {
  expect_identical(RNGkind()[1:3], c("Mersenne-Twister", "Inversion",
                                     "Rejection"))
  J <- par0$J
  TT <- par0$n_quarters
  set.seed(2027)
  lnA <- stats::rnorm(J, 0, par0$sd_A)
  u_el <- stats::runif(J)
  u_ad <- stats::runif(J)
  b0 <- stats::rbeta(J, 4 * par0$b_bar, 4 * (1 - par0$b_bar))
  U_adopt <- matrix(stats::runif(J * (TT + 1)), nrow = J)
  U_switch <- stats::runif(J)
  e_chi <- stats::rnorm(TT + 1)
  e_B <- stats::rnorm(TT + 1)
  e_I <- matrix(stats::rnorm((TT + 1) * 8), nrow = TT + 1)
  ge_near(c(lnA[1], u_el[1], u_ad[1], b0[1], U_adopt[1, 1], U_switch[1],
            e_chi[2], e_B[2], e_I[1, 1], e_I[41, 8], stats::runif(1)),
          c(-0.560926775598736, 0.857222896069288, 0.466069033835083,
            0.337926343560931, 0.151687700068578, 0.677556948969141,
            -0.40667469957205, 1.09998456718613, 0.492564145219518,
            0.018485971401161, 0.00346463057212532), 1e-14)
})

test_that("TP-G13: capital law with orders usable L_b + 1 quarters later (P-G8(iii))", {
  gpow <- function(tau) (par0$g_power_floor + (par0$g_power_max -
    par0$g_power_floor) * exp(-(tau / 4) / par0$efold_mature)) / 4
  for (p in list(p2027(), p99())) {
    f <- p$firm
    e02 <- 0
    e01 <- 0
    for (pv in unique(f$provider)) {
      g <- f[f$provider == pv, ]
      K <- g$compute_stock
      ir <- g$investment_rate
      ord <- function(q) if (q < 0) ir[1] * K[1] else ir[q + 2] * K[q + 1]
      expect_equal(ir[1], 0.1625)
      for (tau in 0:39) {
        cap_g <- max(K[tau + 1] * exp(gpow(tau)), 1e-12)
        law <- function(lag) min((1 - par0$delta / 4) * K[tau + 1] +
                                   ord(tau - lag), cap_g)
        e02 <- max(e02, abs(K[tau + 2] - law(par0$L_b)) / K[tau + 2])
        if (tau >= 4) {
          e01 <- max(e01, abs(K[tau + 2] - law(par0$L_b - 1)) / K[tau + 2])
        }
      }
    }
    expect_lt(e02, 1e-12)
    expect_gt(e01, 1e-2)   # negative control: the v0.1 law orders[tau + 1 - L_b]
  }
})

test_that("TP-G14: the Cournot loss share is constant along a baseline path", {
  r <- p2027()$macro$DWL_cournot / p2027()$macro$W_FB
  expect_lt(max(r) - min(r), 1e-13)
  ge_near(r, rep(0.122053201718946, 41), 1e-13)
})

test_that("TP-G15: ge_mc equals the paths bound in order (P-G12)", {
  m <- ge_mc(R = 3, seed = 2026)
  expect_s3_class(m, "ge_mc")
  ps <- lapply(1:3, function(r) ge_path(seed = 2026 + r, run = r))
  expect_identical(m$macro, do.call(rbind, lapply(ps, `[[`, "macro")))
  expect_identical(m$firm, do.call(rbind, lapply(ps, `[[`, "firm")))
  expect_type(m$macro$run, "integer")
  expect_identical(ps[[1]]$macro, ge_path(seed = 2027, run = 1L)$macro)
  expect_equal(attr(m, "n_solves"), 3L * 41L * 3L)
  expect_equal(attr(m, "n_failed"), 0L)
  expect_length(attr(m, "failed_runs"), 0L)
  expect_output(print(m), "Monte Carlo")
  expect_error(ge_mc(R = 0), "R")
})

test_that("TP-G31: every policy and shock branch at seed 2027 (stage A)", {
  ref <- utils::read.csv(fx("ref_v02_policy_seed2027.csv"),
                         strip.white = TRUE, stringsAsFactors = FALSE)
  x <- list(baseline = list(), subsidy = list(subsidy = c(.2, .2, .2, .2, 0)),
            price_cap = list(P_cap = c(4, 4, 2, 2, 0)),
            gpu_shock = list(Kc_shock = -0.2),
            adoption_shock = list(adopt_shock = 0.3),
            export_ctrl = list(export_ctrl = 0.3),
            openweight_q = list(openweight_gain = 0.5),
            entry = list(entry = TRUE),
            sigma_policy = list(sigma_M_policy = 6),
            kappa_policy = list(kappa_policy = 0.5))
  mb <- p2027()$macro
  cols <- c("tokens_q40", "price_index_q9", "W_q20", "HHI_q40",
            "pv_loss_pct", "rationed_quarters")
  for (nm in names(x)) {
    par <- modifyList(par0, x[[nm]])
    old <- options(AInferEcon.ge_entrant_weight = "engine")
    m <- tryCatch(ge_path(par = par, seed = 2027)$macro,
                  finally = options(old))
    r <- unlist(ref[ref$scenario == nm, cols])
    v <- scen_summ(m)
    expect_lt(rel_diff(v[1:5], r[1:5]), 1e-10)
    expect_equal(unname(v[6]), unname(r[6]))
    q03 <- m[1:4, stageA_macro[-1]]
    b03 <- mb[1:4, stageA_macro[-1]]
    if (nm == "entry") {
      d <- max(vapply(names(q03), function(k) rel_diff(q03[[k]], b03[[k]]),
                      0))
      expect_lt(d, 1e-7)
    } else {
      expect_identical(q03, b03)
    }
  }
})

test_that("TP-G32: the entrant's weight, stage A (E-GE-24) and stage B", {
  wfull <- c(cal$varpi0, 0)
  wA <- AInferEcon:::.ge_entrant_weight(wfull, st, 0.5, "engine")
  wB <- AInferEcon:::.ge_entrant_weight(wfull, st, 0.5, "fixed")
  ge_near(wA, 0.015178499150004, 1e-16)
  ge_near(wA, 0.5 * stats::median(c(cal$varpi0[1:4], 0)), 0)
  ge_near(wB, 0.0758924957500202, 1e-16)
  ge_near(wB / wA, 5, 1e-12)
  parE <- modifyList(par0, list(entry = TRUE))
  old <- options(AInferEcon.ge_entrant_weight = "engine")
  pA <- tryCatch(ge_path(parE, seed = 2027), finally = options(old))
  pB <- ge_path(parE, seed = 2027)
  ent <- function(p, q, col) p$firm[[col]][p$firm$provider == "Entrant" &
                                              p$firm$quarter == q]
  ge_near(c(ent(pA, 4, "price"), ent(pA, 4, "share_spend"),
            ent(pA, 4, "utilisation"), ent(pA, 4, "compute_stock"),
            ent(pA, 40, "compute_stock")),
          c(2.866992242038459, 0.0374260193078068, 0.798397902011168,
            0.616771554958123, 13.1100025158216), 1e-9)
  expect_false(ent(pA, 3, "active"))
  ge_near(c(ent(pB, 4, "price"), ent(pB, 4, "share_spend"),
            ent(pB, 4, "utilisation"), ent(pB, 40, "compute_stock")),
          c(4.487399867937, 0.07171314916383, 1, 35.8402718944485), 1e-9)
  vB <- scen_summ(pB$macro)
  expect_lt(rel_diff(vB[1:5], c(6090.12876973914, 2.00838415815648,
                                598.205543555253, 0.274859283417128,
                                15.9760039751503)), 1e-9)
  expect_equal(unname(vB[6]), 0)
  # the stage-B rule leaves the baseline unchanged
  old <- options(AInferEcon.ge_entrant_weight = "engine")
  pbA <- tryCatch(ge_path(seed = 2027), finally = options(old))
  expect_identical(pbA, p2027())
  old <- options(AInferEcon.ge_entrant_weight = "other")
  expect_error(tryCatch(ge_path(seed = 2027), finally = options(old)),
               "fixed")
})

test_that("TP-G33: column dictionary of 4.7 (baseline and price-cap path)", {
  dict <- function(par) {
    p <- ge_path(par = par, seed = 2027)
    f <- p$firm
    m <- p$macro
    TT <- par$n_quarters
    sg <- par$sigma_M
    set.seed(2027)
    J <- par$J
    lnA <- stats::rnorm(J, 0, par$sd_A)
    z <- (lnA - mean(lnA)) / stats::sd(lnA)
    wsel <- exp(par$adopt_sel * z)
    wsel <- wsel / mean(wsel)
    elig <- stats::runif(J) < par$adopt_max
    adopted <- elig & (stats::runif(J) < pmin(1, par$adopt0 / par$adopt_max *
                                                wsel))
    b0 <- pmin(0.9, pmax(0.05, stats::rbeta(J, 4 * par$b_bar,
                                            4 * (1 - par$b_bar))))
    U_adopt <- matrix(stats::runif(J * (TT + 1)), nrow = J)
    U_switch <- stats::runif(J)
    e_chi <- stats::rnorm(TT + 1)
    e_B <- stats::rnorm(TT + 1)
    devw <- function(b, ad) (exp(lnA) * ifelse(ad, 1 / (1 - b), 1))^(1 /
                                                       (1 - par$alpha_T))
    M0 <- mean(devw(b0, adopted))
    chi <- 1
    lsc <- 0
    shB <- 0
    capex_unit <- par$capex0_annual / 4 /
      sum((par$delta + par$g_Kc) / 4 * cal$K_c0)
    out <- NULL
    alt <- NULL
    S0 <- NULL
    w <- cal$varpi0
    for (t in 0:TT) {
      if (t > 0) {
        chi <- chi * exp(par$g_chi / 4 + par$sd_chi * e_chi[t + 1])
        lsc <- lsc + par$g_scope0 / 4 * exp(-(t / 4) / par$efold_scope)
        shB <- par$rho_B * shB + par$sd_B * e_B[t + 1]
        a <- mean(adopted)
        adopted <- adopted | (elig & !adopted & U_adopt[, t + 1] <
          pmin(1, (par$bass_p + par$bass_q * a / par$adopt_max) * wsel))
      }
      bt <- par$b_max - (par$b_max - b0) * exp(-par$g_b * t / 4)
      dw <- devw(bt, adopted)
      Mj <- ifelse(adopted, 1 / (1 - bt), 1)
      Bt <- cal$B0 * exp(par$g_J * t / 4) * exp(lsc) * mean(dw) / M0 *
        exp(shB)
      ft <- f[f$quarter == t, ]
      mt <- m[m$quarter == t, ]
      act <- ft$active
      ct <- cal$c0 / chi
      capy <- chi * ft$compute_stock
      Qc <- sum(w[act]^(1 / sg) * ft$tokens[act]^((sg - 1) / sg))^(sg /
                                                                    (sg - 1))
      GS <- eps / (eps - 1) * Bt^(1 / eps) * Qc^((eps - 1) / eps)
      spend <- sum(ft$price * ft$tokens)
      sh <- ifelse(act, ft$price * ft$demand, 0)
      sh <- sh / sum(sh)
      PFB <- sum(w[act] * ct[act]^(1 - sg))^(1 / (1 - sg))
      TFB <- Bt * PFB^(-eps) * w * (ct / PFB)^(-sg)
      WFB <- eps / (eps - 1) * Bt^(1 / eps) * sum(w^(1 / sg) *
        TFB^((sg - 1) / sg))^((sg / (sg - 1)) * (eps - 1) / eps) - sum(ct * TFB)
      eU <- ge_solve(w, ct, rep(Inf, 5), Bt, eps, sg, st, par$kappa)
      wU <- ge_welfare(eU$T_s, eU$P, ct, w, Bt, eps, sg)
      shr <- dw / sum(dw)
      St <- sum(exp(lnA) * Mj * (Qc * shr)^par$alpha_T) * exp(par$g_J * t / 4)
      if (is.null(S0)) S0 <- St
      out <- rbind(out, c(
        mc = max(abs(ft$mc - ct) / ct),
        capacity = max(abs(ft$capacity - capy) / capy),
        tokens = max(abs(ft$tokens - pmin(ft$demand, capy)) / ft$tokens),
        utilisation = max(abs(ft$utilisation - ft$tokens / capy)),
        scarcity_premium = max(abs(ft$scarcity_premium -
                                     log(ft$price / ft$price_unconstrained))),
        share_spend = max(abs(ft$share_spend - ft$price * ft$tokens / spend)),
        share_tokens = max(abs(ft$share_tokens - ft$tokens / sum(ft$tokens))),
        lerner = max(abs(ft$lerner - (ft$price - ct) / ft$price)),
        revenue = max(abs(ft$revenue - ft$price * ft$tokens) / ft$revenue),
        profit = max(abs(ft$profit - (ft$price - ct) * ft$tokens) /
                       ft$revenue),
        m_tokens = abs(mt$tokens - sum(ft$tokens)) / mt$tokens,
        m_spend = abs(mt$spend - spend) / spend,
        price_index = abs(mt$price_index - spend / sum(ft$tokens)) /
          mt$price_index,
        mva = abs(mt$market_value_annual - 4 * spend) / mt$market_value_annual,
        ces_price = abs(mt$ces_price - sum(w[act] * ft$price[act]^(1 - sg))^(
          1 / (1 - sg))) / mt$ces_price,
        software = abs(mt$software - 100 * St / S0) / mt$software,
        W = abs(mt$W - (GS - sum(ct * ft$tokens))) / mt$W,
        CS = abs(mt$CS - (GS - spend)) / mt$CS,
        PS = abs(mt$PS - sum((ft$price - ct) * ft$tokens)) / mt$PS,
        W_FB = abs(mt$W_FB - WFB) / mt$W_FB,
        DWL_cournot = abs(mt$DWL_cournot - (mt$W_FB - wU[["W"]])) /
          mt$DWL_cournot,
        DWL_compute = abs(mt$DWL_compute - (wU[["W"]] - mt$W)) / mt$W_FB,
        HHI = abs(mt$HHI - sum(sh[act]^2)) / mt$HHI,
        lerner_avg = abs(mt$lerner_avg - sum(sh * (ft$price - ct) /
                                                ft$price)) / mt$lerner_avg,
        agentic_share = abs(mt$agentic_share - mean(adopted)),
        agentic_multiplier = abs(mt$agentic_multiplier - mean(Mj)) /
          mt$agentic_multiplier,
        token_gini = abs(mt$token_gini - AInferEcon:::.ge_gini(shr * Qc)),
        tokens_per_dev = abs(mt$tokens_per_dev - sum(ft$tokens) /
                               exp(par$g_J * t / 4)) / mt$tokens_per_dev,
        compute_use = abs(mt$compute_use - sum(ft$tokens) / chi) /
          mt$compute_use,
        chi = abs(mt$chi - chi) / chi, B = abs(mt$B - Bt) / Bt,
        capex = abs(mt$capex_annual - sum(ft$investment_rate[act] *
          ft$compute_stock[act]) * capex_unit * 4 *
          exp(-par$g_hw_cost * t / 4)) / mt$capex_annual,
        rationed = as.numeric(mt$rationed != any(ft$demand > capy *
                                                   (1 + 1e-6))),
        utilisation_avg = abs(mt$utilisation_avg - sum(ft$tokens) /
                                sum(capy[act])) / mt$utilisation_avg))
      alt <- rbind(alt, c(
        spend_on_demand = abs(sum(ft$price * ft$demand) - spend) / spend,
        share_spend_on_demand = max(abs(ft$price * ft$demand /
                                          sum(ft$price * ft$demand) -
                                          ft$share_spend)),
        HHI_on_supplied = abs(sum((ft$price * ft$tokens / spend)^2) - mt$HHI),
        mult_adopters = abs(mean(Mj[adopted]) - mt$agentic_multiplier) /
          mt$agentic_multiplier))
    }
    list(dict = apply(out, 2, max), alt = apply(alt, 2, max),
         rationed = sum(m$rationed))
  }
  b <- dict(par0)
  expect_lt(max(b$dict), 1e-12)
  ge_near(b$alt[4], 0.541, 1e-3)
  pc <- dict(modifyList(par0, list(P_cap = c(4, 4, 2, 2, 0))))
  expect_equal(pc$rationed, 10L)
  expect_lt(max(pc$dict), 1e-12)
  ge_near(pc$alt, c(0.515, 0.152, 0.0981, 0.541), 1e-3)
})

test_that("TP-G34: solver failure is visible in ge_path (stage A, fallback = 'none')", {
  par21 <- modifyList(par0, list(sigma_M_policy = 21))
  expect_warning(p <- ge_path(par21, prov_ns, seed = 2027, fallback = "none"),
                 "37 of 123 equilibrium solves did not converge")
  sl <- attr(p, "solver")
  expect_equal(attr(p, "n_failed"), 37L)
  bad <- sl[!sl$converged, ]
  expect_true(all(bad$solve == "eqU"))
  expect_identical(sort(bad$quarter), 4:40)
  expect_true(all(sl$converged[sl$solve == "eq"]))
  expect_lte(max(sl$iter[sl$solve == "eq"]), 317L)
  ge_near(p$macro$DWL_cournot[5] / p$macro$W_FB[5], 0.0238407153470828, 1e-9)
  expect_false(any(p$macro$converged_U[5:41]))
  dfq <- 1.05^(-p$macro$quarter / 4)
  ge_near(100 * sum(dfq * p$macro$DWL_cournot) / sum(dfq * p$macro$W_FB),
          2.45552936626989, 1e-9)
  ge_near(100 * sum(dfq * p$macro$DWL_compute) / sum(dfq * p$macro$W_FB),
          8.06856813576751, 1e-9)
})

test_that("TP-G34: ge_mc and summary() refuse to average over failed solves", {
  skip_on_cran()   # three failing paths and a control path: about 12 s
  par21 <- modifyList(par0, list(sigma_M_policy = 21))
  expect_warning(m <- ge_mc(par21, prov_ns, R = 3, seed = 2026,
                            fallback = "none"),
                 "111 of 369 solves did not converge in 3 of 3 paths")
  expect_equal(attr(m, "n_solves"), 369L)
  expect_equal(attr(m, "n_failed"), 111L)
  expect_identical(attr(m, "failed_runs"), 1:3)
  expect_error(summary(m), "111 solves failed in 3 paths")
  expect_error(suppressMessages(summary(m, failed = "exclude")),
               "no path is left")
  expect_warning(s <- summary(m, failed = "include"), "includes 111")
  expect_true(s$includes_failed)
  expect_equal(s$n_failed, 111L)
  expect_identical(s$runs_used, 1:3)
  par19 <- modifyList(par0, list(sigma_M_policy = 19))
  p19 <- ge_path(par19, prov_ns, seed = 2027, fallback = "none")
  expect_equal(attr(p19, "n_failed"), 0L)
  sl <- attr(p19, "solver")
  expect_equal(max(sl$iter[sl$solve != "FBK"]), 1403L)
})

test_that("TP-G35: the fallback in ge_path (stage B)", {
  skip_on_cran()   # two failing paths: about 5 s
  par21 <- modifyList(par0, list(sigma_M_policy = 21))
  expect_message(pB <- ge_path(par21, prov_ns, seed = 2027),
                 "fallback resolved 37")
  pA <- suppressWarnings(ge_path(par21, prov_ns, seed = 2027,
                                 fallback = "none"))
  expect_equal(attr(pB, "n_failed"), 0L)
  expect_equal(sum(pB$macro$method_U == "roots"), 37L)
  ge_near(pB$macro$DWL_cournot[5] / pB$macro$W_FB[5], 0.0212234852628185,
          1e-9)
  dfq <- 1.05^(-pB$macro$quarter / 4)
  ge_near(100 * sum(dfq * pB$macro$DWL_cournot) / sum(dfq * pB$macro$W_FB),
          2.19607464011296, 1e-9)
  ge_near(100 * sum(dfq * pB$macro$DWL_compute) / sum(dfq * pB$macro$W_FB),
          8.32802286192444, 1e-9)
  keep <- setdiff(names(pA$macro), c("DWL_cournot", "DWL_compute",
                                     "converged_U", "method_U"))
  expect_identical(pA$macro[keep], pB$macro[keep])
  expect_identical(pA$firm, pB$firm)
  # baseline: the stage-B solver changes nothing
  expect_identical(ge_path(seed = 2027, fallback = "none"), p2027())
})

## ---- Monte Carlo and bands ------------------------------------------------------------

test_that("TP-G17: ge_band over 20 paths", {
  skip_on_cran()   # 20 paths: about 7 s
  b <- ge_band(mc20()$macro, "price_index", "quarter")
  expect_named(b, c("quarter", "mean", "lo", "hi"))
  r <- b[b$quarter %in% c(0, 9, 20, 40), ]
  ge_near(unlist(r[1, 2:4]), rep(2.754820936139, 3), 1e-9)
  ge_near(unlist(r[2, 2:4]), c(2.08637212618468, 1.88000701028217,
                               2.28193002593056), 1e-9)
  ge_near(unlist(r[3, 2:4]), c(0.956832318747, 0.866492398388,
                               1.029760620569), 1e-9)
  ge_near(unlist(r[4, 2:4]), c(0.250385698390, 0.196462642786,
                               0.301482595993), 1e-9)
})

test_that("ge_band on a small data frame (no failure rule)", {
  df <- data.frame(g = rep(1:2, each = 5), v = 1:10)
  b <- ge_band(df, "v", "g")
  ge_near(b$mean, c(3, 8))
  ge_near(b$lo, c(1.2, 6.2))
  expect_error(ge_band(df, "x", "g"), "value")
  expect_error(ge_band(df, "v", "h"), "by")
})

test_that("TP-G18: solver iterations over 20 baseline paths", {
  skip_on_cran()
  sl <- attr(mc20(), "solver")
  s2 <- sl[sl$solve %in% c("eq", "eqU"), ]
  expect_equal(nrow(s2), 1640L)
  expect_equal(stats::median(s2$iter), 23)
  expect_equal(max(s2$iter), 48L)
  expect_true(all(sl$converged))
})

test_that("TP-G16: summary(ge_mc(R = 200, seed = 2026)) reproduces the manifest", {
  skip_on_cran()   # 200 paths: about 75 s
  m <- mc200()
  s <- summary(m)
  expect_s3_class(s, "summary.ge_mc")
  man <- ge_read_manifest(ge_manifest_file())
  keys <- c("paths", "HHI0", "lerner0", "dwlc0", "dwlk_peak",
            "dwlk_peak_year", "tot_peak", "cum_c", "cum_k", "cum_tot",
            "cum_tot_lo", "cum_tot_hi", "prem_peak", "prem_peak_year",
            "token_growth")
  for (k in keys) {
    expect_lte(abs(s[[k]] - man[[paste0("ge_", k)]]), 1e-8)
  }
  for (k in c("paths", "dwlk_peak_year", "prem_peak_year")) {
    expect_identical(as.numeric(s[[k]]), man[[paste0("ge_", k)]])
  }
  expect_equal(which.max(s$by_quarter$k) - 1L, 9L)
  expect_equal(which.max(s$by_quarter$prem) - 1L, 9L)
  expect_false(any(m$macro$rationed))
  ref <- utils::read.csv(fx("ref_ge_welfare_by_quarter.csv"))
  for (k in c("c", "k", "tot", "tot_lo", "tot_hi")) {
    ge_near(s$by_quarter[[k]], ref[[k]], 1e-10)
  }
  expect_equal(s$n_solves, 24600L)
  expect_equal(s$n_failed, 0L)
  expect_length(s$failed_runs, 0L)
  s2 <- summary(m, failed = "exclude")
  s3 <- summary(m, failed = "include")
  stats_ <- setdiff(names(s), c("failed"))
  expect_identical(s2[stats_], s[stats_])
  expect_identical(s3[stats_], s[stats_])
  sl <- attr(m, "solver")
  s2l <- sl[sl$solve %in% c("eq", "eqU"), ]
  expect_equal(nrow(s2l), 16400L)
  expect_equal(stats::median(s2l$iter), 23)
  expect_equal(max(s2l$iter), 49L)
  expect_output(print(s), "capacity-first")
  expect_error(summary(m, discount = -1), "discount")
})

test_that("TP-G38: capacity-first ordering in summary() (stage B)", {
  skip_on_cran()
  m <- mc200()
  s <- summary(m)
  ge_near(s$cum_power_K, 0.0131953869530041, 1e-10)
  ge_near(s$cum_capacity_K, 16.0145838300522, 1e-10)
  ge_near(s$cum_power_K + s$cum_capacity_K, s$cum_tot, 1e-10)
  ge_near(c(s$power0_K, s$capacity0_K), c(1.62834451455324, 10.5769756573414),
          1e-10)
  ge_near(c(s$cum_power_K_lo, s$cum_power_K_hi),
          c(0.00226242608359575, 0.0541876917216116), 1e-10)
  ge_near(c(s$cum_capacity_K_lo, s$cum_capacity_K_hi),
          c(14.7269264773222, 17.4240183293656), 1e-10)
  expect_gt(min(m$macro$W_FBK - m$macro$W), -1e-10)
  sl <- attr(m, "solver")
  expect_equal(max(sl$iter[sl$solve == "FBK"]), 51L)
})

## ---- cycle ------------------------------------------------------------------------

test_that("TP-G19: L_b = 1 gives the draft's quadratic (manifest h3_true_*)", {
  z <- ge_cycle(0.05, 0.54, 0.245, 1)
  expect_s3_class(z, "ge_cycle")
  expect_identical(ge_cycle(ge_params()$delta / 4, 0.54, 0.245, 1), z)
  ge_near(z$companion, matrix(c(1.49, 1, -0.758, 0), 2), 1e-15)
  ge_near(Re(z$roots), c(0.745, 0.745), 1e-12)
  ge_near(Im(z$roots), c(0.450527468640925, -0.450527468640925), 1e-12)
  ge_near(z$modulus, 0.870631954387157, 1e-12)
  ge_near(z$modulus, sqrt(0.758), 1e-12)
  ge_near(z$period, 11.5522294650276, 1e-12)
  expect_true(z$stable)
  expect_true(z$oscillatory)
  pr <- polyroot(c(0.758, -1.49, 1))
  pr <- pr[order(-Im(pr))]
  ge_near(Re(z$roots), Re(pr), 1e-12)
  ge_near(Im(z$roots), Im(pr), 1e-12)
  ev <- eigen(matrix(c(0.95, 0.5, -0.49, 0.54), 2, byrow = TRUE))$values
  ge_near(sort(Mod(ev)), sort(Mod(z$roots)), 1e-12)
  ge_near(z$poly, c(0.758, -1.49, 1), 1e-15)
  man <- ge_read_manifest(ge_manifest_file())
  ge_near(c(z$modulus, Re(z$roots[1]), abs(Im(z$roots[1])), z$period,
            z$modulus, z$period),
          c(man$h3_true_mod, man$h3_true_re, man$h3_true_im,
            man$h3_true_period, man$h3_mod_true2, man$h3_period_true2), 1e-12)
  expect_output(print(z), "dominant root")
  expect_error(ge_cycle(0.2 * 5, 0.54, 0.245, 1), "delta_q")
  expect_error(ge_cycle(0.05, 0.54, 0.245, 1.5), "whole")
  # passing the annual delta by mistake gives another system (GE-11)
  ge_near(ge_cycle(0.20, 0.54, 0.245, 1)$modulus, 0.8228, 1e-4)
})

test_that("TP-G20: the cycle implied by all three estimates (corrected, E-GE-23)", {
  man <- ge_read_manifest(ge_manifest_file())
  zfe <- ge_cycle(0.05, man$h3_lam, 0.5 * (man$h3_phi + man$h3_psi), 1)
  zhp <- ge_cycle(0.05, man$h3_lam_hpj,
                  0.5 * (man$h3_phi_hpj + man$h3_psi_hpj), 1)
  ge_near(c(zfe$period, zhp$period), c(11.5019653325163, 11.6461758493733),
          1e-12)
  ge_near(c(zfe$modulus, zhp$modulus),
          c(0.850837706108276, 0.876323559305578), 1e-12)
  expect_gt(abs(zfe$period - man$h3_period_fe), 1e-3)
})

test_that("TP-G20A: manifest h3_period_fe, h3_period_hpj, conditional on lambda", {
  man <- ge_read_manifest(ge_manifest_file())
  zfe <- ge_cycle(0.05, man$h3_lam, 0.245, 1)
  zhp <- ge_cycle(0.05, man$h3_lam_hpj, 0.245, 1)
  ge_near(c(zfe$period, zhp$period), c(11.5043372755487, 11.5748020060301),
          1e-12)
  ge_near(c(zfe$period, zhp$period), c(man$h3_period_fe, man$h3_period_hpj),
          1e-12)
  ge_near(c(zfe$modulus, zhp$modulus),
          c(0.850779452810232, 0.878077483260169), 1e-12)
  tr <- ge_truth()
  h3 <- tr[tr$key %in% c("h3_period_fe", "h3_period_hpj"), ]
  expect_true(all(grepl("bug of the original script", h3$note)))
  expect_true(all(grepl("h3_lam", h3$call)))
})

test_that("TP-G21: the draft's values at L_b = 4 are explosive (E-GE-02)", {
  z4 <- ge_cycle(0.05, 0.54, 0.245, 4)
  ge_near(z4$modulus, 1.056831763733786, 1e-12)
  ge_near(z4$period, 18.2689302799855, 1e-10)
  expect_false(z4$stable)
  ge_near(z4$companion[1, ], c(1.49, -0.513, 0, 0, -0.245), 1e-15)
  ge_near(c(Re(z4$roots), Im(z4$roots)),
          c(0.9949412311763, 0.9949412311763, 0.0177136451126,
            0.0177136451126, -0.5353097525778, 0.356350001182,
            -0.356350001182, 0.639894342043, -0.639894342043, 0), 1e-10)
  res <- vapply(z4$roots, function(r) Mod(sum(z4$poly * r^(0:5))), 0)
  expect_lt(max(res), 1e-12)
  tab <- rbind(c(2, 0.979260185772852, 13.3471396080056),
               c(3, 1.031698299281389, 15.7374278429509),
               c(5, 1.069114622601290, 20.8306359039606),
               c(6, 1.074961416766040, 23.3888754162265),
               c(7, 1.077392427051875, 25.9321880663408),
               c(8, 1.077932899753355, 28.4567668377287))
  for (i in seq_len(nrow(tab))) {
    z <- ge_cycle(0.05, 0.54, 0.245, tab[i, 1])
    ge_near(c(z$modulus, z$period), tab[i, 2:3], 1e-10)
  }
})

test_that("TP-G22: Lambda_max(L_b) is strictly decreasing (P-G10)", {
  lm <- vapply(1:8, function(L) ge_cycle(0.05, 0.54, 0.245, L)$Lambda_max, 0)
  ge_near(lm, c(0.487, 0.2757962578301314, 0.1983792772467103,
                0.1576204431664745, 0.1322339558819814, 0.1148032848525307,
                0.1020496032123256, 0.0922913254100801), 1e-12)
  expect_true(all(diff(lm) < 0))
  ge_near(ge_cycle(0.05, 0.54, 0.245, 1)$omega_star, 0.730261485696965, 1e-10)
  ge_near(ge_cycle(0.05, 0.54, 0.245, 4)$omega_star, 0.311957650904894, 1e-10)
  for (L in 1:8) {
    expect_lt(ge_cycle(0.05, 0.54, 0.999 * lm[L], L)$modulus, 1)
    expect_gt(ge_cycle(0.05, 0.54, 1.001 * lm[L], L)$modulus, 1)
  }
})

test_that("TP-G23: the engine's cycle_roots(delta, m) is ge_cycle(delta, 0, -m, 1)", {
  z <- ge_cycle(0.05, 0, 0.30, 1)
  ge_near(c(z$modulus, z$period), c(0.547722557505166, 12.0554650755507),
          1e-12)
  z2 <- ge_cycle(0.05, 0, 0.245, 1)
  ge_near(c(z2$modulus, z2$period), c(0.494974746830583, 22.0416612448979),
          1e-12)
  # the engine's cycle_roots(0.05, -0.30): roots of lambda^2 - 0.95 lambda + 0.30
  r <- polyroot(c(0.30, -0.95, 1))
  ge_near(Mod(r[which.max(Mod(r))]), z$modulus, 1e-12)
})

test_that("TP-G24: weights delta and delta_g give damped cycles at both lags", {
  a1 <- ge_cycle(0.05, 0.54, 0.0245, 1)
  a4 <- ge_cycle(0.05, 0.54, 0.0245, 4)
  dg <- 0.146067415730337
  b1 <- ge_cycle(dg, 0.54, dg * 0.49, 1)
  b4 <- ge_cycle(dg, 0.54, dg * 0.49, 4)
  ge_near(c(a1$modulus, a4$modulus, b1$modulus, b4$modulus),
          c(0.877382022949, 0.826413356566, 0.729860691648, 0.887979266994),
          1e-9)
  expect_identical(a1$period, Inf)
  expect_false(a1$oscillatory)
  ge_near(c(a4$period, b1$period, b4$period),
          c(68.091426, 20.848706, 21.616441), 1e-6)
})

test_that("TP-G36: stability iff -delta (1 - rho_I) < Lambda < Lambda_max (P-G10)", {
  expect_warning(z <- ge_cycle(0.05, 0.54, -0.01, 4), "wrong sign")
  expect_no_warning(ge_cycle(0.05, 0.54, 0, 4))
  ge_near(z$Lambda_min, -0.023, 1e-15)
  ge_near(suppressWarnings(ge_cycle(0.05, 0.54, -0.0229, 4))$modulus,
          0.999827154364054, 1e-12)
  ge_near(suppressWarnings(ge_cycle(0.05, 0.54, -0.0231, 4))$modulus,
          1.0001725778416, 1e-12)
  step <- if (identical(Sys.getenv("NOT_CRAN"), "true")) 0.0005 else 0.005
  mis <- 0
  tested <- 0
  for (L in 1:8) {
    hi <- ge_cycle(0.05, 0.54, 0.245, L)$Lambda_max
    M <- AInferEcon:::.ge_companion
    for (lam in seq(-0.2, 0.6, by = step)) {
      if (min(abs(lam - -0.023), abs(lam - hi)) < 1e-6) next
      tested <- tested + 1
      st_ <- max(Mod(eigen(M(0.05, 0.54, lam, L),
                           only.values = TRUE)$values)) < 1
      mis <- mis + (st_ != (lam > -0.023 && lam < hi))
    }
  }
  expect_equal(mis, 0)
  if (step == 0.0005) expect_equal(tested, 12799)
  # spot check that ge_cycle()$stable agrees with the companion matrix
  for (lam in c(-0.1, -0.02, 0.1, 0.17, 0.3)) {
    zz <- suppressWarnings(ge_cycle(0.05, 0.54, lam, 4))
    expect_identical(zz$stable, lam > -0.023 && lam < zz$Lambda_max)
  }
})

test_that("TP-G37: the period helper (a negative real root has period 2)", {
  expect_equal(AInferEcon:::.ge_period(-0.9 + 0i), 2)
  expect_identical(AInferEcon:::.ge_period(0.9 + 0i), Inf)
  ge_near(AInferEcon:::.ge_period(0.745 + 0.450527468640925i),
          11.5522294650276, 1e-12)
})

## ---- truth, dataset, greps ----------------------------------------------------------

test_that("TP-G25: ge_truth holds the 47 manifest entries", {
  tr <- ge_truth()
  expect_equal(nrow(tr), 47L)
  expect_named(tr, c("key", "value", "text", "group", "call", "deterministic",
                     "label", "note"))
  expect_equal(sum(tr$deterministic), 35L)
  expect_equal(nrow(ge_truth("deterministic")), 35L)
  expect_equal(nrow(ge_truth("paths")), 12L)
  expect_identical(as.vector(table(tr$group)), c(18L, 4L, 8L, 2L, 3L, 12L))
  expect_true(all(tr$label %in% c("calibration", "simulation")))
  expect_false(anyDuplicated(tr$key) > 0)
  man <- ge_read_manifest(ge_manifest_file())
  expect_identical(tr$value, unname(unlist(man[tr$key])))
  if (requireNamespace("jsonlite", quietly = TRUE)) {
    js <- jsonlite::fromJSON(ge_manifest_file(), simplifyVector = FALSE)
    expect_identical(tr$value, vapply(tr$key, function(k) js[[k]]$value, 0,
                                      USE.NAMES = FALSE))
    expect_identical(tr$text, vapply(tr$key, function(k) js[[k]]$text, "",
                                     USE.NAMES = FALSE))
  }
  h3 <- tr$key %in% c("h3_period_fe", "h3_period_hpj")
  expect_true(all(grepl("bug of the original script", tr$note[h3])))
  expect_equal(sum(!grepl("manifest", tr$call)), 45L)
})

test_that("Acceptance: the 35 deterministic ge_truth() entries to 1e-8", {
  tr <- ge_truth("deterministic")
  man <- ge_read_manifest(ge_manifest_file())
  lin <- mkt_cournot(5, 0.4, 0.5, 1:10)
  e4 <- 1 / (1 - 0.42)
  ca <- (4 * e4 - 1) / (4 * (1 + e4))
  d0 <- 1.40 * 5 / (1 + 4 * ca)
  rc <- mkt_cournot(d0, 0.4, ca * d0, 4)
  sc <- cap_scarcity("linear", shortfall = 0.10, d0 = 5, d1 = 0.4, c = 0.5,
                     N = 4)
  cy <- ge_cycle(0.05, 0.54, 0.5 * 1 * (0.31 + 0.18), 1)
  m0 <- p2027()$macro[1, ]
  got <- c(lin_P = lin$P[4], lin_Q = lin$T[4], lin_q = lin$T_i[4],
           lin_L4 = lin$L[4], lin_L5 = lin$L[5], lin_L10 = lin$L[10],
           lin_eps = -lin$epsilon[4], lin_DWL = lin$DWL[4],
           lin_WFB = lin$W_FB[4], lin_DWLshare = 100 * lin$DWL_share[4],
           lin_profit = lin$profit_i[4],
           lin_DWLshare_N5 = 100 * lin$DWL_share[5],
           lin_DWLshare_N10 = 100 * lin$DWL_share[10],
           eps_T = ge_calibrate()$epsilon, recal_a = d0, recal_c = ca * d0,
           recal_L = rc$L, recal_DWLshare = 100 * rc$DWL_share,
           dw_scar_10pct = sc$dW, dw_scar_10pct_share = 100 * sc$dW_share,
           psi_10pct = sc$Psi, prop3_implied_elast = sc$inv_elasticity,
           h3_true_mod = cy$modulus, h3_true_re = Re(cy$roots[1]),
           h3_true_im = abs(Im(cy$roots[1])), h3_true_period = cy$period,
           h3_mod_true2 = cy$modulus, h3_period_true2 = cy$period,
           h3_period_fe = ge_cycle(0.05, man$h3_lam, 0.245, 1)$period,
           h3_period_hpj = ge_cycle(0.05, man$h3_lam_hpj, 0.245, 1)$period,
           ge_L_anthropic = ge_calibrate()$L0[1],
           ge_L_google = ge_calibrate()$L0[3],
           ge_HHI0 = m0$HHI, ge_lerner0 = m0$lerner_avg,
           ge_dwlc0 = 100 * m0$DWL_cournot / m0$W_FB)
  expect_identical(names(got), tr$key)
  d <- abs(got - tr$value)
  expect_lte(max(d), 1e-8)
  expect_equal(sum(d <= 1e-8), 35L)
})

test_that("Acceptance: the 12 path entries of ge_truth() to 1e-8 (seeds 2027-2226)", {
  skip_on_cran()   # uses the 200 paths of TP-G16
  tr <- ge_truth("paths")
  s <- summary(mc200())
  got <- vapply(sub("^ge_", "", tr$key), function(k) s[[k]], 0)
  d <- abs(got - tr$value)
  expect_lte(max(d), 1e-8)
  ints <- tr$key %in% c("ge_paths", "ge_dwlk_peak_year", "ge_prem_peak_year")
  expect_identical(unname(got[ints]), tr$value[ints])
})

test_that("TP-G26: dataset ge_calibration rebuilds the stage-A inputs", {
  d <- ge_calibration
  expect_s3_class(d, "data.frame")
  expect_named(d, c("id", "anchor", "parameter", "provider", "value", "unit",
                    "status", "fact_id", "grade", "verified", "as_of",
                    "scenario"))
  expect_true(all(d$grade %in% c("A", "P", "S", "none")))
  expect_true(all(d$status %in% c("calibration", "assumed",
                                  "simulation input")))
  expect_true(all(d$scenario == "CompEcon calibration scenario, November 2026"))
  expect_identical(d$as_of[1], as.Date("2026-12-02"))
  expect_equal(sum(d$parameter %in% c("s", "P", "u0")), 15L)
  expect_true(all(.ge_par_names_test <- AInferEcon:::.ge_par_names %in%
                    d$parameter))
  expect_identical(AInferEcon:::.ge_build_providers(d), ge_providers())
  expect_identical(AInferEcon:::.ge_build_params(d), ge_params())
  expect_identical(d$verified[d$parameter == "g_Kc"], TRUE)
  expect_identical(d$status[d$parameter == "alpha_T"], "simulation input")
  so <- ge_sources()
  expect_identical(so$grade, c("none", "A/P", "P", "P", "P", "S", "P", "S",
                               "S", "none", "none"))
  expect_identical(which(so$verified), c(5L, 7L))
  expect_true(all(so$scenario == "CompEcon calibration scenario, November 2026"))
  expect_identical(attr(ge_providers(), "scenario"),
                   "CompEcon calibration scenario, November 2026")
})

test_that("TP-G30: greps of the package sources", {
  rdir <- testthat::test_path("..", "..", "R")
  skip_if_not(dir.exists(rdir), "package sources not available")
  files <- file.path(rdir, c("cap_capacity.R", "ge_engine.R", "ge_cycle.R"))
  src <- unlist(lapply(files, readLines, warn = FALSE))
  code <- sub("#.*$", "", src)
  # no parameter or argument called phi
  expect_false(any(grepl("\\bphi\\s*=", code)))
  expect_false(any(grepl("\\$phi\\b", code)))
  expect_false("phi" %in% names(ge_params()))
  # none of the withdrawn self-citations
  bad <- paste0("Bra", "ss 2026")
  mdir <- testthat::test_path("..", "..", "man")
  docs <- if (dir.exists(mdir)) {
    unlist(lapply(list.files(mdir, full.names = TRUE), readLines, warn = FALSE))
  } else character()
  expect_false(any(grepl(bad, c(src, docs), fixed = TRUE)))
  # no code path compares with a provider name
  nm <- "(==|!=|%in%)\\s*\"(Anthropic|OpenAI|Google|xAI|Open-weight fringe)\""
  expect_false(any(grepl(nm, code)))
  # ASCII only
  expect_false(any(grepl("[^ -~\t]", src)))
  # no ge_truth row labelled as data or as an estimate
  expect_false(any(ge_truth()$label %in% c("data", "estimate")))
})

# Tests of the gro_ layer against the GRO specification (v1.0, frozen 2 Dec 2026, and
# v1.1, in force from 4 Dec 2026): one test_that() per test point TP-R01 to TP-R27
# (section 7), with the spec's tolerances, plus the knife-edge row that v1.1 adopted.
# Expected values: Appendix A.3 (out_gro_ref_testpoints.txt), C.3
# (out_gro_v02_testpoints.txt) and D.2 (out_F03_GRO_freeze.txt).
# Labels: every parameter value is a test value chosen by the spec author
# [cal] (the Tokens as Technology draft's calibration [cal-draft]); outputs are
# analytic values [arith] or solver/simulation outputs [sim]. No value is data
# or an estimate (D-10).
# Long ODE runs and random-draw checks are behind skip_on_cran().

tp_near <- function(object, expected, tol, rel = FALSE) {
  a <- unname(as.numeric(object))
  e <- unname(as.numeric(expected))
  d <- if (rel) abs(a / e - 1) else abs(a - e)
  ok <- length(a) == length(e) && length(a) > 0L && all(is.finite(d)) &&
    all(d <= tol)
  testthat::expect(isTRUE(ok), sprintf(
    "max |difference| %s > %g.\n  actual:   %s\n  expected: %s",
    format(suppressWarnings(max(d))), tol,
    paste(format(a, digits = 15), collapse = ", "),
    paste(format(e, digits = 15), collapse = ", ")))
  invisible(object)
}

B   <- list(alpha_K = 0.33, a = 0.30, s_K = 0.20, delta_K = 0.05)
BX  <- utils::modifyList(B, list(g_H = 0.01, g_E = 0.02, g_T = 0.20, g_Z = 0.01))
BC  <- utils::modifyList(B, list(g_H = 0.01, g_E = 0.02, g_chi = 0.05, s_c = 0.10,
                                 s_Z = 0.20, chi_u = 1, zeta = 0.5, varsigma = 0.5,
                                 nu_A = 0.1))
BCn <- utils::modifyList(BC, list(g_Z = 0.01, s_Z = 0))
mod <- function(x, ...) utils::modifyList(x, list(...))
LSc <- 0.7 * 0.67
pRed <- list(alpha_K = 0.3, a = 0.4, s_K = 0.2, delta_K = 0, s_c = 0.2, s_Z = 0.25,
             chi_u = 1, zeta = 1, varsigma = 0.4)
initX <- list(K = 1, Z = 1, H = 1, E = 1, T = 1)
KY_exact <- function(tau, KY0, KYs, conv) KYs + (KY0 - KYs) * exp(-conv * tau)
row_at <- function(path, tt) path[which.min(abs(path$tau - tt)), ]

## ---- production, wage, ideas ---------------------------------------------------

test_that("TP-R01: gro_output levels, shares, Euler, CES limits, capital regime", {
  o <- gro_output(K = 3, H = 2, T = 5, Z = 1.7, E = 1.2, par = B)
  expect_s3_class(o, "gro_output")
  tp_near(c(o$Y, o$X, o$alpha_T, o$share_K, o$share_T, o$share_H, o$w),
          c(4.84719403151, 2.78077834063, 0.3, 0.33, 0.201, 0.469, 1.13666700039), 1e-10)
  tp_near(o$w, o$LS * o$Y / 2, 1e-12)
  ex <- list(`0.5` = c(4.51355502406, 1.32303581643),
             `0.666666666666667` = c(4.66115185713, 1.25175647117),
             `2` = c(5.07139738825, 0.975096609428))
  for (s in c(1, 0.5, 2 / 3, 2)) {
    o <- gro_output(3, 2, 5, 1.7, 1.2, par = mod(B, sigma_HT = s))
    tp_near(3 * o$MPK + 5 * o$MPT + 2 * o$w - o$Y, 0, 1e-10)       # Euler residual
    if (s != 1) tp_near(c(o$Y, o$w), ex[[format(s, digits = 15)]], 1e-10)
  }
  y1 <- gro_output(3, 2, 5, 1.7, 1.2, par = B)$Y
  dY <- sapply(c(1 + 1e-9, 1 - 1e-9), function(s)
    abs(gro_output(3, 2, 5, 1.7, 1.2, par = mod(B, sigma_HT = s))$Y - y1))
  an <- y1 * 0.67 * 0.3 * 0.7 * log(3)^2 / 2 * 1e-9
  tp_near(an, 4.11569716473e-10, 1e-19)
  expect_true(all(dY < 1e-9))
  tp_near(dY, rep(an, 2), 1e-6, rel = TRUE)
  tp_near(dY, rep(4.11569445191e-10, 2), 1e-10)
  # log-sum-exp branch: E T = 1e300
  oh <- gro_output(K = 1, H = 1, T = 1e300, par = list(alpha_K = 0, a = 0.3, sigma_HT = 2))
  tp_near(rep(log(oh$X), 2), c(688.36758229, log(1e300) + log(0.3) / 0.5), 1e-8)
  ol <- gro_output(K = 1, H = 1, T = 1e300, par = list(alpha_K = 0, a = 0.3, sigma_HT = 0.5))
  tp_near(log(ol$X), 0.356674943939, 1e-10)
  # normalised CES (U-R6): a recovered from alpha_T0 observed at tph0 = 3
  aT0 <- gro_output(3, 2, 5, 1.7, 1.2, par = mod(B, sigma_HT = 2 / 3))$alpha_T
  tp_near(aT0, 0.198355557674, 1e-10)
  tp_near(stats::plogis(stats::qlogis(aT0) - (1 - 1 / (2 / 3)) * log(3)), 0.3, 1e-10)
  # capital regime: T = chi_u (1 - s_Z) s_c K
  oc <- gro_output(K = 4, H = 1, E = 1.5, par = BC, tokens = "capital")
  tp_near(c(oc$Y, oc$T, oc$K_Y, oc$alpha_T), c(1.31676815209, 0.32, 3.6, 0.3), 1e-10)
  tp_near(oc$MPK * 4 / oc$Y, 0.531, 1e-10)
  expect_output(print(oc), "= LS Y/H")
  expect_error(gro_output(4, 1, T = 1, par = BC, tokens = "capital"), "T is computed from K in the capital regime")
  expect_error(gro_output(4, 1, par = B), "the exogenous regime needs T")
  expect_error(gro_output(4, 1, 1, par = mod(B, foo = 1)), "Unknown")
})

test_that("TP-R02: corrected wage against numDeriv at the check point (KF-R1)", {
  pw <- list(alpha_K = 0.33, a = 0.3, sigma_HT = 1 / 1.5)      # r = -0.5
  Yf <- function(H, T) gro_output(K = 3, H = H, T = T, Z = 1.7, E = 1.2, par = pw)$Y
  o <- gro_output(K = 3, H = 2, T = 5, Z = 1.7, E = 1.2, par = pw)
  tp_near(o$w, 1.25175647117, 1e-10)
  tp_near(numDeriv::grad(function(h) Yf(h, 5), 2), 1.25175647119, 1e-6)
  tp_near(o$LS, 0.537101776359, 1e-10)
  # the draft's eq-wagelevel (known false) gives another number; the package never uses it
  X <- o$X; s <- pw$sigma_HT
  w_draft <- 0.67 * 0.7 * 1.7 * 3^0.33 * X^(1 - 0.33 - 1 / s) * 2^(1 / s - 1)
  tp_near(w_draft, 0.727754435776, 1e-10)
  expect_gt(abs(o$w - w_draft), 0.5)
  l <- gro_labour_share(K = 3, H = 2, T = 5, Z = 1.7, E = 1.2, par = pw)
  tp_near(l$e_wT_K, 0.232076002478, 1e-10)
  lw <- function(lT) log(numDeriv::grad(function(h) Yf(h, exp(lT)), 2))
  tp_near(numDeriv::grad(lw, log(5)), l$e_wT_K, 1e-6)
  tp_near(numDeriv::grad(function(h) Yf(h, 5), 2) * 2 / o$Y, o$LS, 1e-6)
})

test_that("TP-R03: gro_labour_share responses (P-R2) against numDeriv", {
  ex <- rbind(c(0.58625, 0.20875, 0.25, 0.125, 0.67),
              c(0.469, 0.201, 0.3, 0, 0.469),
              c(0.38454750625, 0.0724282446828, 0.213024249067, -0.213024249067, 0),
              c(0.354222879446, 0.00157103045051, 0.157103045051, -0.314206090103, 0),
              c(0.353611443719, 0, 0.155833169511, -0.316388556281, 0),
              c(0.338909045417, -0.0395332483084, 0.123541400964, -0.370624202891, 0))
  sig <- c(0.5, 1, 2, 3, 1 / 0.33, 4)
  for (k in seq_along(sig)) {
    p <- mod(B, sigma_HT = sig[k])
    l <- gro_labour_share(K = 3, H = 2, T = 5, Z = 1.7, E = 1.2, par = p)
    tp_near(c(l$LS, l$e_wT_K, l$e_wT_KY, l$e_LS_T, l$LS_inf), ex[k, ], 1e-10)
    wLR <- function(lT) {
      o <- gro_output(K = 1, H = 2, T = exp(lT), Z = 1.7, E = 1.2, par = p)
      lnY <- (log(1.7) + 0.33 * log(2)) / 0.67 + log(o$X)
      log(0.67 * o$alpha_H) + lnY - log(2)
    }
    lLS <- function(lT) log(gro_output(K = 3, H = 2, T = exp(lT), Z = 1.7, E = 1.2, par = p)$LS)
    tp_near(c(numDeriv::grad(wLR, log(5)), numDeriv::grad(lLS, log(5))),
            c(l$e_wT_KY, l$e_LS_T), 1e-9)
  }
  l <- gro_labour_share(3, 2, 5, 1.7, 1.2, par = mod(B, sigma_HT = 4))
  tp_near(l$sigma_wage_switch, 1 / 0.33, 1e-12)
  expect_output(print(l), "lower the wage at given capital")
  expect_output(print(gro_labour_share(3, 2, 5, par = mod(B, sigma_HT = 0.5))),
                "raise the wage at given capital since sigma_HT < 1/alpha_K")
})

test_that("TP-R04: gro_ideas flow, shares, elasticities, asymptotic growth", {
  pid <- list(zeta = 0.5, varsigma = 0.5, nu_A = 0.2)
  g <- gro_ideas(Z = 2, H_Z = 0.1, K_cZ = 0.05, par = pid,
                 growth = list(g_H = 0.01, g_KcZ = 0.10, g_zeta = 0))
  expect_s3_class(g, "gro_ideas")
  tp_near(unlist(g[c("Zdot", "g_Z", "R_Z", "s_A", "e_H", "e_K", "e_Z")]),
          c(0.933032991537, 0.466516495768, 0.125, 0.2, 0.16, 0.04, 0.5), 1e-12)
  tp_near(c(g$g_R_inf, g$g_Z_inf), c(0.1, 0.04), 1e-12)
  g <- gro_ideas(Z = 2, H_Z = 0.1, K_cZ = 0.05, par = pid,
                 growth = list(g_H = -0.01, g_KcZ = -0.02, g_zeta = 0))
  tp_near(c(g$g_R_inf, g$g_Z_inf), c(-0.01, 0), 1e-12)
  # A_Z multiplies the flow, not the shares (U-R2)
  g2 <- gro_ideas(Z = 2, H_Z = 0.1, K_cZ = 0.05, par = c(pid, A_Z = 3))
  tp_near(c(g2$Zdot / 3, g2$s_A), c(0.933032991537, 0.2), 1e-12)
  expect_output(print(g), "A_Z")
})

## ---- gro_bgp -------------------------------------------------------------------

test_that("TP-R05: gro_bgp, exogenous tokens (C9 (i)), draft calibration, presence rule", {
  b <- gro_bgp(BX, "exogenous", ideas = FALSE)
  expect_identical(b$status, "finite")
  tp_near(unlist(b[c("g_Y", "g_YH", "KY", "conv", "hl")]),
          c(0.0879253731343, 0.0779253731343, 1.45005951737, 0.09241, 7.50078109036), 1e-10)
  tp_near(b$g_Y, 0.01 / 0.67 + 0.7 * 0.01 + 0.3 * 0.22, 1e-12)   # P-R3(a)
  TaT <- list(alpha_K = 0.33, a = 0.30, s_K = 0.2, delta_K = 0.05, g_H = 0.025, g_T = 0.65)
  cal <- rbind(c(0.30, 0.65, 0.1875, 0.175875, 3.941135355),
               c(0.20, 0.65, 0.125, 0.134, 5.17274015343),
               c(0.40, 0.65, 0.25, 0.21775, 3.1832247098),
               c(0.30, 0.50, 0.1425, 0.145725, 4.75654266982),
               c(0.30, 0.80, 0.2325, 0.206025, 3.36438383963))
  for (k in seq_len(nrow(cal))) {
    b <- gro_bgp(mod(TaT, a = cal[k, 1], g_T = cal[k, 2]), "exogenous", ideas = FALSE)
    tp_near(unlist(b[c("g_YH", "conv", "hl")]), cal[k, 3:5], 1e-9)
  }
  pX5 <- mod(BX, zeta = 0.5, varsigma = 0.5, nu_A = 0.2, g_KcZ = 0.10)
  b <- gro_bgp(pX5, "exogenous")
  expect_true(b$has_hours && b$has_agents)
  tp_near(unlist(b[c("g_Y", "g_Z", "g_R")]), c(0.132701492537, 0.04, 0.1), 1e-10)
  expect_identical(b$research, "agents")
  tp_near(c(b$ev, b$conv_ev, b$rmix, b$conv, b$hl),
          c(-0.12241, -0.02, 0.02, 0.09, 0.02, 34.657359028), 1e-10)
  expect_identical(b$conv_mode, "ideas")
  b <- gro_bgp(pX5, "exogenous", init = list(K = 1, Z = 1, H = 1, H_Z = 0.1, E = 1, T = 1, K_cZ = 0))
  expect_false(b$has_agents)
  tp_near(unlist(b[c("g_Y", "g_Z", "g_R")]), c(0.0789701492537, 0.004, 0.01), 1e-10)
  expect_identical(b$research, "hours")
  expect_output(print(b), "finite")
})

test_that("TP-R06: gro_bgp, tokens from compute, Z exogenous (C9 (ii))", {
  b <- gro_bgp(BCn, "capital", ideas = FALSE)
  expect_identical(b$status, "finite")
  tp_near(unlist(b[c("g_Y", "g_YH", "g_T", "KY", "conv", "hl")]),
          c(0.0613219616205, 0.0513219616205, 0.11132196162, 1.79659069144, 0.05221,
            13.2761382984), 1e-10)
  tp_near(b$g_YH, (0.01 + 0.3 * 0.67 * 0.07) / LSc, 1e-12)        # C9 (ii)
})

test_that("TP-R07: gro_bgp with agent compute in research (main result, P-R5, P-R10)", {
  b <- gro_bgp(BC, "capital")
  expect_identical(b$status, "finite")
  expect_identical(b$research, "agents")
  tp_near(unlist(b[c("Theta", "slope_inf", "g_Y", "g_YH", "g_Z", "g_T", "KY")]),
          c(0.426439232409, 0.731, 0.0697397769517, 0.0597397769517, 0.0139479553903,
            0.119739776952, 1.67028873021), 1e-10)
  nut <- 0.2
  tp_near(b$g_Y, (LSc * 0.01 + 0.3 * 0.67 * 0.07) / (LSc - nut), 1e-12)   # drv/(LS - nu_tilde)
  tp_near(b$Jac, c(-0.0561579553903, -0.0119739776952, -0.0139479553903, -0.00697397769517), 1e-10)
  tp_near(b$ev, c(-0.059346866856, -0.00378506622947), 1e-10)
  tp_near(sort(Re(eigen(b$Jac)$values)), b$ev, 1e-12)
  tp_near(b$hl, 183.126830163, 1e-8)
  b <- gro_bgp(mod(BC, g_zeta = 0.02), "capital")
  tp_near(c(b$g_Y, b$g_Z), c(0.0846096654275, 0.0209219330855), 1e-10)
  expect_identical(gro_bgp(mod(BC, nu_A = LSc * 0.5), "capital")$status, "explosive_I")
  b <- gro_bgp(mod(BC, nu_A = LSc * 0.5 + 1e-6), "capital")
  expect_identical(b$status, "explosive_II")
  tp_near(b$Theta, 1.00000426439, 1e-10)
  b <- gro_bgp(mod(BC, nu_A = 0.3), "capital")
  expect_identical(b$status, "explosive_II")
  tp_near(b$Theta, 1.27931769723, 1e-10)
  b <- gro_bgp(mod(BC, nu_A = LSc * 0.5, g_H = 0, g_E = 0, g_chi = 0), "capital")
  expect_identical(b$status, "level_dependent")
  expect_true(b$continuum)
  b <- gro_bgp(mod(BC, nu_A = 1.3, varsigma = -2), "capital")
  expect_identical(b$status, "finite")
  tp_near(c(b$Theta, b$g_Y), c(0.92395167022, 0.525981308411), 1e-10)
  b <- gro_bgp(mod(BC, g_zeta = -0.2), "capital")
  expect_identical(b$research, "hours")
  tp_near(c(b$g_Y, b$g_Z, b$g_R), c(0.044264392324, 0.002, 0.01), 1e-10)
  tp_near(b$ev, c(-0.04421, -0.001), 1e-10)
  b <- gro_bgp(mod(BC, s_Z = 0), "capital")
  expect_false(b$has_agents)
  expect_identical(b$status, "finite")
  tp_near(b$g_Y, 0.044264392324, 1e-10)
  # conditional case (P-R10): research hours absent through init
  pcd <- mod(BC, nu_A = 0.3, g_zeta = -0.5)
  in07 <- list(K = 3, Z = 1, H = 1, H_Z = 0, E = 1)
  b <- gro_bgp(pcd, "capital", init = in07)
  expect_identical(b$status, "conditional")
  tp_near(c(b$Theta, b$roots, b$root_slopes, b$g_Y),
          c(1.27931769723, 0.04, 2.14687022901, 0.531, 1.131, 0.04), 1e-10)
  expect_identical(b$root_stable, c(TRUE, FALSE))
  b <- gro_bgp(pcd, "capital")
  expect_identical(b$status, "conditional")
  tp_near(b$roots, c(0.0527931769723, 2.14687022901), 1e-10)
  # reduced system of P-R6 (v0.2 kink-root rule; v1.0 V-R9 with N-G6)
  i0 <- list(K = 1, Z = 1, H = 1, E = 1, H_Z = 0)
  b <- gro_bgp(mod(pRed, nu_A = 0.2), "capital", init = i0)
  expect_identical(b$status, "finite")
  tp_near(b$g_Y, 0, 1e-12)
  expect_identical(b$KY, Inf)
  expect_match(b$message, "rises without bound")
  expect_identical(gro_bgp(mod(pRed, nu_A = 0.252), "capital", init = i0)$status, "level_dependent")
  b <- gro_bgp(mod(pRed, nu_A = 0.3), "capital", init = i0)
  expect_identical(b$status, "explosive_II")
  expect_identical(b$root_stable, FALSE)
  # ODE of the conditional case [sim], tolerance 1e-8
  tr <- gro_transition(pcd, in07, "capital", TRUE, horizon = 400, step = 0.1, tol = 1e-8,
                       out_step = 100)
  expect_identical(tr$status, "ok")
  tp_near(tr$path$g_Y, c(0.378338682757, 0.0409951474907, 0.0400143162952,
                         0.0400002101578, 0.0400000030859), 1e-8)
})

test_that("TP-R08: gro_bgp with sigma_HT != 1 and the AK case (P-R3(d), P-R7)", {
  b <- gro_bgp(mod(BX, sigma_HT = 2), "exogenous", ideas = FALSE)
  tp_near(c(b$g_Y, b$g_X), c(0.234925373134, 0.22), 1e-10)
  b <- gro_bgp(mod(BX, sigma_HT = 0.5), "exogenous", ideas = FALSE)
  tp_near(c(b$g_Y, b$g_X), c(0.024925373134, 0.01), 1e-10)
  b <- gro_bgp(mod(BX, sigma_HT = 2, g_T = -0.05), "exogenous", ideas = FALSE)
  tp_near(b$g_Y, 0.024925373134, 1e-10)
  b <- gro_bgp(mod(BC, sigma_HT = 0.5), "capital")
  expect_identical(b$status, "finite")
  tp_near(c(b$Theta, b$g_Y, b$g_Z), c(0.298507462687, 0.0142553191489, 0.00285106382979), 1e-10)
  tp_near(b$g_Y, 0.67 * 0.01 / (0.67 - 0.2), 1e-12)
  b <- gro_bgp(mod(BC, sigma_HT = 0.5, nu_A = 0.4), "capital")
  expect_identical(b$status, "explosive_II")
  tp_near(b$Theta, 1.19402985075, 1e-10)
  b <- gro_bgp(mod(BC, sigma_HT = 2, g_Z = 0, g_E = 0, g_chi = 0, g_H = 0), "capital", ideas = FALSE)
  expect_identical(b$status, "level_dependent")
  expect_true(is.na(b$g_Y))
  expect_identical(gro_bgp(mod(BC, sigma_HT = 2, g_Z = 0, g_E = 0.02, g_chi = 0, g_H = 0),
                           "capital", ideas = FALSE)$status, "explosive_I")
  b <- gro_bgp(mod(BC, sigma_HT = 2), "capital")
  expect_identical(b$status, "explosive_II")
  tp_near(b$slope_inf, 1.2, 1e-10)
  expect_identical(b$Theta, Inf)
  pAK <- mod(BC, sigma_HT = 2, g_Z = 0, g_E = 0, g_chi = 0, g_H = 0, s_Z = 0)
  iAK <- list(K = 50, Z = 10, H = 1, E = 1)
  b <- gro_bgp(pAK, "capital", ideas = FALSE, init = iAK)
  expect_identical(b$status, "level_dependent")
  expect_identical(b$ld_limit, "AK")
  tp_near(c(b$A_K, b$g_AK, b$g_Y), c(0.411379370653, 0.0322758741307, 0.0322758741307), 1e-10)
  tr <- gro_transition(pAK, iAK, "capital", ideas = FALSE, horizon = 600, step = 0.1,
                       out_step = 100)
  expect_true(all(diff(tr$path$g_K) < 0))
  expect_lt(abs(tr$path$g_K[7] - b$g_AK), 2e-6)
  tp_near(tr$path$g_K[7], 0.0322773965388, 1e-8)
})

## ---- gro_transition ------------------------------------------------------------

test_that("TP-R09: exact K/Y path, exogenous tokens, Cobb-Douglas, Z exogenous (P-R3(b))", {
  b <- gro_bgp(BX, "exogenous", ideas = FALSE)
  tr <- gro_transition(BX, initX, "exogenous", ideas = FALSE, horizon = 100, step = 0.1,
                       tol = 1e-10, out_step = 0.1)
  expect_s3_class(tr, "gro_path")
  expect_identical(tr$status, "ok")
  expect_lt(tr$err, 1e-10)
  KY <- sapply(c(5, 10, 50, 100), function(tt) row_at(tr$path, tt)$KY)
  tp_near(KY, c(1.16652614414, 1.27143608951, 1.44562738935, 1.45001587034), 1e-9)
  tp_near(KY, KY_exact(c(5, 10, 50, 100), 1, b$KY, b$conv), 3.5e-12)
  tp_near(rep(KY_exact(b$hl, 1, b$KY, b$conv), 2), c(1.22502975868, (1 + b$KY) / 2), 1e-9)
  r100 <- row_at(tr$path, 100)
  tp_near(c(r100$g_Y, r100$lnY_per_H), c(0.0879267431956, 7.97555162011), 1e-9)
  lnYHex <- (0.01 * 100 + 0.33 * log(KY_exact(100, 1, b$KY, b$conv))) / 0.67 + 0.3 * 0.21 * 100
  tp_near(r100$lnY_per_H, lnYHex, 1e-9)
  expect_identical(tr$bgp$status, "finite")
  expect_output(print(tr), "not a classification")
  expect_output(print(summary(tr)), "classification")
})

test_that("TP-R10: ideas closed form (research hours only) and K by the integral (P-R3(c))", {
  pI <- mod(BX, zeta = 0, varsigma = 0.5, nu_A = 0.2)
  initI <- list(K = 1, Z = 1, H = 1, H_Z = 0.1, E = 1, T = 1, K_cZ = 0)
  tr <- gro_transition(pI, initI, "exogenous", ideas = TRUE, horizon = 200, step = 0.1,
                       tol = 1e-10, out_step = 50)
  expect_identical(tr$status, "ok")
  expect_equal(tr$step, 0.0125)
  P <- tr$path
  r <- sapply(c(50, 100, 200), function(tt) which(abs(P$tau - tt) < 1e-9))
  tp_near(P$Z[r], c(309.393704384, 1290.52832183, 6174.83231928), 1e-8, rel = TRUE)
  tp_near(P$g_Z[r], c(0.0396436571912, 0.021452362469, 0.0119785764355), 1e-8, rel = TRUE)
  tp_near(log(P$K[r[c(1, 3)]]), c(12.2616310808, 28.1413760255), 1e-8, rel = TRUE)
  # closed form for Z with A_Z (v1.0, N-G2) and K by the linear ODE in K^(1 - alpha_K)
  Zcf <- function(tau, AZ = 1) (1 + 0.5 * AZ * 0.1^0.2 * expm1(0.2 * 0.01 * tau) / (0.2 * 0.01))^2
  tp_near(P$Z[r], Zcf(c(50, 100, 200)), 1e-8, rel = TRUE)
  cK <- 0.67 * 0.05
  Bf <- function(s) Zcf(s) * exp((0.7 * 0.01 + 0.3 * 0.22) * s)^0.67
  vt <- function(t) exp(-cK * t) * (1 + 0.67 * 0.2 *
                                       stats::integrate(function(s) exp(cK * s) * Bf(s), 0, t, rel.tol = 1e-13)$value)
  tp_near(log(P$K[r[c(1, 3)]]), log(c(vt(50), vt(200))) / 0.67, 1e-8, rel = TRUE)
  tp_near(tr$bgp$g_Z, 0.004, 1e-12)
})

test_that("TP-R11: exact K/Y path, tokens from compute, Z exogenous (P-R4)", {
  b <- gro_bgp(BCn, "capital", ideas = FALSE)
  tr <- gro_transition(BCn, list(K = 1, Z = 1, H = 1, E = 1), "capital", ideas = FALSE,
                       tol = 1e-10)
  expect_identical(tr$status, "ok")
  KY0 <- tr$path$KY[1]
  tp_near(c(KY0, b$KY, b$conv), c(1.64475029092, 1.79659069144, 0.05221), 1e-9)
  KY <- sapply(c(10, 50, 100), function(tt) row_at(tr$path, tt)$KY)
  tp_near(KY, c(1.7065078261, 1.78543075822, 1.79577046106), 1e-9)
  tp_near(KY, KY_exact(c(10, 50, 100), KY0, b$KY, b$conv), 1e-9)
})

test_that("TP-R12: reduced system, exact ray solutions, Type II blow-up date (P-R6)", {
  LSi <- 0.6 * 0.7
  Zs <- c(4.94210927182, 4.263515822, 3.73258721802)
  gK0s <- c(0.543469139313, 0.468846224717, 0.410461576468)
  bst <- c("finite", "level_dependent", "explosive_II")
  ray_lnK <- function(tau, gK0, rs) {
    d <- rs - LSi
    if (abs(d) < 1e-15) gK0 * tau else -log(1 - d * gK0 * tau) / d
  }
  nus <- c(0.2, LSi * 0.6, 0.3)
  for (k in 1:3) {
    nu <- nus[k]
    p <- mod(pRed, nu_A = nu)
    ray_s <- (nu + LSi) / (2 - 0.4)
    AY0r <- 0.8^0.3 * ((0.75 * 0.2)^0.4)^0.7
    Z0 <- (ray_s * 0.2 * AY0r / (0.25 * 0.2)^nu)^(1 / (0.4 - 2))
    tp_near(Z0, Zs[k], 1e-9)
    tstar <- if (abs(ray_s - LSi) > 1e-12) 1 / ((ray_s - LSi) * gK0s[k]) else NA
    hz <- if (ray_s > LSi) 2 * tstar else 100
    tr <- gro_transition(p, list(K = 1, Z = Z0, H = 1, H_Z = 0, E = 1), "capital", TRUE,
                         horizon = hz, step = 0.05, tol = 1e-9, out_step = 0.05, g_max = 5)
    tp_near(c(tr$bgp$Theta, tr$path$g_K[1], tr$path$g_Z[1] / tr$path$g_K[1]),
            c(nu / 0.6 / LSi, gK0s[k], ray_s), 1e-10)
    expect_identical(tr$bgp$status, bst[k])
    tts <- if (ray_s > LSi) c(tstar / 2, 0.9 * tstar) else c(50, 100)
    rr <- lapply(tts, function(tt) row_at(tr$path, tt))
    lnK <- sapply(rr, function(x) log(x$K))
    ex <- sapply(rr, function(x) ray_lnK(x$tau, gK0s[k], ray_s))
    tp_near(lnK, ex, 1e-8)
    if (k == 1) {
      expect_identical(tr$status, "ok")
      tp_near(lnK, c(19.4750519958, 31.3077397661), 1e-8)
    } else if (k == 2) {
      expect_identical(tr$status, "ok")
      tp_near(lnK, c(23.4423112359, 46.8846224717), 1e-8)
    } else {
      expect_identical(tr$status, "g_max_exceeded")
      expect_true(tr$tol_met)
      expect_equal(tr$step, 0.025)
      tp_near(sapply(rr, function(x) x$tau), c(40.6, 73.1), 1e-9)
      tp_near(lnK, c(23.1010529172, 76.8002825822), 1e-8)
      tp_near(tr$tau_stop, 74.525, 0.025 + 1e-9)
      tp_near(tstar, 81.2093877828, 1e-9)
      tp_near(tr$tau_star_est, 81.2093877828, 1e-6)
      tp_near(tr$tau_star_est, 81.20938778, 1e-6)
    }
  }
})

test_that("TP-R13: linearised convergence of the agents ABGP; global grid (P-R5(b), P-R13)", {
  p13 <- mod(BC, nu_A = 0.2)
  b <- gro_bgp(p13, "capital")
  tp_near(c(b$Theta, b$g_Y, b$g_Z, b$KY, b$ev, b$hl),
          c(0.852878464819, 0.271884057971, 0.108753623188, 0.621341737956,
            -0.199280074827, -0.006060359956, 114.373929204), 1e-9)
  # H_Z = 0 (v1.0, N-G5(c)): one research input, rmix NA and conv = conv_ev
  b0 <- gro_bgp(p13, "capital", init = list(K = 1, Z = 1, H = 1, H_Z = 0, E = 1))
  expect_true(is.na(b0$rmix))
  tp_near(b0$conv, 0.006060359956, 1e-12)
  start <- function(dKY, dgZ) {
    AY0g <- 0.9^0.33 * ((0.8 * 0.1)^0.3)^0.67
    Msys <- matrix(c(0.5 - 1, -1, 0.2, LSc), 2, 2)
    rhs <- c(log(b$g_Z * dgZ) - 0.2 * log(0.5 * 0.2 * 0.1), log(b$KY * dKY) + log(AY0g))
    s <- solve(Msys, rhs)
    list(K = exp(s[2]), Z = exp(s[1]), H = 1, H_Z = 0, E = 1)
  }
  tr <- gro_transition(p13, start(exp(1e-4), 1), "capital", TRUE, horizon = 300, step = 0.1,
                       tol = 1e-12, out_step = 1)
  expect_identical(tr$status, "ok")
  d <- log(tr$path$KY) - log(b$KY)
  tp_near(d[c(1, 101, 201, 301)], c(1e-4, 1.364e-5, 7.441e-6, 4.059e-6), 1e-3, rel = TRUE)
  rate <- -(log(abs(d[301])) - log(abs(d[201]))) / 100
  tp_near(rate, 0.00606033439022, 1e-5, rel = TRUE)
  tp_near(rate, b$conv, 1e-5, rel = TRUE)
  skip_on_cran()
  grid <- expand.grid(dKY = c(0.2, 0.5, 2, 5), dgZ = c(0.2, 0.5, 2, 5))
  res <- numeric(16); st <- character(16)
  for (i in 1:16) {
    tr <- gro_transition(p13, start(grid$dKY[i], grid$dgZ[i]), "capital", TRUE,
                         horizon = 2000, step = 0.2, tol = 1e-8, out_step = 2000)
    L <- tr$path[nrow(tr$path), ]
    res[i] <- max(abs(log(L$KY) - log(b$KY)), abs(log(L$g_Z) - log(b$g_Z)))
    st[i] <- tr$status
  }
  expect_true(all(st == "ok"))
  expect_lt(max(res), 1e-4)
  tp_near(max(res), 2.42e-5, 1e-7)
})

test_that("TP-R14: long-run growth of the ODE against gro_bgp; Type I and Type II stops", {
  skip_on_cran()
  pX5 <- mod(BX, zeta = 0.5, varsigma = 0.5, nu_A = 0.2, g_KcZ = 0.10)
  cases <- list(
    list(p = pX5, tok = "exogenous", ideas = TRUE,
         init = list(K = 1, Z = 1, H = 1, H_Z = 0.1, E = 1, T = 1, K_cZ = 0.05), hz = 1000,
         ex = 0.1327014926),
    list(p = mod(BX, sigma_HT = 2), tok = "exogenous", ideas = FALSE, init = initX, hz = 400,
         ex = 0.2349253731),
    list(p = mod(BX, sigma_HT = 0.5), tok = "exogenous", ideas = FALSE, init = initX, hz = 400,
         ex = 0.0249253732),
    list(p = BC, tok = "capital", ideas = TRUE, init = list(K = 3, Z = 1, H = 1, H_Z = 0.1, E = 1),
         hz = 3000, ex = 0.0697401484))
  for (cs in cases) {
    tr <- gro_transition(cs$p, cs$init, cs$tok, cs$ideas, horizon = cs$hz, step = 0.2, tol = 1e-8,
                         out_step = cs$hz / 4)
    expect_identical(tr$status, "ok")
    expect_identical(tr$bgp$status, "finite")
    gl <- tr$path$g_Y[nrow(tr$path)]
    tp_near(gl, cs$ex, 1e-6)
    tp_near(gl, tr$bgp$g_Y, 1e-6)
  }
  tr <- gro_transition(mod(BC, sigma_HT = 0.5), list(K = 3, Z = 1, H = 1, H_Z = 0.1, E = 1),
                       "capital", TRUE, horizon = 3000, step = 0.2, tol = 1e-8, out_step = 750)
  g <- tr$path$g_Y[-1]
  tp_near(g, c(0.0182975767, 0.0155464963, 0.0147863976, 0.0144927165), 1e-6)
  expect_true(all(diff(g) < 0))
  expect_lt(g[4] - tr$bgp$g_Y, 3e-4)
  # (ii) Type I: a moving stop
  pE <- mod(BC, sigma_HT = 2, g_Z = 0, g_E = 0.02, g_chi = 0, g_H = 0, s_Z = 0)
  tr <- gro_transition(pE, list(K = 50, Z = 10, H = 1, E = 1), "capital", ideas = FALSE,
                       horizon = 400, step = 0.1, tol = 1e-8, out_step = 50)
  expect_identical(tr$status, "g_max_exceeded")
  expect_identical(tr$bgp$status, "explosive_I")
  tp_near(tr$tau_stop, 307.2, tr$step + 1e-9)
  # (iii) Theta > 1: the stop converges as g_max rises (Type II)
  p3 <- mod(BC, nu_A = 0.3)
  ex3 <- rbind(c(5, 56.65, 61.10534860), c(50, 60.705, 61.16652261), c(500, 61.12125, 61.16717804))
  for (k in 1:3) {
    tr <- gro_transition(p3, list(K = 3, Z = 1, H = 1, H_Z = 0.1, E = 1), "capital", TRUE,
                         horizon = 200, step = 0.01, tol = 1e-8, out_step = 100,
                         g_max = ex3[k, 1], max_halvings = 6)
    expect_identical(tr$status, "g_max_exceeded")
    expect_identical(tr$bgp$status, "explosive_II")
    tp_near(tr$tau_stop, ex3[k, 2], tr$step + 1e-9)
    tp_near(tr$tau_star_est, ex3[k, 3], 1e-6)
  }
  # (iv) grid: 2 starts above g_max at tau = 0, 14 stop later
  st <- character(0); ts <- numeric(0)
  for (K0 in c(0.1, 1, 10, 100)) for (Z0 in c(0.1, 1, 10, 100)) {
    tr <- gro_transition(p3, list(K = K0, Z = Z0, H = 1, H_Z = 0.1, E = 1), "capital", TRUE,
                         horizon = 3000, step = 0.05, tol = 1e-6, out_step = 3000, g_max = 5,
                         max_halvings = 4)
    st <- c(st, if (tr$status == "g_max_exceeded" && tr$tau_stop == 0) "at_start" else tr$status)
    ts <- c(ts, tr$tau_star_est)
  }
  expect_identical(as.vector(table(factor(st, c("at_start", "g_max_exceeded")))), c(2L, 14L))
  tp_near(range(ts[st == "g_max_exceeded"]), c(48.7118193579, 63.6317675678), 1e-6)
  # (v) Theta = 1 (Type I, CL-R3): slope d ln g_Y/d tau and the moving stop
  p1 <- mod(BC, nu_A = LSc * 0.5)
  ex5 <- rbind(c(5, 406.425, 0.006242), c(50, 774.7, 0.006252))
  for (k in 1:2) {
    tr <- gro_transition(p1, list(K = 3, Z = 1, H = 1, H_Z = 0.1, E = 1), "capital", TRUE,
                         horizon = 2000, step = 0.05, tol = 1e-8, out_step = 50,
                         g_max = ex5[k, 1], max_halvings = 4)
    expect_identical(tr$status, "g_max_exceeded")
    expect_true(tr$tol_met)
    expect_identical(tr$halvings, 0L)
    expect_equal(tr$step, 0.025)
    tp_near(tr$err, 4.248e-11, 1e-13)
    expect_identical(tr$bgp$status, "explosive_I")
    tp_near(tr$tau_stop, ex5[k, 2], tr$step + 1e-9)
    pth <- tr$path; n <- nrow(pth)
    sl <- (log(pth$g_Y[n - 1]) - log(pth$g_Y[n - 2])) / (pth$tau[n - 1] - pth$tau[n - 2])
    tp_near(sl, ex5[k, 3], 1e-3, rel = TRUE)
  }
})

## ---- divide, thresholds, simulators --------------------------------------------

test_that("TP-R15: gro_divide, analytic (rising and falling intensity) and path (P-R8)", {
  d <- gro_divide(BX, tgap = 0.5)
  expect_s3_class(d, "gro_divide")
  tp_near(unlist(d[c("ygap_long", "ygap_impact", "wgap_long", "LS_gap", "ygap_limit", "ggap")]),
          c(0.15, 0.1005, 0.15, 0, 0.15, 0), 1e-10)
  expect_identical(d$tph_direction, "rising")
  tp_near(c(d$conv, d$hl), c(0.09241, 7.50078109036), 1e-10)
  exr <- list(`0.5` = rbind(c(0.177825113938, 0.355650227875), c(0.0263105987961, 0.0526211975922),
                            c(0.000277865691639, 0.000555731383277)),
              `2` = rbind(c(0.137328204815, 0.0686641024073), c(0.272286008954, 0.136143004477),
                          c(0.461341764244, 0.230670882122)))
  for (s in c(0.5, 2)) for (k in 1:3) {
    xa <- c(1, 10, 1000)[k]
    d <- gro_divide(mod(BX, sigma_HT = s), init = list(H = 1, E = 1, T = xa), tgap = 0.5)
    tp_near(c(d$ygap_long, d$wgap_long), exr[[as.character(s)]][k, ], 1e-10)
    tp_near(d$ygap_limit, if (s > 1) 0.5 else 0, 1e-12)
  }
  # falling intensity (g_E + g_T - g_H = -0.04; v0.2, GR-08)
  BXf <- mod(BX, g_T = -0.05)
  exf <- list(`1` = rbind(c(0.15, 0.15), c(0.15, 0.15), c(0.15, 0.15)),
              `0.5` = rbind(c(0.177825113938, 0.355650227875), c(0.422643523593, 0.845287047186),
                            c(0.499083622362, 0.998167244724)),
              `2` = rbind(c(0.137328204815, 0.0686641024073), c(0.0535101888267, 0.0267550944133),
                          c(0.00592425241581, 0.0029621262079)))
  lim <- c(`1` = 0.15, `0.5` = 0.5, `2` = 0)
  for (s in c(1, 0.5, 2)) for (k in 1:3) {
    xa <- c(1, 0.1, 0.001)[k]
    d <- gro_divide(mod(BXf, sigma_HT = s), init = list(H = 1, E = 1, T = xa), tgap = 0.5)
    tp_near(c(d$ygap_long, d$wgap_long, d$ygap_limit),
            c(exf[[as.character(s)]][k, ], lim[[as.character(s)]]), 1e-10)
    expect_identical(d$tph_direction, "falling")
  }
  d <- gro_divide(BCn, tokens = "capital", cgap = 0.5)
  tp_near(unlist(d[c("tgap_endog", "ygap_long", "ygap_impact", "ggap")]),
          c(0.714285714286, 0.214285714286, 0.1005, 0), 1e-10)
  TaTd <- list(alpha_K = 0.33, a = 0.3, g_H = 0.025, g_T = 0.65, g_E = 0)
  tp_near(c(gro_divide(TaTd, lag = 3)$ygap_long, gro_divide(TaTd, lag = 3, lag_on = "level")$ygap_long),
          c(0.5625, 0.585), 1e-10)
  d <- gro_divide(BCn, tokens = "capital", lag = 3)
  tp_near(c(d$cgap, d$ygap_long), c(0.21, 0.09), 1e-10)
  expect_output(print(d), "cgap")
  # path: capital regime, both start at A's ABGP K; B has chi_u lower by e^(-0.5)
  b <- gro_bgp(BCn, "capital", ideas = FALSE)
  AY0 <- 0.9^0.33 * (0.1^0.3)^0.67
  KA <- (b$KY * AY0)^(1 / LSc)
  d <- gro_divide(BCn, init = list(K = KA, Z = 1, H = 1, E = 1), tokens = "capital", cgap = 0.5,
                  method = "path", horizon = 100)
  g <- d$gaps[match(c(0, 10, 50, 100), round(d$gaps$tau, 9)), ]
  tp_near(g$ygap, c(0.1005, 0.145409125074, 0.205522041519, 0.213639289029), 1e-9)
  AY0B <- AY0 * exp(-0.5 * 0.3 * 0.67); KYB0 <- KA^LSc / AY0B
  ex <- (log(AY0) - log(AY0B)) / LSc + (1 - LSc) / LSc *
    (log(b$KY) - log(KY_exact(c(0, 10, 50, 100), KYB0, b$KY, b$conv)))
  tp_near(g$ygap, ex, 1e-9)
  expect_output(print(d), "path")
})

test_that("TP-R16: gro_compute_threshold (P-R9)", {
  ct <- gro_compute_threshold(BC, H_Z = 0.1, K_cZ = 0.05, share = 0.5, tol_elast = 0.01,
                              growth = list(g_H = 0.01, g_KcZ = 0.07, g_zeta = 0),
                              w = 2, uc_c = 0.8)
  expect_s3_class(ct, "gro_threshold")
  tp_near(unlist(ct[c("K_cZ_share", "s_A", "elast_H", "K_cZ_elast", "tau_cross", "LS_inf",
                      "nu_A_star", "Theta", "cost_ratio")]),
          c(0.2, 0.2, 0.08, 1.8, 23.1049060187, 0.469, 0.2345, 0.426439232409, 1.25), 1e-10)
  expect_true(ct$priced_out)
  expect_identical(ct$status, "finite")
  ct <- gro_compute_threshold(mod(BC, sigma_HT = 0.5), H_Z = 0.1)
  tp_near(unlist(ct[c("LS_inf", "nu_A_star", "Theta")]), c(0.67, 0.335, 0.298507462687), 1e-10)
  ct <- gro_compute_threshold(mod(BC, sigma_HT = 2), H_Z = 0.1)
  tp_near(unlist(ct[c("LS_inf", "nu_A_star")]), c(0, 0), 1e-12)
  expect_identical(ct$Theta, Inf)
  ce <- gro_compute_threshold(BC, H_Z = 0.1, tokens = "exogenous")
  expect_identical(c(ce$nu_A_star, ce$Theta, ce$LS_inf), c(Inf, NA, NA))
  expect_error(gro_compute_threshold(BC, H_Z = 0.1, w = 1), "both")
  expect_output(print(ct), "nu_A_star")
})

test_that("TP-R17: gro_sim and gro_truth, convergence design (P-R11(a))", {
  tc <- gro_truth("convergence")
  tp_near(unlist(tc[c("g_YH", "conv", "hl", "KY", "slope_lin", "slope_pop")]),
          c(0.0779253731343, 0.09241, 7.50078109036, 1.45005951737, -0.0421239775955,
            -0.0420336202813), 1e-9)
  set.seed(1); s0 <- .Random.seed
  sm <- gro_sim(2000, "convergence", seed = 20261203)
  expect_identical(.Random.seed, s0)
  expect_s3_class(sm, "gro_sim")
  f <- summary(stats::lm(growth ~ lnYH0, data = sm$data))$coefficients
  tp_near(c(f[2, 1], f[2, 2]), c(-0.0422618261594, 0.00022989483345), 1e-9)
  z <- (f[2, 1] - tc$slope_pop) / f[2, 2]
  expect_lt(abs(z), 4)
  tp_near(z, -0.992653356445, 1e-6)
  tp_near(c(sm$data$lnYH0[1:3], sm$data$lnYHS[1:3]),
          c(0.225968073392, -0.103060633082, 0.195797602757, 1.71393411518, 1.70043761711,
            1.75829874611), 1e-9)
  tp_near(gro_truth(sm)$slope_pop, tc$slope_pop, 1e-12)
  tc2 <- gro_truth(design = "convergence", par = list(sd_KY = 0.01))
  tp_near(c(tc2$slope_lin, tc2$slope_pop), c(-0.0421239775955, -0.0421237503504), 1e-9)
  expect_output(print(sm), "sim")
})

test_that("TP-R18: gro_sim and gro_truth, divide design (P-R11(b))", {
  ex <- rbind(c(1, -0.3, -0.299340330716, 0.00386247036585),
              c(0.5, -0.415063129713, -0.414445632533, 0.00394454518574),
              c(2, -0.250830647993, -0.250157791325, 0.00386448732401))
  for (k in 1:3) {
    tt <- gro_truth("divide", par = list(sigma_HT = ex[k, 1]))
    sm <- gro_sim(2000, "divide", list(sigma_HT = ex[k, 1]), seed = 20261204)
    f <- summary(stats::lm(lnYH ~ tgap, data = sm$data))$coefficients
    tp_near(c(tt$slope_pop, f[2, 1], f[2, 2]), ex[k, 2:4], 1e-9)
    expect_lt(abs((f[2, 1] - tt$slope_pop) / f[2, 2]), 4)
  }
  tt <- gro_truth("divide", par = list(tokens = "capital"))
  sm <- gro_sim(2000, "divide", list(tokens = "capital"), seed = 20261205)
  f <- summary(stats::lm(lnYH ~ cgap, data = sm$data))$coefficients
  tp_near(c(tt$slope_pop, f[2, 1], f[2, 2]), c(-0.428571428571, -0.427223890538, 0.00388551236411), 1e-9)
  expect_lt(abs((f[2, 1] - tt$slope_pop) / f[2, 2]), 4)
  tp_near(gro_truth("divide")$slope_pop, -0.3, 1e-9)
  expect_error(gro_sim(10, "divide", list(tokens = "capital", sigma_HT = 2)), "Cobb-Douglas")
})

test_that("TP-R19: corrected draft numbers (KF-R3, KF-R4, P-R12)", {
  phi_d <- 0.3; beta_d <- 0.33; dl <- log(5)                     # [cal-draft]
  tp_near(c((1 - beta_d) * phi_d * dl, phi_d * dl), c(0.323497020399, 0.48283137373), 1e-10)
  tp_near(c(phi_d * (1 - beta_d) / (1 - phi_d * (1 - beta_d)) * dl, phi_d / (1 - phi_d) * dl),
          c(0.404877372214, 0.689759105329), 1e-10)
  lnS <- function(lp, Kfix = TRUE) {
    f <- function(lS) {
      lT <- log(0.1) + lS - lp
      if (Kfix) lS - (beta_d * log(2) + (1 - beta_d) * (phi_d * lT)) else
        lS - (beta_d * (log(3) + lS) + (1 - beta_d) * (phi_d * lT))
    }
    stats::uniroot(f, c(-50, 50), tol = 1e-14)$root
  }
  tp_near(c(lnS(-dl) - lnS(0), lnS(-dl, FALSE) - lnS(0, FALSE)), c(0.404877372214, 0.689759105329), 1e-10)
  # contribution of g_E to the growth of output per hour, from gro_bgp (KF-R4)
  dE <- function(p, tok) (gro_bgp(mod(p, g_E = p$g_E + 0.01), tok, ideas = FALSE)$g_YH -
                            gro_bgp(p, tok, ideas = FALSE)$g_YH) / 0.01
  tp_near(c(dE(BX, "exogenous"), dE(BCn, "capital")), c(0.3, 0.428571428571), 1e-10)
  # P-R12: lognormal Gini map at the draft's eta = 0.65 against the draft's bound
  GC <- c(0.3, 0.5, 0.85)
  tp_near(2 * stats::pnorm(0.65 * stats::qnorm((GC + 1) / 2)) - 1,
          c(0.197767053494, 0.338916944217, 0.650569989193), 1e-10)
  tp_near(GC * 0.65 / 0.5, c(0.39, 0.65, 1.105), 1e-12)
})

test_that("TP-R20: validation rules V-R1 to V-R9 and starts above g_max", {
  expect_error(gro_bgp(mod(BC, varsigma = 1), "capital"),
               "varsigma >= 1 \\(Romer's linear form or stronger\\) is outside the semi-endogenous model")
  expect_error(gro_output(1, 1, 1, par = mod(B, a = 1)), "par\\$a must be in \\(0, 1\\)")
  expect_error(gro_output(1, 1, 1, par = mod(B, sigma_HT = 0)), "par\\$sigma_HT must be a finite number > 0")
  expect_error(gro_bgp(BC[setdiff(names(BC), "s_c")], "capital"), "the capital regime needs par\\$s_c")
  expect_error(gro_ideas(Z = 1, H_Z = 0, K_cZ = 0, par = BC), "no research input")
  expect_error(gro_transition(mod(BX, zeta = 0.5, varsigma = 0.5, nu_A = 0.2),
                              list(K = 1, Z = 1, H = 1, E = 1, T = 1, H_Z = 0, K_cZ = 0)), "ideas = TRUE needs a research input")
  expect_no_error(gro_bgp(BC, "capital", init = list(K = 1, Z = 1, H = 1, H_Z = 0, E = 1)))
  expect_error(gro_output(4, 1, T = 1, par = BC, tokens = "capital"), "T is computed from K in the capital regime")
  expect_error(gro_divide(mod(BCn, sigma_HT = 2), tokens = "capital", cgap = 0.5), "needs sigma_HT = 1")
  expect_error(gro_divide(BX, init = c(initX, list(H_Z = 0.1)), tgap = 0.5, method = "path"), "needs ideas = FALSE")
  expect_error(gro_bgp(mod(BX, g_H = Inf), ideas = FALSE), "par\\$g_H must be finite")
  expect_error(gro_transition(BX, list(K = Inf, H = 1, T = 1), ideas = FALSE), "init\\$K' must be finite")
  expect_warning(bn <- gro_bgp(mod(BX, g_H = 0, g_E = 0, g_T = 0, g_Z = -0.05, delta_K = 0.02),
                               ideas = FALSE), "K/Y has no positive steady state")
  expect_identical(bn$status, "none")
  p3 <- mod(BC, nu_A = 0.3)
  KZ <- list(c(0.1, 100), c(1, 100))
  gK0 <- c(34.183485, 11.576557)
  for (k in 1:2) {
    tr <- gro_transition(p3, list(K = KZ[[k]][1], Z = KZ[[k]][2], H = 1, H_Z = 0.1, E = 1),
                         "capital", TRUE, horizon = 10, step = 0.05, g_max = 5)
    expect_identical(tr$status, "g_max_exceeded")
    expect_identical(tr$tau_stop, 0)
    expect_true(is.na(tr$tau_star_est))
    expect_identical(tr$bgp$status, "explosive_II")
    tp_near(tr$path$g_K[1], gK0[k], 5e-7)
  }
  set.seed(2); s0 <- .Random.seed
  invisible(gro_sim(10, seed = 5))
  expect_identical(.Random.seed, s0)
})

## ---- v0.2 test points ----------------------------------------------------------

test_that("TP-R21: classification edge cases of 4.4 with ODE checks (GR-02)", {
  # (a) capital, sigma 2, no ideas: max(g_AK, g_H)
  ca <- list(c(10, 0.05, 0.0322758741, 0.05, 0.0500000002), c(4, 0, -0.0170896503, 0, 0.0000000002),
             c(4, 0.02, -0.0170896503, 0.02, 0.02), c(4, -0.01, -0.0170896503, -0.01, -0.0099958371))
  for (cs in ca) {
    pa <- mod(BC, sigma_HT = 2, g_Z = 0, g_E = 0, g_chi = 0, g_H = cs[2], s_Z = 0)
    b <- gro_bgp(pa, "capital", ideas = FALSE, init = list(K = 50, Z = cs[1], H = 1, E = 1))
    expect_identical(b$status, "level_dependent")
    expect_identical(b$ld_limit, "hours")
    tp_near(c(b$g_AK, b$g_Y), cs[3:4], 1e-10)
  }
  # (b) capital, sigma 0.5, no ideas: min(g_AK, g_H)
  pb <- mod(BC, sigma_HT = 0.5, g_Z = 0, g_E = 0, g_chi = 0, g_H = 0.01, s_Z = 0)
  b <- gro_bgp(pb, "capital", ideas = FALSE, init = list(K = 1, Z = 0.5, H = 1, E = 1))
  expect_identical(b$status, "level_dependent")
  expect_identical(b$ld_limit, "AK_tokens_scarce")
  tp_near(c(b$A_K, b$g_AK, b$g_Y), c(0.2313123345, -0.0037375331, -0.0037375331), 1e-10)
  b3 <- gro_bgp(pb, "capital", ideas = FALSE, init = list(K = 1, Z = 3, H = 1, E = 1))
  expect_identical(b3$ld_limit, "hours")
  tp_near(c(b3$A_K, b3$g_AK, b3$g_Y), c(1.3878740073, 0.2275748015, 0.01), 1e-10)
  # (c) Z unbounded: research hours only with g_H = 0
  pc <- mod(BC, sigma_HT = 2, g_Z = 0, g_E = 0, g_chi = 0, g_H = 0, s_Z = 0)
  inc <- list(K = 1, Z = 1, H = 1, H_Z = 0.1, E = 1)
  b <- gro_bgp(pc, "capital", init = inc)
  expect_identical(b$status, "explosive_I")
  expect_true(b$Z_unbounded)
  tp_near(c(b$slope_inf, b$c_inf), c(1, 0), 1e-12)
  b <- gro_bgp(mod(pc, sigma_HT = 0.5), "capital", init = inc)
  expect_identical(b$status, "finite")
  tp_near(b$g_Y, 0, 1e-12)
  # (d) slope_inf = 1, c_inf < 0, one stable root
  pd <- mod(BC, nu_A = LSc * 0.5, g_zeta = -0.06)
  b <- gro_bgp(pd, "capital")
  expect_identical(b$status, "finite")
  tp_near(c(b$roots, b$root_slopes, b$slope_inf, b$c_inf, b$g_Y),
          c(0.05, 0.531, 1, -0.00938, 0.05), 1e-10)
  skip_on_cran()
  for (cs in ca) {
    pa <- mod(BC, sigma_HT = 2, g_Z = 0, g_E = 0, g_chi = 0, g_H = cs[2], s_Z = 0)
    tr <- gro_transition(pa, list(K = 50, Z = cs[1], H = 1, E = 1), "capital", FALSE,
                         horizon = 2000, step = 0.5, tol = 1e-8, out_step = 1000)
    expect_identical(tr$status, "ok")
    tp_near(tr$path$g_K[3], tr$bgp$g_Y, 5e-6)
    tp_near(tr$path$g_K[3], cs[5], 1e-10)
  }
  for (Z0 in c(0.5, 3)) {
    tr <- gro_transition(pb, list(K = 1, Z = Z0, H = 1, E = 1), "capital", FALSE,
                         horizon = 3000, step = 0.5, tol = 1e-8, out_step = 1500)
    expect_identical(tr$status, "ok")
    tp_near(tr$path$g_K[3], tr$bgp$g_Y, 5e-6)
  }
  stops <- c(59.85, 193.85)
  for (k in 1:2) {
    tr <- gro_transition(pc, inc, "capital", TRUE, horizon = 400, step = 0.05, tol = 1e-8,
                         out_step = 25, g_max = c(5, 50)[k])
    expect_identical(tr$status, "g_max_exceeded")
    tp_near(tr$tau_stop, stops[k], tr$step + 1e-9)
    tp_near(tr$path$g_K[1:3], c(0.09201, 0.94529, 3.52953), 5e-6)
  }
  ex <- list(c(0.04000041, 0.04329677, 0.04999829), c(0.04000015, 0.04148010, 0.04999515))
  for (k in 1:2) {
    tr <- gro_transition(pd, list(K = c(3, 3000)[k], Z = 1, H = 1, H_Z = 0.1, E = 1), "capital",
                         TRUE, horizon = 12000, step = 0.5, tol = 1e-8, out_step = 4000, g_max = 50)
    expect_identical(tr$status, "ok")
    tp_near(tr$path$g_Y[-1], ex[[k]], 5e-9)
    tp_near(tr$path$g_Y[4], 0.05, 1e-5)
  }
})

test_that("TP-R22: research-mix mode, conv = min(conv_ev, rmix) (GR-01)", {
  pm <- mod(BC, varsigma = -5, nu_A = 0.5, g_E = 0, g_chi = 0, g_H = 0.01)
  b <- gro_bgp(pm, "capital")
  tp_near(c(b$Theta, b$g_Y, b$g_Z), c(0.177683013504, 0.0121607605877, 0.00101339671564), 1e-10)
  expect_identical(b$research, "agents")
  tp_near(c(b$ev, b$conv_ev, b$rmix, b$conv, b$hl),
          c(-0.0304460652909, -0.00478771171859, 0.00478771171859, 0.00216076058773,
            0.00216076058773, 320.788515163), 1e-9)
  expect_identical(b$conv_mode, "research mix")
  b0 <- gro_bgp(pm, "capital", init = list(K = 1, Z = 1, H = 1, H_Z = 0, E = 1))
  tp_near(c(b0$conv, b0$hl), c(0.0047877117, 144.776298), 1e-6)
  expect_identical(b0$conv_mode, "K/Y-ideas")
  expect_true(is.na(b0$rmix))
  pe <- mod(BX, zeta = 0.5, varsigma = 0.5, nu_A = 0.2, g_KcZ = 0.011)
  b <- gro_bgp(pe, "exogenous")
  tp_near(c(b$g_Y, b$g_Z, b$conv_ev, b$rmix, b$conv, b$hl),
          c(0.0795671641791, 0.0044, 0.0022, 0.001, 0.001, 693.14718056), 1e-9)
  expect_identical(b$conv_mode, "research mix")
  b <- gro_bgp(mod(pe, g_KcZ = 0.01), "exogenous")
  tp_near(b$conv, 0.002, 1e-12)
  expect_identical(b$conv_mode, "ideas")
  bb <- gro_bgp(pm, "capital")
  A0 <- 0.9^0.33 * ((0.8 * 0.1)^0.3)^0.67
  KYs <- 0.2 / (0.05 + bb$g_Y)
  M <- matrix(c(LSc, 0.5, -1, -6), 2, 2)
  s0 <- solve(M, c(log(1.2 * KYs) + log(A0), log(bb$g_Z) - 0.5 * log(0.5 * 0.2 * 0.1)))
  ex <- list(c(0.004745, 0.004784, 0.004787, 0.004788, 0.004788),
             c(0.002784, 0.002338, 0.002199, 0.002167, 0.002161))
  HZs <- c(0, 0.05)
  for (k in 1:2) {
    tr <- gro_transition(pm, list(K = exp(s0[1]), Z = exp(s0[2]), H = 1, H_Z = HZs[k], E = 1),
                         "capital", TRUE, horizon = 3000, step = 0.5, tol = 1e-11, out_step = 500)
    expect_identical(tr$status, "ok")
    gap <- abs(tr$path$g_Y - bb$g_Y)
    rates <- -diff(log(gap[-1])) / 500
    tp_near(rates, ex[[k]], 5e-7)
    tp_near(rates[5], tr$bgp$conv, 1e-5)
  }
})

test_that("TP-R23: convergent economy started above g_max (GR-03)", {
  runs <- list(list(K = 1e-4, gm = 5), list(K = 1e-4, gm = 50), list(K = 0.01, gm = 5))
  gK0 <- c(8.688786, 8.688786, 0.957978)
  for (k in 1:3) {
    tr <- gro_transition(BC, list(K = runs[[k]]$K, Z = 1, H = 1, H_Z = 0.1, E = 1), "capital",
                         TRUE, horizon = 100, step = 0.05, tol = 1e-8, out_step = 50,
                         g_max = runs[[k]]$gm)
    expect_identical(tr$bgp$status, "finite")
    tp_near(tr$path$g_K[1], gK0[k], 5e-7)
    if (k == 1) {
      expect_identical(tr$status, "g_max_exceeded")
      expect_identical(tr$tau_stop, 0)
      expect_identical(tr$message,
                       "g_max exceeded; gro_bgp reports a stable ABGP: raise g_max to follow the transition")
      tp_near(tr$path$g_Y, 5.42683447, 1e-8)
    } else {
      expect_identical(tr$status, "ok")
      expect_true(is.na(tr$message))
      tp_near(tr$path$g_Y, if (k == 2) c(5.42683447, 0.20446139, 0.13642453) else
        c(1.32185402, 0.20439634, 0.13640487), 1e-8)
    }
  }
})

test_that("TP-R24: A_Z and the unit of the research input (GR-04, N-G4)", {
  pI <- mod(BX, zeta = 0, varsigma = 0.5, nu_A = 0.2)
  runs <- list(c(0.1, 1), c(100, 1), c(100, 1000^-0.2))
  ex <- list(c(0.63095734448, 0.0396436571912, 0.021452362469, 0.0119785764355),
             c(2.51188643151, 0.041406379685, 0.0219090425306, 0.0120938217833),
             c(0.63095734448, 0.0396436571912, 0.021452362469, 0.0119785764355))
  res <- list()
  for (k in 1:3) {
    tr <- gro_transition(mod(pI, A_Z = runs[[k]][2]),
                         list(K = 1, Z = 1, H = 1, H_Z = runs[[k]][1], E = 1, T = 1, K_cZ = 0),
                         "exogenous", TRUE, horizon = 200, step = 0.1, tol = 1e-10, out_step = 50)
    expect_identical(tr$status, "ok")
    tp_near(tr$path$g_Z[c(1, 2, 3, 5)], ex[[k]], 1e-8, rel = TRUE)
    tp_near(c(tr$bgp$g_Z, tr$bgp$g_Y), c(0.004, 0.0789701492537), 1e-12)
    res[[k]] <- tr$path
  }
  tp_near(c(res[[1]]$g_Y[2], res[[2]]$g_Y[2]), c(0.135772256829, 0.138704898866), 1e-8, rel = TRUE)
  expect_lt(max(abs(log(res[[3]]$Z) - log(res[[1]]$Z))), 1e-12)
  expect_lt(max(abs(res[[3]]$g_Y - res[[1]]$g_Y)), 1e-12)
  # P-R3(c) closed form with A_Z (N-G2): Z(200) of run 3
  Zcf <- (1 + 0.5 * 1000^-0.2 * 100^0.2 * expm1(0.2 * 0.01 * 200) / (0.2 * 0.01))^2
  tp_near(c(res[[3]]$Z[5], Zcf), c(6174.83231928, 6174.83231928), 1e-8, rel = TRUE)
})

test_that("TP-R25: agent-effectiveness sensitivity g_zeta = g_E + g_chi (decision 21)", {
  ex <- rbind(c(0.426439232409, 0.0697397769517, 0.0139479553903, 1.67028873021,
                0.00378506622947, 183.126830163),
              c(0.426439232409, 0.121784386617, 0.0383568773234, 1.1642501623,
                0.00985958057173, 70.3018932212))
  gz <- c(0, 0.07)
  for (k in 1:2) {
    b <- gro_bgp(mod(BC, g_zeta = gz[k]), "capital")
    tp_near(unlist(b[c("Theta", "g_Y", "g_Z", "KY", "conv")]), ex[k, 1:5], 1e-10)
    tp_near(b$hl, ex[k, 6], 1e-8)
    tp_near(b$g_Y, b$drv / (LSc - 0.2), 1e-12)
  }
})

test_that("TP-R26: Lyapunov function decreases along the TP-R13 grid (P-R13)", {
  p13 <- mod(BC, nu_A = 0.2)
  b <- gro_bgp(p13, "capital")
  tp_near(c(b$Theta, LSc * 0.5 - 0.2), c(0.852878464819, 0.0345), 1e-10)
  skip_on_cran()
  us <- 0.05 + b$g_Y; vs <- b$g_Z; nu <- 0.2
  start <- function(dKY, dgZ) {
    AY0g <- 0.9^0.33 * ((0.8 * 0.1)^0.3)^0.67
    Msys <- matrix(c(0.5 - 1, -1, nu, LSc), 2, 2)
    rhs <- c(log(b$g_Z * dgZ) - nu * log(0.5 * 0.2 * 0.1), log(b$KY * dKY) + log(AY0g))
    s <- solve(Msys, rhs)
    list(K = exp(s[2]), Z = exp(s[1]), H = 1, H_Z = 0, E = 1)
  }
  grid <- expand.grid(dKY = c(0.2, 0.5, 2, 5), dgZ = c(0.2, 0.5, 2, 5))
  incV <- -Inf; V0 <- V300 <- numeric(16)
  Vmin <- nu * (us - us * log(us)) + (vs - vs * log(vs))
  for (i in 1:16) {
    tr <- gro_transition(p13, start(grid$dKY[i], grid$dgZ[i]), "capital", TRUE, horizon = 300,
                         step = 0.1, tol = 1e-10, out_step = 1)
    u <- tr$path$g_K + 0.05; v <- tr$path$g_Z
    V <- nu * (u - us * log(u)) + (v - vs * log(v))
    incV <- max(incV, max(diff(V)))
    V0[i] <- V[1] - Vmin; V300[i] <- V[length(V)] - Vmin
  }
  expect_lt(incV, 0)
  tp_near(incV, -1.70e-9, 1e-11)
  tp_near(c(min(V0), max(V0), max(V300)), c(0.0334, 0.414, 0.0186), 5e-4)
})

## ---- v1.0 test point and the recorded deviation ---------------------------------

test_that("TP-R27: neutral root and status 'undetermined' (N-G1); regression on the test-point sets", {
  p27 <- mod(BC, sigma_HT = 0.5, nu_A = 0.4, g_zeta = -0.03, g_H = 0, g_E = 0, g_chi = 0)
  for (HZ in c(0, 0.1)) {
    b <- gro_bgp(p27, "capital", init = list(K = 1, Z = 1, H = 1, H_Z = HZ, E = 1))
    expect_identical(b$status, "undetermined")
    expect_identical(b$message, "the growth map does not decide; run gro_transition from init")
    tp_near(b$roots, c(0, 0.024 / 0.13), 1e-10)
    tp_near(b$roots[2], 0.184615384615, 1e-10)
    tp_near(c(b$root_slopes, b$slope_inf, b$c_inf, b$Theta),
            c(0.33, 1.13, 1.13, -0.024, 1.19402985075), 1e-10)
    expect_identical(b$root_stable, c(NA, FALSE))
    expect_true(b$continuum)
    expect_true(is.na(b$g_Y))
    expect_identical(b$has_hours, HZ > 0)
  }
  # regression: statuses and g_Y of block (2a) of Appendix D (37 sets)
  BXi <- mod(BX, zeta = 0.5, varsigma = 0.5, nu_A = 0.2, g_KcZ = 0.10)
  I1 <- list(K = 1, Z = 1, H = 1, E = 1, T = 1)
  sets <- list(
    list(BXi, "exogenous", TRUE, NULL, "finite", 0.132701492537),
    list(BXi, "exogenous", TRUE, c(I1, list(H_Z = 0.1, K_cZ = 0)), "finite", 0.0789701492537),
    list(mod(BC, s_Z = 0, g_Z = 0.01), "capital", FALSE, NULL, "finite", 0.0613219616205),
    list(BC, "capital", TRUE, NULL, "finite", 0.0697397769517),
    list(mod(BC, g_zeta = 0.02), "capital", TRUE, NULL, "finite", 0.0846096654275),
    list(mod(BC, nu_A = 0.2345), "capital", TRUE, NULL, "explosive_I", NA),
    list(mod(BC, nu_A = 0.234501), "capital", TRUE, NULL, "explosive_II", NA),
    list(mod(BC, nu_A = 0.3), "capital", TRUE, NULL, "explosive_II", NA),
    list(mod(BC, nu_A = 0.2345, g_H = 0, g_E = 0, g_chi = 0), "capital", TRUE, NULL, "level_dependent", NA),
    list(mod(BC, nu_A = 1.3, varsigma = -2), "capital", TRUE, NULL, "finite", 0.525981308411),
    list(mod(BC, g_zeta = -0.2), "capital", TRUE, NULL, "finite", 0.0442643923241),
    list(mod(BC, s_Z = 0), "capital", TRUE, NULL, "finite", 0.0442643923241),
    list(mod(BC, nu_A = 0.3, g_zeta = -0.5), "capital", TRUE, list(K = 3, Z = 1, H = 1, H_Z = 0, E = 1), "conditional", 0.04),
    list(mod(BC, nu_A = 0.3, g_zeta = -0.5), "capital", TRUE, NULL, "conditional", 0.0527931769723),
    list(mod(pRed, nu_A = 0.2), "capital", TRUE, c(I1, list(H_Z = 0)), "finite", 0),
    list(mod(pRed, nu_A = 0.252), "capital", TRUE, c(I1, list(H_Z = 0)), "level_dependent", NA),
    list(mod(pRed, nu_A = 0.3), "capital", TRUE, c(I1, list(H_Z = 0)), "explosive_II", NA),
    list(mod(BX, sigma_HT = 2), "exogenous", FALSE, NULL, "finite", 0.234925373134),
    list(mod(BX, sigma_HT = 0.5), "exogenous", FALSE, NULL, "finite", 0.0249253731343),
    list(mod(BX, sigma_HT = 2, g_T = -0.05), "exogenous", FALSE, NULL, "finite", 0.0249253731343),
    list(mod(BC, sigma_HT = 0.5), "capital", TRUE, NULL, "finite", 0.0142553191489),
    list(mod(BC, sigma_HT = 0.5, nu_A = 0.4), "capital", TRUE, NULL, "explosive_II", NA),
    list(mod(BC, sigma_HT = 2, g_H = 0, g_E = 0, g_chi = 0, s_Z = 0), "capital", FALSE, NULL, "level_dependent", NA),
    list(mod(BC, sigma_HT = 2, g_H = 0, g_E = 0.02, g_chi = 0, s_Z = 0), "capital", FALSE, NULL, "explosive_I", NA),
    list(mod(BC, sigma_HT = 2), "capital", TRUE, NULL, "explosive_II", NA),
    list(mod(BC, sigma_HT = 2, g_H = 0, g_E = 0, g_chi = 0, s_Z = 0), "capital", FALSE, list(K = 50, Z = 10, H = 1, E = 1), "level_dependent", 0.0322758741307),
    list(mod(BC, nu_A = 0.2), "capital", TRUE, list(K = 1, Z = 1, H = 1, H_Z = 0, E = 1), "finite", 0.271884057971),
    list(mod(BC, sigma_HT = 2, s_Z = 0, g_E = 0, g_chi = 0, g_H = 0.05), "capital", FALSE, list(K = 50, Z = 10, H = 1, E = 1), "level_dependent", 0.05),
    list(mod(BC, sigma_HT = 2, s_Z = 0, g_E = 0, g_chi = 0, g_H = -0.01), "capital", FALSE, list(K = 50, Z = 4, H = 1, E = 1), "level_dependent", -0.01),
    list(mod(BC, sigma_HT = 0.5, s_Z = 0, g_E = 0, g_chi = 0), "capital", FALSE, list(K = 1, Z = 0.5, H = 1, E = 1), "level_dependent", -0.0037375330915),
    list(mod(BC, sigma_HT = 0.5, s_Z = 0, g_E = 0, g_chi = 0), "capital", FALSE, list(K = 1, Z = 3, H = 1, E = 1), "level_dependent", 0.01),
    list(mod(BC, sigma_HT = 2, s_Z = 0, g_H = 0, g_E = 0, g_chi = 0), "capital", TRUE, list(K = 1, Z = 1, H = 1, H_Z = 0.1, E = 1), "explosive_I", NA),
    list(mod(BC, sigma_HT = 0.5, s_Z = 0, g_H = 0, g_E = 0, g_chi = 0), "capital", TRUE, list(K = 1, Z = 1, H = 1, H_Z = 0.1, E = 1), "finite", 0),
    list(mod(BC, nu_A = 0.2345, g_zeta = -0.06), "capital", TRUE, NULL, "finite", 0.05),
    list(mod(BC, varsigma = -5, nu_A = 0.5, g_E = 0, g_chi = 0), "capital", TRUE, NULL, "finite", 0.0121607605877),
    list(mod(BC, varsigma = -5, nu_A = 0.5, g_E = 0, g_chi = 0), "capital", TRUE, list(K = 1, Z = 1, H = 1, H_Z = 0, E = 1), "finite", 0.0121607605877),
    list(mod(BC, g_zeta = 0.07), "capital", TRUE, NULL, "finite", 0.121784386617))
  expect_length(sets, 37L)
  for (s in sets) {
    b <- gro_bgp(s[[1]], s[[2]], s[[3]], s[[4]])
    expect_identical(b$status, s[[5]])
    if (is.na(s[[6]])) expect_true(is.na(b$g_Y)) else tp_near(b$g_Y, s[[6]], 1e-10)
  }
  # ODE from two starts [sim]: one converges toward the neutral root, one explodes
  ini <- function(K0) list(K = K0, Z = 1, H = 1, H_Z = 0, E = 1)
  tr <- gro_transition(p27, ini(0.01), "capital", TRUE, horizon = 1000, step = 0.05, tol = 1e-8,
                       out_step = 250, g_max = 50)
  tp_near(c(tr$path$g_K[1], tr$path$g_Z[1]), c(0.029577, 0.025119), 5e-7)
  expect_identical(tr$status, "ok")
  expect_true(tr$tol_met)
  expect_equal(tr$step, 0.025)
  tp_near(tr$path$g_Y, c(0.0546587337502, 0.0957464673291, 0.0177011429493,
                         0.00125964855129, 6.54521288022e-05), 1e-8)
  expect_identical(tr$bgp$status, "undetermined")
  tr <- gro_transition(p27, ini(1), "capital", TRUE, horizon = 1000, step = 0.05, tol = 1e-8,
                       out_step = 250, g_max = 50)
  tp_near(c(tr$path$g_K[1], tr$path$g_Z[1]), c(0.021044, 0.158489), 5e-7)
  expect_identical(tr$status, "g_max_exceeded")
  expect_true(tr$tol_met)
  expect_equal(tr$step, 0.0125)
  tp_near(tr$tau_stop, 248.5125, 0.0125 + 1e-9)
  tp_near(tr$tau_star_est, 248.9807481, 1e-6)
  tr5 <- gro_transition(p27, ini(1), "capital", TRUE, horizon = 1000, step = 0.05, tol = 1e-8,
                        out_step = 250, g_max = 5)
  tp_near(tr5$tau_stop, 244.275, tr5$step + 1e-9)
  # the closure check's 4,000 random draws (seed 424242): exactly 7 "undetermined"
  skip_on_cran()
  set.seed(424242)
  und <- integer(0)
  for (i in 1:4000) {
    reg <- sample(c("capital", "exogenous"), 1); ideas <- stats::runif(1) < 0.7
    sig <- sample(c(1, 1, 0.5, 2), 1)
    dr <- function() if (stats::runif(1) < 0.45) 0 else round(stats::runif(1, -0.05, 0.08), 3)
    p <- list(alpha_K = stats::runif(1, 0.1, 0.5), a = stats::runif(1, 0.1, 0.6), s_K = 0.2,
              delta_K = stats::runif(1, 0, 0.08), s_c = 0.2,
              s_Z = sample(c(0, 0.25), 1, prob = c(0.2, 0.8)), chi_u = 1,
              zeta = sample(c(0, 1), 1, prob = c(0.2, 0.8)), varsigma = stats::runif(1, -2, 0.8),
              sigma_HT = sig, g_H = dr(), g_E = dr(), g_chi = dr(), g_T = dr(), g_zeta = dr(),
              g_KcZ = dr(), g_Z = dr())
    LSi <- if (sig == 1) (1 - p$a) * (1 - p$alpha_K) else if (sig < 1) 1 - p$alpha_K else 0.5
    p$nu_A <- stats::runif(1, 0.3, 1.6) * (1 - p$varsigma) * LSi
    ii <- list(K = 1, Z = 1, H = 1, E = 1, T = 1, H_Z = sample(c(0, 0.1), 1),
               K_cZ = sample(c(0, 0.05), 1))
    if (ideas && ii$H_Z == 0 && (reg == "exogenous" && (ii$K_cZ == 0 || p$zeta == 0) ||
                                 reg == "capital" && p$zeta * p$s_Z == 0)) ii$H_Z <- 0.1
    st <- suppressWarnings(gro_bgp(p, reg, ideas, ii)$status)
    if (st == "undetermined") und <- c(und, i)
  }
  expect_identical(und, c(36L, 250L, 1765L, 3094L, 3501L, 3852L, 3864L))
})

test_that("Deviation (closure check section 12): knife-edge Theta = 1 under sigma_HT < 1", {
  # BC with sigma_HT 0.5, nu_A 0.335 (nu_tilde + alpha_K = 1), g_zeta -0.03, no other drivers
  pk <- mod(BC, sigma_HT = 0.5, nu_A = 0.335, g_zeta = -0.03, g_H = 0, g_E = 0, g_chi = 0)
  ik <- list(K = 1, Z = 1, H = 1, H_Z = 0, E = 1)
  expect_silent(b <- gro_bgp(pk, "capital", init = ik))
  expect_identical(b$status, "level_dependent")     # v1.0 text: falls through to "multiple"
  tp_near(c(b$Theta, b$slope_inf, b$c_inf), c(1, 1, -0.0201), 1e-10)
  tp_near(b$roots, 0, 1e-12)
  expect_identical(b$root_stable, NA)               # neutral root at the end of the continuum
  expect_true(b$continuum)
  expect_true(is.na(b$g_Y))
  # the transition from three starts converges toward g_Y = 0 [sim]
  for (K0 in c(0.01, 1, 100)) {
    tr <- gro_transition(pk, utils::modifyList(ik, list(K = K0)), "capital", TRUE,
                         horizon = 1000, step = 0.1, tol = 1e-8, out_step = 250, g_max = 50)
    expect_identical(tr$status, "ok")
    expect_identical(tr$bgp$status, "level_dependent")
    g <- tr$path$g_Y
    expect_lt(abs(g[length(g)]), 1e-4)
    expect_lt(abs(g[length(g)]), abs(g[3]))
  }
})

## ---- AK cases with g_E + g_chi != 0 (corrections audit of 5 Dec 2026, C-04) -------------------------

test_that("AK cases: the hours branch has its kink at g_H - g_E - g_chi", {
  # A_K constant needs g_Z = -(1 - alpha_K)(g_E + g_chi); the long-run rate is max(g_AK, g_hours)
  # (sigma > 1) or min(g_AK, g_hours) (sigma < 1), g_hours = g_H - g_E - g_chi. Parameters of the
  # Paper 4 calibration with s_Z = 0, no ideas; reference values from the corrected rule.
  P <- list(alpha_K = 0.30, a = 0.20, s_K = 0.22, delta_K = 0.06, g_H = 0.01, s_c = 0.10, s_Z = 0,
            chi_u = 1, sigma_HT = 2, g_E = 0.02, g_chi = 0, g_Z = -0.7 * 0.02)
  ini <- function(z) list(K = 1, Z = z, H = 1, E = 1)
  b <- gro_bgp(P, "capital", ideas = FALSE, init = ini(10))
  expect_identical(b$status, "level_dependent")
  expect_identical(b$ld_limit, "hours")
  tp_near(c(b$g_AK, b$g_hours, b$g_Y), c(-0.0153175038, -0.01, -0.01), 1e-9)
  b <- gro_bgp(P, "capital", ideas = FALSE, init = ini(12.2))
  expect_identical(b$ld_limit, "AK")   # g_AK < g_H, but above g_H - g_E - g_chi
  tp_near(c(b$g_AK, b$g_Y), c(-0.0054873546, -0.0054873546), 1e-9)
  P5 <- mod(P, sigma_HT = 0.5)
  b <- gro_bgp(P5, "capital", ideas = FALSE, init = ini(0.5))
  expect_identical(b$ld_limit, "hours")   # g_AK < g_H, but above g_H - g_E - g_chi
  tp_near(c(b$g_AK, b$g_Y), c(0.0056061331, -0.01), 1e-9)
  b <- gro_bgp(P5, "capital", ideas = FALSE, init = ini(0.2))
  expect_identical(b$ld_limit, "AK_tokens_scarce")
  tp_near(b$g_Y, b$g_AK, 1e-15)
  expect_lt(b$g_Y, -0.01)
  # g_chi enters like g_E
  b <- gro_bgp(mod(P, g_E = 0, g_chi = 0.02), "capital", ideas = FALSE, init = ini(10))
  tp_near(c(b$g_hours, b$g_Y), c(-0.01, -0.01), 1e-12)
  # with g_E + g_chi = 0 the rule is the earlier max/min(g_AK, g_H)
  b <- gro_bgp(mod(P, g_E = 0, g_Z = 0), "capital", ideas = FALSE, init = ini(10))
  tp_near(c(b$g_hours, b$g_Y), c(0.01, 0.01), 1e-12)
})

test_that("AK cases with g_E + g_chi != 0: gro_bgp agrees with the simulated transition", {
  skip_on_cran()
  P <- list(alpha_K = 0.30, a = 0.20, s_K = 0.22, delta_K = 0.06, g_H = 0.01, s_c = 0.10, s_Z = 0,
            chi_u = 1, sigma_HT = 2, g_E = 0.02, g_chi = 0, g_Z = -0.7 * 0.02)
  for (cs in list(list(P, 10), list(P, 12.2), list(mod(P, sigma_HT = 0.5), 0.5),
                  list(mod(P, sigma_HT = 0.5), 0.2), list(mod(P, g_E = 0.01, g_chi = 0.02,
                                                              g_Z = -0.7 * 0.03), 11))) {
    ini <- list(K = 1, Z = cs[[2]], H = 1, E = 1)
    b <- gro_bgp(cs[[1]], "capital", ideas = FALSE, init = ini)
    tr <- gro_transition(cs[[1]], init = ini, tokens = "capital", ideas = FALSE, horizon = 4000,
                         step = 0.1, out_step = 1000)
    expect_identical(tr$status, "ok")
    expect_lt(abs(tail(tr$path$g_Y, 1) - b$g_Y), 2e-6)
  }
})

test_that("AK cases, sigma < 1, hours limit with delta_K + g_hours < 0: K/Y rises without bound", {
  # Help-page rates (B with g_H 0.01, g_E 0.02, g_chi 0.05; delta_K 0.05) and A_K constant.
  P <- mod(B, s_c = 0.10, s_Z = 0, chi_u = 1, sigma_HT = 0.5, g_H = 0.01, g_E = 0.02, g_chi = 0.05,
           g_Z = -(1 - B$alpha_K) * 0.07)
  b <- gro_bgp(P, "capital", ideas = FALSE, init = list(K = 1, Z = 1, H = 1, E = 1))
  expect_identical(b$status, "level_dependent")
  expect_identical(b$ld_limit, "hours")
  tp_near(b$g_hours, -0.06, 1e-12)
  tp_near(c(b$g_K, b$g_Y), c(-0.05, (1 - 0.33) * -0.06 - 0.33 * 0.05), 1e-12)
  expect_identical(b$KY, Inf)
  expect_match(b$message, "delta_K + g_hours < 0", fixed = TRUE)
  # at delta_K + g_hours >= 0 the hours rate g_hours applies (the two formulas meet at equality)
  b2 <- gro_bgp(mod(P, g_chi = 0.02, g_Z = -(1 - B$alpha_K) * 0.04), "capital", ideas = FALSE,
                init = list(K = 1, Z = 1, H = 1, E = 1))
  tp_near(c(b2$g_hours, b2$g_Y), c(-0.03, -0.03), 1e-12)
  # the pre-existing case g_H < -delta_K with g_E + g_chi = 0
  b3 <- gro_bgp(mod(P, g_H = -0.08, g_E = 0, g_chi = 0, g_Z = 0), "capital", ideas = FALSE,
                init = list(K = 1, Z = 1, H = 1, E = 1))
  expect_identical(b3$ld_limit, "hours")
  tp_near(b3$g_Y, (1 - 0.33) * -0.08 - 0.33 * 0.05, 1e-12)
  skip_on_cran()
  tr <- gro_transition(P, init = list(K = 1, Z = 1, H = 1, E = 1), tokens = "capital", ideas = FALSE,
                       horizon = 6000, step = 0.1, out_step = 2000)
  expect_identical(tr$status, "ok")
  expect_lt(abs(tail(tr$path$g_Y, 1) - b$g_Y), 1e-6)
  expect_lt(abs(tail(tr$path$g_K, 1) + 0.05), 1e-6)
})

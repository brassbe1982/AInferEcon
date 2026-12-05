# Tests of the tpf_ layer against the frozen specification TPF v1.0
# (02_Monograph/specs/TPF_v1.0.md). One test_that() per test point TP-P01..TP-P17, then the
# directly checkable propositions. Expected values are those of Appendix A.2 (TPF_ref.R) and
# A.5 (TPF_v02_testpoints.R); where both exist, A.5 governs. Every number is a calibration
# value, a list price (grade P) or simulation output; none is an estimate from data
# ("sigma_HT has no estimate"). Monte Carlo replications and very large samples run only off
# CRAN (skip_on_cran()).

## ---- reference code (base R, from TPF_ref.R / TPF_v02_testpoints.R) ------------------------
tL <- function(d, a, r) AInferEcon:::.tpf_L(d, a, r)
naive_ces <- function(H, TS, a, r, A = 1) A * ((1 - a) * H^r + a * TS^r)^(1 / r)

## Hours fixed (H = 1), product demand Y = B_Y P_Y^-eta: T_S solving the token FOC.
foc_sr <- function(P, H, a, r, eta, BY = 1) {
  f <- function(lt) {
    lnY <- log(H) + tL(lt - log(H), a, r)
    aT <- plogis(qlogis(a) + r * (lt - log(H)))
    lnp <- if (is.finite(eta)) (log(BY) - lnY) / eta else 0
    lnp + log(aT) + lnY - lt - log(P)
  }
  exp(uniroot(f, c(-40, 40), tol = 1e-14)$root)
}
el_num <- function(fun, P, ...) {
  d <- 1e-5
  -(log(fun(P * exp(d), ...)) - log(fun(P * exp(-d), ...))) / (2 * d)
}
## Solved industry model: hours supply H = w^eps_H, demand Y = B_Y P_Y^-eta, price = unit cost.
ucost <- function(w, PS, a, s, A = 1) (1 / A) * ((1 - a)^s * w^(1 - s) + a^s * PS^(1 - s))^(1 / (1 - s))
solve_eq <- function(PS, a, s, eta, eH, BY = 2, A = 1, wfix = NA) {
  share_T <- function(w) {
    Phi <- (1 - a)^s * w^(1 - s) + a^s * PS^(1 - s)
    a^s * PS^(1 - s) / Phi
  }
  dem <- function(w) {
    c0 <- ucost(w, PS, a, s, A)
    Y <- if (is.finite(eta)) BY * c0^(-eta) else NA
    aT <- share_T(w)
    list(Y = Y, H = Y * c0 * (1 - aT) / w, TS = Y * c0 * aT / PS, c0 = c0)
  }
  if (!is.na(wfix)) {
    z <- dem(wfix)
    return(c(w = wfix, H = z$H, TS = z$TS))
  }
  if (is.infinite(eta)) {
    w <- exp(uniroot(function(lw) log(ucost(exp(lw), PS, a, s, A)), c(-30, 30), tol = 1e-14)$root)
    H <- w^eH
    aT <- share_T(w)
    TS <- H * (aT / (1 - aT)) * w / PS
    return(c(w = w, H = H, TS = TS))
  }
  lw <- uniroot(function(lw) log(dem(exp(lw))$H) - eH * lw, c(-30, 30), tol = 1e-14)$root
  w <- exp(lw)
  z <- dem(w)
  c(w = w, H = z$H, TS = z$TS)
}
numel <- function(PS, ...) {
  d <- 1e-5
  up <- solve_eq(PS * exp(d), ...)
  dn <- solve_eq(PS * exp(-d), ...)
  c(eps = -(log(up[["TS"]]) - log(dn[["TS"]])) / (2 * d),
    el_H = (log(up[["H"]]) - log(dn[["H"]])) / (2 * d),
    el_w = (log(up[["w"]]) - log(dn[["w"]])) / (2 * d))
}
aT_eq <- function(PS, a, s, w) a^s * PS^(1 - s) / ((1 - a)^s * w^(1 - s) + a^s * PS^(1 - s))
hicks <- function(k, s, eta, e) (s * (eta + e) + k * e * (eta - s)) / (eta + e - k * (eta - s))

## Collect all warnings of an expression (testthat 3e lets extra warnings bubble up).
tpf_collect <- function(expr) {
  w <- character()
  v <- withCallingHandlers(expr, warning = function(cnd) {
    w <<- c(w, conditionMessage(cnd))
    invokeRestart("muffleWarning")
  })
  list(value = v, warnings = w)
}
## Maximum absolute difference check (the specification's tolerances are absolute).
near <- function(object, expected, tol) {
  a <- unname(as.numeric(object))
  e <- unname(as.numeric(expected))
  d <- if (length(a) == length(e)) max(abs(a - e)) else NA_real_
  expect(isTRUE(d <= tol), sprintf("max |difference| %s > %g.\n  actual:   %s\n  expected: %s",
                                   format(d), tol, paste(format(a, digits = 15), collapse = ", "),
                                   paste(format(e, digits = 15), collapse = ", ")))
  invisible(object)
}

## ---- TP-P01 --------------------------------------------------------------------------------
test_that("TP-P01: CES values, stability, invariance and the TaT wage point (calibration)", {
  exp_vals <- list(
    `0.5` = c(84.2105263158, 0.6315789474, 0.1939058172, 1.3296398892, 2.6592797784, 0.1458333333),
    `1` = c(105.5606328618, 0.3, 0.4618277688, 0.7917047465, 1.5834094929, 0.5833333333),
    `2` = c(115.6, 0.1764705882, 0.595, 0.51, 1.02, 1.1666666667))
  for (s in c(0.5, 1, 2)) {
    x <- tpf_ces(H = 160, T = 2e7, E = 2, A = 1, a = 0.3, sigma_HT = s)
    expect_s3_class(x, "tpf_ces")
    near(x$T_S, 40, 1e-10)
    near(c(x$Y, x$alpha_T, x$Y_H, x$Y_TS, x$Y_T_per_M, x$MRTS), exp_vals[[as.character(s)]], 1e-10)
    near(x$Y_H * 160 + x$Y_TS * x$T_S - x$Y, 0, 1e-10)                      # Euler (P-P1 a)
    near(x$MRTS, (0.7 / 0.3) * (40 / 160)^(1 / s), 1e-10)                  # P-P1 (d)
  }
  near(tpf_ces(160, 2e7, 2, 1, 0.3, 1 + 1e-12)$Y, 105.5606328619, 1e-10)
  near(naive_ces(160, 40, 0.3, 1e-12), 105.5710292845, 1e-8)               # naive: off by 1e-2
  near(naive_ces(160, 40, 0.3, 1e-8), 105.5606337638, 1e-8)
  near(naive_ces(160, 40, 0.3, -1), 84.2105263158, 1e-10)                  # P-P1 (e)
  x1 <- tpf_ces(160, 2e7, 2, 1.7, 0.3, 0.5)
  x3 <- tpf_ces(3 * 160, 3 * 2e7, 2, 1.7, 0.3, 0.5)
  near(x3$Y / x1$Y, 3, 1e-12)
  expect_equal(tpf_ces(160, 1e7, 4, 1, 0.3, 0.5)$Y, tpf_ces(160, 2e7, 2, 1, 0.3, 0.5)$Y)  # P-P1 (b)
  expect_true(is.finite(log(tpf_ces(1, 1e306, 1, 1, 0.3, 3)$X)))
  expect_true(is.finite(log(tpf_ces(1, 1e-294, 1, 1, 0.3, 0.2)$X)))
  xx <- tpf_ces(160, 2e7, 2, 1, 0.3, 0.5)
  rel <- xx$Y_TS / xx$Y_H
  near(xx$alpha_T / xx$alpha_H, 1.7142857143, 1e-10)
  near((0.3 / 0.7)^0.5 * rel^(1 - 0.5), 1.7142857143, 1e-10)
  near(1 * 0.7 * (xx$X / 160)^(1 / 0.5), xx$Y_H, 1e-12)                    # C3 wage = Y_H
  ## TaT wage point (C9 check point; check inputs, calibration)
  aK <- 0.33; Z <- 1.7; K <- 3; sg <- 1 / 1.5
  Xf <- function(H) tpf_ces(H, 5e6, 1.2, 1, 0.3, sg)$X                      # T_S = 1.2 * 5 = 6
  Yf <- function(H) Z * K^aK * Xf(H)^(1 - aK)
  wn <- (Yf(2 + 1e-6) - Yf(2 - 1e-6)) / 2e-6
  wc <- (1 - aK) * (1 - 0.3) * Z * K^aK * Xf(2)^(1 / sg - aK) * 2^(-1 / sg)
  wd <- (1 - aK) * (1 - 0.3) * Z * K^aK * Xf(2)^(1 - aK - 1 / sg) * 2^(1 / sg - 1)
  near(c(wn, wc, wd), c(1.251756, 1.251756, 0.727754), 1e-6)
})

## ---- TP-P02 --------------------------------------------------------------------------------
test_that("TP-P02: Prop. C3(i), hours fixed, check rows (B_Y = 1) (calibration)", {
  rows <- list(c(.4, .5, Inf), c(.4, -1, Inf), c(.3, .5, 2), c(.6, -2, .8), c(.42, 0, Inf))
  eaT <- c(0.2285714286, 0.5291502622, 0.1551724138, 0.6379141715, 0.42)
  eeps <- c(2.592593, 1.061910, 2.000000, 0.530884, 1.724138)
  for (i in seq_along(rows)) {
    a <- rows[[i]][1]; r <- rows[[i]][2]; eta <- rows[[i]][3]; sg <- 1 / (1 - r)
    TS <- foc_sr(0.7, 1, a, r, eta)
    aT <- tpf_ces(1, TS * 1e6, 1, 1, a, sg)$alpha_T
    near(aT, eaT[i], 1e-6)
    ef <- tpf_elasticity(sg, eta, 0, alpha_T = aT)$epsilon
    near(ef, eeps[i], 1e-6)
    near(el_num(foc_sr, 0.7, H = 1, a = a, r = r, eta = eta), ef, 1e-6)
  }
  near(plogis(qlogis(0.3) + 0.5 * log(foc_sr(0.7, 1, 0.3, 0.5, 2, BY = 2))), 0.2061939174, 1e-6)
})

## ---- TP-P03 --------------------------------------------------------------------------------
test_that("TP-P03: tpf_elasticity against a solved industry model (calibration)", {
  rows <- list(c(.4, 2, .8, .5), c(.3, .5, 2, 1.5), c(.6, 1.25, 3, .2), c(.4, 2, Inf, .5))
  ew <- c(1.18737911, 0.91578826, 0.55812996, 0.46666667)
  eaT <- c(0.4298393034, 0.3640100344, 0.6106889868, 0.2285714286)
  eeps <- c(1.28983763, 0.86968032, 1.97708087, 2.74074074)
  eh <- c(0.14203247, -0.27726024, -0.10028702, -0.14814815)
  ewg <- c(0.28406495, -0.18484016, -0.50143509, -0.29629630)
  for (i in seq_along(rows)) {
    a <- rows[[i]][1]; s <- rows[[i]][2]; eta <- rows[[i]][3]; eH <- rows[[i]][4]
    eq <- solve_eq(0.7, a, s, eta, eH)
    aT <- aT_eq(0.7, a, s, eq[["w"]])
    near(eq[["w"]], ew[i], 1e-8)
    near(aT, eaT[i], 1e-8)
    el <- tpf_elasticity(s, eta, eH, alpha_T = aT)
    ne <- numel(0.7, a, s, eta, eH)
    near(el$epsilon, eeps[i], 1e-8)
    near(ne[["eps"]], el$epsilon, 1e-8)
    near(if (is.finite(eta)) hicks(aT, s, eta, eH) else (s + aT * eH) / (1 - aT), el$epsilon, 1e-12)
    near(el$el_hours, eh[i], 1e-8)
    near(ne[["el_H"]], el$el_hours, 1e-8)
    near(el$el_wage, ewg[i], 1e-8)
    near(ne[["el_w"]], el$el_wage, 1e-8)
  }
  near(tpf_elasticity(2, 0.8, c(0, 0.5, 2, 10, Inf), alpha_T = 0.4)$epsilon,
       c(1.25, 1.3258426966, 1.4146341463, 1.4893617021, 1.52), 1e-8)
  lim <- tpf_elasticity(2, 0.8, 1, alpha_T = 0.4)$limits
  near(c(lim$hours_fixed, lim$hours_elastic), c(1.25, 1.52), 1e-12)
  near(tpf_elasticity(1.3, 1.3, c(0, Inf), alpha_T = 0.4)$epsilon, c(1.3, 1.3), 1e-8)
  near(tpf_elasticity(2, Inf, 0, alpha_T = 0.4)$epsilon, 3.3333333333, 1e-8)
  near(tpf_elasticity(2, 0, Inf, alpha_T = 0.4)$epsilon, 1.2, 1e-8)
  ## el_eff = epsilon - 1 (P-P6): at epsilon = 0.8 it is -0.2
  e08 <- tpf_elasticity(0.8, 0.8, 0, alpha_T = 0.4)
  near(e08$epsilon, 0.8, 1e-12)
  near(e08$el_eff, -0.2, 1e-8)
})

## ---- TP-P04 --------------------------------------------------------------------------------
test_that("TP-P04: the drafts' (alpha_T, epsilon) pairs (simulation inputs of the drafts)", {
  pairs <- list(c(0.42, 1 / (1 - 0.42)), c(0.60, 0.85), c(0.30, 0.5))
  near(vapply(pairs, function(p) p[2] * (1 - p[1]), 0), c(1, 0.34, 0.35), 1e-6)
  ## implied sigma reproduces epsilon under the price-taker hours-fixed formula
  for (p in pairs) {
    near(tpf_elasticity(p[2] * (1 - p[1]), Inf, 0, alpha_T = p[1])$epsilon, p[2], 1e-12)
  }
  near(tpf_elasticity(1, Inf, 0, alpha_T = c(0.42, 0.6, 0.3))$epsilon,
       c(1.724138, 2.5, 1.428571), 1e-6)
  eta_i <- 0.6 / (1 / 0.85 - 0.4)
  near(eta_i, 0.772727, 1e-6)
  near(eta_i, 17 / 22, 1e-12)
  near(tpf_elasticity(1, eta_i, 0, alpha_T = 0.6)$epsilon, 0.85, 1e-12)
  eta_ii <- (0.85 - 0.4) / 0.6
  near(eta_ii, 0.75, 1e-12)
  near(tpf_elasticity(1, eta_ii, Inf, alpha_T = 0.6)$epsilon, 0.85, 1e-12)
  eta_neg <- (0.5 - 0.7) / 0.3
  near(eta_neg, -0.666667, 1e-6)
  expect_error(tpf_elasticity(1, eta_neg, Inf, alpha_T = 0.3), "eta")
  ## Demirer et al. epsilon just above 1 (data, grade A): sigma = eta = 1 gives 1 at any share
  near(tpf_elasticity(1, 1, c(0, Inf), alpha_T = 0.37)$epsilon, c(1, 1), 1e-12)
})

## ---- TP-P05 --------------------------------------------------------------------------------
test_that("TP-P05: TaT Proposition 3 counterexamples, hours elastic (calibration)", {
  rows <- list(c(1.5, 3), c(0.5, 0.2))
  eaT <- c(0.4258806747, 0.3746657156)
  eel <- c(-0.63882101, 0.11239971)
  epc <- c(7.0715, -1.1581)
  for (i in 1:2) {
    s <- rows[[i]][1]; eta <- rows[[i]][2]; w0 <- 1.3; PS <- 0.7; a <- 0.4
    f <- function(P) solve_eq(P, a, s, eta, Inf, wfix = w0)
    aT <- aT_eq(PS, a, s, w0)
    near(aT, eaT[i], 1e-8)
    d <- 1e-5
    num <- (log(f(PS * exp(d))[["H"]]) - log(f(PS * exp(-d))[["H"]])) / (2 * d)
    el <- tpf_elasticity(s, eta, Inf, alpha_T = aT)$el_hours
    near(el, eel[i], 1e-8)
    near(num, el, 1e-8)
    near(100 * (f(PS * 0.9)[["H"]] / f(PS)[["H"]] - 1), epc[i], 1e-4)
  }
})

## ---- TP-P06 --------------------------------------------------------------------------------
test_that("TP-P06: thinking budget, checks (calibration)", {
  rows <- list(c(-2, 1.5, 0, 1e6), c(-1, 0.6, 3, 1e6), c(-3, 2.5, 1, 2e5))
  eT <- c(2.3898610184, 1.9100015987, 5.6182269891)
  esh <- c(1, 0.38900, 0.52911)
  eS <- c(0.33333, 0.35166, 0.78836)
  for (i in 1:3) {
    o <- tpf_ttc_optimum(c0 = rows[[i]][3], p_out = rows[[i]][4], psi0 = rows[[i]][1],
                         psi = rows[[i]][2])
    expect_identical(o$case, "interior")
    near(o$T_star, eT[i], 1e-8)
    near(o$share, esh[i], 1e-5)
    near(rows[[i]][2] * (1 - o$S_star), esh[i], 1e-5)
    near(o$S_star, eS[i], 1e-5)
  }
  o1 <- tpf_ttc_optimum(c0 = 0, p_out = 1e6, psi0 = -2, psi = 0.9)
  expect_identical(o1$case, "corner")
  expect_identical(o1$T_star, 0)
  o2 <- tpf_ttc_optimum(c0 = 0.05, p_out = 20, psi0 = -2, psi = -0.1)
  expect_identical(o2$case, "corner")
  expect_identical(o2$T_star, 0)
})

## ---- TP-P07 --------------------------------------------------------------------------------
test_that("TP-P07: thinking budget in package units (calibration; p_out grade P)", {
  o20 <- tpf_ttc_optimum(c0 = 0.05, p_out = 20, psi0 = -6, psi = 0.8)
  o40 <- tpf_ttc_optimum(c0 = 0.05, p_out = 40, psi0 = -6, psi = 0.8)
  expect_lt(abs(o20$T_star / 1721.7287953207 - 1), 1e-8)
  expect_lt(abs(o40$T_star / 1128.715370 - 1), 1e-8)
  near(c(o20$S_star, o20$share, o20$spend, o20$cost_per_success, o20$dlnT_dlnp, o20$dlnT_dlnc0,
         o20$dlnT_dpsi0),
       c(0.4902180840, 0.4078255328, 0.0344345759, 0.1722388028, -0.6015899916, 0.6015899916,
         -0.4980125105), 1e-8)
  near(c(o40$S_star, o40$share, o40$spend, o40$cost_per_success, o40$dlnT_dlnp, o40$dlnT_dlnc0,
         o40$dlnT_dpsi0),
       c(0.4068671559, 0.4745062753, 0.0451486148, 0.2338567108, -0.6175105462, 0.6175105462,
         -0.4781118172), 1e-8)
  near(o40$T_star / o20$T_star, 0.6555709432, 1e-8)
  near(o40$spend / o20$spend, 1.3111418864, 1e-8)
  ## central differences equal the closed forms (P-P9)
  lT <- function(c0 = 0.05, p = 20, p0 = -6) log(tpf_ttc_optimum(c0, p, p0, 0.8)$T_star)
  h <- 1e-5
  near((lT(p = 20 * exp(h)) - lT(p = 20 * exp(-h))) / (2 * h), o20$dlnT_dlnp, 1e-9)
  near((lT(c0 = 0.05 * exp(h)) - lT(c0 = 0.05 * exp(-h))) / (2 * h), o20$dlnT_dlnc0, 1e-9)
  near((lT(p0 = -6 + h) - lT(p0 = -6 - h)) / (2 * h), o20$dlnT_dpsi0, 1e-9)
  cps <- function(Tt) tpf_ttc(Tt, -6, 0.8, c0 = 0.05, p_out = 20)$cost_per_success
  near(c(cps(o20$T_star * 1.1), cps(o20$T_star / 1.1)), c(0.1725542177, 0.1725518779), 1e-8)
  expect_gt(cps(o20$T_star * 1.1), o20$cost_per_success)
  expect_gt(cps(o20$T_star / 1.1), o20$cost_per_success)
  tt <- tpf_ttc(1e4, -6, 0.8)
  near(c(tt$S, tt$elasticity), c(0.7971008738, 0.1623193009), 1e-8)
  num <- (log(tpf_ttc(1e4 * exp(1e-6), -6, 0.8)$S) - log(tpf_ttc(1e4 * exp(-1e-6), -6, 0.8)$S)) / 2e-6
  near(num, tt$elasticity, 1e-8)
  ## efficiency link (P-P10): 20,000 other tokens per attempt (calibration)
  near(1e6 * o20$S_star / (2e4 + o20$T_star), 22.5680970704, 1e-8)
})

## ---- TP-P08 --------------------------------------------------------------------------------
test_that("TP-P08: NLS recovery on cost_min, Jacobian and invariances (simulation)", {
  d <- tpf_sim(500, "cost_min", seed = 20261210)$data
  f <- tpf_fit(d, "nls")
  expect_s3_class(f, "tpf_fit")
  near(f$sigma_HT, 0.59041586, 1e-6)
  near(sqrt(f$vcov[3, 3]), 0.15868832, 1e-6)
  near(f$coef["sigma_HT", c("lower", "upper")], c(0.432267, 0.806424), 1e-6)
  near(f$a, 0.30093040, 1e-6)
  near(f$coef["a", "se"], 0.03536255, 1e-6)
  near(f$alpha0, 0.37702947, 1e-6)
  near(f$coef["alpha0", "se"], 0.02053444, 1e-6)
  near(f$lnA, 0.00720333, 1e-6)
  near(f$normalisation$k0, -0.49111271, 1e-6)
  near(f$sd_dr, 0.491341, 1e-6)
  near(f$ssr, 21.2265343782, 1e-6)
  ## 3 iterations on the reference platform (complete suite); 2 on macOS with R 4.5.3 (GitHub Actions,
  ## 5 Dec 2026), with the same estimates to 1e-6
  if (identical(Sys.getenv("NOT_CRAN"), "true")) expect_identical(as.integer(f$iterations), 3L) else
    expect_true(as.integer(f$iterations) %in% 1:6)
  expect_false(f$weak)
  expect_false(f$at_bound)
  near(f$coef["sigma_HT", "se"], f$sigma_HT * sqrt(f$vcov[3, 3]), 1e-12)
  near(log(f$normalisation$T_S0 / f$normalisation$H0), f$normalisation$k0, 1e-12)
  expect_equal(f$r, 1 - 1 / f$sigma_HT)
  ## analytic Jacobian against numDeriv at the estimate
  th <- f$theta
  dr <- log(d$E * d$T / 1e6 / d$H) - f$normalisation$k0
  Ja <- AInferEcon:::.tpf_nls_fJ(th, dr)$J
  Jn <- numDeriv::jacobian(function(t) t[1] + tL(dr, plogis(t[2]), 1 - exp(-t[3])), th)
  expect_lt(max(abs(Ja - Jn)), 1e-9)
  ## series region and near it
  dd <- c(-1.2, 0.8, 2.5)
  for (rr in c(1e-7, 2e-6, -3e-6)) {
    zz <- AInferEcon:::.tpf_dL(dd, 0.3, rr)
    near(zz$L, tL(dd, 0.3, rr), 1e-15)
    near(sum(zz$dr), numDeriv::grad(function(x) sum(tL(dd, 0.3, x)), rr), 1e-9)
    near(sum(zz$da), numDeriv::grad(function(x) sum(tL(dd, x, rr)), 0.3), 1e-9)
  }
  near(tL(0.8, 0.3, 1e-7), 0.3 * 0.8 + 1e-7 / 2 * 0.3 * 0.7 * 0.64, 1e-15)
  ## invariance: Y x 7, H and T x 3; T_S x 5 (through E)
  d2 <- d; d2$Y <- d$Y * 7; d2$H <- d$H * 3; d2$T <- d$T * 3
  f2 <- tpf_fit(d2, "nls")
  near(f2$sigma_HT, 0.5904158552, 1e-9)
  near(f2$a, 0.3009304011, 1e-9)
  near(f2$lnA - f$lnA, log(7 / 3), 1e-9)
  d3 <- d; d3$E <- d$E * 5
  f3 <- tpf_fit(d3, "nls")
  near(c(f3$sigma_HT, f3$alpha0, f3$a), c(0.5904158552, 0.3770294675, 0.5679839234), 1e-9)
  expect_named(coef(f), c("sigma_HT", "alpha0", "a", "lnA"))
  expect_identical(dim(vcov(f)), c(3L, 3L))
  expect_output(print(f), "share")
  expect_output(print(summary(f)), "sigma_HT")
})

## ---- TP-P09 --------------------------------------------------------------------------------
test_that("TP-P09: NLS with hours fixed, reference run (simulation)", {
  xh <- tpf_sim(500, "hours_fixed", seed = 20261211)$data
  g <- suppressWarnings(tpf_fit(xh, "nls"))
  near(c(g$sigma_HT, g$a), c(0.98576841, 0.71979683), 1e-6)
  ## interior bound a^(1/r) of the hours_fixed design
  near(0.3^(1 / (1 - 1 / 0.6)), 6.085806, 1e-6)
})

test_that("TP-P09: NLS Monte Carlo and large samples (simulation; off CRAN)", {
  skip_on_cran()
  set.seed(31)
  mc <- t(replicate(200, {
    g <- suppressWarnings(tpf_fit(tpf_sim(500, "cost_min")$data, "nls"))
    c(ls = log(g$sigma_HT), se = sqrt(g$vcov[3, 3]),
      cov = g$coef["sigma_HT", "lower"] < 0.6 & 0.6 < g$coef["sigma_HT", "upper"], a = g$a)
  }))
  near(c(mean(mc[, "ls"]), sd(mc[, "ls"]), mean(mc[, "se"]), mean(mc[, "cov"]), mean(mc[, "a"])),
       c(-0.498161, 0.159694, 0.152060, 0.960, 0.299133), 1e-6)
  expect_gte(mean(mc[, "cov"]), 0.92)
  expect_lte(mean(mc[, "cov"]), 0.98)
  set.seed(32)
  mh <- t(replicate(100, {
    g <- suppressWarnings(tpf_fit(tpf_sim(500, "hours_fixed")$data, "nls"))
    c(s = g$sigma_HT, a = g$a)
  }))
  qs <- unname(quantile(mh[, "s"], c(0.25, 0.5, 0.75)))
  near(c(mean(mh[, "s"]), sd(mh[, "s"]), qs[2], qs[1], qs[3], mean(mh[, "s"] > 0.7),
         mean(mh[, "a"]), median(mh[, "a"])),
       c(0.925680, 0.378022, 0.837227, 0.691125, 1.016416, 0.74, 0.759120, 0.759000), 1e-6)
  expect_gt(qs[2], 0.7)                                       # acceptance: median above 0.7
  big <- vapply(c(5e4, 4e5), function(nn) {
    g <- suppressWarnings(tpf_fit(tpf_sim(nn, "hours_fixed", seed = 20261216)$data, "nls"))
    c(g$sigma_HT, g$a)
  }, numeric(2))
  near(big, c(0.777116, 0.761653, 0.793221, 0.757939), 1e-6)
  expect_gt(big[1, 2], 0.7)
  g0 <- suppressWarnings(tpf_fit(tpf_sim(5e4, "hours_fixed", par = list(sd_A = 0),
                                         seed = 20261216)$data, "nls"))
  near(c(g0$sigma_HT, g0$a), c(0.599928, 0.300994), 1e-6)
  expect_lt(abs(g0$sigma_HT - 0.6), 0.01)
})

## ---- TP-P10 --------------------------------------------------------------------------------
test_that("TP-P10: weak identification and failure (simulation; threshold 0.25 calibration)", {
  x1 <- tpf_sim(500, "cost_min", par = list(sd_rel = 0.05, sd_u = 0.01), seed = 20261212)$data
  r1 <- tpf_collect(tpf_fit(x1, "nls"))
  g1 <- r1$value
  expect_true(any(grepl("weakly identified", r1$warnings)))
  expect_true(any(grepl("standard errors are NA", r1$warnings)))
  near(g1$sd_dr, 0.031430, 1e-6)
  near(g1$sigma_HT, 100, 1e-6)
  expect_true(g1$at_bound)
  expect_true(g1$weak)
  expect_lt(abs(log10(g1$rcond) - log10(1.68e-12)), 0.05)
  expect_true(all(is.na(g1$coef[, "se"])))
  x2 <- tpf_sim(500, "cost_min", par = list(sd_rel = 0.15, sd_u = 0.02), seed = 20261212)$data
  r2 <- tpf_collect(tpf_fit(x2, "nls"))
  g2 <- r2$value
  near(g2$sd_dr, 0.091336, 1e-6)
  near(g2$sigma_HT, 100, 1e-6)
  expect_true(g2$at_bound)
  expect_true(g2$weak)
  expect_true(all(is.na(g2$coef[, "se"])))
  expect_true(any(grepl("weakly identified", r2$warnings)))
  two <- data.frame(Y = c(1, 2, 3, 4), H = 1, T = c(2, 2, 4, 4) * 1e6, E = 1)
  expect_error(tpf_fit(two, "nls"), "sigma_HT not identified")
  d8 <- tpf_sim(500, "cost_min", seed = 20261210)$data
  r8 <- tpf_collect(tpf_fit(d8, "nls"))
  expect_false(r8$value$weak)
  expect_length(r8$warnings, 0)
  near(r8$value$sd_dr, 0.491341, 1e-6)
})

test_that("TP-P10: weak-identification Monte Carlo (simulation; off CRAN)", {
  skip_on_cran()
  set.seed(35)
  mw <- t(replicate(200, {
    g <- suppressWarnings(tpf_fit(tpf_sim(500, "cost_min", par = list(sd_rel = 0.2, sd_u = 0.03))$data,
                                  "nls"))
    c(sd = g$sd_dr, bound = g$at_bound, s = g$sigma_HT, w01 = g$sd_dr < 0.1, w25 = g$weak)
  }))
  near(c(mean(mw[, "sd"]), mean(mw[, "bound"]), median(mw[, "s"]), mean(mw[, "w01"]),
         mean(mw[, "w25"])), c(0.123888, 0.2950, 0.524035, 0, 1), 1e-6)
})

## ---- TP-P11 --------------------------------------------------------------------------------
test_that("TP-P11: relative demand, omitted E and measured E (simulation)", {
  xr <- tpf_sim(20000, "cost_min", seed = 20261213)$data
  rd <- tpf_fit(xr, "relative_demand", P = "P_S", price_index = "task")
  near(rd$sigma_HT, 0.59979189, 1e-6)
  near(rd$coef["sigma_HT", "se"], 0.00088714, 1e-6)
  near(rd$a, 0.29975613, 1e-6)
  near(rd$coef["a", "se"], 0.00035900, 1e-6)
  rm_ <- tpf_fit(xr, "relative_demand", price_index = "matched")
  near(c(rm_$sigma_HT, rm_$a), c(rd$sigma_HT, rd$a), 1e-10)
  ## omitted E: tokens on w/P (KF-P10)
  X <- cbind(1, log(xr$w / xr$P))
  bno <- drop(solve(crossprod(X), crossprod(X, log(xr$T / xr$H))))
  near(bno[2], 0.64773978, 1e-6)
  near(tpf_truth(design = "cost_min")$plim_noE, 0.64931507, 1e-8)
  XL <- cbind(1, log(xr$w / xr$P), log(xr$E))
  bl <- drop(solve(crossprod(XL), crossprod(XL, log(xr$T / xr$H))))
  near(bl[2:3], c(0.59978472, -0.39715468), 1e-6)
  dl <- cov(log(xr$E), log(xr$w / xr$P)) / var(log(xr$w / xr$P))
  near(bno[2], bl[2] + bl[3] * dl, 1e-10)
  near(bno[2], 0.6477397759, 1e-10)
  ## E measured with error (seed 20261219)
  em <- c(0.606297, 0.649238); et <- c(0.601032, 0.603513)
  for (i in 1:2) {
    sm <- c(0.1, 0.3)[i]
    set.seed(20261219)
    m <- rnorm(nrow(xr), 0, sm)
    xo <- xr; xo$E <- xr$E * exp(m)
    fm <- tpf_fit(xo, "relative_demand", price_index = "matched")
    ft <- tpf_fit(xo, "relative_demand", P = "P_S", price_index = "task")
    lim <- (0.6 * 0.64 + sm^2) / (0.64 + sm^2)
    near(fm$sigma_HT, em[i], 1e-6)
    near(ft$sigma_HT, et[i], 1e-6)
    expect_lt(abs(fm$sigma_HT - lim), 0.005)
    expect_lt(abs(ft$sigma_HT - 0.6), 0.005)
  }
})

## ---- TP-P12 --------------------------------------------------------------------------------
test_that("TP-P12: thinking logit recovery and plug-in T* (simulation; p_out grade P)", {
  xt <- tpf_sim(4000, "ttc", seed = 20261214)$data
  gl <- tpf_fit(xt, "ttc")
  expect_identical(gl$vcov_type, "model")
  near(c(gl$psi0, gl$psi), c(-6.06894832, 0.80292516), 1e-6)
  near(gl$coef[, "se"], c(0.29984910, 0.03463001), 1e-6)
  near(gl$coef["psi", "upper"] - gl$psi, qnorm(0.975) * gl$coef["psi", "se"], 1e-12)
  oh <- tpf_ttc_optimum(c0 = 0.05, p_out = 20, fit = gl)
  near(oh$T_star, 1769.131762, 1e-6)
  near(oh$se_ln_T_star, 0.06625467, 1e-6)
  near(oh$grad_ln_T_star, c(-0.4967399989, -2.4362130261), 1e-9)
  gT <- numDeriv::grad(function(b) log(tpf_ttc_optimum(0.05, 20, b[1], b[2])$T_star),
                       c(gl$psi0, gl$psi))
  near(oh$grad_ln_T_star, gT, 1e-9)
  near(oh$ci_T_star, exp(log(oh$T_star) + c(-1, 1) * qnorm(0.975) * oh$se_ln_T_star), 1e-9)
  near(tpf_ttc_optimum(0.05, 20, -6, 0.8)$T_star, 1721.728795, 1e-6)
})

test_that("TP-P12: thinking logit coverage over 400 replications (simulation; off CRAN)", {
  skip_on_cran()
  set.seed(33)
  mt <- t(replicate(400, {
    g <- tpf_fit(tpf_sim(4000, "ttc")$data, "ttc")
    c(psi = g$psi, cov = g$coef["psi", "lower"] < 0.8 & 0.8 < g$coef["psi", "upper"])
  }))
  near(c(mean(mt[, 1]), sd(mt[, 1]), mean(mt[, 2])), c(0.804271, 0.033449, 0.9525), 1e-6)
  expect_gte(mean(mt[, 2]), 0.93)
  expect_lte(mean(mt[, 2]), 0.97)
})

## ---- TP-P13 --------------------------------------------------------------------------------
test_that("TP-P13: simulator conventions (simulation)", {
  set.seed(1)
  s0 <- .Random.seed
  z <- tpf_sim(500, "cost_min", seed = 20261210)
  expect_identical(.Random.seed, s0)
  near(sum(z$data$Y), 70691.306243, 1e-6)
  expect_s3_class(z, "tpf_sim")
  expect_named(z, c("data", "design", "par", "seed"))
  expect_named(tpf_truth(design = "cost_min"), c("design", "a", "sigma", "r", "alpha_T_med", "plim_noE"))
  expect_named(tpf_truth(design = "hours_fixed"), c("design", "a", "sigma", "r"))
  expect_named(tpf_truth(design = "ttc"), c("design", "psi0", "psi"))
  near(tpf_truth(design = "cost_min")$alpha_T_med, 0.3755736691, 1e-10)
  expect_named(tpf_sim(3, "cost_min", seed = 1)$data,
               c("firm", "Y", "H", "T", "E", "T_S", "w", "P", "P_S"))
  expect_named(tpf_sim(3, "hours_fixed", seed = 1)$data,
               c("firm", "Y", "H", "T", "E", "T_S", "P", "P_S"))
  expect_named(tpf_sim(3, "ttc", seed = 1)$data, c("attempt", "T_th", "success"))
  expect_identical(tpf_truth(z), tpf_truth(design = "cost_min"))
  expect_error(tpf_sim(10, "cost_min", par = list(u = 1)), "Unknown")
  expect_output(print(z), "cost_min")
  ## unseeded calls advance the caller's stream
  set.seed(2); a1 <- tpf_sim(5, "ttc")$data; a2 <- tpf_sim(5, "ttc")$data
  expect_false(identical(a1, a2))
})

## ---- TP-P14 --------------------------------------------------------------------------------
test_that("TP-P14: validation and the price-index rule R6", {
  expect_error(tpf_ces(H = 160, T = 2e7, a = 0.3, sigma_HT = 0.5), "'E' is required")
  expect_error(tpf_ces(160, 2e7, 2, a = 1, sigma_HT = 0.5), "'a'")
  expect_error(tpf_ces(160, 2e7, 2, a = 0.3, sigma_HT = 0), "sigma_HT")
  expect_error(tpf_elasticity(1, Inf, Inf, alpha_T = 0.4), "both be infinite")
  ce <- tpf_ces(160, 2e7, 2, a = 0.3, sigma_HT = 0.5)
  expect_error(tpf_elasticity(0.5, 1, 0, alpha_T = 0.4, ces = ce), "not both")
  near(tpf_elasticity(eta = 1, eps_H = 0, ces = ce)$epsilon,
       tpf_elasticity(0.5, 1, 0, alpha_T = ce$alpha_T)$epsilon, 1e-15)
  expect_error(tpf_elasticity(1, eps_H = 0, alpha_T = 0.4), "eta.*has no default")
  expect_error(tpf_elasticity(1, eta = 1, alpha_T = 0.4), "eps_H.*has no default")
  d <- tpf_sim(200, "cost_min", seed = 3)$data
  h <- tpf_sim(200, "hours_fixed", seed = 3)$data
  for (pi_ in c("hedonic", "frontier")) {
    expect_error(tpf_fit(d, "relative_demand", price_index = pi_), "counted twice")
    expect_error(tpf_fit(h, "share", price_index = pi_), "counted twice")
  }
  expect_warning(u1 <- tpf_fit(d, "relative_demand", price_index = "unit_value"), "no estimate")
  expect_true(is.na(u1$sigma_HT))
  expect_warning(u2 <- tpf_fit(h, "share", price_index = "unit_value"), "no estimate")
  expect_true(is.na(u2$sigma_HT))
  expect_error(tpf_fit(d, "relative_demand"), "price_index.*no default")
  expect_error(tpf_fit(h, "share"), "price_index.*no default")
  expect_error(tpf_fit(d, "relative_demand", price_concept = "matched"), "renamed 'price_index'")
  h2 <- h; h2$Y[1] <- h2$P[1] * h2$T[1] / 1e6
  expect_error(tpf_fit(h2, "share", price_index = "matched"), "strictly between 0 and revenue")
  xw <- tpf_sim(500, "cost_min", par = list(sd_rel = 0.15, sd_u = 0.02), seed = 20261212)$data
  expect_warning(tpf_collect(tpf_fit(xw, "nls")), NA)          # collected, then checked:
  expect_true(any(grepl("weakly identified", tpf_collect(tpf_fit(xw, "nls"))$warnings)))
  rr <- tpf_collect(tpf_ttc_optimum(c0 = 0.05, p_out = 20, psi0 = 200, psi = 0.8))
  expect_true(rr$value$below_one_token)
  expect_true(any(grepl("below one token", rr$warnings)))
  g <- tpf_fit(tpf_sim(1000, "ttc", seed = 5)$data, "ttc")
  expect_output(print(g), "randomised thinking budgets")
  expect_identical(g$assumption, "randomised thinking budgets")
  ## further validation
  expect_error(tpf_fit(d, "nls", vcov = "model"), "vcov")
  expect_error(tpf_fit(d, "nls", vcov = "cluster"), "cluster")
  expect_error(tpf_ttc(1e3, -6, 0.8, c0 = 0.05), "both")
  expect_error(tpf_ttc_optimum(c0 = -1, p_out = 20, psi0 = -6, psi = 0.8), "c0")
  expect_error(tpf_ttc_optimum(c0 = 0.05, p_out = 20, psi0 = -6, psi = 0.8, fit = g), "not both")
  dn <- d; dn$Y[1:3] <- NA
  fn <- tpf_fit(dn, "nls")
  expect_identical(fn$n_dropped, 3L)
  expect_identical(fn$n, 197L)
})

## ---- TP-P15 --------------------------------------------------------------------------------
test_that("TP-P15: qualifiers of P-P4 (calibration; random draws simulation)", {
  e1 <- tpf_elasticity(c(0.5, 1, 1.5), eta = 1, eps_H = 1, alpha_T = 0.4)
  near(e1$el_hours, c(-0.1111111111, 0, 0.0909090909), 1e-10)
  near(e1$el_wage, e1$el_hours, 1e-12)
  e0 <- tpf_elasticity(c(0.5, 1, 1.5), eta = 1, eps_H = 0, alpha_T = 0.4)
  near(e0$el_hours, c(0, 0, 0), 1e-12)
  ei <- tpf_elasticity(c(0.5, 1, 1.5), eta = 1, eps_H = Inf, alpha_T = 0.4)
  near(ei$el_wage, c(0, 0, 0), 1e-12)
  near(ei$el_hours, c(-0.2, 0, 0.2), 1e-10)
  eaT <- c(0.3943685089, 0.4, 0.4046285872)
  eel <- c(-0.10937571, 0, 0.09186441)
  for (i in 1:3) {
    s <- c(0.5, 1, 1.5)[i]
    eq <- solve_eq(0.7, 0.4, s, 1, 1)
    aT <- aT_eq(0.7, 0.4, s, eq[["w"]])
    near(aT, eaT[i], 1e-8)
    ne <- numel(0.7, 0.4, s, 1, 1)
    el <- tpf_elasticity(s, 1, 1, alpha_T = aT)$el_hours
    near(el, eel[i], 1e-8)
    near(ne[["el_H"]], el, 1e-8)
  }
  set.seed(41)
  ok <- okw <- okf <- nz <- 0
  for (i in 1:300) {
    a <- runif(1, 0.1, 0.9); s <- exp(runif(1, log(0.2), log(5)))
    eta <- exp(runif(1, log(0.2), log(5))); eH <- exp(runif(1, log(0.05), log(5)))
    ne <- tryCatch(numel(0.7, a, s, eta, eH), error = function(e) NULL)
    if (is.null(ne)) { nz <- nz + 1; next }
    ok <- ok + (sign(-ne[["el_H"]]) == sign(eta - s))
    okw <- okw + (sign(-ne[["el_w"]]) == sign(eta - s))
    eq <- solve_eq(0.7, a, s, eta, eH)
    el <- tpf_elasticity(s, eta, eH, alpha_T = aT_eq(0.7, a, s, eq[["w"]]))
    okf <- okf + (sign(-el$el_hours) == sign(eta - s) && sign(-el$el_wage) == sign(eta - s))
  }
  expect_identical(c(ok, okw, okf, nz), c(300, 300, 300, 0))
  near(numel(0.7, 0.4, 0.5, 1, 0)[["el_H"]], 0, 1e-12)
})

## ---- TP-P16 --------------------------------------------------------------------------------
test_that("TP-P16: extreme logit intercepts (calibration; p_out grade P)", {
  g <- function(psi0, psi) function(u) {
    x <- 20 * exp(u) / 1e6
    x / (0.05 + x) - psi * plogis(-(psi0 + psi * u))
  }
  u0 <- log(1e6 * 0.05 / 20)
  for (cs in list(c(200, 0.8), c(-400, 3))) {
    expect_error(uniroot(g(cs[1], cs[2]), c(u0 - 80, u0 + 80), tol = 1e-14),
                 "not of opposite sign")
  }
  r1 <- tpf_collect(tpf_ttc_optimum(0.05, 20, psi0 = 200, psi = 0.8))
  o1 <- r1$value
  near(log(o1$T_star), -106.888388, 1e-6)
  expect_lt(abs(o1$T_star / 3.79283e-47 - 1), 1e-5)
  near(o1$S_star, 1, 1e-12)
  expect_lt(abs(o1$share - 0.8 * plogis(-(200 + 0.8 * log(o1$T_star)))), 1e-60)
  expect_true(o1$below_one_token)
  expect_true(any(grepl("below one token", r1$warnings)))
  r2 <- tpf_collect(tpf_ttc_optimum(0.05, 20, psi0 = -400, psi = 3))
  o2 <- r2$value
  near(log(o2$T_star), 133.564382, 1e-6)
  expect_lt(abs(o2$T_star / 1.01455e58 - 1), 1e-5)
  near(o2$S_star, 0.6666666667, 1e-10)
  expect_lt(abs(o2$share - 3 * plogis(-(-400 + 3 * log(o2$T_star)))), 1e-12)
  expect_false(o2$below_one_token)
  expect_length(r2$warnings, 0)
  near(tpf_ttc_optimum(0.05, 20, -6, 0.8)$T_star, 1721.7287953207, 1e-8)
})

## ---- TP-P17 --------------------------------------------------------------------------------
test_that("TP-P17: share-equation estimator on hours_fixed (simulation)", {
  xh <- tpf_sim(500, "hours_fixed", seed = 20261211)$data
  g <- tpf_fit(xh, "share", P = "P_S", price_index = "task")
  near(g$r, -0.65956279, 1e-6)
  near(g$coef["r", "se"], 0.00616388, 1e-6)
  near(tpf_truth(design = "hours_fixed")$r, -0.66666667, 1e-8)
  near(g$sigma_HT, 0.60256834, 1e-6)
  near(g$coef["sigma_HT", "se"], 0.00223804, 1e-6)
  near(g$ci_sigma_HT, c(0.598203, 0.606998), 1e-6)
  near(g$alpha0, 0.25603265, 1e-6)
  near(g$coef["alpha0", "se"], 0.00062584, 1e-6)
  near(g$a, 0.29836525, 1e-6)
  near(g$coef["a", "se"], 0.00084371, 1e-6)
  expect_identical(g$df, 498)
  gn <- suppressWarnings(tpf_fit(xh, "nls"))
  near(c(gn$sigma_HT, gn$a), c(0.98576841, 0.71979683), 1e-6)
  expect_lt(max(abs(xh$P_S * xh$T_S / (xh$P * xh$T / 1e6) - 1)), 1e-14)
  gm <- tpf_fit(xh, "share", price_index = "matched")
  near(c(gm$r, gm$sigma_HT, gm$a), c(g$r, g$sigma_HT, g$a), 1e-10)
  ## revenue given as output times a product-price column
  xp <- xh; xp$PY <- 2; xp$Y <- xh$Y / 2
  gp <- tpf_fit(xp, "share", P_Y = "PY", price_index = "matched")
  near(gp$sigma_HT, g$sigma_HT, 1e-10)
  ## no output error: exact recovery
  xe <- tpf_sim(500, "hours_fixed", par = list(sd_v = 0), seed = 20261211)$data
  ge <- tpf_fit(xe, "share", P = "P_S", price_index = "task")
  near(c(ge$r, ge$sigma_HT, ge$a), c(-2 / 3, 0.6, 0.3), 1e-10)
  expect_lt(ge$resid_sd, 1e-13)
  ## n = 200,000
  xb <- tpf_sim(2e5, "hours_fixed", seed = 20261218)$data
  gb <- tpf_fit(xb, "share", P = "P_S", price_index = "task")
  near(c(gb$r, gb$sigma_HT, gb$a), c(-0.667528, 0.599690, 0.300237), 1e-6)
  expect_lt(abs(gb$sigma_HT - 0.6), 0.005)
  expect_lt(abs(gb$a - 0.3), 0.005)
  expect_output(print(g), "token first-order condition")
})

test_that("TP-P17: share-equation Monte Carlo, 400 replications (simulation; off CRAN)", {
  skip_on_cran()
  set.seed(36)
  ms <- t(replicate(400, {
    f <- tpf_fit(tpf_sim(500, "hours_fixed")$data, "share", P = "P_S", price_index = "task")
    c(s = f$sigma_HT, r = f$r, se_r = f$coef["r", "se"],
      cov = f$ci_sigma_HT[1] < 0.6 & 0.6 < f$ci_sigma_HT[2], a = f$a)
  }))
  near(c(mean(ms[, "s"]), median(ms[, "s"]), mean(ms[, "r"]), sd(ms[, "r"]), mean(ms[, "se_r"]),
         mean(ms[, "cov"]), mean(ms[, "a"])),
       c(0.599838, 0.599833, -0.667141, 0.006452, 0.006356, 0.9375, 0.300192), 1e-6)
  expect_gte(mean(ms[, "cov"]), 0.92)
  expect_lte(mean(ms[, "cov"]), 0.98)
})

## ---- propositions -------------------------------------------------------------------------
test_that("P-P1 (c), P-P5: the token share rises with T_S/H iff sigma_HT > 1 (calibration)", {
  for (s in c(0.5, 1, 2)) {
    x <- tpf_ces(160, c(1e7, 2e7, 4e7), 2, a = 0.3, sigma_HT = s)
    near(x$alpha_T, plogis(qlogis(0.3) + (1 - 1 / s) * log(x$T_S / 160)), 1e-14)
    dA <- diff(x$alpha_T)
    if (s > 1) expect_true(all(dA > 0)) else if (s < 1) expect_true(all(dA < 0)) else
      near(dA, c(0, 0), 1e-15)
  }
})

test_that("P-P2: cost-minimising share and input ratio (calibration)", {
  a <- 0.3; s <- 0.6; w <- 50; PS <- c(10, 20, 40)
  lr <- s * log(a / (1 - a)) + s * log(w / PS)
  x <- tpf_ces(160, 1e6 * 160 * exp(lr) / 2, 2, a = a, sigma_HT = s)
  near(x$Y_TS / x$Y_H, PS / w, 1e-12)                                      # first-order condition
  near(x$alpha_T / x$alpha_H, (a / (1 - a))^s * (PS / w)^(1 - s), 1e-12)
  expect_true(all(diff(x$alpha_T) > 0))                                    # sigma < 1: share falls as P_S falls
})

test_that("P-P3 (iii), P-P7: Le Chatelier and the local nature of epsilon (calibration)", {
  eH <- c(0, 0.1, 0.5, 1, 3, 10, 100, Inf)
  for (cs in list(c(0.4, 2, 0.8), c(0.3, 0.5, 2), c(0.6, 1.25, 3))) {
    e <- tpf_elasticity(cs[2], cs[3], eH, alpha_T = cs[1])$epsilon
    expect_true(all(diff(e) > 0))
  }
  for (eh in c(0, 1, Inf)) {
    near(tpf_elasticity(2, 0.8, eh, alpha_T = 1 - 1e-12)$epsilon, 0.8, 1e-9)   # alpha_T -> 1: eta
    near(tpf_elasticity(0.5, 3, eh, alpha_T = 1e-12)$epsilon, 0.5, 1e-9)       # alpha_T -> 0: sigma
  }
  e <- tpf_elasticity(0.7, 1.9, 0.3, alpha_T = 0.45)
  near(e$el_eff, e$epsilon - 1, 1e-15)                                         # P-P6
})

test_that("P-P8, P-P9: thinking budget optimum and comparative statics (calibration)", {
  o <- tpf_ttc_optimum(0.05, 20, -6, 0.8)
  near(o$share, 0.8 * (1 - o$S_star), 1e-12)
  grid <- exp(seq(log(o$T_star) - 2, log(o$T_star) + 2, length.out = 41))
  expect_true(all(tpf_ttc(grid, -6, 0.8, 0.05, 20)$cost_per_success >= o$cost_per_success - 1e-15))
  expect_gt(o$dlnT_dlnp, -1)
  expect_lt(o$dlnT_dlnp, 0)
  expect_lt(o$dlnT_dpsi0, 0)
  o2 <- tpf_ttc_optimum(0.05 * 3, 20 * 3, -6, 0.8)
  near(o2$T_star, o$T_star, 1e-8)                                         # only c0/p_out matters
  o40 <- tpf_ttc_optimum(0.05, 40, -6, 0.8)
  expect_gt(o40$spend, o$spend)
  expect_lt(o40$S_star, o$S_star)
  oc <- tpf_ttc_optimum(0, 20, -2, 1.5)                                   # c0 = 0, psi > 1
  near(oc$S_star, 1 - 1 / 1.5, 1e-14)
  near(oc$dlnT_dpsi0, -1 / 1.5, 1e-12)
  expect_output(print(o), "interior")
})

test_that("P-P11, P-P15: NLS inconsistent and share consistent with hours fixed (simulation)", {
  xh <- tpf_sim(2000, "hours_fixed", seed = 7)$data
  gs <- tpf_fit(xh, "share", price_index = "matched")
  gn <- suppressWarnings(tpf_fit(xh, "nls"))
  expect_lt(abs(gs$sigma_HT - 0.6), 0.02)
  expect_gt(gn$sigma_HT, 0.7)
  ## cluster variance (U7): df = n_clu - 1
  xh$cl <- rep(1:50, length.out = nrow(xh))
  gc <- tpf_fit(xh, "share", price_index = "matched", cluster = "cl")
  expect_identical(gc$vcov_type, "cluster")
  expect_identical(gc$df, 49)
  expect_identical(gc$n_clusters, 50L)
  near(gc$sigma_HT, gs$sigma_HT, 1e-14)
})

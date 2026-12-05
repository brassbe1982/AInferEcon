# Tests of the mkt_ layer against the frozen specification MKT v1.0
# (02_Monograph/specs/MKT_v1.0.md). One test_that() per test point TP-M01..TP-M30, then the
# directly checkable propositions and the validation rules. Tolerances are maximum absolute
# differences, 1e-12 unless the specification states otherwise. Every number is a calibration
# value, a test point or simulation output; none is an estimate from data.

## ---- calibration of the CompEcon draft (calibration, not data) ----------------------------
## As the engine's calibrate(): spend shares, blended prices, strategic flags, alpha = 0.42.
cal_s0 <- c(0.47, 0.27, 0.12, 0.04, 0.10) / sum(c(0.47, 0.27, 0.12, 0.04, 0.10))
cal_P <- c(6.00, 5.00, 2.50, 2.50, 0.60)
cal_st <- c(TRUE, TRUE, TRUE, TRUE, FALSE)
cal_eps <- 1 / (1 - 0.42)
cal_L0 <- c(0.449266666666667, 0.399933333333333, 0.362933333333333, 0.3432, 0)
cal_c0 <- cal_P * (1 - cal_L0)
cal_w0 <- cal_s0 * cal_P^(3 - 1)
cal_w0 <- cal_w0 / sum(cal_w0)
cal_tok <- (cal_s0 / cal_P) / sum(cal_s0 / cal_P)

## Copies of the engine functions (ge_engine.R, MD5 6904db3a000bcf051dc28922386cb7e8), verbatim.
eng_lerner_ab <- function(s, strategic, eps, sigma, kappa = 0) {
  SF  <- sum(s[strategic])
  st  <- ifelse(strategic, s + kappa * (SF - s), 0)
  L   <- ifelse(strategic, st / eps + (1 - st) / sigma, 0)
  pmin(L, 0.95)
}
eng_cournot_linear <- function(a, b, c, N) {
  P <- (a + N * c) / (N + 1); Q <- N * (a - c) / (b * (N + 1))
  WFB <- (a - c)^2 / (2 * b); DWL <- (a - c)^2 / (2 * b * (N + 1)^2)
  data.frame(N = N, P = P, Q = Q, q_i = Q / N, lerner = (P - c) / P,
             elasticity = -P / (b * Q), profit_i = (a - c)^2 / (b * (N + 1)^2),
             DWL = DWL, W_FB = WFB, DWL_share = DWL / WFB)
}
## The engine file itself, when the project tree is present (never on CRAN).
eng_file <- function() {
  p <- tryCatch(testthat::test_path("..", "..", "..", "..", "05_Data-and-results", "replication",
                                    "compecon_esm2", "replication", "R", "ge_engine.R"),
                error = function(e) "")
  if (nzchar(p) && file.exists(p)) p else ""
}

## Unconstrained within-period equilibrium: the engine's solve_eq() with cap = Inf and no
## price cap (all providers active), using mkt_lerner_ab() for the markups.
solve_unc <- function(w, cc, eps, sig, st, kappa, tol = 1e-14, maxit = 20000) {
  L <- mkt_lerner_ab(w / sum(w), st, eps, sig, kappa)
  p <- cc / (1 - L)
  for (it in seq_len(maxit)) {
    s <- w * p^(1 - sig); s <- s / sum(s)
    L <- mkt_lerner_ab(s, st, eps, sig, kappa)
    pn <- cc / (1 - L)
    lp <- 0.5 * log(p) + 0.5 * log(pn)
    if (max(abs(lp - log(p))) < tol) { p <- exp(lp); break }
    p <- exp(lp)
  }
  s <- w * p^(1 - sig); s <- s / sum(s)
  list(p = p, s = s, L = (p - cc) / p, iter = it)
}

## Regression function of 3.5 (exact margins for the identification designs).
f_exact <- function(kappa, epsF, sh, sD, eps, sig = Inf) {
  st <- (1 - kappa) * sh + kappa * sD
  if (is.infinite(sig)) return(st / (eps + (1 - sD) * epsF))
  eD <- eps + (1 - sD) * epsF * (sig - eps) / (sig + epsF)
  1 / sig + (1 / eps - 1 / sig) * st * eps / eD
}

se_of <- function(f) unname(sqrt(diag(f$vcov)))

## ===========================================================================================
## Test points
## ===========================================================================================

test_that("TP-M01: linear Cournot benchmark at N = 4 reproduces the manifest", {
  x <- mkt_cournot(5, 0.4, 0.5, 1:10)
  expect_s3_class(x, "mkt_cournot")
  expect_identical(attr(x, "status"), "teaching benchmark")
  expect_identical(attr(x, "demand"), "linear")
  expect_named(x, c("N", "P", "T", "T_i", "L", "epsilon", "profit_i", "DWL", "W_FB", "DWL_share"))
  r <- x[x$N == 4, ]
  expect_equal(r$P, 1.4, tolerance = 1e-12)
  expect_equal(r$T, 9, tolerance = 1e-12)
  expect_equal(r$T_i, 2.25, tolerance = 1e-12)
  expect_equal(r$L, 0.642857142857143, tolerance = 1e-12)
  expect_equal(r$epsilon, 0.388888888888889, tolerance = 1e-12)
  expect_equal(r$profit_i, 2.025, tolerance = 1e-12)
  expect_equal(r$DWL, 1.0125, tolerance = 1e-12)
  expect_equal(r$W_FB, 25.3125, tolerance = 1e-12)
  expect_equal(r$DWL_share, 0.04, tolerance = 1e-12)
  ## manifest (results_manifest.json), absolute tolerance 1e-8
  man <- c(lin_P = 1.4, lin_Q = 9, lin_q = 2.25, lin_L4 = 0.642857142857143,
           lin_eps = -0.388888888888889, lin_profit = 2.025, lin_DWL = 1.0125,
           lin_WFB = 25.3125, lin_DWLshare = 4)
  got <- c(r$P, r$T, r$T_i, r$L, -r$epsilon, r$profit_i, r$DWL, r$W_FB, 100 * r$DWL_share)
  expect_lt(max(abs(got - man)), 1e-8)
  ## port of the engine: identical columns, elasticity with the opposite sign (E-MKT-05)
  en <- eng_cournot_linear(5, 0.4, 0.5, 1:10)
  expect_identical(x$P, en$P)
  expect_identical(x$T, en$Q)
  expect_identical(x$L, en$lerner)
  expect_identical(x$epsilon, -en$elasticity)
  expect_identical(x$DWL_share, en$DWL_share)
  ## P-M1: L = 1/(N epsilon) with the point elasticity
  expect_lt(max(abs(x$L - 1 / (x$N * x$epsilon))), 1e-12)
})

test_that("TP-M02: rows N = 5 and N = 10", {
  x <- mkt_cournot(5, 0.4, 0.5, 1:10)
  expect_equal(x$L[x$N == 5], 0.6, tolerance = 1e-12)
  expect_equal(x$L[x$N == 10], 0.45, tolerance = 1e-12)
  expect_lt(abs(x$DWL_share[x$N == 5] - 0.0277777777777778), 1e-12)
  expect_lt(abs(x$DWL_share[x$N == 10] - 0.00826446280991735), 1e-12)
  man <- c(lin_L5 = 0.6, lin_L10 = 0.45, lin_DWLshare_N5 = 2.77777777777778,
           lin_DWLshare_N10 = 0.826446280991735)
  got <- c(x$L[x$N == 5], x$L[x$N == 10], 100 * x$DWL_share[x$N == 5], 100 * x$DWL_share[x$N == 10])
  expect_lt(max(abs(got - man)), 1e-8)
})

test_that("TP-M03: elasticity-consistent recalibration (P-M3)", {
  eps <- 1 / (1 - 0.42)
  ca <- (4 * eps - 1) / (4 * (1 + eps))
  d0 <- 1.40 * 5 / (1 + 4 * ca)
  x <- mkt_cournot(d0, 0.4, ca * d0, 4)
  expect_lt(abs(d0 - 2.212), 1e-12)
  expect_lt(abs(ca * d0 - 1.197), 1e-12)
  expect_lt(abs(x$L - 0.145), 1e-12)
  expect_lt(abs(x$DWL_share - 0.04), 1e-12)
  expect_lt(abs(x$epsilon - 1.72413793103448), 1e-12)
  man <- c(recal_a = 2.212, recal_c = 1.197, recal_L = 0.145, recal_DWLshare = 4)
  expect_lt(max(abs(c(d0, ca * d0, x$L, 100 * x$DWL_share) - man)), 1e-8)
})

test_that("TP-M04: loss share 1/(N + 1)^2 for any linear demand; Gauss-Seidel check", {
  for (p in list(c(5, 0.4, 0.5), c(10, 2, 3), c(1, 0.05, 0))) {
    x <- mkt_cournot(p[1], p[2], p[3], 1:10)
    expect_lt(max(abs(x$DWL_share - 1 / (2:11)^2)), 1e-12)
  }
  expect_equal(round(100 * mkt_cournot(5, 0.4, 0.5, 1:10)$DWL_share, 4),
               c(25, 11.1111, 6.25, 4, 2.7778, 2.0408, 1.5625, 1.2346, 1, 0.8264))
  nash_lin <- function(a, b, cvec, it = 2000) {
    q <- rep(0, length(cvec))
    for (k in seq_len(it)) for (i in seq_along(q)) q[i] <- max(0, (a - cvec[i] - b * sum(q[-i])) / (2 * b))
    q
  }
  q4 <- nash_lin(5, 0.4, rep(0.5, 4))
  expect_lt(abs(5 - 0.4 * sum(q4) - 1.4), 1e-9)
  expect_lt(abs(sum(q4) - 9), 1e-9)
})

test_that("TP-M05: iso-elastic benchmark (P-M2), with numerical integration", {
  chk <- function(N, eps, L, P, share) {
    x <- mkt_cournot(c = 1, N = N, epsilon = eps, demand = "isoelastic")
    expect_lt(abs(x$L - L), 1e-12)
    expect_lt(abs(x$P - P), 1e-12)
    expect_lt(abs(x$DWL_share - share), 1e-12)
    num <- stats::integrate(function(q) (1 / q)^(1 / eps) - 1, x$T, 1, rel.tol = 1e-12)$value
    expect_lt(abs(num / x$W_FB - x$DWL_share), 1e-10)
    expect_lt(abs(x$DWL / x$W_FB - x$DWL_share), 1e-12)
  }
  chk(4, 1 / 0.58, 0.145, 1.16959064327485, 0.0135016547593795)
  chk(2, 2, 0.25, 1.33333333333333, 0.0625)
  chk(4, 1.2, 0.208333333333333, 1.26315789473684, 0.00588359915520087)
  expect_error(mkt_cournot(c = 1, N = 1, epsilon = 0.9, demand = "isoelastic"), "N \\* epsilon > 1")
  expect_warning(x <- mkt_cournot(c = 1, N = 2, epsilon = 0.9, demand = "isoelastic"), "infinite")
  expect_true(all(is.na(x$DWL_share)) && all(is.na(x$W_FB)))
  expect_error(mkt_cournot(5, 0.4, c = 1, N = 4, epsilon = 2, demand = "isoelastic"), "leave them missing")
})

test_that("TP-M06: calibration Lerner indices identical to the engine's lerner_ab", {
  L <- mkt_lerner_ab(cal_s0, cal_st, cal_eps, 3)
  expect_lt(max(abs(L - cal_L0)), 1e-12)
  expect_identical(L, eng_lerner_ab(cal_s0, cal_st, cal_eps, 3))
  for (k in c(0, 0.3, 0.5, 1)) {
    expect_identical(mkt_lerner_ab(cal_s0, cal_st, cal_eps, 3, k), eng_lerner_ab(cal_s0, cal_st, cal_eps, 3, k))
  }
  ## manifest ge_L_anthropic, ge_L_google (1e-8)
  expect_lt(abs(L[1] - 0.449266666666667), 1e-8)
  expect_lt(abs(L[3] - 0.362933333333333), 1e-8)
  ## against the engine file itself, read-only, when the project tree is present
  f <- eng_file()
  skip_if(!nzchar(f), "engine file not available")
  eng <- new.env()
  sys.source(f, envir = eng)
  ec <- eng$calibrate()
  for (k in c(0, 0.3, 1)) {
    expect_identical(mkt_lerner_ab(ec$s0, ec$prov$strategic, ec$eps, 3, k),
                     eng$lerner_ab(ec$s0, ec$prov$strategic, ec$eps, 3, k))
  }
  expect_identical(suppressWarnings(mkt_lerner_ab(c(1, 0), c(TRUE, FALSE), 1.02, 3, L_max = 0.95)),
                   eng$lerner_ab(c(1, 0), c(TRUE, FALSE), 1.02, 3, 0))
})

test_that("TP-M07: conduct kappa = 0.3 and kappa = 1", {
  expect_lt(max(abs(mkt_lerner_ab(cal_s0, cal_st, cal_eps, 3, kappa = 0.3) -
                      c(0.481086666666667, 0.446553333333333, 0.420653333333333, 0.40684, 0))), 1e-12)
  expect_lt(max(abs(mkt_lerner_ab(cal_s0, cal_st, cal_eps, 3, kappa = 1) -
                      c(rep(0.555333333333333, 4), 0))), 1e-12)
})

test_that("TP-M08: the cap binds only with a warning (MKT-11)", {
  expect_warning(L <- mkt_lerner_ab(c(1, 0), c(TRUE, FALSE), 1.02, 3), "row\\(s\\) 1")
  expect_identical(L[1], 0.95)
  expect_no_warning(L2 <- mkt_lerner_ab(c(1, 0), c(TRUE, FALSE), 1.02, 3, L_max = Inf))
  expect_lt(abs(L2[1] - 0.980392156862745), 1e-12)
  expect_no_warning(mkt_lerner_ab(cal_s0, cal_st, cal_eps, 3))
  ## internal version for ge_solve(): no warning, returns L_capped
  expect_no_warning(r <- .mkt_lerner_ab_internal(c(1, 0), c(TRUE, FALSE), 1.02, 3))
  expect_identical(r$L[1], 0.95)
  expect_identical(r$L_capped, c(TRUE, FALSE))
})

test_that("TP-M09: Bertrand conduct", {
  L <- mkt_lerner_ab(cal_s0, cal_st, cal_eps, 3, conduct = "bertrand")
  expect_lt(max(abs(L - c(0.41660680936647, 0.376574470847942, 0.351259689922481, 0.33910196445276, 0))), 1e-12)
  expect_error(mkt_lerner_ab(cal_s0, cal_st, cal_eps, 3, kappa = 0.2, conduct = "bertrand"), "bertrand")
  expect_error(mkt_lerner_ab(cal_s0, cal_st, cal_eps, 3, epsilon_F = 1, conduct = "bertrand"), "bertrand")
})

test_that("TP-M10: fringe supply elasticity epsilon_F in (3.2)", {
  s <- c(.35, .25, .15, .25); g <- c(TRUE, TRUE, TRUE, FALSE)
  expect_lt(max(abs(mkt_lerner_ab(s, g, 1.2, 3, 0.3, epsilon_F = 2) -
                      c(0.53768115942029, 0.507246376811594, 0.476811594202899, 0))), 1e-12)
  expect_lt(max(abs(mkt_lerner_ab(s, g, 1.2, 3, 0.3, epsilon_F = 0) -
                      c(0.568333333333333, 0.533333333333333, 0.498333333333333, 0))), 1e-12)
  expect_lt(max(abs(mkt_lerner_ab(s, g, 1.2, 3, 0.3, epsilon_F = Inf) -
                      c(0.504242424242424, 0.478787878787879, 0.453333333333333, 0))), 1e-12)
  expect_lt(max(abs(mkt_lerner_ab(s, g, 1.2, 3, 1, epsilon_F = 2) -
                      c(rep(0.659420289855073, 3), 0))), 1e-12)
  expect_lt(max(abs(mkt_lerner_ab(cal_s0, cal_st, cal_eps, 3, epsilon_F = 2) -
                      c(0.445933695933696, 0.398018648018648, 0.362082362082362, 0.342916342916343, 0))), 1e-12)
  expect_lt(max(abs(mkt_lerner_ab(cal_s0, cal_st, cal_eps, 3, epsilon_F = Inf) -
                      c(0.441278708876474, 0.395344506517691, 0.360893854748603, 0.34252017380509, 0))), 1e-12)
  ## (3.2') equals the bracket form of (3.2)
  bracket <- function(s, g, eps, sig, k, eF) {
    sD <- sum(s[g]); sF <- 1 - sD; st <- (1 - k) * s + k * sD
    den <- if (is.infinite(eF)) 1 + sF * (sig / eps - 1) else 1 + sF * eF * (sig - eps) / (eps * (sig + eF))
    ifelse(g, 1 / sig + (1 / eps - 1 / sig) * st / den, 0)
  }
  for (eF in c(0, 2, 25, Inf)) {
    expect_lt(max(abs(mkt_lerner_ab(s, g, 1.2, 3, 0.3, eF) - bracket(s, g, 1.2, 3, 0.3, eF))), 1e-14)
  }
})

test_that("TP-M11: finite differences of the inverse demand system confirm (3.2)", {
  inv_dem <- function(Tq, w, A, eps, sig) {
    Q <- sum(w^(1 / sig) * Tq^((sig - 1) / sig))^(sig / (sig - 1))
    A^(1 / eps) * Q^(1 / sig - 1 / eps) * w^(1 / sig) * Tq^(-1 / sig)
  }
  with_fringe <- function(TD, w, A, eps, sig, B_F, eps_F, TF_fixed) {
    nF <- length(w)
    if (eps_F == 0) return(c(TD, TF_fixed))
    f <- function(lt) { Tq <- c(TD, exp(lt)); log(inv_dem(Tq, w, A, eps, sig)[nF]) - (lt - log(B_F)) / eps_F }
    c(TD, exp(stats::uniroot(f, c(-40, 40), tol = 1e-15)$root))
  }
  fd_check <- function(kappa, eps_F, sig, eps = 1.5, w = c(0.5, 0.3, 0.15, 0.05), A = 10,
                       TD = c(1.2, 0.9, 0.6), B_F = 0.8, i = 1, h = 1e-6) {
    TF0 <- 0.7
    base <- with_fringe(TD, w, A, eps, sig, B_F, eps_F, TF0)
    if (eps_F > 0) TF0 <- base[4]
    P0 <- inv_dem(base, w, A, eps, sig); s <- P0 * base / sum(P0 * base)
    bump <- function(d) { TDd <- TD * exp(kappa * d); TDd[i] <- TD[i] * exp(d)
      Tq <- with_fringe(TDd, w, A, eps, sig, B_F, eps_F, TF0); log(inv_dem(Tq, w, A, eps, sig)[i]) }
    num <- -(bump(h) - bump(-h)) / (2 * h)
    form <- suppressWarnings(mkt_lerner_ab(s, c(TRUE, TRUE, TRUE, FALSE), eps, sig, kappa, eps_F, L_max = Inf))[i]
    num - form
  }
  d <- c(fd_check(0, 0, 3), fd_check(0.4, 0, 3), fd_check(1, 0, 3), fd_check(0, 2, 3), fd_check(0.4, 2, 3),
         fd_check(0.4, 25, 3), fd_check(0.4, 2, 8), fd_check(0.4, 2, 1.2), fd_check(0.4, 2, 200))
  expect_lt(max(abs(d)), 1e-8)
  ## sigma_M -> Inf limit equals the homogeneous formula (3.3)
  s <- c(.35, .25, .15, .25); g <- c(TRUE, TRUE, TRUE, FALSE)
  expect_lt(max(abs(mkt_lerner_ab(s, g, 1.2, 1e9, 0.3, 2, L_max = Inf)[1:3] -
                      mkt_dominant_fringe(s[1:3], 1.2, 2, 0.3, s_D = 0.75)$L)), 1e-8)
})

test_that("TP-M12: dominant group with fringe; L_D for every kappa (MKT-03)", {
  s <- c(.35, .25, .15)
  expect_lt(max(abs(mkt_dominant_fringe(s, 1.2, 2, 0)$L -
                      c(0.205882352941176, 0.147058823529412, 0.0882352941176471))), 1e-12)
  expect_lt(max(abs(mkt_dominant_fringe(s, 1.2, 2, 0.3)$L -
                      c(0.276470588235294, 0.235294117647059, 0.194117647058824))), 1e-12)
  expect_lt(max(abs(mkt_dominant_fringe(s, 1.2, 2, 1)$L - rep(0.441176470588235, 3))), 1e-12)
  expect_lt(max(abs(mkt_dominant_fringe(s, 1.2, 0, 0)$L - c(0.291666666666667, 0.208333333333333, 0.125))), 1e-12)
  for (k in c(0, 0.3, 1)) expect_lt(abs(mkt_dominant_fringe(s, 1.2, 2, k)$L_D - 0.441176470588235), 1e-12)
  x <- mkt_dominant_fringe(s, 1.2, 2)
  expect_identical(x$L, mkt_dominant_fringe(s, 1.2, 2, kappa = 0)$L)
  expect_identical(x$basis, "quality-adjusted quantity")
  expect_s3_class(x, "mkt_dominant_fringe")
  expect_equal(x$markup, 1 / (1 - x$L))
  expect_equal(x$residual_elasticity, (1.2 + 0.25 * 2) / s)
  ## L_D is not the share-weighted mean of the Cournot indices (0.162745, test point)
  expect_lt(abs(sum(s * x$L) / 0.75 - 0.162745098039216), 1e-12)
  expect_error(mkt_dominant_fringe(c(0.9), 0.5, 0), "no interior optimum|No interior optimum")
})

test_that("TP-M13: a single dominant firm sets L_D (P-M5)", {
  dom <- function(c = 1, B = 10, eps = 1.2, B_F = 1.1, eps_F = 2) {
    o <- stats::optimize(function(lp) { P <- exp(lp); -(P - c) * (B * P^(-eps) - B_F * P^eps_F) },
                         c(log(c), log((B / B_F)^(1 / (eps + eps_F)))), tol = 1e-14)
    P <- exp(o$minimum); sD <- 1 - (B_F / B) * P^(eps + eps_F)
    c(P = P, s_D = sD, L = (P - c) / P)
  }
  r <- dom()
  expect_lt(abs(r[["P"]] - 1.46892770207337), 1e-8)
  expect_lt(abs(r[["s_D"]] - 0.623474813072428), 1e-8)
  expect_lt(abs(r[["L"]] - 0.3192313), 1e-7)
  expect_lt(abs(mkt_dominant_fringe(r[["s_D"]], 1.2, 2)$L_D - r[["L"]]), 1e-8)
})

test_that("TP-M14: a Cournot group in Nash equilibrium satisfies (3.3); finite differences", {
  homP <- function(TD, B, eps, B_F, eps_F) {
    exp(stats::uniroot(function(lp) B * exp(-eps * lp) - sum(TD) - B_F * exp(eps_F * lp), c(-30, 30), tol = 1e-15)$root)
  }
  fd_c7 <- function(kappa, eps_F, eps = 1.2, B = 10, TD = c(2.0, 1.5, 0.8), B_F = 1.1, i = 1, h = 1e-6) {
    P0 <- homP(TD, B, eps, B_F, eps_F); s <- TD / (B * P0^(-eps)); sD <- sum(s)
    bump <- function(d) { TDd <- TD * exp(kappa * d); TDd[i] <- TD[i] * exp(d); log(homP(TDd, B, eps, B_F, eps_F)) }
    num <- -(bump(h) - bump(-h)) / (2 * h)
    num - mkt_dominant_fringe(s, eps, eps_F, kappa, s_D = sD)$L[i]
  }
  d <- c(fd_c7(0, 0), fd_c7(0, 2), fd_c7(0.3, 2), fd_c7(1, 2), fd_c7(0.3, 6))
  expect_lt(max(abs(d)), 1e-8)
  nash_c7 <- function(cv = c(1, 1.1, 1.25), B = 10, eps = 1.2, B_F = 1.1, eps_F = 2) {
    TD <- rep(1, length(cv))
    for (k in 1:300) for (i in seq_along(cv)) {
      TD[i] <- stats::optimize(function(x) { Tq <- TD; Tq[i] <- x; -(homP(Tq, B, eps, B_F, eps_F) - cv[i]) * x },
                               c(1e-8, 20), tol = 1e-13)$minimum
    }
    P <- homP(TD, B, eps, B_F, eps_F); s <- TD / (B * P^(-eps))
    list(L = (P - cv) / P, s = s)
  }
  r <- nash_c7()
  expect_lt(max(abs(r$L - c(0.2336340, 0.1569974, 0.0420425))), 1e-7)
  expect_lt(max(abs(r$L - mkt_dominant_fringe(r$s, 1.2, 2, 0)$L)), 1e-8)
})

test_that("TP-M15: HHI on two bases and three fringe treatments (P-M7)", {
  fr <- !cal_st
  h <- function(...) as.numeric(mkt_hhi(...))
  expect_lt(abs(h(cal_s0, "revenue") - 0.3198), 1e-12)
  expect_lt(abs(h(cal_tok, "tokens") - 0.298931379071625), 1e-12)
  expect_lt(abs(h(cal_s0, "revenue", fringe = fr, fringe_as = "atomistic") - 0.3098), 1e-12)
  expect_lt(abs(h(cal_tok, "tokens", fringe = fr, fringe_as = "atomistic") - 0.0881247570453681), 1e-12)
  expect_lt(abs(h(cal_s0, "revenue", fringe = fr, fringe_as = "drop") - 0.382469135802469), 1e-12)
  expect_lt(abs(h(cal_tok, "tokens", fringe = fr, fringe_as = "drop") - 0.301247258021279), 1e-12)
  expect_error(mkt_hhi(cal_s0), "revenue.*tokens")
  x <- mkt_hhi(cal_s0, "revenue")
  expect_s3_class(x, "mkt_hhi")
  expect_lt(abs(attr(x, "n_eff") - 3.12695434646654), 1e-12)
  expect_lt(abs(h(cal_s0, "revenue", scale = "points") - 3198), 1e-8)
  expect_match(paste(capture.output(print(x)), collapse = " "), "revenue")
  expect_match(paste(capture.output(print(mkt_hhi(cal_tok, "tokens"))), collapse = " "), "tokens")
  expect_true(all(nchar(capture.output(print(x))) <= getOption("width")))
  ## manifest ge_HHI0 (equilibrium shares at solver tolerance; 1e-8)
  expect_lt(abs(h(cal_s0, "revenue") - 0.319799999908384), 1e-8)
  ## v0.2 (MKT-02): equal indices with unequal prices
  expect_lt(abs(h(c(0.6, 0.4), "revenue") - 0.52), 1e-12)
  expect_lt(abs(h(c(0.4, 0.6), "tokens") - 0.52), 1e-12)
  ## identity (3.4b) at the calibration
  wt <- cal_tok^2 / sum(cal_tok^2)
  Pavg <- sum(cal_tok * cal_P)
  ratio <- h(cal_s0, "revenue") / h(cal_tok, "tokens")
  expect_lt(abs(ratio - 1.06981074048896), 1e-12)
  expect_lt(abs(ratio - sum(wt * (cal_P / Pavg)^2)), 1e-12)
})

test_that("TP-M16: mean markup and concentration, identity (3.4) (P-M6)", {
  sD <- sum(cal_s0[cal_st]); HD <- sum(cal_s0[cal_st]^2)
  for (kk in list(c(0, 0.376417333333333), c(0.3, 0.413432133333333), c(1, 0.4998))) {
    k <- kk[1]
    lhs <- sum(cal_s0 * mkt_lerner_ab(cal_s0, cal_st, cal_eps, 3, k))
    rhs <- ((1 - k) * HD + k * sD^2) / cal_eps + (sD - (1 - k) * HD - k * sD^2) / 3
    expect_lt(abs(lhs - kk[2]), 1e-12)
    expect_lt(abs(rhs - kk[2]), 1e-12)
  }
})

test_that("TP-M17: pass-through matrix of the differentiated model (P-M8)", {
  pt <- mkt_passthrough("ab", s = cal_s0, strategic = cal_st, epsilon = cal_eps, sigma_M = 3)
  expect_s3_class(pt, "mkt_passthrough")
  expect_lt(max(abs(pt$own - c(0.826163609190564, 0.868497306745692, 0.926639589925583, 0.972246976665136, 1))), 1e-9)
  expect_lt(max(abs(pt$index - c(0.413264694734914, 0.276077015463395, 0.137189050881521,
                                 0.0485213486412329, 0.124947890278937))), 1e-9)
  expect_lt(max(abs(rowSums(pt$rate) - 1)), 1e-12)
  expect_true(all(pt$rate >= -1e-12 & pt$rate <= 1 + 1e-12))
  expect_lt(abs(pt$spectral_radius - 0.308083), 1e-6)
  expect_lt(max(abs(rowSums(pt$Gamma))), 1e-14)
  ev <- eigen(pt$Gamma)$values
  expect_lt(max(abs(Im(ev))), 1e-12)
  expect_true(all(Re(ev) <= 1e-12))
  ## against numerical derivatives of the solved unconstrained equilibrium
  skip_if_not_installed("numDeriv")
  lp <- function(lc) log(solve_unc(cal_w0, exp(lc), cal_eps, 3, cal_st, 0)$p)
  e0 <- solve_unc(cal_w0, cal_c0, cal_eps, 3, cal_st, 0)
  expect_lt(max(abs(e0$s - cal_s0)), 1e-12)
  pt_eq <- mkt_passthrough("ab", s = e0$s, strategic = cal_st, epsilon = cal_eps, sigma_M = 3)
  Jn <- numDeriv::jacobian(lp, log(cal_c0))
  expect_lt(max(abs(Jn - pt_eq$rate)), 1e-8)
})

test_that("TP-M18: other pass-through models; L_i >= 1 is an error (MKT-07)", {
  expect_lt(abs(mkt_passthrough("constant_elasticity", L = 4 / 17)$rate_common - 1.30769230769231), 1e-12)
  x <- mkt_passthrough("linear", N = 4)
  expect_equal(x$rate_common, 0.8)
  expect_equal(x$rate_own, 0.2)
  expect_error(mkt_passthrough("ab", s = c(0.7, 0.3), epsilon = 0.5, sigma_M = 3), "L_i >= 1")
  expect_error(mkt_passthrough("constant_elasticity", L = 1), "0 <= L < 1")
  expect_warning(mkt_passthrough("ab", s = cal_s0, strategic = cal_st, epsilon = cal_eps, sigma_M = 3, kappa = 0.3),
                 "not guaranteed")
})

test_that("TP-M19: mkt_sim(seed = 1) reproduces the reference generator", {
  d <- mkt_sim(seed = 1)
  expect_s3_class(d, "mkt_sim")
  expect_equal(nrow(d), 600L)
  expect_named(d, c("period", "provider", "P", "c", "s", "s_D", "T", "L", "L_obs"))
  tol <- 1e-10
  expect_lt(max(abs(d$P[1:3] - 1.4757810393469939)), tol)
  expect_lt(max(abs(d$c[1:3] - c(0.98766932006853281, 1.05875552691987806, 1.08167103888349847))), tol)
  expect_lt(max(abs(d$s[1:3] - c(0.36057581880210621, 0.25574282461712144, 0.22194862122894773))), tol)
  expect_lt(max(abs(d$s_D[1:3] - 0.83826726464817436)), tol)
  expect_lt(max(abs(d$T[1:3] - 0.62686451801580512)), tol)
  expect_lt(max(abs(d$L_obs[1:3] - c(0.32367238006554988, 0.26716550429401864, 0.26947077089420429))), tol)
  expect_lt(max(abs(d$L - (d$s + 0.3 * (d$s_D - d$s)) / (1.2 + 2 * (1 - d$s_D)))), 1e-12)
  expect_lt(max(abs(tapply(d$s, d$period, sum) - tapply(d$s_D, d$period, mean))), 1e-12)
  expect_true(all(d$period == rep(1:200, each = 3)))
  expect_true(all(d$provider == rep(1:3, 200)))
  expect_equal(range(round(d$P, 4)), c(1.3134, 1.6057))
  expect_equal(attr(d, "truth")$kappa, 0.3)
  ## seed convention: the caller's random-number state is restored
  set.seed(99); u1 <- runif(1); set.seed(99); invisible(mkt_sim(n_periods = 5, seed = 1)); u2 <- runif(1)
  expect_identical(u1, u2)
  expect_match(paste(capture.output(print(d)), collapse = " "), "simulation")
})

test_that("TP-M20: noise-free margins recover (kappa, epsilon_F) by NLS and the linear form", {
  d <- mkt_sim(seed = 1)
  f1 <- mkt_conduct(d$L, d$s, d$s_D, 1.2)
  f2 <- mkt_conduct(d$L, d$s, d$s_D, 1.2, method = "linear")
  for (f in list(f1, f2)) {
    expect_lt(max(abs(f$coefficients - c(0.3, 2))), 1e-8)
    expect_named(f$coefficients, c("kappa", "epsilon_F"))
  }
  expect_true(f1$converged)
})

test_that("TP-M21: noisy margins, cluster and HC1 variances, linear form (MKT-04)", {
  d <- mkt_sim(seed = 1)
  f <- mkt_conduct(d$L_obs, d$s, d$s_D, 1.2, cluster = d$period)
  expect_s3_class(f, "mkt_conduct")
  expect_s3_class(f, "ie_fit")
  expect_lt(max(abs(f$coefficients - c(0.300221231380121, 1.99744890851367))), 1e-6)
  expect_lt(max(abs(se_of(f) - c(0.00436832352489958, 0.0441354376160515))), 1e-6)
  expect_identical(f$vcov_type, "cluster")
  expect_true(f$converged)
  expect_true(f$in_bounds)
  expect_lte(f$iterations, 5L)
  expect_equal(f$residuals, d$L_obs - f$fitted)
  expect_equal(f$ssr, sum(f$residuals^2))
  expect_equal(f$nobs, 600L)
  expect_equal(f$df.residual, 598L)
  expect_identical(f$model, "homogeneous")
  expect_equal(f$fixed$epsilon, 1.2)
  expect_equal(f$fixed$sigma_M, Inf)
  fh <- mkt_conduct(d$L_obs, d$s, d$s_D, 1.2)
  expect_identical(fh$vcov_type, "HC1")
  expect_lt(max(abs(se_of(fh) - c(0.00412854456217617, 0.0419922682472987))), 1e-6)
  fl <- mkt_conduct(d$L_obs, d$s, d$s_D, 1.2, method = "linear")
  expect_lt(max(abs(fl$coefficients - c(0.285774593817531, 1.84675369036733))), 1e-8)
  expect_lt(max(abs(se_of(fl) - c(0.00400672040969683, 0.0400882614238308))), 1e-8)
  flc <- mkt_conduct(d$L_obs, d$s, d$s_D, 1.2, method = "linear", cluster = d$period)
  expect_lt(max(abs(se_of(flc) - c(0.00423581952022652, 0.0418936049260551))), 1e-8)
  expect_equal(flc$residuals, d$L_obs - flc$fitted)
  expect_equal(flc$iterations, 0L)
  expect_true(flc$converged)
  expect_match(paste(capture.output(print(f)), collapse = " "), "one-sided")
})

test_that("TP-M22: Monte Carlo over seeds 1 to 200", {
  skip_on_cran()
  mc <- t(vapply(1:200, function(sd) {
    dd <- mkt_sim(seed = sd)
    mkt_conduct(dd$L_obs, dd$s, dd$s_D, 1.2)$coefficients
  }, numeric(2)))
  m <- colMeans(mc); sdv <- apply(mc, 2, stats::sd)
  expect_lt(max(abs(m - c(0.300255661759887, 2.00241483878155))), 1e-5)
  expect_lt(max(abs(sdv - c(0.00391829535551169, 0.0402960943633724))), 1e-5)
  expect_true(all(abs(m - c(0.3, 2)) <= 4 * sdv / sqrt(200)))
  d1 <- mkt_sim(seed = 1)
  ratio <- se_of(mkt_conduct(d1$L_obs, d1$s, d1$s_D, 1.2)) / sdv
  expect_true(all(ratio >= 0.9 & ratio <= 1.15))
})

test_that("TP-M23: conduct recovered from equilibria of the differentiated model (local solver)", {
  ## The specification places TP-M23 in the ge_ test file (ge_solve()); here the same
  ## equilibria come from the engine's fixed point with mkt_lerner_ab() (no capacity bound).
  W <- t(vapply(1:6, function(j) {
    w <- cal_w0 * c(1, 1 + 0.1 * j, 1 - 0.05 * j, 1 + 0.2 * j, 1); w / sum(w)
  }, numeric(5)))
  expect_lt(max(abs(W[1, ] - c(0.666312245259614, 0.292397660818713, 0.0280583613916947,
                               0.0118140469017662, 0.00141768562821194))), 1e-12)
  for (k in c(0, 0.25, 0.6)) {
    dat <- do.call(rbind, lapply(1:6, function(j) {
      e <- solve_unc(W[j, ], cal_c0, cal_eps, 3, cal_st, k)
      data.frame(L = e$L[cal_st], s = e$s[cal_st], s_D = sum(e$s[cal_st]))
    }))
    expect_equal(nrow(dat), 24L)
    f <- mkt_conduct(dat$L, dat$s, dat$s_D, cal_eps, sigma_M = 3, epsilon_F = 0)
    expect_lt(abs(f$coefficients[["kappa"]] - k), 1e-10)
    expect_true(f$converged)
    expect_identical(f$model, "ab")
  }
})

test_that("TP-M24: a misspecified epsilon moves the estimates (requirement 2)", {
  d <- mkt_sim(seed = 1)
  expect_lt(max(abs(mkt_conduct(d$L, d$s, d$s_D, epsilon = 1.0)$coefficients -
                      c(0.235852465886064, 2.37829061397921))), 1e-6)
  expect_lt(max(abs(mkt_conduct(d$L, d$s, d$s_D, epsilon = 1.4)$coefficients -
                      c(0.371841593484008, 1.71409899201988))), 1e-6)
})

test_that("TP-M25: mkt_truth()", {
  tr <- mkt_truth()
  expect_s3_class(tr, "mkt_truth")
  expect_named(tr, c("sim", "benchmark", "calibration", "not_reproduced"))
  expect_true(tr$sim$kappa == 0.3)
  expect_true(tr$sim$epsilon_F == 2)
  expect_equal(tr$sim$epsilon, 1.2)
  x <- mkt_cournot(5, 0.4, 0.5, 1:10)
  r <- x[x$N == 4, ]
  class(r) <- "data.frame"
  expect_equal(tr$benchmark$outputs, r, ignore_attr = TRUE)
  expect_equal(c(tr$benchmark$P, tr$benchmark$T, tr$benchmark$L, tr$benchmark$DWL_share),
               c(1.4, 9, 0.642857142857143, 0.04), tolerance = 1e-12)
  expect_match(tr$benchmark$label, "teaching benchmark; not a market price")
  expect_gte(nrow(tr$not_reproduced), 4L)
  expect_named(tr$not_reproduced, c("claim", "source", "what_the_formulas_give"))
  cl <- tr$not_reproduced$claim
  expect_true(any(grepl("N = 4 symmetric providers", cl)))
  expect_true(any(grepl("P* = $1.40", cl, fixed = TRUE)))
  expect_true(any(grepl("26-31%", cl, fixed = TRUE)))
  expect_true(any(grepl("Cournot loss is 18%", cl, fixed = TRUE)))
  ## v0.2: the epsilon_F = Inf robustness row of TP-M29
  expect_lt(max(abs(tr$calibration$epsilon_F_Inf$L -
                      c(0.441278708876474, 0.395344506517691, 0.360893854748603, 0.34252017380509, 0))), 1e-12)
  expect_lt(abs(tr$calibration$epsilon_F_Inf$mean_L - 0.371152079453755), 1e-12)
  expect_identical(tr$calibration$label, "calibration")
  expect_lt(abs(tr$calibration$hhi[["revenue_one"]] - 0.3198), 1e-12)
  expect_lt(abs(tr$calibration$hhi_ratio - 1.06981074048896), 1e-12)
  expect_match(paste(capture.output(print(tr)), collapse = " "), "claims")
})

test_that("TP-M26: linear form with finite sigma_M and one-parameter estimation (MKT-04)", {
  d <- mkt_sim(seed = 1)
  e <- d$L_obs - d$L
  eD <- 1.2 + (1 - d$s_D) * 2 * (3 - 1.2) / (3 + 2)
  Lab <- 1 / 3 + (1 / 1.2 - 1 / 3) * (0.7 * d$s + 0.3 * d$s_D) * 1.2 / eD
  ## (a) exact margins
  a1 <- mkt_conduct(Lab, d$s, d$s_D, 1.2, sigma_M = 3, epsilon_F = 2, method = "linear")
  a2 <- mkt_conduct(Lab, d$s, d$s_D, 1.2, sigma_M = 3, epsilon_F = 2)
  a3 <- mkt_conduct(Lab, d$s, d$s_D, 1.2, sigma_M = 3, kappa = 0.3)
  expect_lt(abs(a1$coefficients[["kappa"]] - 0.3), 1e-10)
  expect_lt(abs(a2$coefficients[["kappa"]] - 0.3), 1e-10)
  expect_lt(abs(a3$coefficients[["epsilon_F"]] - 2), 1e-8)
  expect_equal(unname(a3$start), 1)
  ## (b) noisy margins
  Lno <- Lab + e
  b1 <- mkt_conduct(Lno, d$s, d$s_D, 1.2, sigma_M = 3, epsilon_F = 2, cluster = d$period)
  b1h <- mkt_conduct(Lno, d$s, d$s_D, 1.2, sigma_M = 3, epsilon_F = 2)
  expect_lt(abs(b1$coefficients[["kappa"]] - 0.300691052103914), 1e-6)
  expect_lt(abs(se_of(b1h) - 0.00181551814982056), 1e-6)
  expect_lt(abs(se_of(b1) - 0.00181246586235748), 1e-6)
  expect_lt(abs(unname(b1$start) - 0.30075087139161), 1e-8)
  b2 <- mkt_conduct(Lno, d$s, d$s_D, 1.2, sigma_M = 3, epsilon_F = 2, cluster = d$period, method = "linear")
  b2h <- mkt_conduct(Lno, d$s, d$s_D, 1.2, sigma_M = 3, epsilon_F = 2, method = "linear")
  expect_lt(abs(b2$coefficients[["kappa"]] - 0.30075087139161), 1e-8)
  expect_lt(abs(se_of(b2h) - 0.00181393048904112), 1e-8)
  expect_lt(abs(se_of(b2) - 0.00180627152139203), 1e-8)
  expect_lt(abs(b2$ssr - 0.0671057616227237), 1e-8)
  b3 <- mkt_conduct(Lno, d$s, d$s_D, 1.2, sigma_M = 3, kappa = 0.3, cluster = d$period)
  b3h <- mkt_conduct(Lno, d$s, d$s_D, 1.2, sigma_M = 3, kappa = 0.3)
  expect_lt(abs(b3$coefficients[["epsilon_F"]] - 1.97177804023077), 1e-6)
  expect_lt(abs(se_of(b3h) - 0.0685566755931116), 1e-6)
  expect_lt(abs(se_of(b3) - 0.0679971675351452), 1e-6)
  expect_equal(unname(b3$start), 1)
  b4 <- mkt_conduct(Lno, d$s, d$s_D, 1.2, sigma_M = 3, cluster = d$period)
  b4h <- mkt_conduct(Lno, d$s, d$s_D, 1.2, sigma_M = 3)
  expect_lt(max(abs(b4$coefficients - c(0.299913545300328, 1.96865782875577))), 1e-6)
  expect_lt(max(abs(se_of(b4h) - c(0.00543649781465479, 0.205042829821011))), 1e-6)
  expect_lt(max(abs(se_of(b4) - c(0.00573693355301853, 0.215209575267367))), 1e-6)
  expect_equal(unname(b4$start), c(0.5, 1))
  expect_true(b4$converged)
  expect_error(mkt_conduct(Lno, d$s, d$s_D, 1.2, sigma_M = 3, method = "linear"), "no linear form")
})

test_that("TP-M27: identification designs of P-M9 (MKT-01; closure check N-M2)", {
  Tn <- 200; eps <- 1.2
  mk <- function(sh, sdD, per) data.frame(period = per, s = sh, s_D = sdD)
  set.seed(101)
  dA <- do.call(rbind, lapply(1:Tn, function(t) { u <- runif(3, 0.5, 1.5); mk(0.8 * u / sum(u), 0.8, t) }))
  dA2 <- do.call(rbind, lapply(1:Tn, function(t) { N <- 2 + (t %% 3); mk(rep(0.8 / N, N), 0.8, t) }))
  sDB <- runif(Tn, 0.6, 0.95)
  dB <- do.call(rbind, lapply(1:Tn, function(t) mk(rep(sDB[t] / 3, 3), sDB[t], t)))
  dC <- do.call(rbind, lapply(1:Tn, function(t) mk(rep(0.8 / 3, 3), 0.8, t)))
  dD <- do.call(rbind, lapply(1:Tn, function(t) { u <- runif(3, 0.5, 1.5); mk(u / sum(u), 1, t) }))
  dE <- do.call(rbind, lapply(1:Tn, function(t) mk(sDB[t], sDB[t], t)))
  cfac <- function(rel, k) ((1 - k) * rel + k) / (1 - rel)
  ffac <- function(sD, epsF) (1 - sD) / (eps + (1 - sD) * epsF)
  target <- cfac(1 / 3, 0.3) * ffac(0.8, 2)
  sD_for <- function(N) stats::uniroot(function(sD) cfac(1 / N, 0.3) * ffac(sD, 2) - target,
                                       c(0.01, 0.999999), tol = 1e-15)$root
  sF <- c(sD_for(2), 0.8, sD_for(4))
  dF <- do.call(rbind, lapply(1:Tn, function(t) { j <- 1 + (t %% 3); N <- c(2, 3, 4)[j]; mk(rep(sF[j] / N, N), sF[j], t) }))
  fit <- function(d, sig) mkt_conduct(f_exact(0.3, 2, d$s, d$s_D, eps, sig), d$s, d$s_D, eps, sigma_M = sig)
  rc_inf <- c(A = 0.1096, A2 = 0.1348, B = 0.2083)
  rc_3 <- c(A = 0.1096, A2 = 0.1348, B = 0.2272)
  dl <- list(A = dA, A2 = dA2, B = dB)
  for (nm in names(dl)) {
    for (sig in c(Inf, 3)) {
      f <- fit(dl[[nm]], sig)
      expect_lt(max(abs(f$coefficients - c(0.3, 2))), 1e-8)
      expect_true(f$converged)
      expect_lt(abs(f$rcond - if (is.infinite(sig)) rc_inf[[nm]] else rc_3[[nm]]), 1e-3)
    }
  }
  expect_error(fit(dC, Inf), "not identified: the sample")
  expect_error(fit(dC, 3), "not identified: the sample")
  expect_error(fit(dF, Inf), "not identified: the sample")
  fF <- fit(dF, 3)
  expect_lt(max(abs(fF$coefficients - c(0.3, 2))), 1e-8)
  expect_error(fit(dD, Inf), "epsilon_F is not identified")
  expect_error(fit(dE, Inf), "kappa is not identified")
})

test_that("TP-M28: a root that is not an interior equilibrium is an error (MKT-05, P-M10)", {
  expect_error(mkt_sim(n_periods = 1, N = 3, kappa = 0.6, c_bar = c(1, 1.04, 1.45), sd_c = 0,
                       fringe_ratio = c(0.05, 0.05), seed = 1),
               "period 1.*non-positive share")
  r <- .mkt_sim_period(c(1, 1.04, 1.45), 0.05, 0.6, 1.2, 2)
  expect_lt(abs(r$Upsilon_lo - 0.932293387959629), 1e-10)
  expect_lt(abs(r$P - 1.68694272772425), 1e-10)
  expect_lt(max(abs(r$s - c(0.663981170800157, 0.561251395030761, -0.49172880660554))), 1e-9)
})

test_that("TP-M29: epsilon_F = Inf robustness row at the calibration", {
  L <- mkt_lerner_ab(cal_s0, cal_st, cal_eps, 3, epsilon_F = Inf)
  expect_lt(max(abs(L - c(0.441278708876474, 0.395344506517691, 0.360893854748603, 0.34252017380509, 0))), 1e-12)
  expect_lt(abs(sum(cal_s0 * L) - 0.371152079453755), 1e-12)
  expect_lt(max(abs(cal_P * (1 - L) - c(3.35232774674115, 3.02327746741155, 1.59776536312849,
                                        1.64369956548728, 0.6))), 1e-12)
  L0 <- mkt_lerner_ab(cal_s0, cal_st, cal_eps, 3, epsilon_F = 0)
  expect_lt(abs(sum(cal_s0 * L0) - 0.376417333333333), 1e-12)
  expect_lt(max(abs(cal_P * (1 - L0) - c(3.3044, 3.00033333333333, 1.59266666666667, 1.642, 0.6))), 1e-12)
})

test_that("TP-M30: sigma_M = Inf gives the homogeneous formula (MKT-10)", {
  s <- c(.35, .25, .15, .25); g <- c(TRUE, TRUE, TRUE, FALSE)
  expect_lt(max(abs(mkt_lerner_ab(s, g, 1.2, Inf, 0.3, 2) -
                      c(0.276470588235294, 0.235294117647059, 0.194117647058824, 0))), 1e-12)
  expect_identical(mkt_lerner_ab(s, g, 1.2, Inf, 0.3, Inf), c(0, 0, 0, 0))
  expect_error(mkt_lerner_ab(s, g, 1.2, Inf, conduct = "bertrand"), "finite sigma_M")
  ## no fringe: sigma_M = Inf, epsilon_F = Inf gives st/epsilon
  expect_lt(max(abs(mkt_lerner_ab(c(0.6, 0.4), c(TRUE, TRUE), 1.2, Inf, 0, Inf) - c(0.5, 1 / 3))), 1e-12)
})

## ===========================================================================================
## Propositions checkable directly
## ===========================================================================================

test_that("P-M4: L_i <= max(1/epsilon, 1/sigma_M) on random test points (MKT-11)", {
  set.seed(505); mx <- -Inf
  for (i in 1:500) {
    n <- sample(2:6, 1); s <- rexp(n); s <- s / sum(s) * runif(1, 0.5, 1); g <- c(rep(TRUE, n - 1), FALSE)
    ee <- runif(1, 0.3, 4); sg <- runif(1, 1.01, 30); kk <- runif(1); eF <- sample(c(0, 2, 10, Inf), 1)
    Lv <- .mkt_lerner_core(s, g, ee, sg, kk, eF)[g]
    mx <- max(mx, max(Lv) - max(1 / ee, 1 / sg))
  }
  expect_lte(mx, 1e-12)
})

test_that("P-M7: identity (3.4b) and HHI bounds on random test points", {
  set.seed(303); mx <- 0; bnd <- TRUE; cvd <- 0
  for (i in 1:300) {
    n <- sample(2:8, 1); Tq <- rexp(n); Pq <- exp(rnorm(n))
    tok <- Tq / sum(Tq); rev <- Pq * Tq / sum(Pq * Tq)
    lhs <- as.numeric(mkt_hhi(rev, "revenue"))
    rhs <- as.numeric(mkt_hhi(tok, "tokens")) * sum((tok^2 / sum(tok^2)) * (Pq / sum(tok * Pq))^2)
    mx <- max(mx, abs(lhs - rhs))
    h <- as.numeric(mkt_hhi(Tq, "tokens"))
    bnd <- bnd && h >= 1 / n - 1e-15 && h <= 1 + 1e-15
    cv2 <- (sd(tok) * sqrt((n - 1) / n) / mean(tok))^2
    cvd <- max(cvd, abs(h - (1 + cv2) / n))
  }
  expect_lt(mx, 1e-14)
  expect_true(bnd)
  expect_lt(cvd, 1e-12)
  ## two providers: equal indices iff P1/P2 in {1, (T2/T1)^2}
  Tq <- c(0.3, 0.7); rho <- (0.7 / 0.3)^2
  rev <- c(rho, 1) * Tq / sum(c(rho, 1) * Tq)
  expect_lt(abs(as.numeric(mkt_hhi(rev, "revenue")) - as.numeric(mkt_hhi(Tq, "tokens"))), 1e-12)
})

test_that("P-M8: pass-through properties at random shares (kappa = 0, sigma_M > max(epsilon, 1))", {
  set.seed(11)
  for (i in 1:50) {
    n <- sample(2:6, 1); s <- rexp(n); s <- s / sum(s); g <- c(rep(TRUE, n - 1), runif(1) < 0.5)
    ee <- runif(1, 1.1, 3); sg <- ee + runif(1, 0.1, 10)
    pt <- mkt_passthrough("ab", s = s, strategic = g, epsilon = ee, sigma_M = sg)
    expect_lt(max(abs(rowSums(pt$rate) - 1)), 1e-12)
    expect_true(all(pt$rate >= -1e-12 & pt$rate <= 1 + 1e-12))
    ev <- eigen(pt$Gamma)$values
    expect_true(all(abs(Im(ev)) < 1e-10) && all(Re(ev) <= 1e-12))
  }
})

test_that("P-M10: Upsilon is decreasing; with kappa = 0 every root is interior", {
  set.seed(404); bad <- 0
  for (i in 1:300) {
    cmi <- sort(runif(3, 0.8, 1.6)); ri <- runif(1, 0.01, 0.2)
    r <- .mkt_sim_period(cmi, ri, 0, 1.2, 2)
    if (r$root) bad <- bad + any(r$s <= 0)
  }
  expect_equal(bad, 0)
  cm <- c(1, 1.04, 1.45); ee <- 3.2
  Ups <- function(P) { sD <- 1 - 0.05 * P^ee; sD * (1 + 2 * 0.6) - (1.2 + (1 - sD) * 2) * sum(1 - cm / P) }
  Pg <- seq(1.45 * (1 + 1e-6), 0.05^(-1 / ee) * (1 - 1e-6), length.out = 200)
  expect_true(all(diff(vapply(Pg, Ups, 0)) < 0))
  expect_error(mkt_sim(n_periods = 2, c_bar = c(5, 5, 5), seed = 1), "period 1: no root")
})

## ===========================================================================================
## Validation (section 2.2)
## ===========================================================================================

test_that("validation of mkt_cournot and mkt_lerner_ab", {
  expect_error(mkt_cournot(5, 0.4, 0.5, 2.5), "whole number")
  expect_error(mkt_cournot(5, 0.4, 0.5, 0), "whole number")
  expect_error(mkt_cournot(0.4, 0.4, 0.5, 4), "d0 > c")
  expect_error(mkt_cournot(5, -1, 0.5, 4), "'d1' must be positive")
  expect_error(mkt_cournot(5, 0.4, 0.5, 4, epsilon = 1), "NULL for linear")
  expect_error(mkt_lerner_ab(c(0.6, 0.6), epsilon = 1.2, sigma_M = 3), "at most 1")
  expect_error(mkt_lerner_ab(c(-0.1, 0.6), epsilon = 1.2, sigma_M = 3), ">= 0")
  expect_error(mkt_lerner_ab(c(0.4, 0.6), c(TRUE, NA), 1.2, 3), "logical")
  expect_error(mkt_lerner_ab(c(0.4, 0.6), c(TRUE, TRUE), 1.2, 3, kappa = 1.5), "kappa")
  expect_error(mkt_lerner_ab(c(0.4, 0.6), c(TRUE, TRUE), 1.2, 3, epsilon_F = -1), "epsilon_F")
  expect_error(mkt_lerner_ab(c(0.4, 0.6), c(TRUE, TRUE), 1.2, 3, L_max = 0), "L_max")
  expect_error(mkt_lerner_ab(c(0.4, 0.6), c(TRUE, TRUE), Inf, 3), "finite")
  expect_warning(mkt_lerner_ab(c(0.4, 0.6), c(TRUE, TRUE), 2, 1.5), "sigma_M <= epsilon")
  ## default strategic: every row strategic
  expect_identical(mkt_lerner_ab(c(0.4, 0.6), epsilon = 2, sigma_M = 3),
                   mkt_lerner_ab(c(0.4, 0.6), c(TRUE, TRUE), 2, 3))
  expect_match(paste(capture.output(print(mkt_cournot(5, 0.4, 0.5, 4))), collapse = " "), "teaching benchmark")
})

test_that("validation of mkt_dominant_fringe, mkt_hhi and mkt_passthrough", {
  expect_error(mkt_dominant_fringe(c(0.5, 0), 1.2, 2), "0 < s <= s_D")
  expect_error(mkt_dominant_fringe(c(0.5, 0.3), 1.2, 2, s_D = 0.4), "0 < s <= s_D")
  expect_error(mkt_dominant_fringe(c(0.5, 0.3), 1.2, 2, s_D = 1.2), "s_D")
  expect_error(mkt_dominant_fringe(c(0.5, 0.3), 1.2, -1), "epsilon_F")
  expect_error(mkt_hhi(c(0.5, 0.5), "spend"), "revenue")
  expect_error(mkt_hhi(c(0, 0), "revenue"), "positive sum")
  expect_error(mkt_hhi(c(0.5, 0.5), "revenue", fringe = c(TRUE, TRUE), fringe_as = "drop"), "no positive share")
  expect_error(mkt_hhi(c(0.5, 0.5), "revenue", fringe = TRUE), "logical")
  expect_error(mkt_passthrough("ab", s = c(0.5, 0.4), epsilon = 1.2, sigma_M = 3), "sum to one")
  expect_error(mkt_passthrough("ab", s = c(0.5, 0.5), epsilon = 1.2, sigma_M = 0.9), "sigma_M > 1")
  expect_warning(mkt_passthrough("ab", s = c(0.5, 0.5), epsilon = 2, sigma_M = 1.5), "not guaranteed")
  expect_error(mkt_passthrough("linear", N = 0), "whole number")
  pt <- mkt_passthrough("ab", s = c(0.5, 0.5), epsilon = 1.2, sigma_M = 3)
  expect_identical(pt, mkt_passthrough("ab", s = c(0.5, 0.5), strategic = c(TRUE, TRUE), epsilon = 1.2, sigma_M = 3))
  expect_match(paste(capture.output(print(pt)), collapse = " "), "own pass-through")
  x <- mkt_dominant_fringe(c(0.35, 0.25), 1.2, 2)
  expect_match(paste(capture.output(print(x)), collapse = " "), "quality-adjusted quantity")
})

test_that("validation of mkt_conduct and mkt_sim", {
  d <- mkt_sim(n_periods = 30, seed = 2)
  expect_error(mkt_conduct(d$L_obs, d$s, d$s_D, 1.2, kappa = 0.3, epsilon_F = 2), "At least one")
  expect_error(mkt_conduct(d$L_obs, d$s[-1], d$s_D, 1.2), "length")
  expect_error(mkt_conduct(d$L_obs, d$s, d$s_D, 1.2, sigma_M = 1.1), "max\\(epsilon, 1\\)")
  expect_error(mkt_conduct(d$L_obs, d$s + 1, d$s_D, 1.2), "0 < s <= s_D <= 1")
  expect_error(mkt_conduct(d$L_obs[1:2], d$s[1:2], d$s_D[1:2], 1.2), "exceed")
  expect_error(mkt_conduct(d$L_obs, d$s, d$s_D, 1.2, cluster = d$period[-1]), "cluster")
  expect_warning(f <- mkt_conduct(d$L_obs + 0.3, d$s, d$s_D, 1.2), "outside")
  expect_false(f$in_bounds)
  expect_error(mkt_sim(N = 2), "length\\(c_bar\\)")
  expect_error(mkt_sim(kappa = 1), "kappa < 1")
  expect_error(mkt_sim(fringe_ratio = c(0.1, 0.05)), "fringe_ratio")
  expect_error(mkt_sim(sd_e = -1), "sd_e")
})

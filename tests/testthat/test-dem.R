# Tests of the dem_ layer against the frozen specification DEM v1.0 (02_Monograph/specs/DEM_v1.0.md).
# One test_that() per test point TP-D01 .. TP-D29, then the cross-checks of section 15 (TP-D-SS with
# sampleSelection, TP-D-PY with the independent Python likelihood) and the interface rules.
# Expected values are those printed in the specification (Appendices B to D). Labels: parameter values and
# fixture rows are test values [cal]; simulated data are [sim]; arithmetic on them [arith]. No number here
# is an estimate from data. Slow test points (multistart fits, Monte Carlo draws) are behind skip_on_cran().

## ---- helpers ---------------------------------------------------------------------------------------------
expect_near <- function(object, expected, tol, label = NULL) {
  a <- as.numeric(object); e <- as.numeric(expected)
  d <- if (length(a) == length(e) && length(a)) max(abs(a - e)) else Inf
  lab <- if (is.null(label)) paste(deparse(substitute(object)), collapse = "") else label
  expect(isTRUE(d <= tol), sprintf("%s: max |difference| = %.3g > tolerance %.3g", lab, d, tol))
  invisible(d)
}
expect_rel <- function(object, expected, tol, label = NULL) {
  a <- as.numeric(object); e <- as.numeric(expected)
  d <- if (length(a) == length(e) && length(a)) max(abs(a - e) / abs(e)) else Inf
  lab <- if (is.null(label)) paste(deparse(substitute(object)), collapse = "") else label
  expect(isTRUE(d <= tol), sprintf("%s: max relative difference = %.3g > tolerance %.3g", lab, d, tol))
  invisible(d)
}
dem_report <- function(...) {                       # optional record of achieved values (not a test)
  f <- Sys.getenv("AINFERECON_DEM_REPORT", "")
  if (nzchar(f)) cat(..., "\n", file = f, append = TRUE, sep = "")
}
.dem_test_cache <- new.env(parent = emptyenv())
cached <- function(key, expr) {
  if (!exists(key, envir = .dem_test_cache, inherits = FALSE)) assign(key, expr, envir = .dem_test_cache)
  get(key, envir = .dem_test_cache, inherits = FALSE)
}

## fixture of TP-D08 (Table 14.2a) and the tail rows of Table 14.2c [cal]
FIX <- data.frame(
  x1   = c(-1.5, -0.8, -0.3, 0.0, 0.2, 0.5, 0.9, 1.3, 1.8, -2.2, 2.5, 0.1),
  ln_P = c(0.4, -0.2, 0.1, 0.6, -0.5, 0.3, -0.1, 0.2, -0.4, 0.8, -0.7, 0.0),
  z1   = c(0.3, -1.1, 0.8, -0.4, 1.5, -0.2, 0.6, -1.7, 0.9, 0.0, 2.1, -0.6),
  d    = c(0, 1, 1, 0, 1, 1, 1, 0, 1, 0, 1, 1),
  y    = c(NA, 12.1, 13.4, NA, 14.2, 11.7, 13.0, NA, 15.3, NA, 12.6, 13.9))
FIX$T <- ifelse(FIX$d == 1, exp(FIX$y), 0)
TAIL <- rbind(FIX[, c("x1", "ln_P", "z1", "d", "y")],
              data.frame(x1 = 0, ln_P = 0, z1 = c(-40, 0, 40, 49.625), d = c(1, 1, 0, 0), y = c(13.5, 13 + 9 * 1.2, NA, NA)))
TAIL$T <- ifelse(TAIL$d == 1, exp(TAIL$y), 0)
B0 <- c(13, -0.8, 0.5); G0 <- c(0.3, -0.6, 0.4, 0.8)
FAMS <- .dem_builtin_names()
MARG <- expand.grid(link = c("probit", "logit"), margin = c("lognormal", "gamma"), stringsAsFactors = FALSE)

th_for <- function(f, mag) {
  fam <- .dem_family(f)
  if (fam$npar == 0L) numeric(0) else fam$tau_inv(if (fam$sign < 0) -mag else mag)
}
tau_sign <- function(f, mag) { fam <- .dem_family(f); if (fam$npar == 0L) 0 else if (fam$sign < 0) -mag else mag }
ll_at <- function(data, f, link = "probit", margin = "lognormal", s = if (margin == "lognormal") 1.2 else 1.5,
                  theta = th_for(f, 0.3), beta = B0, gamma = G0, part = ~ ln_P + x1 + z1) {
  D <- .dem_prepare(T ~ ln_P + x1, part, data)
  m <- .dem_model_mat(D$X, D$Z, D$d, D$y, .dem_family(f), link, margin)
  .dem_ll_obs(list(beta = beta, s = s, gamma = gamma, theta = theta), m)
}
ll_heckman <- function(beta, sigma, gamma, rho, X, Z, d, y) {   # Heckman (1979), written independently
  zg <- drop(Z %*% gamma); ll <- pnorm(-zg, log.p = TRUE); i <- which(d == 1)
  e2 <- (y[i] - drop(X[i, , drop = FALSE] %*% beta)) / sigma
  ll[i] <- dnorm(e2, log = TRUE) - log(sigma) + pnorm((zg[i] + rho * e2) / sqrt(1 - rho^2), log.p = TRUE)
  ll
}
dsg <- function(s, excl = TRUE) list(X = cbind(1, s$ln_P, s$x1),
  Z = if (excl) cbind(1, s$ln_P, s$x1, s$z1) else cbind(1, s$ln_P, s$x1), d = s$d, y = ifelse(s$d == 1, log(s$T), NA))
fit_dem <- function(data, family = "gaussian", part = ~ ln_P + x1 + z1, ...) {
  dem_twopart(T ~ ln_P + x1, part, data = data, family = family, ...)
}

## TP-D02 argument grid (v0.2): two-tailed uniforms built from their logs [cal]
LABS <- c("e^-700", "e^-650", "1e-40", "1e-8", "0.3", "1-1e-8", "1-1e-40", "1-e^-650", "1-e^-700")
dU <- function(lab) switch(lab, "e^-700" = .dem_ua(-700, -exp(-700)), "e^-650" = .dem_ua(-650, -exp(-650)),
  "1e-40" = .dem_ua(log(1e-40), log1p(-1e-40)), "1e-8" = .dem_ua(log(1e-8), log1p(-1e-8)),
  "0.3" = .dem_ua(log(0.3), log1p(-0.3)), "1-1e-8" = .dem_ua(log1p(-1e-8), log(1e-8)),
  "1-1e-40" = .dem_ua(log1p(-1e-40), log(1e-40)), "1-e^-650" = .dem_ua(-exp(-650), -650),
  "1-e^-700" = .dem_ua(-exp(-700), -700))
grid_lh <- function(f, th, labs = LABS) {
  P <- expand.grid(l1 = labs, l2 = labs, stringsAsFactors = FALSE)
  A1 <- lapply(P$l1, dU); A2 <- lapply(P$l2, dU)
  a1 <- list(lu = vapply(A1, `[[`, 0, "lu"), ls = vapply(A1, `[[`, 0, "ls"))
  a2 <- list(lu = vapply(A2, `[[`, 0, "lu"), ls = vapply(A2, `[[`, 0, "ls"))
  o <- .dem_family(f)$log_h(a1, a2, th)
  cbind(P, lh = o$lh, lhc = o$lhc)
}

## =========================================================================================================
## 14.1 Kernel and registry
## =========================================================================================================

test_that("TP-D01: h at four points equals Table 14.1a [cal]", {
  pts <- rbind(c(0.2, 0.7), c(0.9, 0.1), c(0.5, 0.5), c(0.03, 0.97))
  tab <- list(
    gaussian = c(0.077614733790, 0.994051529539, 0.5, 0.000111570623),
    frank = c(0.068171584842, 0.987661242102, 0.5, 0.002385085401),
    clayton = c(0.047667235092, 0.987865574202, 0.437819747121, 0.000300046542),
    clayton90 = c(0.289183938044, 0.690226830340, 0.562180252879, 0.066017338531),
    clayton180 = c(0.111068473625, 0.994136836626, 0.562180252879, 0.000675784784),
    clayton270 = c(0.198922287595, 0.806121349244, 0.437819747121, 0.299742348009),
    gumbel = c(0.093886881417, 0.989641469821, 0.530080521685, 0.001305696169),
    gumbel90 = c(0.214323552481, 0.768861955216, 0.469919478315, 0.253953382009),
    gumbel180 = c(0.064256275449, 0.985932718591, 0.469919478315, 0.000918572114),
    gumbel270 = c(0.264865331008, 0.717777938515, 0.530080521685, 0.124226487006),
    joe = c(0.115353457318, 0.993094067494, 0.571112783569, 0.000943883512),
    joe90 = c(0.185256446540, 0.812116520564, 0.428887216431, 0.316884105676),
    joe180 = c(0.045765554706, 0.985697879119, 0.428887216431, 0.000433500395),
    joe270 = c(0.288494564485, 0.680325769343, 0.571112783569, 0.063123372147))
  for (f in names(tab)) {
    cop <- dem_copula(f, tau = tau_sign(f, 0.4))
    expect_near(cop$h(pts[, 1], pts[, 2]), tab[[f]], 1e-12, label = f)
  }
  expect_near(dem_copula("gaussian", tau = -0.4)$h(pts[, 1], pts[, 2]),
              c(0.254850999224, 0.743116425219, 0.5, 0.168952674691), 1e-12)
  expect_near(dem_copula("frank", tau = -0.4)$h(pts[, 1], pts[, 2]),
              c(0.278745041502, 0.741493011011, 0.5, 0.106716137787), 1e-12)
  expect_near(vapply(c("gaussian", "frank", "clayton", "gumbel", "joe"), function(f) dem_copula(f, tau = 0.4)$theta, 0),
              c(0.587785, 4.161064, 1.333333, 1.666667, 2.219070), 1e-6)
})

test_that("TP-D02: tail-safe kernels are finite on the v0.2 grid and match Tables 14.1b and 14.1c [cal]", {
  out <- list(); k <- 0
  for (f in FAMS[-1]) for (a in c(0.2, 0.8, 0.95)) {
    k <- k + 1; out[[k]] <- cbind(family = f, tau = tau_sign(f, a), grid_lh(f, th_for(f, a)))
  }
  for (f in c("gaussian", "frank")) for (a in c(-0.8, -0.95)) {
    k <- k + 1; out[[k]] <- cbind(family = f, tau = a, grid_lh(f, .dem_family(f)$tau_inv(a)))
  }
  S <- do.call(rbind, out)
  expect_equal(nrow(S), 3726L)
  expect_true(all(is.finite(S$lh) & is.finite(S$lhc)))
  t14c <- c(gaussian = -4.5052008079e+05, frank = -7.7395897640e+02, clayton = -2.7296336438e+04,
            clayton270 = -2.7296336438e+04, clayton90 = -2.7300000000e+04, clayton180 = -2.7300000000e+04,
            gumbel = -1.4127439478e+04, gumbel270 = -1.4127439478e+04, gumbel90 = -1.4124470526e+04,
            gumbel180 = -1.4124470526e+04, joe = -2.7107029792e+04, joe270 = -2.7107029792e+04,
            joe90 = -2.7103373324e+04, joe180 = -2.7103373324e+04)
  for (f in names(t14c)) expect_rel(min(S$lhc[S$family == f & abs(S$tau) == 0.95]), t14c[[f]], 1e-10, label = f)
  inner <- S$l1 %in% LABS[2:8] & S$l2 %in% LABS[2:8]
  t14b <- c(gaussian = -2.5738153838e+04, frank = -6.6529058310e+02, clayton = -5.8478027754e+03,
            clayton270 = -5.8478027754e+03, clayton90 = -5.8500000000e+03, clayton180 = -5.8500000000e+03,
            gumbel = -3.2775111924e+03, gumbel270 = -3.2775111924e+03, gumbel90 = -3.2759078895e+03,
            gumbel180 = -3.2759078895e+03, joe = -5.6990094248e+03, joe270 = -5.6990094248e+03,
            joe90 = -5.6968383495e+03, joe180 = -5.6968383495e+03)
  for (f in names(t14b)) expect_rel(min(S$lhc[S$family == f & abs(S$tau) == 0.8 & inner]), t14b[[f]], 1e-10, label = f)
  ## Frank at the R4a bound (v0.1 kernel: -Inf)
  thF <- .dem_family("frank")$tau_inv(0.95)
  expect_near(thF, 78.319777, 1e-6)
  fr <- .dem_k_frank(dU("1-e^-700"), dU("0.3"), thF)
  expect_rel(fr$lhc, -750.4630434, 1e-10)
  fr2 <- .dem_k_frank(dU("e^-700"), dU("0.3"), -thF)
  expect_rel(fr2$lh, -750.4630434, 1e-10)
  ## DEM-K1 contrast at (1 - e^-650, 0.3), tau_K = 0.8
  for (cs in list(c("clayton", -657.43455786), c("gumbel", -3250.8881494), c("joe", -5695.9976758))) {
    o <- .dem_family(cs[1])$log_h(dU("1-e^-650"), dU("0.3"), th_for(cs[1], 0.8))
    expect_rel(o$lhc, as.numeric(cs[2]), 1e-10, label = cs[1])
  }
  ## near independence: Clayton expansion switch, Gumbel and Joe near theta = 1 (1,944 values), Frank +-5e-9 (162)
  near <- list(); k <- 0
  for (f in FAMS[grepl("clayton|gumbel|joe", FAMS)]) {
    ths <- if (grepl("clayton", f)) c(9e-11, 1.1e-10) else c(1 + 1e-9, 1 + 1e-6)
    for (th in ths) { k <- k + 1; near[[k]] <- grid_lh(f, th) }
  }
  for (th in c(5e-9, -5e-9)) { k <- k + 1; near[[k]] <- grid_lh("frank", th) }
  N <- do.call(rbind, near)
  expect_equal(nrow(N), 1944L + 162L)
  expect_true(all(is.finite(N$lh) & is.finite(N$lhc)))
  ## Frank expansion branch at the TP-D08 (c) row-13 arguments (v1.0, N-D3)
  a1 <- .dem_part_ua(-31.7, "probit"); a2 <- .dem_ua_z(0.5 / 1.2)
  expect_near(.dem_k_frank(a1, a2, 5e-9)$lhc, -506.8212478834, 1e-9)
  expect_near(.dem_k_frank(a1, a2, -5e-9)$lhc, -506.8212478850, 1e-9)
})

test_that("TP-D03: inverse h-functions round-trip; simulated Kendall's tau [cal] [sim]", {
  G3 <- expand.grid(w = c(1e-6, 0.01, 0.3, 0.5, 0.77, 0.99, 1 - 1e-6), u2 = c(1e-6, 0.05, 0.5, 0.95, 1 - 1e-6))
  cases <- c(lapply(FAMS[-1], function(f) list(f, tau_sign(f, 0.4))), list(list("gaussian", -0.4), list("frank", -0.4)))
  for (cs in cases) {
    cop <- dem_copula(cs[[1]], tau = cs[[2]])
    u1 <- cop$hinv(G3$w, G3$u2)
    expect_true(all(u1 >= 0 & u1 <= 1))
    expect_near(cop$h(u1, G3$u2), G3$w, 1e-9, label = cs[[1]])
  }
  for (tt in c(0.9, -0.9, 0.95, -0.95)) {                 # Frank in log space (V2-01, N-D2)
    cop <- dem_copula("frank", tau = tt); u1 <- cop$hinv(G3$w, G3$u2)
    expect_true(all(is.finite(u1) & u1 >= 0 & u1 <= 1))
    expect_near(cop$h(u1, G3$u2), G3$w, 1e-9, label = paste("frank", tt))
  }
  skip_on_cran()
  for (cs in cases) {
    cop <- dem_copula(cs[[1]], tau = cs[[2]])
    set.seed(20261203); u2 <- runif(10000); w <- runif(10000)
    kt <- cor(cop$hinv(w, u2), u2, method = "kendall")
    expect_near(kt, cs[[2]], 0.03, label = cs[[1]])
    if (cs[[1]] == "frank") expect_near(kt, if (cs[[2]] > 0) 0.40416 else -0.41082, 1e-5)
  }
})

test_that("TP-D04: Kendall's tau and its inverse [arith]", {
  joe <- .dem_family("joe"); fr <- .dem_family("frank")
  expect_near(joe$tau(c(1.5, 2, 3, 6)), c(0.219272460477, 0.355065933152, 0.517962498230, 0.722590942440), 1e-10)
  expect_near(joe$tau(2), 2 - pi^2 / 6, 1e-12)
  series <- function(th, K = 2e6) { k <- 1:K; 1 - 4 * sum(1 / (k * (th * k + 2) * (th * (k - 1) + 2))) }
  for (th in c(1.5, 3, 6)) expect_near(joe$tau(th), series(th), 1e-10)
  expect_near(fr$tau(c(-8, -1, 0.5, 2.914, 8, 38)),
              c(-0.602619651551, -0.110018536449, 0.055417254325, 0.299696693099, 0.602619651551, 0.899293446169), 1e-10)
  tg <- c(0.05, 0.3, 0.6, 0.9)
  ref <- list(clayton = c(0.105263, 0.857143, 3, 18), gumbel = c(1.052632, 1.428571, 2.5, 10),
              joe = c(1.091432, 1.772105, 3.826659, 18.738669), frank = c(0.450914, 2.917434, 7.929642, 38.281210),
              gaussian = c(0.078459, 0.453990, 0.809017, 0.987688))
  for (f in names(ref)) {
    fam <- .dem_family(f); th <- vapply(tg, fam$tau_inv, 0)
    expect_near(th, ref[[f]], 1e-6, label = f)
    expect_near(fam$tau(th), tg, 1e-10, label = paste(f, "round trip"))
  }
  expect_near(fr$tau_inv(-0.3), -2.917434, 1e-6)
  expect_near(vapply(c("gaussian", "frank", "clayton", "gumbel", "joe"), function(f) .dem_family(f)$tau_inv(0.95), 0),
              c(0.996917, 78.319777, 38, 20, 38.724328), 1e-6)
  expect_near(.dem_family("clayton90")$tau(.dem_family("clayton90")$tau_inv(-0.4)), -0.4, 1e-12)
})

## RoyAI families copied verbatim from RoyAI-source/R/roy_copula.R and R/roy_dependence.R (the parts used for
## Clayton, Gumbel and Gaussian); RoyAI is not a dependency, the contract is only a list structure.
roy_eps <- 1e-15
roy_clamp01 <- function(x, eps = roy_eps) pmin(pmax(x, eps), 1 - eps)
roy_copula_par <- function(family, tau) {
  tau <- max(min(tau, 0.995), -0.995)
  out <- list(family = family, tau = tau, rot = 0)
  out$theta <- switch(family, gaussian = sin(pi * tau / 2), clayton = 2 * abs(tau) / (1 - abs(tau)),
                      gumbel = 1 / (1 - abs(tau)))
  if (family %in% c("clayton", "gumbel") && tau < 0) out$rot <- 90
  out
}
roy_h_base <- function(v, u, cp) {
  u <- roy_clamp01(u); v <- roy_clamp01(v); th <- cp$theta
  h <- switch(cp$family,
    gaussian = if (abs(th) < 1e-12) v else pnorm((qnorm(v) - th * qnorm(u)) / sqrt(1 - th^2)),
    clayton = if (th < 1e-10) v else exp(-(1 + 1 / th) * log1p(u^th * expm1(-th * log(v)))),
    gumbel = if (th - 1 < 1e-10) v else {
      x <- -log(u); y <- -log(v); A <- (x^th + y^th)^(1 / th)
      exp(-A + (1 - th) * log(A) + (th - 1) * log(x) + x)
    })
  roy_clamp01(h, 1e-300)
}
roy_hfunc <- function(v, u, cp) if (cp$rot == 90) roy_h_base(v, 1 - u, cp) else roy_h_base(v, u, cp)
roy_family <- function(fam) {
  structure(list(name = paste0("roy_", fam), npar = 1L, par_names = "tau",
                 h = function(v, u, theta) roy_hfunc(v, u, roy_copula_par(fam, theta[1])),
                 linkinv = function(eta) tanh(eta), link = function(theta) atanh(theta),
                 start = 0, tau = function(theta) theta[1], cond_mean = NULL), class = "roy_dependence")
}
roy_gaussian <- function() {
  structure(list(name = "roy_gaussian", npar = 1L, par_names = "rho",
                 h = function(v, u, theta) { rho <- theta[1]; pnorm((qnorm(v) - rho * qnorm(u)) / sqrt(1 - rho^2)) },
                 linkinv = function(eta) tanh(eta), link = function(theta) atanh(theta), start = 0,
                 tau = function(theta) 2 / pi * asin(theta),
                 cond_mean = function(c, theta, select = TRUE) {
                   if (select) theta * dnorm(c) / pnorm(c) else -theta * dnorm(c) / pnorm(-c)
                 }), class = "roy_dependence")
}

test_that("TP-D05: RoyAI families register unchanged; RoyAI's 90 degrees is DEM's 270 [cal]", {
  rc <- ie_register_copula(roy_family("clayton"), overwrite = TRUE)
  rg <- ie_register_copula(roy_family("gumbel"), overwrite = TRUE)
  rn <- ie_register_copula(roy_gaussian(), overwrite = TRUE)
  expect_identical(rc$origin, "RoyAI")
  expect_false(rc$tail_safe)
  reg <- ie_copulas()
  expect_true(all(c("roy_clayton", "roy_gumbel", "roy_gaussian") %in% reg$name))
  expect_false(reg$tail_safe[reg$name == "roy_clayton"])
  G5 <- expand.grid(v = c(0.05, 0.2, 0.5, 0.8, 0.95), u = c(0.05, 0.3, 0.6, 0.9))
  for (b in c("clayton", "gumbel")) {
    rf <- .dem_family(paste0("roy_", b))
    pos <- dem_copula(b, tau = 0.4); neg <- dem_copula(paste0(b, "270"), tau = -0.4)
    expect_near(rf$h(G5$v, G5$u, 0.4), pos$h(G5$v, G5$u), 1e-12, label = b)
    expect_near(rf$h(G5$v, G5$u, -0.4), neg$h(G5$v, G5$u), 1e-12, label = paste(b, "270"))
    d90 <- max(abs(rf$h(G5$v, G5$u, -0.4) - dem_copula(paste0(b, "90"), tau = -0.4)$h(G5$v, G5$u)))
    expect_near(d90, if (b == "clayton") 0.408 else 0.211, 5e-4, label = paste(b, "90"))
  }
  expect_near(.dem_family("roy_gaussian")$h(G5$v, G5$u, 0.5), dem_copula("gaussian", theta = 0.5)$h(G5$v, G5$u), 1e-12)
  ## a family object passed directly is used (already registered under its name)
  expect_identical(.dem_family(roy_gaussian())$name, "roy_gaussian")
})

test_that("TP-D06: registry defaults (bisection, tau_inv) and validation [cal]", {
  G6 <- expand.grid(w = c(0.01, 0.3, 0.5, 0.9, 0.999), u2 = c(0.02, 0.5, 0.98))
  G3 <- expand.grid(w = c(1e-6, 0.01, 0.3, 0.5, 0.77, 0.99, 1 - 1e-6), u2 = c(1e-6, 0.05, 0.5, 0.95, 1 - 1e-6))
  strip <- function(f, drop, name) {
    cp <- unclass(.dem_family(f)); for (x in drop) cp[x] <- list(NULL)
    cp$name <- name; cp$origin <- NULL; cp$tail_safe <- NULL
    structure(cp, class = "ie_copula")
  }
  for (f in c("gaussian", "frank", "clayton", "clayton90", "clayton180", "clayton270")) {
    th <- th_for(f, 0.5); ref <- .dem_family(f)
    u <- ie_register_copula(strip(f, "hinv", paste0("nohinv_", f)), overwrite = TRUE)
    expect_identical(u$origin, "user")
    expect_near(u$hinv(G6$w, G6$u2, th), ref$hinv(G6$w, G6$u2, th), 1e-12, label = paste(f, "TP-D06 grid"))
    expect_near(u$hinv(G3$w, G3$u2, th), ref$hinv(G3$w, G3$u2, th), 1e-10, label = paste(f, "TP-D03 grid"))
  }
  ## (b) validation
  bad <- strip("clayton", "h", "bad_no_h")
  expect_error(ie_register_copula(bad), "missing the required")
  expect_error(ie_register_copula(.dem_family("gaussian")), "already registered")
  sw <- strip("clayton", c("hinv", "log_h"), "swapped_clayton")
  hc <- .dem_family("clayton")$h
  sw$h <- function(v, u, theta) hc(u, v, theta)
  expect_error(ie_register_copula(sw), "swapped")
  expect_error(ie_register_copula(list(name = "x")), "ie_copula")
  ## (c) the link-scale default for a missing tau_inv (tol = 1e-14, N-D1)
  for (b in c("gaussian", "frank", "clayton", "gumbel", "joe")) {
    u <- ie_register_copula(strip(b, "tau_inv", paste0("notauinv_", b)), overwrite = TRUE)
    for (t in c(0.05, 0.4, 0.9)) expect_rel(u$tau_inv(t), .dem_family(b)$tau_inv(t), 1e-10, label = paste(b, t))
  }
  rt <- ie_register_copula(roy_family("clayton"), overwrite = TRUE)
  expect_near(rt$tau_inv(-0.4), -0.4, 1e-10)
  ## the built-in families pass the validation of section 3.6
  for (f in FAMS) expect_true(.dem_validate(.dem_family(f)))
})

## =========================================================================================================
## 14.2 Likelihood
## =========================================================================================================

test_that("TP-D07: the likelihood is normalised (P-D1); the swapped conditioning is not [cal]", {
  tot <- function(f, link, margin, zg, swapped = FALSE) {
    fam <- .dem_family(f); th <- th_for(f, 0.5); a1 <- .dem_part_ua(zg, link)
    famS <- if (swapped) .dem_family(switch(f, clayton90 = "clayton270", clayton270 = "clayton90",
      gumbel90 = "gumbel270", gumbel270 = "gumbel90", joe90 = "joe270", joe270 = "joe90", f)) else fam
    lhc <- function(a2) {
      a1r <- .dem_rep_ua(a1, length(a2$lu))
      if (!swapped) fam$log_h(a1r, a2, th)$lhc else famS$log_h(a2, a1r, th)$lhc
    }
    I <- if (margin == "lognormal") {
      integrate(function(e) exp(dnorm(e, log = TRUE) + lhc(.dem_ua_z(e))), -Inf, Inf,
                rel.tol = 1e-12, abs.tol = 0, subdivisions = 2000L)$value
    } else {
      nu <- 1.5
      integrate(function(w) exp(dgamma(w, nu, rate = nu, log = TRUE) +
        lhc(.dem_ua(pgamma(w, nu, rate = nu, log.p = TRUE), pgamma(w, nu, rate = nu, lower.tail = FALSE, log.p = TRUE)))),
        0, Inf, rel.tol = 1e-12, abs.tol = 0, subdivisions = 2000L)$value
    }
    exp(a1$lu) + I
  }
  dev <- 0; sw <- list()
  for (f in FAMS) for (i in seq_len(nrow(MARG))) for (zg in c(-1.2, 0.4)) {
    dev <- max(dev, abs(tot(f, MARG$link[i], MARG$margin[i], zg) - 1))
    sw[[f]] <- max(sw[[f]], abs(tot(f, MARG$link[i], MARG$margin[i], zg, TRUE) - 1))
  }
  expect_lte(dev, 1e-10)
  ref <- c(clayton = 0.6035, clayton90 = 0.1091, clayton180 = 0.6892, clayton270 = 0.1664, frank = 0.6523,
           gaussian = 0.6407, gumbel = 0.6579, gumbel90 = 0.1493, gumbel180 = 0.6205, gumbel270 = 0.1126,
           independence = 0.3849, joe = 0.6931, joe90 = 0.1707, joe180 = 0.5991, joe270 = 0.1083)
  for (f in names(ref)) {
    expect_gt(sw[[f]], 0.05)
    expect_near(sw[[f]], ref[[f]], 5e-5, label = f)
  }
})

test_that("TP-D08: fixture log-likelihoods, tail rows and row order [cal]", {
  t14b <- rbind(
    independence = c(-17.01936785137, -17.03910770342, -17.59439085150, -17.61413070355),
    gaussian = c(-17.64685771961, -17.23866109303, -18.10458403159, -17.60592536906),
    frank = c(-17.79224458452, -17.45228591510, -18.22395256687, -17.81784962830),
    clayton = c(-17.41867405979, -17.15433830025, -18.04562373083, -17.65707048861),
    clayton90 = c(-17.14212017275, -17.55986055610, -17.71621132568, -18.20101957924),
    clayton180 = c(-17.96017317703, -17.43730629366, -18.28130503665, -17.65356066152),
    clayton270 = c(-16.67411297006, -18.13644453532, -17.28942315959, -19.57710688753),
    gumbel = c(-17.78968273169, -17.35435609251, -18.18675143460, -17.66054914025),
    gumbel90 = c(-16.77250653072, -17.91692657359, -17.37629471628, -19.15379481955),
    gumbel180 = c(-17.52189077177, -17.21259938758, -18.09198931396, -17.66528645157),
    gumbel270 = c(-17.05675435026, -17.67572137830, -17.62727081885, -18.42893186533),
    joe = c(-17.97802961704, -17.46250722803, -18.29113724980, -17.66589114706),
    joe90 = c(-16.65605359936, -18.19206777754, -17.24775996232, -19.84439002805),
    joe180 = c(-17.40744162812, -17.16753460722, -18.06672638761, -17.67960608114),
    joe270 = c(-17.19879597166, -17.57703499056, -17.73056459847, -18.16140467509))
  combos <- list(c("probit", "lognormal"), c("probit", "gamma"), c("logit", "lognormal"), c("logit", "gamma"))
  perm <- c(7, 2, 11, 4, 9, 1, 12, 5, 3, 10, 6, 8)
  for (f in rownames(t14b)) for (j in 1:4) {
    ll <- ll_at(FIX, f, combos[[j]][1], combos[[j]][2])
    expect_near(sum(ll), t14b[f, j], 1e-10, label = paste(f, combos[[j]][1], combos[[j]][2]))
    llp <- ll_at(FIX[perm, ], f, combos[[j]][1], combos[[j]][2])   # (d) rows permuted
    expect_near(sum(llp), sum(ll), 1e-12, label = paste("permuted", f))
  }
  expect_near(ll_at(FIX, "gaussian"), c(-0.481410161588481, -3.340698047769324, -1.379780552837698, -0.433822465578275,
    -1.279469214538412, -2.737811474137292, -1.339188722258820, -0.293870400277818, -1.509939402297496,
    -0.156153700809633, -2.799134145071406, -1.895579432448131), 1e-12)
  expect_near(ll_at(FIX, "joe270", "logit", "gamma"), c(-0.554355244468527, -2.162775622379169, -1.768720887674576,
    -0.521089613865937, -1.473824208311746, -1.919630885191220, -1.179799361596087, -0.416636695888239,
    -2.292190179085665, -0.297475814557990, -2.755921513009126, -2.818984649066025), 1e-12)
  ## (c) Table 14.2c: |tau_K| = 0.6, probit / lognormal
  t14c <- rbind(independence = c(-508.0093135, -42.08267025), gaussian = c(-1429.6101194, -41.60126009),
    frank = c(-508.6222212, -41.60837593), clayton = c(-507.8625787, -41.62280408),
    clayton90 = c(-2026.8203111, -43.52690074), clayton180 = c(-2024.1396730, -41.60126009),
    clayton270 = c(-509.8730573, -169.36911485), gumbel = c(-1266.2990655, -41.60126009),
    gumbel90 = c(-518.2641527, -106.42834045), gumbel180 = c(-516.1481663, -41.60149097),
    gumbel270 = c(-1268.4085267, -48.24455978), joe = c(-1936.7718168, -41.60126009),
    joe90 = c(-509.7295712, -162.22912351), joe180 = c(-507.8352588, -41.62676423),
    joe270 = c(-1939.2716150, -43.44345257))
  for (f in rownames(t14c)) {
    ll <- ll_at(TAIL, f, theta = th_for(f, 0.6))
    expect_true(all(is.finite(ll)))
    expect_near(ll[13], t14c[f, 1], 1e-7, label = paste(f, "row 13"))
    expect_near(ll[14], t14c[f, 2], 1e-8, label = paste(f, "row 14"))
    expect_near(ll[15], -526.039962, 1e-6); expect_near(ll[16], -804.608442, 1e-6)   # never clamped (D-09)
  }
  ## the plain path: a copy of clayton without log_h is not tail-safe and gives -Inf in row 13
  cp <- unclass(.dem_family("clayton")); cp$log_h <- NULL; cp$hinv <- NULL; cp$name <- "plain_clayton"
  cp$origin <- NULL; cp$tail_safe <- NULL
  ie_register_copula(structure(cp, class = "ie_copula"), overwrite = TRUE)
  expect_message(llp <- ll_at(TAIL, "plain_clayton", theta = th_for("clayton", 0.6)), "not tail-safe")
  expect_identical(llp[13], -Inf)
  ## RoyAI's Clayton registered unchanged clamps its arguments: finite but wrong (D-08)
  ie_register_copula(roy_family("clayton"), overwrite = TRUE)
  llr <- suppressMessages(ll_at(TAIL, "roy_clayton", theta = 0.6))
  lf13 <- dnorm(0.5 / 1.2, log = TRUE) - log(1.2)
  expect_near(llr[13] - lf13, -34.4342, 1e-4)
  expect_near(ll_at(TAIL, "clayton", theta = th_for("clayton", 0.6))[13] - lf13, -506.6745, 1e-4)
})

test_that("TP-D09: the Gaussian copula with probit / lognormal margins is Heckman's likelihood [cal] [sim]", {
  rho <- sin(0.15 * pi)
  D <- dsg(FIX)
  a <- ll_at(FIX, "gaussian", theta = rho); b <- ll_heckman(B0, 1.2, G0, rho, D$X, D$Z, D$d, D$y)
  expect_near(sum(a), -17.646857719613, 1e-11); expect_near(a, b, 1e-12)
  ie_register_copula(roy_gaussian(), overwrite = TRUE)                 # the plain path through the RoyAI contract
  expect_near(suppressMessages(ll_at(FIX, "roy_gaussian", theta = rho)), b, 1e-12)
  sim <- dem_sim(2000, "gaussian", tau = 0.3, seed = 20261203)$data
  Ds <- dsg(sim)
  expect_equal(sum(sim$d), 1167L)
  as <- ll_at(sim, "gaussian", theta = rho); bs <- ll_heckman(B0, 1.2, G0, rho, Ds$X, Ds$Z, Ds$d, Ds$y)
  expect_near(sum(as), -2778.6928924762, 1e-9); expect_near(as, bs, 1e-11)
  Dt <- dsg(TAIL)
  at <- ll_at(TAIL, "gaussian", theta = rho)
  expect_near(at[13:15], c(-631.0306913707, -41.6012605174, -526.0399619836), 1e-9)
  expect_near(at, ll_heckman(B0, 1.2, G0, rho, Dt$X, Dt$Z, Dt$d, Dt$y), 1e-11)
  ## (b) the joint MLE (generic copula path, numerical gradient, 8 starts) equals an independent Heckman ML
  skip_on_cran()
  fit <- cached("tpd09", fit_dem(sim))
  hk_negll <- function(q) -sum(ll_heckman(q[1:3], exp(q[4]), q[5:8], tanh(q[9]), Ds$X, Ds$Z, Ds$d, Ds$y))
  hk_grad <- function(q) {                                   # analytic score
    b <- q[1:3]; s <- exp(q[4]); g <- q[5:8]; r <- tanh(q[9]); X <- Ds$X; Z <- Ds$Z; d <- Ds$d
    zg <- drop(Z %*% g); i0 <- d == 0; lam0 <- exp(dnorm(-zg[i0], log = TRUE) - pnorm(-zg[i0], log.p = TRUE))
    gg <- -colSums(lam0 * Z[i0, , drop = FALSE])
    i1 <- d == 1; e <- (Ds$y[i1] - drop(X[i1, ] %*% b)) / s; q1 <- sqrt(1 - r^2); A <- (zg[i1] + r * e) / q1
    lam <- exp(dnorm(A, log = TRUE) - pnorm(A, log.p = TRUE))
    gb <- colSums((e - lam * r / q1) / s * X[i1, , drop = FALSE]); gs <- sum(e^2 - 1 - lam * r * e / q1)
    gg <- gg + colSums(lam / q1 * Z[i1, , drop = FALSE]); gr <- sum(lam * (e + r * zg[i1]) / q1)
    -c(gb, gs, gg, gr)
  }
  st <- c(lm.fit(Ds$X[Ds$d == 1, ], Ds$y[Ds$d == 1])$coefficients, log(sd(Ds$y[Ds$d == 1])),
          glm.fit(Ds$Z, Ds$d, family = binomial("probit"))$coefficients, 0)
  hk <- optim(st, hk_negll, hk_grad, method = "BFGS", control = list(maxit = 5000, reltol = 1e-15))
  hk_par <- c(hk$par[1:3], exp(hk$par[4]), hk$par[5:8], tanh(hk$par[9]))
  cf <- coef(fit)
  dem_par <- cf[c(1:4, 5:8, 9)]
  expect_true(fit$regular); expect_true(all(fit$runs$regular))
  expect_lte(diff(range(fit$runs$loglik)), 1e-8)
  expect_near(fit$loglik, -hk$value, 1e-8)
  expect_near(fit$loglik, -2775.3878927930, 1e-8)
  d_par <- expect_near(dem_par, hk_par, 1e-6)
  expect_near(dem_par, c(12.98456664, -0.7627888604, 0.5141238598, 1.184574519, 0.2847365287, -0.6764740528,
                         0.3750160566, 0.8641576102, 0.4491231064), 1e-6)
  H <- numDeriv::jacobian(function(q) -hk_grad(q), hk$par)
  se_hk <- sqrt(diag(solve(-H)))[c(1:3, 5:8)]
  se_dem <- sqrt(diag(vcov(fit, "hessian")))[c(1:3, 5:8)]
  d_se <- expect_rel(se_dem, se_hk, 1e-5)
  expect_near(se_dem, c(0.057941173, 0.070958526, 0.035659377, 0.032953359, 0.067804627, 0.034368788, 0.039986017), 1e-7)
  dem_report("TP-D09 (b): max |DEM - Heckman| natural parameters ", format(d_par, digits = 3),
             "; |dLL| ", format(abs(fit$loglik + hk$value), digits = 3), "; max relative SE difference ", format(d_se, digits = 3))
})

test_that("TP-D10: the independence family is the classical two-part model (P-D4) [cal] [sim]", {
  D <- dsg(FIX); zg <- drop(D$Z %*% G0); i <- FIX$d == 1; xb <- drop(D$X[i, ] %*% B0)
  for (j in seq_len(nrow(MARG))) {
    lk <- MARG$link[j]; mg <- MARG$margin[j]; F1 <- if (lk == "probit") pnorm else plogis
    bin <- sum(FIX$d * log(F1(zg)) + (1 - FIX$d) * log(F1(-zg)))
    dens <- if (mg == "lognormal") sum(dnorm(FIX$y[i], xb, 1.2, log = TRUE)) else
      sum(dgamma(FIX$T[i], shape = 1.5, rate = 1.5 / exp(xb), log = TRUE) + FIX$y[i])
    expect_near(sum(ll_at(FIX, "independence", lk, mg)), bin + dens, 1e-12)
  }
  skip_on_cran()
  ref <- c("probit/lognormal" = -2945.99240296, "probit/gamma" = -2601.65199694,
           "logit/lognormal" = -2948.28626659, "logit/gamma" = -2603.94586056)
  for (j in seq_len(nrow(MARG))) {
    lk <- MARG$link[j]; mg <- MARG$margin[j]
    sim <- dem_sim(2000, "independence", int_margin = mg, seed = 20261204)$data
    f <- fit_dem(sim, "independence", part_link = lk, int_margin = mg)
    g <- glm(d ~ ln_P + x1 + z1, family = binomial(lk), data = sim); ip <- sim$d == 1
    if (mg == "lognormal") {
      l <- lm(log(T) ~ ln_P + x1, data = sim[ip, ]); b <- coef(l); s <- sqrt(mean(residuals(l)^2))
      ll_ref <- as.numeric(logLik(g)) + sum(dnorm(log(sim$T[ip]), fitted(l), s, log = TRUE))
      sh <- coef(f)[["sigma_u"]]
    } else {
      gm <- glm(T ~ ln_P + x1, family = Gamma("log"), data = sim[ip, ]); b <- coef(gm); mu <- fitted(gm); Ti <- sim$T[ip]
      s <- uniroot(function(nu) sum(log(nu) + 1 - digamma(nu) + log(Ti / mu) - Ti / mu), c(1e-3, 1e3), tol = 1e-14)$root
      ll_ref <- as.numeric(logLik(g)) + sum(dgamma(Ti, s, rate = s / mu, log = TRUE) + log(Ti))
      sh <- coef(f)[["shape"]]
    }
    nm <- paste(lk, mg, sep = "/")
    expect_near(f$loglik, ref[[nm]], 1e-8, label = nm)
    expect_near(f$loglik, ll_ref, 1e-8, label = nm)
    expect_near(coef(f)[paste0("gamma:", c("(Intercept)", "ln_P", "x1", "z1"))], coef(g), 1e-6, label = nm)
    expect_near(coef(f)[paste0("beta:", c("(Intercept)", "ln_P", "x1"))], b, 1e-6, label = nm)
    expect_near(sh, s, 1e-8, label = nm)
  }
})

test_that("TP-D11: Pr(d = 1 | e_2) is monotone in the sign of tau_K (P-D2) [cal]", {
  eg <- c(-4, -2, 0, 2, 4)
  for (f in FAMS) {
    fam <- .dem_family(f); a1 <- .dem_rep_ua(.dem_part_ua(0.3, "probit"), 5)
    pr <- exp(fam$log_h(a1, .dem_ua_z(eg), th_for(f, 0.4))$lhc)
    s <- if (fam$npar == 0L) 0 else fam$sign
    if (fam$base %in% c("gaussian", "frank")) s <- 1
    if (s > 0) expect_true(all(diff(pr) > 0), label = f)
    if (s < 0) expect_true(all(diff(pr) < 0), label = f)
    if (s == 0) expect_near(pr, rep(0.617911, 5), 1e-6)
    if (f == "gaussian") expect_near(pr, c(0.005617, 0.139567, 0.644614, 0.965917, 0.999475), 1e-6)
    if (f == "clayton") expect_near(pr, c(0.000005, 0.028741, 0.711461, 0.889889, 0.894057), 1e-6)
    if (f == "joe90") expect_near(pr, c(0.881748, 0.878766, 0.723814, 0.028273, 0.000009), 1e-6)
  }
})

## =========================================================================================================
## 14.3 Numerics, identification and variance
## =========================================================================================================

test_that("TP-D12: boundary rule for a one-signed family at independence; Frank multistart [sim]", {
  skip_on_cran()
  simB <- dem_sim(2000, "clayton90", tau = -0.3, seed = 20261205)$data
  expect_warning(fb <- suppressMessages(fit_dem(simB, "clayton")), "independence boundary")
  expect_true(fb$flags$boundary)
  expect_identical(fb$family$name, "clayton")
  expect_near(fb$loglik, -2878.72688941, 1e-6)
  expect_equal(unname(fb$lr_indep), c(0, 1))
  expect_true(all(!fb$runs_family$regular))
  expect_true(all(!fb$runs_family$R3c) && all(!fb$runs_family$R4b))
  expect_lte(max(abs(fb$runs_family$tau_K)), 1e-6)
  expect_equal(unname(coef(fb)[c("theta", "tau_K")]), c(0, 0))
  expect_true(is.na(vcov(fb)["theta", "theta"]))
  fr <- fit_dem(simB, "clayton90")
  expect_true(fr$regular)
  expect_near(fr$loglik, -2860.37000106, 1e-6); expect_near(coef(fr)[["tau_K"]], -0.28047, 1e-5)
  simF <- dem_sim(2000, "frank", tau = 0.5, seed = 20261206)$data
  ff <- fit_dem(simF, "frank")
  expect_true(all(ff$runs$regular))
  expect_near(ff$loglik, -2780.694463, 1e-6); expect_near(coef(ff)[["tau_K"]], 0.496881, 1e-5)
})

test_that("TP-D13: exclusion restriction, W-EXCL and both variances [sim]", {
  skip_on_cran()
  s1 <- dem_sim(2000, "gaussian", tau = 0.3, exclusion = TRUE, seed = 20261207)$data
  s0 <- dem_sim(2000, "gaussian", tau = 0.3, exclusion = FALSE, seed = 20261207)$data
  expect_no_warning(f1 <- fit_dem(s1))
  expect_warning(f0 <- fit_dem(s0, part = ~ ln_P + x1), "No variable of the participation equation")
  expect_identical(f1$identification, "exclusion restriction"); expect_identical(f0$identification, "functional form")
  for (f in list(f1, f0)) { expect_true(all(f$runs$regular)); expect_lte(diff(range(f$runs$loglik)), 1e-6) }
  se <- function(f, v) sqrt(diag(vcov(f, v)))
  expect_near(c(coef(f1)[["theta"]], coef(f1)[["beta:ln_P"]], f1$loglik), c(0.47816, -0.78292, -2783.151514), 1e-4)
  expect_near(c(se(f1, "hessian")[["theta"]], se(f1, "sandwich")[["theta"]], se(f1, "hessian")[["beta:ln_P"]],
                se(f1, "sandwich")[["beta:ln_P"]]), c(0.067682, 0.070471, 0.074614, 0.076405), 1e-5)
  expect_near(c(coef(f0)[["theta"]], coef(f0)[["beta:ln_P"]], f0$loglik), c(-0.06464, -0.59310, -3052.112887), 1e-4)
  expect_near(c(se(f0, "hessian")[["theta"]], se(f0, "sandwich")[["theta"]], se(f0, "hessian")[["beta:ln_P"]],
                se(f0, "sandwich")[["beta:ln_P"]]), c(0.346034, 0.200497, 0.156353, 0.106316), 1e-5)
  expect_near(se(f0, "hessian")[["theta"]] / se(f1, "hessian")[["theta"]], 5.1126, 1e-3)
  expect_near(se(f0, "sandwich")[["theta"]] / se(f1, "sandwich")[["theta"]], 2.8451, 1e-3)
})

test_that("TP-D14: the four variances; cluster variance equals sandwich::vcovCL (P-D16) [sim]", {
  skip_on_cran()
  simC <- dem_sim(2000, "independence", n_clusters = 100, seed = 20261208)$data
  fl <- fit_dem(simC, "independence", part_link = "logit", cluster = "cluster")
  fp <- fit_dem(simC, "independence", part_link = "probit", cluster = "cluster")
  expect_identical(fl$vcov_type, "cluster")
  ig <- paste0("gamma:", c("(Intercept)", "ln_P", "x1", "z1")); ib <- paste0("beta:", c("(Intercept)", "ln_P", "x1"))
  expect_near(sqrt(diag(vcov(fl, "cluster")[ig, ig])), c(0.064613, 0.096823, 0.062628, 0.070669), 1e-6)
  expect_near(sqrt(diag(vcov(fl, "cluster")[ib, ib])), c(0.059524, 0.065732, 0.035442), 1e-6)
  skip_if_not_installed("sandwich")
  ip <- simC$d == 1
  for (lk in c("logit", "probit")) {
    f <- if (lk == "logit") fl else fp
    g <- glm(d ~ ln_P + x1 + z1, family = binomial(lk), data = simC)
    Vg <- sandwich::vcovCL(g, cluster = simC$cluster, type = "HC0", cadjust = TRUE)
    Vg1 <- sandwich::vcovCL(g, cluster = seq_len(nrow(simC)), type = "HC0", cadjust = TRUE)
    rc <- max(abs(sqrt(diag(vcov(f, "cluster")[ig, ig])) / sqrt(diag(Vg)) - 1))
    rs <- max(abs(sqrt(diag(vcov(f, "sandwich")[ig, ig])) / sqrt(diag(Vg1)) - 1))
    if (lk == "logit") {
      expect_lte(rc, 1e-6); expect_lte(rs, 1e-6)
      expect_lte(max(abs(vcov(f, "cluster")[ig, ig] - Vg)), 1e-8)
      l <- lm(log(T) ~ ln_P + x1, data = simC[ip, ])
      Vb <- sandwich::vcovCL(l, cluster = simC$cluster[ip], type = "HC0", cadjust = TRUE)
      expect_lte(max(abs(sqrt(diag(vcov(f, "cluster")[ib, ib])) / sqrt(diag(Vb)) - 1)), 1e-6)
    } else {
      expect_near(rc, 2.42e-3, 1e-4); expect_near(rs, 3.07e-3, 1e-4)     # observed against expected information
    }
  }
  simV <- dem_sim(2000, "gaussian", tau = 0.3, n_clusters = 100, seed = 20261209)$data
  fv <- fit_dem(simV, cluster = "cluster")
  t143 <- rbind(c(13.026791, 0.0686645, 0.0685365, 0.0689321, 0.0839939), c(-0.796801, 0.0804351, 0.0792999, 0.0820923, 0.0898611),
    c(0.502742, 0.0413431, 0.0424360, 0.0404583, 0.0459445), c(1.265666, 0.0315549, 0.0312420, 0.0320521, 0.0339988),
    c(0.220420, 0.0325802, 0.0325241, 0.0326599, 0.0419205), c(-0.659519, 0.0686062, 0.0693043, 0.0679978, 0.0616849),
    c(0.408757, 0.0349432, 0.0363500, 0.0336633, 0.0363601), c(0.836603, 0.0400930, 0.0406337, 0.0396061, 0.0398727),
    c(0.415410, 0.0745572, 0.0757423, 0.0736116, 0.0777352), c(0.272724, 0.0521798, 0.0530092, 0.0515181, 0.0544040))
  expect_rel(coef(fv), t143[, 1], 1e-4)
  for (j in 1:4) expect_rel(sqrt(diag(vcov(fv, c("hessian", "opg", "sandwich", "cluster")[j]))), t143[, j + 1], 1e-4,
                            label = c("hessian", "opg", "sandwich", "cluster")[j])
})

## =========================================================================================================
## 14.4 Random intercept
## =========================================================================================================

test_that("TP-D15: Gauss-Hermite nodes; random-intercept likelihood by adaptive quadrature [cal] [sim]", {
  for (nq in c(3, 7, 15, 25)) expect_near(sum(.dem_gh_nodes(nq)$w), sqrt(pi), 1e-13)
  if (requireNamespace("statmod", quietly = TRUE)) {
    for (nq in c(3, 7, 15, 25)) {
      a <- .dem_gh_nodes(nq); b <- statmod::gauss.quad(nq, "hermite")
      expect_near(a$x, b$nodes, 1e-13); expect_near(a$w, b$weights, 1e-13)
    }
  }
  sim <- dem_sim(200, "gaussian", tau = 0.3, n_clusters = 40, seed = 20261210)$data
  D <- .dem_prepare(T ~ ln_P + x1, ~ ln_P + x1 + z1, sim, cluster = "cluster")
  mk <- function(f, cl, link = "probit", margin = "lognormal", data = D)
    .dem_model_mat(data$X, data$Z, data$d, data$y, .dem_family(f), link, margin, cl = cl, re = TRUE, nq = 7)
  ## (b) sigma_mu = 1e-8 gives the likelihood without the random intercept
  ref_b <- c(gaussian = -312.749667163485, clayton = -321.966284939868, joe270 = -330.892132225055)
  for (f in names(ref_b)) {
    m <- mk(f, D$cluster)
    p <- list(beta = B0, s = 1.2, gamma = G0, theta = th_for(f, 0.3), sigma_mu = 1e-8, gamma_mu = 0.6)
    a <- sum(.dem_re_ll(p, m)); b <- sum(.dem_ll_obs(p, m))
    expect_near(a, b, 1e-9, label = f); expect_near(a, ref_b[[f]], 1e-9, label = f)
  }
  ## (c) singleton clusters: exact Heckman likelihood with composite parameters (P-D13)
  rho <- sin(0.15 * pi); p <- list(beta = B0, s = 1.2, gamma = G0, theta = rho, sigma_mu = 0.5, gamma_mu = 0.6)
  S <- sqrt(1.2^2 + 0.25); V <- 1 + 0.36 * 0.25; rs <- (0.6 * 0.25 + rho * 1.2) / (sqrt(V) * S)
  expect_near(c(S, sqrt(V), rs), c(1.3, 1.0440306509, 0.5119129103), 1e-10)
  Dd <- dsg(sim)
  exact <- sum(ll_heckman(B0, S, G0 / sqrt(V), rs, Dd$X, Dd$Z, Dd$d, Dd$y))
  expect_near(exact, -310.688103519495, 1e-9)
  m1 <- mk("gaussian", seq_len(nrow(sim)))
  ad <- c(`1` = -310.693119691716, `3` = -310.688280199816, `5` = -310.688103588030, `7` = -310.688103519492)
  na <- c(`1` = -312.749667163485, `3` = -310.679624357167, `5` = -310.688172653748, `7` = -310.688103382689)
  ## reference values to 1e-8, except the one-node adaptive value (a Laplace approximation at a numerically
  ## found mode), which is checked to 1e-6 (relative 3e-9): it differed by 1.1e-7 (macOS) and 2.3e-7 (Ubuntu)
  ## from the Windows reference in GitHub Actions, 5 Dec 2026, while the other values agreed to 1e-8
  for (nq in c(1, 3, 5, 7)) {
    expect_near(sum(.dem_re_ll(p, m1, nq = nq)), ad[[as.character(nq)]], if (nq == 1) 1e-6 else 1e-8,
                label = paste("adaptive", nq))
    expect_near(sum(.dem_re_ll(p, m1, nq = nq, adaptive = FALSE)), na[[as.character(nq)]], 1e-8, label = paste("non-adaptive", nq))
  }
  ## (d) clusters of five against stats::integrate
  ref_d <- list(list("gaussian", "probit", "lognormal", -300.5264583777, -1.89e-11, 0),
                list("clayton", "logit", "gamma", -261.6411911655, 5.73e-5, -3.82e-9),
                list("joe270", "probit", "gamma", -287.3535051446, 2.19e-4, -5.98e-7))
  for (cs in ref_d) {
    f <- cs[[1]]
    simk <- dem_sim(200, f, tau = tau_sign(f, 0.3), part_link = cs[[2]], int_margin = cs[[3]], n_clusters = 40,
                    seed = 20261211)$data
    Dk <- .dem_prepare(T ~ ln_P + x1, ~ ln_P + x1 + z1, simk, cluster = "cluster")
    mkk <- mk(f, Dk$cluster, cs[[2]], cs[[3]], Dk)
    pk <- list(beta = B0, s = if (cs[[3]] == "lognormal") 1.2 else 1.5, gamma = G0, theta = th_for(f, 0.3),
               sigma_mu = 0.5, gamma_mu = 0.6)
    adk <- .dem_re_adapt(pk, mkk)
    ref <- sum(vapply(seq_len(mkk$G), function(g) {
      idx <- which(mkk$cl == g)
      mg <- .dem_model_mat(Dk$X[idx, , drop = FALSE], Dk$Z[idx, , drop = FALSE], Dk$d[idx], Dk$y[idx],
                           .dem_family(f), cs[[2]], cs[[3]])
      gf <- function(mm) vapply(mm, function(u) sum(.dem_ll_obs(pk, mg, mu = u, mup = 0.6 * u)), 0) +
        dnorm(mm, 0, 0.5, log = TRUE)
      c0 <- gf(adk$mode[g])
      c0 + log(integrate(function(mm) exp(gf(mm) - c0), adk$mode[g] - 15 * adk$scale[g], adk$mode[g] + 15 * adk$scale[g],
                         rel.tol = 1e-13, abs.tol = 0, subdivisions = 2000L)$value)
    }, 0))
    expect_near(ref, cs[[4]], 1e-8, label = paste(f, "integrate"))
    l7 <- sum(.dem_re_ll(pk, mkk)); l15 <- sum(.dem_re_ll(pk, mkk, nq = 15))
    expect_near(l7 - ref, cs[[5]], 0.01 * abs(cs[[5]]) + 1e-10, label = paste(f, "nq 7"))
    expect_near(l15 - ref, cs[[6]], 0.01 * abs(cs[[6]]) + 1e-10, label = paste(f, "nq 15"))
    expect_lte(abs(l15 - l7), max(1e-2, 1e-4 * 40))
  }
})

test_that("TP-D16: truth recovery with the random intercept [sim]", {
  skip_on_cran()
  sim <- dem_sim(2000, "gaussian", tau = 0.3, n_clusters = 200, seed = 20261212)
  fr <- cached("tpd16", fit_dem(sim$data, cluster = "cluster", random = TRUE, nq = 7))
  expect_true(fr$regular); expect_true(all(fr$runs$regular))
  expect_near(fr$loglik, -2867.437440, 1e-4)
  expect_lte(diff(range(fr$runs$loglik)), 1e-4)
  truth <- c(13, -0.8, 0.5, 1.2, 0.3, -0.6, 0.4, 0.8, sin(0.15 * pi), 0.3, 0.5, 0.6)
  se <- sqrt(diag(vcov(fr)))
  z <- (coef(fr) - truth) / se
  expect_true(all(abs(z) <= 4))
  expect_near(coef(fr), c(13.156869, -0.855422, 0.462016, 1.142021, 0.336604, -0.666921, 0.409217, 0.789264,
                          0.413842, 0.271627, 0.525566, 0.591836), 1e-4)
  expect_near(se, c(0.0724044, 0.0744286, 0.0378747, 0.0315239, 0.0408483, 0.0694995, 0.0340241, 0.0442417,
                    0.0814643, 0.0569691, 0.0507991, 0.1056748), 1e-4)
  expect_lte(abs(fr$flags$quad_delta), max(1e-2, 1e-4 * 200))
  ic <- dem_icc(fr)
  expect_near(ic$estimate, c(0.174775, 0.088216, 0.124169), 1e-4)
  expect_true(all(is.finite(ic$se) & ic$se > 0))
  expect_near(dem_truth(sim)$icc, c(0.147929, 0.082569, 0.110518), 1e-6)
  dem_report("TP-D16 (random intercept, gaussian): max |z| ", sprintf("%.3f", max(abs(z))))
})

## =========================================================================================================
## 14.5 Means, elasticities, ICC, selection
## =========================================================================================================

nd0 <- data.frame(x1 = 0, ln_P = 0, z1 = 0)
truth_at <- function(f, mag = 0.4, ...) dem_truth(family = f, par = c(list(tau = tau_sign(f, mag)), list(...)), newdata = nd0)

test_that("TP-D17: means by integration equal the closed forms and Table 14.5a [cal] [sim]", {
  ## (a) the closed forms: rho 0.5, sigma_u 0.9, z'g 0.3, x'b 0.2
  tr <- dem_truth(family = "gaussian", par = list(theta = 0.5, sigma_u = 0.9, beta = c(0.2, 0, 0), gamma = c(0.3, 0, 0, 0)),
                  newdata = nd0)
  expect_near(tr$ET, 1.416240, 1e-6)
  ms <- .dem_mspec(.dem_family("gaussian"), 0.5, "probit", "lognormal", c(0.2, 0, 0), 0.9, c(0.3, 0, 0, 0))
  expect_near(.dem_logpart(0.2, 0.3, ms), 0.477749, 1e-6)
  ## (b) SBP by integrate (the general path) against Phi(z'g + rho sigma_u)
  for (cs in list(c(0.3, 0.5, 0.9, 0.77337264762313), c(-1.5, -0.4, 1.2, 0.02385176434151),
                  c(2.0, 0.8, 0.6, 0.99343088086445), c(0, 0, 1, 0.5))) {
    msg <- .dem_mspec(.dem_family("gaussian"), cs[2], "probit", "lognormal", B0, cs[3], G0)
    msg$fam$origin <- "test"                                   # force the numerical path
    expect_near(.dem_sbp(cs[1], msg), pnorm(cs[1] + cs[2] * cs[3]), 1e-12)
    expect_near(.dem_sbp(cs[1], msg), cs[4], 1e-12)
  }
  ## (c) Table 14.5a, integration column: E[T]/exp(x'b) at x'b = 0, z'g = 0.3, |tau_K| = 0.4
  t145 <- c(independence.lognormal = 1.26945775, gaussian.lognormal = 1.73113522, gaussian.gamma = 0.77906185,
    frank.lognormal = 1.72077903, frank.gamma = 0.78198054, clayton.lognormal = 1.68585227, clayton.gamma = 0.77808889,
    clayton90.lognormal = 0.87215208, clayton180.lognormal = 1.73695208, clayton270.lognormal = 0.60764261,
    gumbel.lognormal = 1.72435201, gumbel90.lognormal = 0.65643970, gumbel90.gamma = 0.42883635,
    gumbel180.lognormal = 1.70030724, gumbel270.lognormal = 0.78382528, joe.lognormal = 1.73355460,
    joe90.lognormal = 0.60179822, joe180.lognormal = 1.67785002, joe180.gamma = 0.77709096, joe270.lognormal = 0.88769989)
  val <- c()
  for (nm in names(t145)) {
    f <- sub("\\..*", "", nm); mg <- sub(".*\\.", "", nm); s <- if (mg == "lognormal") 1.2 else 1.5
    ms <- .dem_mspec(.dem_family(f), th_for(f, 0.4), "probit", mg, B0, s, G0)
    val[nm] <- .dem_latent(0, ms) * .dem_sbp(0.3, ms)
    expect_near(val[nm], t145[[nm]], 1e-8, label = nm)
  }
  skip_on_cran()
  set.seed(3); n <- 4e6; e2 <- rnorm(n); e1 <- 0.5 * e2 + sqrt(1 - 0.25) * rnorm(n); d <- (0.3 + e1 > 0)
  Tt <- d * exp(0.2 + 0.9 * e2)
  expect_near(mean(Tt), 1.417436, 1e-6); expect_lte(abs(mean(Tt) - 1.416240) / (sd(Tt) / sqrt(n)), 4)
  rm(e1, e2, d, Tt)
  for (nm in names(t145)) {
    f <- sub("\\..*", "", nm); mg <- sub(".*\\.", "", nm); s <- if (mg == "lognormal") 1.2 else 1.5
    fam <- .dem_family(f)
    set.seed(20261213); u2 <- runif(1e6); w <- runif(1e6)
    u1 <- if (fam$npar == 0L) w else fam$hinv(w, u2, th_for(f, 0.4))
    dd <- qnorm(u1) + 0.3 > 0
    Ts <- dd * (if (mg == "lognormal") exp(s * qnorm(u2)) else qgamma(u2, s, rate = s))
    expect_lte(abs(mean(Ts) - val[[nm]]) / (sd(Ts) / 1e3), 4)
    expect_lte(abs(mean(dd) - pnorm(0.3)) / sqrt(pnorm(0.3) * (1 - pnorm(0.3)) / 1e6), 4)
  }
})

test_that("TP-D18: elasticity decomposition and the participants' slope (erratum E9) [cal] [arith]", {
  ## (a) check values: beta_P -0.4, gamma_P -0.3, rho 0.5, sigma_u 0.9
  tr <- dem_truth(family = "gaussian", par = list(theta = 0.5, sigma_u = 0.9, beta = c(0.2, -0.4, 0), gamma = c(0.3, -0.3, 0, 0)),
                  newdata = nd0)
  expect_near(tr$elasticity, 0.516815, 1e-6)
  ## (b) every family
  ext <- c(independence = 0.37033251, gaussian = 0.17137552, frank = 0.17374894, clayton = 0.23490418, clayton90 = 0.66201398,
           clayton180 = 0.13483762, clayton270 = 0.56560837, gumbel = 0.15329318, gumbel90 = 0.58005886, gumbel180 = 0.19988150,
           gumbel270 = 0.63864468, joe = 0.13222441, joe90 = 0.55069139, joe180 = 0.24142632, joe270 = 0.65458803)
  dif <- c(gaussian = 0.239588, frank = 0.265419, clayton = 0.174172, clayton90 = -0.291774, clayton180 = 0.291774,
           clayton270 = -0.174172, gumbel = 0.260377, gumbel90 = -0.201988, gumbel180 = 0.201988, gumbel270 = -0.260377,
           joe = 0.294350, joe90 = -0.165016, joe180 = 0.165016, joe270 = -0.294350, independence = 0)
  for (f in FAMS) {
    r <- truth_at(f)$rows
    expect_near(r$intensive, 0.8, 1e-12)
    expect_near(r$extensive, ext[[f]], 1e-6, label = paste(f, "extensive"))
    expect_near(r$total, 0.8 + ext[[f]], 1e-6)
    expect_near(r$slope_participants + 0.8, dif[[f]], 1e-6, label = paste(f, "slope"))
  }
  expect_near(0.6 * .dem_imr(0.3 + th_for("gaussian", 0.4) * 1.2), ext[["gaussian"]], 1e-8)
  ## (c) aggregate elasticity over 1,000 buyers of dem_sim
  sim <- dem_sim(1000, "gaussian", tau = 0.3, seed = 20261214)
  tr <- dem_truth(sim)
  expect_near(mean(tr$rows$total), 1.07934325, 1e-8); expect_near(tr$elasticity, 0.94679449, 1e-8)
  expect_near(tr$participation, 0.583985, 1e-6)
  D <- dsg(sim$data); rho <- sin(0.15 * pi)
  ETf <- function(dl) exp(drop(D$X %*% B0) - 0.8 * dl + 0.72) * pnorm(drop(D$Z %*% G0) - 0.6 * dl + rho * 1.2)
  expect_near(-(log(sum(ETf(1e-5))) - log(sum(ETf(-1e-5)))) / 2e-5, tr$elasticity, 1e-7)
  ## (d), (e) slopes among participants: the three regimes of the erratum
  sl <- function(bP, gP, rho, su, zg) dem_truth(family = "gaussian", par = list(theta = rho, sigma_u = su,
                beta = c(13, bP, 0.5), gamma = c(zg, gP, 0.4, 0.8)), newdata = nd0)$rows$slope_participants
  expect_near(sl(-0.8, -0.6, 0.45399, 1.2, 0.3), -0.61494821, 1e-8)
  expect_near(sl(-0.05, -0.8, 0.8, 1.5, 0), 0.56115498, 1e-8)
  expect_near(sl(-0.8, -0.6, -0.45399, 1.2, 0.3), -0.98505179, 1e-8)
  expect_near(sl(-0.4, -0.8, 0.8, 1.5, 0), 0.21115498, 1e-8)
  sel <- function(gP, rho, su, zg) rho * su * gP * .dem_imrp(zg)
  expect_near(c(sel(-0.6, 0.45399, 1.2, 0.3), sel(-0.8, 0.8, 1.5, 0)), c(0.18505179, 0.61115498), 1e-8)
  slope_2d <- function(bP, gP, rho, su, zg, h = 1e-4) {     # bivariate normal by integration (no closed form)
    m <- function(c0) integrate(function(e2) su * e2 * dnorm(e2) * pnorm((c0 + rho * e2) / sqrt(1 - rho^2)),
                                -Inf, Inf, rel.tol = 1e-13)$value / pnorm(c0)
    bP + (m(zg + gP * h) - m(zg - gP * h)) / (2 * h)
  }
  expect_near(slope_2d(-0.4, -0.8, 0.8, 1.5, 0), 0.21115498, 1e-6)
  set.seed(7); K <- 2e5
  G <- data.frame(bP = -runif(K, 0.01, 2), gP = -runif(K, 0.01, 2), r = runif(K, 0.01, 0.99), s = runif(K, 0.2, 3), c = runif(K, -3, 3))
  G$Sel <- G$r * G$s * G$gP * .dem_imrp(G$c); G$slope <- G$bP + G$Sel
  expect_true(all(G$slope > G$bP))
  expect_true(all((G$slope > 0) == (G$Sel > abs(G$bP))))
  expect_true(all((abs(G$slope) > abs(G$bP)) == (G$Sel > 2 * abs(G$bP))))
  expect_near(mean(G$slope > 0), 0.2050, 5e-5)
  expect_near(mean(G$Sel > abs(G$bP) & G$Sel < 2 * abs(G$bP)), 0.0987, 5e-5)
})

test_that("TP-D19: mean with the random intercept, closed form (P-D14) = 40-node quadrature [cal] [sim]", {
  rho <- sin(0.15 * pi)
  ms <- .dem_mspec(.dem_family("gaussian"), rho, "probit", "lognormal", B0, 1.2, G0, re = TRUE, sigma_mu = 0.5, gamma_mu = 0.6)
  cf <- .dem_means_re(c(0, 1), c(0.3, -1.2), ms, "unconditional")
  qd <- .dem_means_re(c(0, 1), c(0.3, -1.2), ms, "unconditional", force_quad = TRUE)
  expect_near(cf, c(1.9314372374, 1.9884581135), 1e-9); expect_near(qd, cf, 1e-9)
  skip_on_cran()
  for (cs in list(c(0, 0.3, 1.930909, 0.003527), c(1, -1.2, 1.984605, 0.007896))) {
    set.seed(20261215); M <- 2e6; mu <- 0.5 * rnorm(M); e2 <- rnorm(M); e1 <- rho * e2 + sqrt(1 - rho^2) * rnorm(M)
    Ts <- (cs[2] + 0.6 * mu + e1 > 0) * exp(cs[1] + mu + 1.2 * e2)
    expect_near(mean(Ts), cs[3], 1e-6)
    expect_lte(abs(mean(Ts) - (if (cs[1] == 0) cf[1] else cf[2])) / cs[4], 4)
  }
})

test_that("TP-D20: intraclass correlations, model (P-D15) and descriptive ANOVA [cal] [sim]", {
  icc <- function(...) dem_truth(family = "gaussian", par = list(tau = 0.3, sigma_mu = 0.5, gamma_mu = 0.6, ...), newdata = nd0)$icc
  expect_near(icc(), c(0.1479289941, 0.08256880734, 0.11051841753), 1e-9)
  expect_near(icc(part_link = "logit"), c(0.1479289941, 0.02662825780, 0.06276218121), 1e-9)
  expect_near(icc(int_margin = "gamma"), c(0.2110056851, 0.08256880734, 0.13199427169), 1e-9)
  sA <- dem_sim(2000, "gaussian", tau = 0.3, n_clusters = 200, seed = 20261216)$data
  lat <- data.frame(T = exp(sA$y_lat), cluster = sA$cluster, ln_P = sA$ln_P, x1 = sA$x1)
  a <- dem_icc(lat, tokens = "T", cluster = "cluster", formula = ~ ln_P + x1, beta = B0)
  expect_near(a$icc[1], 0.135031, 1e-6)
  b <- dem_icc(sA, tokens = "T", cluster = "cluster", formula = ~ ln_P + x1, beta = B0)
  expect_near(b$icc, c(0.110008, 0.040213), 1e-6)
  expect_true(all(b$type == "descriptive; ignores selection"))
})

test_that("TP-D21: dem_select ranks families, tests independence and applies the Vuong p-value rule [sim]", {
  skip_on_cran()
  sim <- dem_sim(2000, "clayton", tau = 0.4, seed = 20261250)$data
  expect_equal(sum(sim$d), 1181L)
  sel <- suppressWarnings(suppressMessages(dem_select(T ~ ln_P + x1, ~ ln_P + x1 + z1, sim, families = FAMS)))
  tb <- sel$table
  top <- c("clayton", "joe180", "gumbel180", "gaussian", "frank", "gumbel", "clayton180", "joe", "independence")
  ok <- tb$regular & !tb$boundary
  expect_identical(tb$family[ok], top)
  expect_identical(sel$best, "clayton/probit/lognormal")
  ll <- c(-2715.895234, -2716.291534, -2717.920106, -2722.227295, -2726.263032, -2730.285112, -2734.201087, -2736.384973, -2742.790034)
  expect_near(tb$logLik[ok], ll, 1e-5)
  expect_near(tb$AIC[tb$family == "clayton"], 5449.790467, 1e-5)
  expect_near(tb$dAIC[ok][2:9], c(0.7926, 4.0497, 12.6641, 20.7356, 28.7798, 36.6117, 40.9795, 51.7896), 1e-4)
  neg <- c("clayton90", "clayton270", "gumbel90", "gumbel270", "joe90", "joe270")
  expect_true(all(tb$boundary[tb$family %in% neg]))
  expect_near(tb$logLik[tb$family %in% neg], rep(-2742.790034, 6), 1e-5)
  expect_true(all(tb$LR_indep[tb$family %in% neg] == 0) && all(tb$p_indep[tb$family %in% neg] == 1))
  lr <- c(clayton = 53.789600, joe180 = 52.996999, gumbel180 = 49.739854, gaussian = 41.125476, frank = 33.054004,
          gumbel = 25.009843, clayton180 = 17.177894, joe = 12.810121)
  expect_near(tb$LR_indep[match(names(lr), tb$family)], lr, 1e-4)
  expect_true(all(tb$p_indep[match(names(lr), tb$family)] < 0.05))
  expect_near(tb$p_indep[tb$family == "gaussian"], 1.427633e-10, 1e-14)
  expect_near(tb$p_indep[tb$family == "clayton"], 1.115754e-13, 1e-17)
  V <- sel$vuong
  v1 <- V[V$model_B == "joe180/probit/lognormal", ]; v2 <- V[V$model_B == "gaussian/probit/lognormal", ]
  v3 <- V[V$model_B == "independence/probit/lognormal", ]
  expect_near(c(v1$sum_dll, v1$sdl, v1$statistic, v1$p_value), c(0.39630061, 0.012542933, 0.7064975, 0.479878805), 1e-5)
  expect_near(c(v2$sum_dll, v2$sdl, v2$statistic, v2$p_value), c(6.33206181, 0.076444196, 1.8521904, 0.063998486), 1e-5)
  expect_near(c(v3$sum_dll, v3$sdl, v3$statistic, v3$statistic_bic), c(26.89479994, 0.151847217, 3.9604678, 3.4008219), 1e-5)
  expect_true(is.na(v3$p_value)); expect_match(v3$note, "does not reject independence")
  expect_output(print(sel), "Vuong")
})

test_that("TP-D28: on independent data the Vuong p-value is withheld unless both families reject independence [sim]", {
  skip_on_cran()
  ctl2 <- list(allow_few_starts = TRUE, starts_subset = c("S1", "S3")); ctl1 <- list(allow_few_starts = TRUE, starts_subset = "S1")
  vz <- guard01 <- rule02 <- numeric(20)
  for (r in 1:20) {
    s <- dem_sim(2000, "independence", seed = 20261300 + r)$data
    fg <- fit_dem(s, "gaussian", control = ctl2); fk <- fit_dem(s, "frank", control = ctl2)
    f0 <- fit_dem(s, "independence", control = ctl1)
    pg <- .dem_lr_indep(fg$loglik, f0$loglik, fg$family); pk <- .dem_lr_indep(fk$loglik, f0$loglik, fk$family)
    vz[r] <- .dem_vuong(fg$ll_i, fk$ll_i, fg$npar, fk$npar)[["statistic"]]
    guard01[r] <- abs(coef(fg)[["tau_K"]]) >= 0.02 && abs(coef(fk)[["tau_K"]]) >= 0.02
    rule02[r] <- pg[["p"]] < 0.05 && pk[["p"]] < 0.05
    if (r == 5) {
      expect_near(c(pg[["LR"]], pk[["LR"]]), c(6.730, 6.534), 1e-3)
      expect_near(vz[r], 0.110, 1e-3)
    }
  }
  expect_near(c(mean(vz), sd(vz)), c(-0.083, 0.513), 1e-3)
  expect_equal(sum(guard01), 11); expect_equal(sum(rule02), 1)
  expect_equal(which(rule02 == 1), 5L)
})

test_that("TP-D29: conditional means with the random intercept are ratios of marginal integrals (P-D19) [cal] [sim]", {
  rho <- sin(0.15 * pi)
  ms <- .dem_mspec(.dem_family("gaussian"), rho, "probit", "lognormal", B0, 1.2, G0, re = TRUE, sigma_mu = 0.5, gamma_mu = 0.6)
  xb <- c(0, 0, 0, 1); zg <- c(-1.2, 0.3, 1.5, -1.2)
  exp_c <- c(5.8428812677, 3.1503990121, 2.4730774626, 15.8825979759)
  exp_l <- c(1.0954212900, 0.4155323828, 0.1022949104, 2.0954212900)
  exp_u <- c(0.7315128596, 1.9314372374, 2.2866172557, 1.9884581135)
  for (tp in c("conditional", "log_participants", "unconditional")) {
    e <- switch(tp, conditional = exp_c, log_participants = exp_l, unconditional = exp_u)
    expect_near(.dem_means_re(xb, zg, ms, tp), e, 1e-9, label = paste(tp, "closed form"))
    expect_near(.dem_means_re(xb, zg, ms, tp, force_quad = TRUE), e, 1e-9, label = paste(tp, "quadrature"))
  }
  gh <- .dem_gh_nodes(40); mu <- sqrt(2) * 0.5 * gh$x; w <- gh$w / sqrt(pi)
  ms0 <- ms; ms0$re <- FALSE
  wrong <- t(vapply(1:4, function(i) {
    pr <- pnorm(zg[i] + 0.6 * mu); ET <- exp(mu) * .dem_latent(xb[i], ms0) * .dem_sbp(zg[i] + 0.6 * mu, ms0)
    c(sum(w * ET / pr), sum(w * .dem_logpart(xb[i] + mu, zg[i] + 0.6 * mu, ms0)))
  }, numeric(2)))
  expect_near(wrong[, 1], c(4.917095, 2.931369, 2.426983, 13.366050), 1e-6)
  expect_near(exp_l - wrong[, 2], c(0.173535, 0.073148, 0.020290, 0.173535), 1e-6)
  ## (b) Clayton
  thc <- .dem_family("clayton")$tau_inv(0.4)
  mc <- .dem_mspec(.dem_family("clayton"), thc, "probit", "lognormal", B0, 1.2, G0, re = TRUE, sigma_mu = 0.5, gamma_mu = 0.6)
  q <- c(.dem_means_re(0, 0.3, mc, "participation"), .dem_means_re(0, 0.3, mc, "conditional"),
         .dem_means_re(0, 0.3, mc, "log_participants"))
  expect_near(q, c(0.61307702, 3.22661274, 0.53917093), 1e-8)
  skip_on_cran()
  set.seed(20261271); M <- 2e6; mu <- 0.5 * rnorm(M); u2 <- runif(M); w3 <- runif(M)
  u1 <- .dem_family("clayton")$hinv(w3, u2, thc); d <- (0.3 + 0.6 * mu + qnorm(u1)) > 0
  y <- mu + 1.2 * qnorm(u2); Tt <- d * exp(y)
  R <- sum(Tt) / sum(d); seR <- sd(Tt - R * d) / (mean(d) * sqrt(M)); L <- mean(y[d]); seL <- sd(y[d]) / sqrt(sum(d))
  expect_lte(abs(R - q[2]) / seR, 4); expect_lte(abs(L - q[3]) / seL, 4)
  expect_near(c(mean(d), R, L), c(0.614406, 3.219545, 0.537570), 1e-6)
})

## =========================================================================================================
## 14.6 Simulator and truth recovery
## =========================================================================================================

test_that("TP-D22: dem_sim conventions and design truths [sim]", {
  set.seed(1); before <- .Random.seed
  s1 <- dem_sim(1000, "gaussian", tau = 0.3, seed = 20261260)
  expect_identical(.Random.seed, before)
  expect_identical(s1, dem_sim(1000, "gaussian", tau = 0.3, seed = 20261260))
  set.seed(1); a <- dem_sim(10, "gaussian"); b <- runif(1)
  set.seed(1); invisible(rnorm(10)); invisible(rnorm(10)); invisible(rnorm(10)); invisible(runif(10)); invisible(runif(10))
  expect_identical(b, runif(1))
  r1 <- s1$data[1, ]
  expect_near(c(r1$x1, r1$ln_P, r1$z1, r1$d, r1$T), c(0.554135589, 0.465520338, 0.30147965, 1, 3263429.504), 1e-3)
  expect_near(c(r1$x1, r1$ln_P, r1$z1), c(0.554135589, 0.465520338, 0.30147965), 1e-8)
  expect_equal(sum(s1$data$d), 582L)
  expect_identical(names(s1$data), c("id", "cluster", "x1", "ln_P", "z1", "d", "T", "y_lat"))
  tr <- dem_truth(s1)
  expect_near(tr$par[["theta"]], 0.4539904997, 1e-10)
  expect_near(c(tr$participation, tr$elasticity, mean(tr$rows$total)), c(0.58862418, 0.95118777, 1.07297589), 1e-6)
  expect_near(tr$ET, 877318.1660, 1e-4)
  expect_near(pnorm(0.3 / sqrt(1.89)), 0.58637033, 1e-8)
  expect_error(dem_sim(10, "clayton", tau = -0.3), "rotation 90 or 270")
  expect_equal(dem_sim(10, "clayton90", seed = 1)$tau_K, -0.3)
  skip_on_cran()
  for (f in FAMS) {
    s <- dem_sim(20000, f, tau = tau_sign(f, 0.3), seed = 20261261)$data
    expect_near(mean(s$d), 0.58637033, 0.015, label = f)
    expect_near(mean(s$d), 0.58637033, 0.006, label = f)
  }
})

test_that("TP-D23, TP-D24: truth recovery for every family and margin combination [sim]", {
  skip_on_cran()
  designs <- c(lapply(FAMS, function(f) list(f, tau_sign(f, 0.4), "probit", "lognormal")),
               list(list("gaussian", -0.4, "probit", "lognormal"), list("frank", -0.4, "probit", "lognormal"),
                    list("gaussian", 0.4, "logit", "lognormal"), list("frank", 0.4, "probit", "gamma"),
                    list("clayton", 0.4, "logit", "gamma")))
  ref_ll <- c(-4307.1257, -4146.1556, -4194.0225, -4114.6578, -4317.6460, -4400.1834, -4063.2932, -4247.6765, -4133.2251,
              -4058.5988, -4277.8001, -4344.4936, -4040.7353, -4060.7543, -4287.7239, -4154.0129, -4152.7439, -4350.2606,
              -3590.3560, -3499.6361)
  ref_np <- c(1752, 1714, 1768, 1782, 1808, 1791, 1752, 1771, 1713, 1730, 1790, 1804, 1728, 1738, 1731, 1747, 1737, 1703,
              1754, 1659)
  out <- data.frame()
  for (k in seq_along(designs)) {
    ds <- designs[[k]]; f <- ds[[1]]
    sim <- dem_sim(3000, f, tau = ds[[2]], part_link = ds[[3]], int_margin = ds[[4]], seed = 20261220 + k)
    expect_equal(sum(sim$data$d), ref_np[k])
    t0 <- proc.time()[[3]]
    fit <- fit_dem(sim$data, f, part_link = ds[[3]], int_margin = ds[[4]])
    tr <- c(B0, if (ds[[4]] == "lognormal") 1.2 else c(1.5, sqrt(trigamma(1.5))), G0,
            if (f != "independence") c(sim$theta, sim$tau_K))
    z <- (coef(fit) - tr) / sqrt(diag(vcov(fit)))
    expect_true(fit$regular, label = paste("design", k))
    expect_true(all(abs(z) <= 4), label = paste("design", k))
    expect_near(fit$loglik, ref_ll[k], 1e-3, label = paste("design", k, "logLik"))
    out <- rbind(out, data.frame(design = k, family = f, margins = paste(ds[[3]], ds[[4]], sep = "/"),
                                 loglik = fit$loglik, n_regular = sum(fit$runs$regular), max_abs_z = max(abs(z)),
                                 seconds = proc.time()[[3]] - t0))
  }
  expect_true(all(out$n_regular == 8))
  dem_report("TP-D23/24 recovery: ", paste(sprintf("%d %s %s max|z| %.2f (%d/8 regular, %.0fs)", out$design, out$family,
                                                      out$margins, out$max_abs_z, out$n_regular, out$seconds), collapse = "; "))
  dem_report("TP-D23/24 largest |z| over all designs: ", sprintf("%.3f", max(out$max_abs_z)))
})

## =========================================================================================================
## 14.7 The draft's claims (known-false claims of section 16)
## =========================================================================================================

test_that("TP-D25: the sign of the OLS bias under the draft's own DGP (KF-D3, KF-D4) [sim]", {
  skip_on_cran()
  draft_dgp <- function(seed, re_on = TRUE) {              # the draft's DGP (its l. 876-951), base R
    set.seed(seed)
    mod <- data.frame(company = rep(c("OpenAI", "Anthropic", "Google", "xAI"), each = 2),
                      price = c(15, 2, 25, 5, 12, 3, 15, 4), cap = c(0.90, 0.60, 0.85, 0.55, 0.80, 0.50, 0.82, 0.52))
    a <- c(-1.50, -0.080, 1.200, 0.050, 0.040, 0.600); b <- c(3.80, -0.050, 1.500, 0.030, 0.020, 0.950)
    rho <- 0.420; s2 <- 0.700; D <- 2000; M <- 8; TT <- 12
    expv <- pmax(0, rnorm(D, 5, 2)); size <- sample(1:10, D, replace = TRUE)
    rec <- rnorm(4, 0, 0.35) * re_on; rem <- rnorm(M, 0, 0.28) * re_on
    N <- D * M * TT; g <- expand.grid(dev = 1:D, m = 1:M, t = 1:TT)
    z1 <- rnorm(N); z2 <- rho * z1 + sqrt(1 - rho^2) * rnorm(N)
    ag <- runif(N, 0.1, 0.7); zg <- 0.75 + 0.20 * cos(2 * pi * g$t / 12) + rnorm(N, 0, 0.04)
    pr <- mod$price[g$m] * (1 + 0.15 * zg) + rnorm(N, 0, 1)
    ci <- match(mod$company[g$m], unique(mod$company)); re <- rec[ci] + rem[g$m]
    Xm <- cbind(1, pr, mod$cap[g$m], expv[g$dev], size[g$dev], ag)
    idx1 <- drop(Xm %*% a) + re; d <- as.integer(idx1 + z1 > 0); lT <- drop(Xm %*% b) + re + s2 * z2
    i <- d == 1; ols <- lm.fit(Xm[i, ], lT[i])$coefficients; lam <- .dem_imr(idx1[i])
    proj <- lm.fit(Xm[i, ], lam)$coefficients
    c(ols_price = unname(ols[2]), ols_cap = unname(ols[3]), pred_bias_price = rho * s2 * unname(proj[2]),
      draft_formula_price = rho * s2 * cov(pr[i], lam) / var(pr[i]), cov_price_imr = cov(pr[i], lam))
  }
  R <- t(sapply(20261230 + 1:5, draft_dgp)); R0 <- t(sapply(20261230 + 1:5, draft_dgp, re_on = FALSE))
  expect_near(R[, "ols_price"], c(-0.05234598, -0.08431607, 0.00343355, 0.08674043, 0.00169590), 1e-4)
  expect_near(R[, "ols_cap"], c(2.777556, 3.293643, 0.303667, -3.462761, -0.795809), 1e-4)
  expect_true(all(R[, "cov_price_imr"] > 0)); expect_near(range(R[, "cov_price_imr"]), c(0.775368, 1.713806), 1e-4)
  expect_near(range(R[, "draft_formula_price"]), c(0.00701811, 0.01347914), 1e-4)
  expect_near(R0[, "ols_price"], c(-0.0320721, -0.0329496, -0.0350816, -0.0326781, -0.0323770), 1e-4)
  expect_true(all(R0[, "ols_price"] > -0.05)); expect_true(all(R0[, "ols_cap"] < 1.5))
  expect_near(mean(R0[, "ols_cap"]), 1.26699, 1e-4)
  expect_near(mean(R0[, "pred_bias_price"]), 0.0178, 1e-4)
})

test_that("TP-D26: the draft's likelihood describes another model (KF-D1, P-D9) [sim] [arith]", {
  zz <- 0.4
  tot <- pnorm(-zz) + pnorm(zz) * integrate(function(e) dnorm(e) * exp(-0.5 * log(1 - 0.5^2) -
    (0.5^2 * (zz^2 + e^2) - 2 * 0.5 * zz * e) / (2 * (1 - 0.5^2))), -Inf, Inf, rel.tol = 1e-12)$value
  expect_near(tot, 1, 1e-10)
  ms <- .dem_mspec(.dem_family("gaussian"), 0.5, "probit", "lognormal", c(0, 0, 0), 1, c(zz, 0, 0, 0))
  expect_near(.dem_logpart(0, zz, ms), 0.280941, 1e-6)
  skip_on_cran()
  sim <- dem_sim(20000, "gaussian", tau = 0.3, seed = 20261240)$data
  D <- dsg(sim)
  ll_draft <- function(q) {
    b <- q[1:3]; s <- exp(q[4]); g <- q[5:8]; r <- tanh(q[9]); zg <- drop(D$Z %*% g); ll <- pnorm(-zg, log.p = TRUE)
    i <- D$d == 1; e <- (D$y[i] - drop(D$X[i, ] %*% b)) / s; x1 <- zg[i]
    lc <- -0.5 * log(1 - r^2) - (r^2 * (x1^2 + e^2) - 2 * r * x1 * e) / (2 * (1 - r^2))
    ll[i] <- pnorm(zg[i], log.p = TRUE) + dnorm(e, log = TRUE) - log(s) + lc
    sum(ll)
  }
  od <- optim(c(13, -0.8, 0.5, log(1.2), 0.3, -0.6, 0.4, 0.8, 0), function(q) -ll_draft(q), method = "BFGS",
              control = list(maxit = 5000, reltol = 1e-14))
  expect_near(c(od$par[1], tanh(od$par[9])), c(13.4245, -0.200484), 1e-4)
  fc <- fit_dem(sim, n_starts = 1L, control = list(allow_few_starts = TRUE))
  expect_near(c(coef(fc)[[1]], coef(fc)[["theta"]]), c(12.9917, 0.451327), 1e-4)
})

test_that("TP-D27: arithmetic on the draft's numbers [arith]", {
  expect_near(0.35^2 / (0.35^2 + 0.28^2 + 1), 0.102007, 1e-6)
  expect_near(0.123 / (0.123 + 0.078 + 0.884), 0.113364, 1e-6)
  expect_near(c((0.35^2 + 0.28^2) / (0.35^2 + 0.28^2 + 1), 0.28^2 / (0.35^2 + 0.28^2 + 1)), c(0.167291, 0.065284), 1e-6)
  expect_near(c(0.218 + 0.174, 0.357 - 0.218), c(0.392, 0.139), 1e-12)
  expect_near(sqrt(1 + 2999 * 0.139), 20.441649, 1e-6)
  c0 <- qnorm(0.378)
  expect_near(0.378 / dnorm(c0), 0.994372, 1e-6)
  expect_near(pnorm(c0 + 0.42 * 0.7) / 0.378, 1.305087, 1e-6)
  expect_near(c(.dem_family("gaussian")$tau(0.417), .dem_family("frank")$tau(2.914), .dem_family("clayton")$tau(0.843),
                .dem_family("gumbel")$tau(1.421)), c(0.2738, 0.2997, 0.2965, 0.2963), 5e-5)
  sg2 <- 0.35^2 + 0.28^2
  expect_near(c(dnorm(-0.3) / sqrt(1 + sg2), dnorm(-0.3 / sqrt(1 + sg2)) / sqrt(1 + sg2)), c(0.348027, 0.350657), 1e-6)
})

## =========================================================================================================
## Section 15: cross-checks
## =========================================================================================================

test_that("TP-D-SS: sampleSelection::selection agrees with the Gaussian fit of TP-D09 [sim]", {
  skip_on_cran()
  skip_if_not_installed("sampleSelection")
  sim <- dem_sim(2000, "gaussian", tau = 0.3, seed = 20261203)$data
  sim$y <- ifelse(sim$d == 1, log(sim$T), NA)
  fit <- cached("tpd09", fit_dem(sim))
  cf <- coef(fit)
  st <- c(cf[paste0("gamma:", c("(Intercept)", "ln_P", "x1", "z1"))], cf[paste0("beta:", c("(Intercept)", "ln_P", "x1"))],
          cf[["sigma_u"]], cf[["theta"]])
  ord <- function(b) c(b[5:7], b[8], b[1:4], b[9])        # sampleSelection order -> DEM order
  ## (i) the log-likelihood at fixed parameters (DEM's MLE plugged into sampleSelection)
  a <- sampleSelection::selection(d ~ ln_P + x1 + z1, y ~ ln_P + x1, data = sim, method = "ml", start = unname(st), iterlim = 0)
  d_fixed <- abs(as.numeric(logLik(a)) - fit$loglik)
  expect_lte(d_fixed, 1e-8)
  ## (ii) refit from DEM's estimate with tightened tolerances (maxLik Newton-Raphson:
  ##      tol = 1e-16, reltol = 0, gradtol = 1e-12, iterlim = 200)
  b <- sampleSelection::selection(d ~ ln_P + x1 + z1, y ~ ln_P + x1, data = sim, method = "ml", start = unname(st),
                                  tol = 1e-16, reltol = 0, gradtol = 1e-12, iterlim = 200)
  d_tight <- max(abs(ord(unname(coef(b))) - unname(cf[1:9])))
  expect_lte(d_tight, 1e-6)
  expect_near(as.numeric(logLik(b)), -2775.387892793, 1e-8)
  ## default settings from sampleSelection's own start
  cdef <- sampleSelection::selection(d ~ ln_P + x1 + z1, y ~ ln_P + x1, data = sim, method = "ml")
  d_def <- max(abs(ord(unname(coef(cdef))) - unname(cf[1:9])))
  expect_lte(d_def, 1e-6)
  dem_report("TP-D-SS: |logLik at fixed parameters| ", format(d_fixed, digits = 3), "; max |parameter difference| tightened ",
             format(d_tight, digits = 3), ", default settings ", format(d_def, digits = 3))
})

test_that("TP-D-PY: an independent Python likelihood agrees to 1e-10 (D-7) [cal]", {
  py <- Sys.getenv("AINFERECON_PYTHON", "")
  skip_if(!nzchar(py) || !file.exists(py), "AINFERECON_PYTHON does not point to a Python executable")
  script <- system.file("scripts", "crosscheck_python", "dem_loglik.py", package = "AInferEcon")
  skip_if(!nzchar(script), "dem_loglik.py not found")
  td <- tempfile("dem_py"); dir.create(td)
  dat <- data.frame(row = seq_len(nrow(TAIL)), x1 = TAIL$x1, ln_P = TAIL$ln_P, z1 = TAIL$z1, d = TAIL$d, y = TAIL$y)
  write.csv(dat, file.path(td, "data.csv"), row.names = FALSE, na = "NA")
  cases <- data.frame(); R <- list()
  for (f in FAMS) for (j in seq_len(nrow(MARG))) {
    id <- paste(f, MARG$link[j], MARG$margin[j], sep = "/"); s <- if (MARG$margin[j] == "lognormal") 1.2 else 1.5
    th <- th_for(f, 0.3)
    cases <- rbind(cases, data.frame(case = id, family = f, part_link = MARG$link[j], int_margin = MARG$margin[j],
                                     theta = if (length(th)) sprintf("%.17g", th) else "NA", s = s, rows = "1;2;3;4;5;6;7;8;9;10;11;12"))
    R[[id]] <- ll_at(FIX, f, MARG$link[j], MARG$margin[j])
  }
  for (f in FAMS) {
    id <- paste(f, "tail", sep = "/"); th <- th_for(f, 0.6)
    cases <- rbind(cases, data.frame(case = id, family = f, part_link = "probit", int_margin = "lognormal",
                                     theta = if (length(th)) sprintf("%.17g", th) else "NA", s = 1.2, rows = "13;14;15;16"))
    R[[id]] <- ll_at(TAIL, f, theta = th)[13:16]
  }
  write.csv(cases, file.path(td, "cases.csv"), row.names = FALSE)
  # Windows: system2() does not quote the command, so use the short (8.3) path when it contains spaces
  if (.Platform$OS.type == "windows") py <- utils::shortPathName(py)
  st <- system2(py, c(shQuote(script), shQuote(file.path(td, "data.csv")), shQuote(file.path(td, "cases.csv")),
                      shQuote(file.path(td, "out.csv"))), stdout = TRUE, stderr = TRUE)
  expect_true(file.exists(file.path(td, "out.csv")), info = paste(st, collapse = "\n"))
  out <- read.csv(file.path(td, "out.csv"), stringsAsFactors = FALSE)
  dmax <- 0
  for (id in names(R)) {
    o <- out[out$case == id, ]
    expect_equal(nrow(o), length(R[[id]]))
    dmax <- max(dmax, max(abs(o$ll - R[[id]])))
    expect_near(o$ll, R[[id]], 1e-10, label = id)
  }
  dem_report("TP-D-PY: max |ll_i(R) - ll_i(Python)| = ", format(dmax, digits = 3))
})

## =========================================================================================================
## Regression tests of the G3 numerics audit (02_Monograph/audit/G3_numerics_DEM_v1.md): M-1, m-1 to m-5, N-3
## =========================================================================================================

## the auditor's fourth-order nested-difference Hessian of LL (G05b), step pair (hin, hout) times max(1, |x|)
g3_hess_ref <- function(fit, hin, hout) {
  d4 <- function(f, x, j, h) { e <- rep(0, length(x)); e[j] <- h; (-f(x + 2 * e) + 8 * f(x + e) - 8 * f(x - e) + f(x - 2 * e)) / (12 * h) }
  m <- fit$model; par <- unname(fit$par); ad <- fit$adapt; p <- length(par)
  llsum <- function(q) sum(.dem_llvec(q, m, ad))
  grad <- function(q) vapply(seq_len(p), function(j) d4(llsum, q, j, hin * max(1, abs(q[j]))), 0)
  H <- vapply(seq_len(p), function(j) d4(grad, par, j, hout * max(1, abs(par[j]))), numeric(p))
  (H + t(H)) / 2
}
## max relative difference of diag(V_H) and diag(V_S) between the fit and the auditor's three step pairs
g3_v_gap <- function(fit) {
  S <- fit$scores; n <- nrow(S)
  refs <- list(g3_hess_ref(fit, 1e-4, 1e-3), g3_hess_ref(fit, 3e-5, 3e-3), g3_hess_ref(fit, 1e-4, 5e-4))
  gap <- function(H) {
    VH <- solve(-H); VS <- VH %*% (n / (n - 1) * crossprod(S)) %*% VH
    c(hessian = max(abs(diag(fit$vcov_internal$hessian) / diag(VH) - 1)),
      sandwich = max(abs(diag(fit$vcov_internal$sandwich) / diag(VS) - 1)))
  }
  apply(vapply(refs, gap, numeric(2)), 1, max)
}

test_that("G3 M-1: gamma margin with shape below 1: finite log-participant means, elasticities and truths [cal] [sim]", {
  ## G07b reference values [cal]: E[ln Gm | d = 1] at x'b = 0, z'g = 0.3, probit, tau_K 0.4, shapes 0.5, 0.8, 0.99,
  ## from the auditor's integrand written with the finite log density in t (out_G07b_gamma_shape_below_one.txt)
  shapes <- c(0.5, 0.8, 0.99)
  ref <- list(independence = c(-1.270362845461, -0.741865015392, -0.583735968202),
              gaussian = c(-0.484187086557, -0.198869050456, -0.118944215565),
              clayton = c(-0.382089330200, -0.133611534903, -0.065042824515),
              joe180 = c(-0.375422914827, -0.129525070646, -0.061731762794))
  for (f in names(ref)) for (k in seq_along(shapes)) {
    fam <- .dem_family(f); th <- if (fam$npar) fam$tau_inv(0.4) else numeric(0)
    ms <- .dem_mspec(fam, th, "probit", "gamma", NULL, shapes[k], NULL)
    expect_near(.dem_logpart(0, 0.3, ms), ref[[f]][k], 1e-9, label = sprintf(".dem_logpart %s shape %.2f", f, shapes[k]))
  }
  ## independence: closed form digamma(nu) - log(nu) [arith]
  expect_near(ref$independence, digamma(shapes) - log(shapes), 1e-11)
  ## user-facing functions on a clayton / gamma fit whose parameters are set to the reference point [cal]
  sim <- dem_sim(400, "clayton", tau = 0.4, int_margin = "gamma", par = list(shape = 0.7), seed = 770101)
  fit <- suppressWarnings(dem_twopart(T ~ ln_P + x1, ~ ln_P + x1 + z1, data = sim, family = "clayton", int_margin = "gamma",
                                      n_starts = 1L, control = list(allow_few_starts = TRUE)))
  nd <- data.frame(x1 = 0, ln_P = 0, z1 = 0)
  nd2 <- data.frame(x1 = c(0, 1, -0.5), ln_P = c(0, -0.5, 0.4), z1 = c(0, 0.3, -1))
  for (k in seq_along(shapes)) {
    p <- .dem_unpack(unname(fit$par), fit$model)
    p$beta <- c(0, -0.8, 0.5); p$gamma <- c(0.3, -0.6, 0.4, 0.8); p$s <- shapes[k]; p$theta <- .dem_family("clayton")$tau_inv(0.4)
    fk <- fit; fk$par <- stats::setNames(.dem_pack(p, fit$model), names(fit$par))
    lab <- sprintf("shape %.2f", shapes[k])
    expect_near(dem_mean(fk, nd, "log_participants"), ref$clayton[k], 1e-9, label = paste("dem_mean", lab))
    expect_near(predict(fk, nd, type = "log_participants"), ref$clayton[k], 1e-9, label = paste("predict", lab))
    el <- dem_elasticity(fk, "ln_P", newdata = nd2)
    expect_true(all(is.finite(as.matrix(el))) && all(is.finite(attr(el, "aggregate"))), label = paste("dem_elasticity", lab))
    tr <- dem_truth(family = "clayton", par = list(tau = 0.4, int_margin = "gamma", shape = shapes[k]), newdata = nd2)
    expect_true(is.finite(tr$elasticity) && all(is.finite(as.matrix(tr$rows))), label = paste("dem_truth", lab))
  }
  expect_true(is.finite(dem_truth(sim, newdata = sim$data[1:10, ])$elasticity))
})

test_that("G3 m-1: the Clayton inverse h is tail-safe at |tau_K| 0.98 and 0.99 (G01b) [cal] [sim]", {
  ## G01b: the closed form returned 0 at (w, u2) = (0.5, 0.01), tau_K 0.99; the log-space value is 0.01000035245 [cal]
  th <- dem_copula("clayton", tau = 0.99)$theta
  v <- .dem_family("clayton")$hinv(0.5, 0.01, th)
  expect_near(v, 0.01000035245, 5e-12)                   # G01b printed 10 significant digits
  expect_near(.dem_family("clayton")$h(v, 0.01, th), 0.5, 1e-12)
  ## G01b: draws with u1 in {0, 1} or NaN, 2e5 draws, seed 4242: 152 / 5548 (base family at 0.98 / 0.99) before the fix
  G <- expand.grid(w = c(1e-6, 0.01, 0.3, 0.5, 0.77, 0.99, 1 - 1e-6), u = c(0.01, 0.05, 0.5, 0.95, 0.99))
  for (f in c("clayton", "clayton90", "clayton180", "clayton270")) for (a in c(0.98, 0.99)) {
    fam <- .dem_family(f); tt <- if (fam$sign < 0) -a else a
    cop <- dem_copula(f, tau = tt)
    set.seed(4242); U <- cop$sim(2e5)
    bad <- !is.finite(U[, 1]) | U[, 1] <= 0 | U[, 1] >= 1
    expect_equal(sum(bad), 0L, label = sprintf("wrong draws %s tau_K %.2f", f, tt))
    vv <- fam$hinv(G$w, G$u, cop$theta)
    expect_near(fam$h(vv, G$u, cop$theta), G$w, 1e-12, label = sprintf("round trip %s tau_K %.2f", f, tt))
  }
  ## rotations 90 and 180 use log(1 - w): exact at a w that 1 - w would lose (clayton90, tau_K -0.6, u2 0.3) [cal]
  f90 <- .dem_family("clayton90"); th6 <- f90$tau_inv(-0.6)
  v90 <- f90$hinv(1e-20, 0.3, th6)
  expect_rel(f90$h(v90, 0.3, th6), 1e-20, 1e-10)
})

test_that("G3 m-2: the Hessian and sandwich variances are within 1e-6 of fourth-order Hessians (G05b) [sim]", {
  ## small Frank logit / lognormal design, one start: numDeriv's default settings were 1.3e-6 away [sim]
  sim <- dem_sim(600, "frank", tau = -0.35, part_link = "logit", seed = 550002)
  fit <- dem_twopart(T ~ ln_P + x1, ~ ln_P + x1 + z1, data = sim, family = "frank", part_link = "logit",
                     n_starts = 1L, control = list(allow_few_starts = TRUE))
  g <- g3_v_gap(fit)
  ## the 1e-6 criterion (G05b) is checked in the complete suite; in CRAN mode only a cross-platform bound of
  ## 1e-4, because the gap was 7.2e-6 / 1.4e-5 on macOS with R 4.5.3 (GitHub Actions, 5 Dec 2026)
  tv <- if (identical(Sys.getenv("NOT_CRAN"), "true")) 1e-6 else 1e-4
  expect_lte(g[["hessian"]], tv); expect_lte(g[["sandwich"]], tv)
  dem_report("G3 m-2 (small Frank): diag V gap hessian ", format(g[["hessian"]], digits = 3), ", sandwich ",
             format(g[["sandwich"]], digits = 3))
  skip_on_cran()
  ## the two G05b designs (default settings: 1.6e-6 / 3.2e-6 and 5.3e-6 / 1.0e-5 in V_H / V_S) [sim]
  fits <- list(
    frank = dem_twopart(T ~ ln_P + x1, ~ ln_P + x1 + z1, data = dem_sim(1500, "frank", tau = -0.35, part_link = "logit", seed = 550002)$data,
                        family = "frank", part_link = "logit"),
    gaussian_re = dem_twopart(T ~ ln_P + x1, ~ ln_P + x1 + z1,
                              data = dem_sim(400, "gaussian", tau = 0.3, n_clusters = 40, seed = 550003, par = list(sigma_mu = 0.6))$data,
                              family = "gaussian", cluster = "cluster", random = TRUE))
  for (nm in names(fits)) {
    g <- g3_v_gap(fits[[nm]])
    expect_lte(g[["hessian"]], 1e-6, label = paste(nm, "hessian"))
    expect_lte(g[["sandwich"]], 1e-6, label = paste(nm, "sandwich"))
    dem_report("G3 m-2 (", nm, "): diag V gap hessian ", format(g[["hessian"]], digits = 3), ", sandwich ",
               format(g[["sandwich"]], digits = 3))
  }
})

test_that("G3 m-3: the Python cross-check is tail-safe on the gamma margin [cal]", {
  py <- Sys.getenv("AINFERECON_PYTHON", "")
  skip_if(!nzchar(py) || !file.exists(py), "AINFERECON_PYTHON does not point to a Python executable")
  script <- system.file("scripts", "crosscheck_python", "dem_loglik.py", package = "AInferEcon")
  skip_if(!nzchar(script), "dem_loglik.py not found")
  td <- tempfile("dem_py3"); dir.create(td)
  ## gamma quantile q = nu e^{y - x'b} from 1e-300 to 1e5: F or 1 - F far below 1e-16 (G02 (a): ValueError at q = 40
  ## for Gumbel and at q = 800; errors up to 7.9e-5 for 1e-15 < min(F, 1 - F) < 1e-6) [cal]
  qs <- c(1e-300, 1e-30, 1e-12, 1e-6, 0.5, 5, 40, 80, 300, 745, 800, 2000, 1e5)
  zs <- c(-39, 0, 20, -5, 3, 0, 1, 10, -20, 0, 2, -3, 5)
  qs <- c(qs, NA); zs <- c(zs, 0)                       # one non-participant row (required by the model frame)
  cases <- data.frame(); R <- list(); dat <- data.frame()
  for (nu in c(0.5, 1.5, 8)) {
    rows <- nrow(dat) + seq_along(qs)
    Tk <- ifelse(is.na(qs), 0, exp(13 + log(qs / nu)))
    dk <- data.frame(row = rows, x1 = 0, ln_P = 0, z1 = zs, d = as.integer(Tk > 0), y = ifelse(Tk > 0, log(Tk), NA), T = Tk)
    dat <- rbind(dat, dk)
    for (f in FAMS) {
      id <- paste(f, nu, sep = "/"); th <- th_for(f, 0.6)
      cases <- rbind(cases, data.frame(case = id, family = f, part_link = "probit", int_margin = "gamma",
                                       theta = if (length(th)) sprintf("%.17g", th) else "NA", s = nu,
                                       rows = paste(rows, collapse = ";")))
      R[[id]] <- ll_at(dk, f, "probit", "gamma", s = nu, theta = th)
    }
  }
  write.csv(dat[, c("row", "x1", "ln_P", "z1", "d", "y")], file.path(td, "data.csv"), row.names = FALSE, na = "NA")
  write.csv(cases, file.path(td, "cases.csv"), row.names = FALSE)
  if (.Platform$OS.type == "windows") py <- utils::shortPathName(py)
  st <- system2(py, c(shQuote(script), shQuote(file.path(td, "data.csv")), shQuote(file.path(td, "cases.csv")),
                      shQuote(file.path(td, "out.csv"))), stdout = TRUE, stderr = TRUE)
  expect_true(file.exists(file.path(td, "out.csv")), info = paste(st, collapse = "\n"))
  out <- read.csv(file.path(td, "out.csv"), stringsAsFactors = FALSE)
  dmax <- 0
  for (id in names(R)) {
    o <- out[out$case == id, ]
    expect_equal(nrow(o), length(R[[id]]))
    expect_true(all(is.finite(o$ll)) && all(is.finite(R[[id]])), label = id)
    d <- max(abs(o$ll - R[[id]]) / pmax(1, abs(R[[id]])))
    dmax <- max(dmax, d)
    expect_lte(d, 1e-11, label = id)
  }
  dem_report("G3 m-3: gamma tails, max |ll_R - ll_py| / max(1, |ll_R|) = ", format(dmax, digits = 3))
})

test_that("G3 m-4: distinct regular maxima within the LR band are flagged (G04 (b)) [cal] [sim]", {
  ## synthetic run table [cal]: two regular maxima of opposite sign, LL gap 0.020 (G04 (b), Gaussian)
  mk <- function(ll, tk, P) list(tab = data.frame(loglik = ll, regular = TRUE, tau_K = tk),
                                 runs = lapply(seq_len(nrow(P)), function(i) list(par = P[i, ])))
  P <- rbind(c(13, 0.2, 0.360), c(13, 0.2, -0.380), c(13, 0.2, 0.360 + 1e-4))
  a <- mk(c(-1920.27753, -1920.25719, -1920.27753), c(0.3445, -0.3634, 0.3445), P)
  mx <- .dem_maxima_flags(a$tab, a$runs, pick = 2L)
  expect_true(mx$distinct); expect_false(mx$several)
  expect_near(mx$tau_K, c(-0.3634, 0.3445), 1e-12)
  b <- mk(c(-1920.27753, -1917.0, -1920.27753), c(0.3445, -0.3634, 0.3445), P)       # gap 3.28 > 1.92: not flagged
  expect_false(.dem_maxima_flags(b$tab, b$runs, pick = 2L)$distinct)
  cc <- mk(c(-1920.27753, -1920.27750, -1920.27753), c(0.3445, -0.3634, 0.3445), P)  # gap 3e-5: the 5.4 rule too
  mc <- .dem_maxima_flags(cc$tab, cc$runs, pick = 2L)
  expect_true(mc$several && mc$distinct)
  d1 <- mk(c(-10, -10 + 1e-9), c(0.3, 0.3), P[c(1, 3), ])                                # one maximum: nothing
  md <- .dem_maxima_flags(d1$tab, d1$runs, pick = 2L)
  expect_false(md$several || md$distinct)
  skip_on_cran()
  ## the G04 (b) design [sim]: Gaussian, no exclusion restriction; tau_K -0.363 (selected) and +0.344, LL gap 0.020
  sw <- dem_sim(1200, "gaussian", tau = 0.3, exclusion = FALSE, par = list(gamma = c(0.3, -0.25, 0.15)), seed = 440011)$data
  wmsg <- character(0)
  fw <- withCallingHandlers(dem_twopart(T ~ ln_P + x1, ~ ln_P + x1, data = sw, family = "gaussian"),
                            warning = function(cnd) { wmsg <<- c(wmsg, conditionMessage(cnd)); invokeRestart("muffleWarning") })
  expect_true(fw$flags$distinct_maxima); expect_false(fw$flags$several_maxima)
  expect_true(any(grepl("distinct regular maxima", wmsg)))
  expect_near(fw$flags$distinct_tau_K, c(-0.363384, 0.344469), 1e-4)
  dem_report("G3 m-4: distinct maxima tau_K ", paste(format(fw$flags$distinct_tau_K, digits = 6), collapse = ", "))
})

test_that("G3 m-5: Frank tau_K near independence by its series; tau_inv inverted; N-3 vectorised tau_inv [arith]", {
  fr <- .dem_family("frank")
  ## G01c reference: the series theta/9 - theta^3/900 + theta^5/52920, exact to double precision below 1e-2 [arith]
  th <- c(1e-9, 1e-7, 1e-6, 1e-5, 1e-4, 1e-3, 9.99e-3, -1e-6, -1e-3)
  expect_rel(fr$tau(th), th / 9 - th^3 / 900 + th^5 / 52920, 1e-14)
  ## continuity at the switch and agreement with the Debye form above it (G01c: 3e-12 at theta 0.1) [arith]
  expect_rel(fr$tau(c(1.001e-2, 0.1)), c(1.001e-2, 0.1) / 9 - c(1.001e-2, 0.1)^3 / 900 + c(1.001e-2, 0.1)^5 / 52920, 1e-10)
  ## tau_inv: G01c gave 5.37e-8 for tau 1e-9 (truth 9e-9) and 2.28e-8 for 1e-11 [arith]
  tt <- c(1e-11, 1e-9, 1e-7, 1e-5, 9.99e-4, -1e-7)
  expect_rel(vapply(tt, fr$tau_inv, 0), 9 * tt + 7.29 * tt^3, 1e-12)
  expect_rel(fr$tau(fr$tau_inv(c(1e-9, 1e-4, 9.99e-4, 1.001e-3, 0.05))), c(1e-9, 1e-4, 9.99e-4, 1.001e-3, 0.05), 1e-11)
  ## d tau / d theta = 1/9 at theta 1e-4 (G01c: 0.10716, -3.6%), as it enters the delta-method SE of tau_K [arith]
  expect_rel(numDeriv::grad(fr$tau, 1e-4), 1 / 9, 1e-7)
  expect_rel(numDeriv::grad(fr$tau, 1e-3), 1 / 9 - 3e-6 / 900, 1e-7)
  ## N-3: tau_inv of Frank and Joe take vectors; values of TP-D04 [arith]
  expect_near(fr$tau_inv(c(-0.3, 0.05, 0.3, 0.9)), c(-2.917434, 0.450914, 2.917434, 38.281210), 1e-6)
  expect_near(.dem_family("joe")$tau_inv(c(0.05, 0.3, 0.6, 0.9)), c(1.091432, 1.772105, 3.826659, 18.738669), 1e-6)
  expect_near(.dem_family("joe90")$tau_inv(c(-0.3, -0.6)), c(1.772105, 3.826659), 1e-6)
})

## =========================================================================================================
## Interface rules (sections 1.4, 4, 5.1, 5.8, 8, 10)
## =========================================================================================================

test_that("interface: fit methods, means, elasticities and validation messages [sim]", {
  sim <- dem_sim(400, "gaussian", tau = 0.3, seed = 1)
  ctl <- list(allow_few_starts = TRUE)
  fit <- dem_twopart(T ~ ln_P + x1, ~ ln_P + x1 + z1, data = sim, n_starts = 1L, control = ctl)
  expect_s3_class(fit, "dem_twopart")
  expect_identical(names(coef(fit)), c("beta:(Intercept)", "beta:ln_P", "beta:x1", "sigma_u", "gamma:(Intercept)",
                                       "gamma:ln_P", "gamma:x1", "gamma:z1", "theta", "tau_K"))
  expect_equal(attr(logLik(fit), "df"), 9L); expect_equal(nobs(fit), 400L)
  expect_near(AIC(fit), -2 * fit$loglik + 18, 1e-9)
  expect_identical(fit$vcov_type, "sandwich")
  expect_output(print(summary(fit)), "z value"); expect_output(print(fit), "dem_twopart")
  expect_true(fit$derived[["tau_K"]])
  nd <- data.frame(x1 = c(0, 1), ln_P = c(0, -0.5), z1 = c(0, 0.3))
  b <- coef(fit); rho <- b[["theta"]]; su <- b[["sigma_u"]]
  xb <- b[[1]] + b[[2]] * nd$ln_P + b[[3]] * nd$x1; zg <- b[[5]] + b[[6]] * nd$ln_P + b[[7]] * nd$x1 + b[[8]] * nd$z1
  expect_near(dem_mean(fit, nd, "participation"), pnorm(zg), 1e-12)
  expect_rel(dem_mean(fit, nd, "unconditional"), exp(xb + su^2 / 2) * pnorm(zg + rho * su), 1e-12)
  expect_rel(dem_mean(fit, nd, "conditional"), exp(xb + su^2 / 2) * pnorm(zg + rho * su) / pnorm(zg), 1e-12)
  expect_near(dem_mean(fit, nd, "log_participants"), xb + rho * su * .dem_imr(zg), 1e-10)
  expect_rel(predict(fit, nd, type = "latent"), exp(xb + su^2 / 2), 1e-12)
  el <- dem_elasticity(fit, "ln_P", newdata = nd)
  expect_near(el$intensive, rep(-b[[2]], 2), 1e-12)
  expect_near(el$extensive, -b[[6]] * .dem_imr(zg + rho * su), 1e-10)
  ag <- attr(el, "aggregate"); expect_true(is.finite(ag[["se"]]) && ag[["se"]] > 0)
  expect_near(ag[["estimate"]], sum(el$ET * el$total) / sum(el$ET), 1e-12)
  expect_message(dem_elasticity(fit, "z1", newdata = nd, se = FALSE), "not in the intensity equation")
  expect_error(dem_icc(fit), "dem_icc needs random = TRUE")
  ## validation rules
  expect_error(dem_twopart(T ~ ln_P + x1, ~ ln_P + x1 + z1, data = sim, n_starts = 2L), "at least 8")
  expect_error(dem_twopart(T ~ ln_P + x1, ~ ln_P + x1 + z1, data = sim, family = "gaussian", rotation = 90), "rotation")
  expect_error(dem_twopart(T ~ ln_P + x1, ~ ln_P + x1 + z1, data = sim, random = TRUE), "needs 'cluster'")
  sing <- sim$data; sing$cl <- seq_len(nrow(sing))
  expect_error(dem_twopart(T ~ ln_P + x1, ~ ln_P + x1 + z1, data = sing, cluster = "cl", random = TRUE), "singleton")
  neg <- sim$data; neg$T[1] <- -1
  expect_error(dem_twopart(T ~ ln_P + x1, ~ ln_P + x1 + z1, data = neg), "finite and >= 0")
  na <- sim$data; na$x1[1:3] <- NA
  expect_message(f2 <- dem_twopart(T ~ ln_P + x1, ~ ln_P + x1 + z1, data = na, n_starts = 1L, control = ctl),
                 "3 rows dropped because of missing values")
  expect_equal(f2$n, 397L)
  expect_warning(dem_twopart(T ~ ln_P + x1, ~ ln_P + x1, data = sim, n_starts = 1L, control = ctl),
                 "identified by functional form only")
  ## dem_copula
  expect_error(dem_copula("clayton", tau = -0.4), "clayton allows tau_K > 0; use rotation 90 or 270 for tau_K < 0")
  expect_error(dem_copula("gaussian", theta = 0.3, tau = 0.2), "exactly one")
  cop <- dem_copula("joe", rotation = 180, tau = 0.4)
  expect_identical(cop$family$name, "joe180")
  set.seed(2); uu <- cop$sim(5); expect_equal(dim(uu), c(5L, 2L))
  expect_output(print(cop), "joe180")
  expect_identical(dem_copula("clayton90", tau = -0.4)$theta, dem_copula("clayton", rotation = 90, tau = -0.4)$theta)
})

test_that("interface: random intercept fit, dem_icc and dem_select on a small design [sim]", {
  skip_on_cran()
  sim <- dem_sim(300, "gaussian", tau = 0.3, n_clusters = 30, seed = 5)
  ctl <- list(allow_few_starts = TRUE)
  fr <- dem_twopart(T ~ ln_P + x1, ~ ln_P + x1 + z1, data = sim, cluster = "cluster", random = TRUE,
                    n_starts = 2L, control = ctl)
  expect_true(fr$random); expect_equal(nobs(fr), 30L)
  expect_true(all(c("sigma_mu", "gamma_mu") %in% names(coef(fr))))
  ic <- dem_icc(fr); expect_identical(ic$icc, c("ICC_y", "ICC_d", "ICC_dy"))
  m0 <- dem_mean(fr, sim$data[1:3, ], "conditional"); mz <- dem_mean(fr, sim$data[1:3, ], "conditional", re = "zero")
  expect_true(all(is.finite(m0)) && all(m0 != mz))
  sel <- suppressWarnings(dem_select(T ~ ln_P + x1, ~ ln_P + x1 + z1, sim, families = c("independence", "gaussian", "clayton"),
                                     n_starts = 1L, control = ctl))
  expect_s3_class(sel, "dem_select")
  expect_true(all(c("LR_indep", "p_indep", "dAIC") %in% names(sel$table)))
})

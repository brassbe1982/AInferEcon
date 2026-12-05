# Tests of release fix 8: the delta-method standard error of dem_elasticity() interpolates ln SBP in the
# participation index (one Chebyshev interpolant per value of (theta, s), .dem_sbp_engine) instead of one
# integrate() per row and parameter vector. The per-row columns and the aggregate estimate still use the exact
# integrals and are bitwise those of the direct computation; the standard error agrees with the exact delta
# method (every SBP its own integral, .dem_elas_se(fast = FALSE)) within a relative 1e-6; the Gaussian /
# probit / lognormal closed forms never use the engine. Labels: simulated data [sim]; parameter values,
# row choices and tolerances are test values [cal]. Heavy comparisons are behind skip_on_cran().

ctl8 <- list(allow_few_starts = TRUE)
fit8 <- function(fam, n = 300, seed = 81, tau = 0.3, ...) {
  sim <- dem_sim(n, family = fam, tau = tau, seed = seed, ...)
  suppressMessages(dem_twopart(T ~ ln_P + x1, ~ ln_P + x1 + z1, data = sim, family = fam, n_starts = 1L, control = ctl8,
              part_link = sim$par$part_link, int_margin = sim$par$int_margin))
}
rows8 <- function(fit, k) {                               # the first k rows of the estimation sample
  data.frame(ln_P = fit$model$X[seq_len(k), "ln_P"], x1 = fit$model$X[seq_len(k), "x1"],
             z1 = fit$model$Z[seq_len(k), "z1"])
}
rel8 <- function(a, b) abs(a / b - 1)
PC8 <- list(ix = 2L, iz = 2L)                              # ln_P is column 2 of both model matrices

test_that("fix 8: the Chebyshev helpers interpolate a smooth function to rounding [cal]", {
  f <- function(x) stats::pnorm(x, log.p = TRUE) + sin(x) / 3
  cf <- .dem_cheb_coef(f(.dem_cheb_pts(64L, -3, 4)))
  x <- seq(-3, 4, length.out = 101)
  expect_lt(max(abs(.dem_cheb_eval(cf, x, -3, 4) - f(x))), 1e-12)
  expect_equal(.dem_cheb_pts(32L, -3, 4), .dem_cheb_pts(64L, -3, 4)[seq(1L, 65L, by = 2L)], tolerance = 1e-15)
})

test_that("fix 8: Clayton rows and estimate are the exact integrals, the SE matches the exact delta method [sim]", {
  fit <- fit8("clayton")
  nd <- rows8(fit, 6)
  el <- dem_elasticity(fit, "ln_P", newdata = nd)
  ## reference rows written directly from the exact SBP and log-participants integrals (h = 1e-4 as in 7.2)
  ms <- .dem_mspec_par(fit$par, fit$model); D <- .dem_newX(fit, nd); h <- 1e-4
  xb <- drop(D$X %*% ms$beta); zg <- drop(D$Z %*% ms$gamma); bP <- ms$beta[2]; gP <- ms$gamma[2]
  ET <- .dem_latent(xb, ms) * .dem_sbp(zg, ms)
  ext <- -gP * (log(.dem_sbp(zg + h, ms)) - log(.dem_sbp(zg - h, ms))) / (2 * h)
  sl <- (.dem_logpart(xb + bP * h, zg + gP * h, ms) - .dem_logpart(xb - bP * h, zg - gP * h, ms)) / (2 * h)
  ## bitwise on the reference platform (complete suite); in CRAN mode to 1e-12 (relative), because the last
  ## bits differ across platforms (macOS, R 4.5.3: differences of about 2e-16 in GitHub Actions, 5 Dec 2026)
  same8 <- if (identical(Sys.getenv("NOT_CRAN"), "true")) function(a, b) expect_identical(a, b) else
    function(a, b) expect_equal(a, b, tolerance = 1e-12)
  same8(unname(el$ET), unname(ET))
  same8(unname(el$extensive), unname(ext))
  same8(unname(el$total), unname(-bP + ext))
  same8(unname(el$slope_participants), unname(sl))
  same8(unname(el$intensive), rep(-bP, 6))
  ag <- attr(el, "aggregate")
  same8(ag[["estimate"]], sum(ET * (-bP + ext)) / sum(ET))
  ## standard error: fast against the exact delta method
  se_ex <- .dem_elas_se(fit, D, PC8, fast = FALSE)
  expect_true(is.finite(ag[["se"]]) && ag[["se"]] > 0)
  expect_lt(rel8(ag[["se"]], se_ex), 1e-6)
  ## the engine: interpolated SBP at the base (theta, s) and at another one, the exact integral outside [a, b]
  D30 <- .dem_newX(fit, rows8(fit, 30))
  eng <- .dem_sbp_engine(fit$par, fit$model, D30, PC8)
  ev <- environment(eng)
  x <- seq(ev$a, ev$b, length.out = 7)
  expect_lt(max(abs(log(eng(x, ms)) - log(.dem_sbp(x, ms)))), 1e-10)
  expect_true(ev$Nfix %in% c(64L, 128L, 256L))
  p2 <- fit$par; p2[length(p2)] <- p2[length(p2)] + 0.01  # another theta: an interpolant of degree Nfix
  ms2 <- .dem_mspec_par(p2, fit$model)
  expect_lt(max(abs(log(eng(x, ms2)) - log(.dem_sbp(x, ms2)))), 1e-10)
  expect_false(is.null(get(ev$key_of(ms2), envir = ev$cache)$cf))
  out <- c(ev$a - 0.5, ev$b + 0.5)
  expect_identical(eng(out, ms), .dem_sbp(out, ms))
})

test_that("fix 8: the random-intercept means take SBP in one call, with the per-row values [sim]", {
  fit <- fit8("clayton", n = 200, seed = 82)
  m <- fit$model; m$re <- TRUE
  par <- c(unname(fit$par), log(0.5), 0.6)                 # sigma_mu = 0.5, gamma_mu = 0.6 [cal]
  ms <- .dem_mspec_par(par, m)
  xb <- drop(m$X[1:3, ] %*% ms$beta); zg <- drop(m$Z[1:3, ] %*% ms$gamma)
  gh <- .dem_gh_nodes(40L); mu <- sqrt(2) * ms$sigma_mu * gh$x; w <- gh$w / sqrt(pi)
  ref <- vapply(1:3, function(i) sum(w * exp(mu) * .dem_latent(xb[i], ms) * .dem_sbp(zg[i] + ms$gamma_mu * mu, ms)),
                numeric(1))
  expect_identical(.dem_means_re(xb, zg, ms, "unconditional"), ref)
  P <- vapply(1:3, function(i) sum(w * .dem_F1(zg[i] + ms$gamma_mu * mu, ms$link)), numeric(1))
  expect_identical(.dem_means_re(xb, zg, ms, "conditional"), ref / P)
})

test_that("fix 8: the Gaussian / probit / lognormal closed forms are unchanged [sim]", {
  fit <- fit8("gaussian")
  nd <- rows8(fit, 5)
  D <- .dem_newX(fit, nd)
  expect_identical(.dem_sbp_engine(fit$par, fit$model, D, PC8), .dem_sbp)
  el <- dem_elasticity(fit, "ln_P", newdata = nd)
  expect_identical(attr(el, "aggregate")[["se"]], .dem_elas_se(fit, D, PC8, fast = FALSE))
  ms <- .dem_mspec_par(fit$par, fit$model)
  zg <- drop(D$Z %*% ms$gamma)
  expect_identical(unname(el$extensive), unname(-ms$gamma[2] * .dem_imr(zg + ms$theta * ms$s)))
  expect_identical(unname(el$ET), unname(.dem_latent(drop(D$X %*% ms$beta), ms) * stats::pnorm(zg + ms$theta * ms$s)))
})

test_that("fix 8: fast and exact standard errors agree for other margins, links and the random intercept [sim]", {
  skip_on_cran()
  ## 30 rows: every (theta, s) of the jacobian is interpolated (3 x 30 indices > the interpolant's cost)
  for (spec in list(list(fam = "frank", part_link = "logit", int_margin = "lognormal"),
                    list(fam = "gumbel", part_link = "probit", int_margin = "gamma"),
                    list(fam = "clayton90", part_link = "probit", int_margin = "lognormal", tau = -0.3))) {
    fit <- fit8(spec$fam, n = 300, seed = 83, tau = if (is.null(spec$tau)) 0.3 else spec$tau,
                part_link = spec$part_link, int_margin = spec$int_margin)
    D <- .dem_newX(fit, rows8(fit, 30))
    se_f <- .dem_elas_se(fit, D, PC8); se_e <- .dem_elas_se(fit, D, PC8, fast = FALSE)
    expect_lt(rel8(se_f, se_e), 1e-6, label = paste(spec, collapse = "/"))
  }
  ## random intercept (Clayton, sigma_mu 0.5, gamma_mu 0.6, an illustrative variance) [cal]: one row
  fit <- fit8("clayton", n = 200, seed = 82)
  m <- fit$model; m$re <- TRUE
  V <- matrix(0, 11, 11); V[1:9, 1:9] <- fit$vcov_internal[[fit$vcov_type]]; V[10, 10] <- 0.02; V[11, 11] <- 0.01
  obj <- list(par = c(unname(fit$par), log(0.5), 0.6), model = m, vcov_internal = list(v = V), vcov_type = "v")
  D <- list(X = m$X[1, , drop = FALSE], Z = m$Z[1, , drop = FALSE])
  se_f <- .dem_elas_se(obj, D, PC8); se_e <- .dem_elas_se(obj, D, PC8, fast = FALSE)
  expect_lt(rel8(se_f, se_e), 1e-6, label = "clayton random intercept")
})

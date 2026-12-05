# Tests of the reb_ layer against REB v1.0 (frozen 3 Dec 2026): test points TP-REB-01 to TP-REB-41
# (section 13), one test_that() per test point. Expected values come from the appendix reference
# code and its output (Appendix B; 02_Monograph/audit/scripts_v02_REB/ and scripts_freeze_v10/).
# Labels: every value from reb_sim(), from the legacy simulator and from the base R generators
# below is a simulation output; hand examples are arithmetic test values; the OpenRouter figures of
# TP-REB-15 are data of grade P with calibrated epsilon. Nothing here is an estimate from data.
# Legacy data (100,000 rows) and the Monte Carlo test points (TP-REB-36 to 38, 40(f)) are behind
# skip_on_cran(). The Monte Carlo test points run a reduced number of replications by default;
# set the environment variable AINFERECON_FULL_MC=true for the full reference designs (slow).

## ---- helpers ----------------------------------------------------------------------------------
reb_t_close <- function(object, expected, tol) {
  a <- as.numeric(object); e <- as.numeric(expected)
  d <- if (length(a) == length(e)) max(abs(a - e)) else Inf
  expect_true(is.finite(d) && d <= tol,
              info = sprintf("max abs difference %.3g exceeds %.3g (got %s)", d, tol,
                             paste(format(a, digits = 12), collapse = ", ")))
}
reb_t_rel <- function(object, expected, tol) {
  a <- as.numeric(object); e <- as.numeric(expected)
  d <- if (length(a) == length(e)) max(abs(a / e - 1)) else Inf
  expect_true(is.finite(d) && d <= tol,
              info = sprintf("max relative difference %.3g exceeds %.3g (got %s)", d, tol,
                             paste(format(a, digits = 12), collapse = ", ")))
}
reb_t_cache <- new.env()
reb_t_cached <- function(key, expr) {
  if (!exists(key, envir = reb_t_cache, inherits = FALSE)) assign(key, expr, envir = reb_t_cache)
  get(key, envir = reb_t_cache)
}
reb_t_full_mc <- function() identical(toupper(Sys.getenv("AINFERECON_FULL_MC")), "TRUE")

## default cells, seed 1 (simulation), with the instrument column log(price_list)
reb_t_sim <- function(cell) reb_t_cached(paste0("sim_", cell), {
  s <- reb_sim(cell, seed = 1); if (!is.null(s$price_list)) s$ln_Plist <- log(s$price_list)
  s$ln_T <- log(s$tokens); s$ln_P <- log(s$price); s
})
reb_t_est <- function(s, iv = TRUE, ...) {
  if (iv) {
    suppressMessages(reb_elasticities(s, "tokens", "price", "efficiency", shifters = "shifter", id = "id",
                                      time = "time", fe = "twoway", method = "iv", instruments = "ln_Plist", ...))
  } else {
    suppressMessages(reb_elasticities(s, "tokens", "price", "efficiency", shifters = "shifter", id = "id",
                                      time = "time", fe = "twoway", ...))
  }
}
reb_t_iv <- function(cell) reb_t_cached(paste0("iv_", cell), reb_t_est(reb_t_sim(cell)))

## panels B and U of Appendix A.2 (base R generator; simulation)
reb_t_mk <- function(N, TT, seed, unbal = FALSE) {
  set.seed(seed); dd <- expand.grid(t = 1:TT, id = 1:N); a <- rnorm(N)[dd$id]; ft <- rnorm(TT)[dd$t]
  dd$z <- rnorm(nrow(dd)) + 0.3 * ft; dd$w <- rnorm(nrow(dd)) + 0.5 * a; v <- rnorm(nrow(dd))
  dd$x <- 0.8 * dd$z + 0.4 * dd$w + 0.5 * a + 0.6 * v + rnorm(nrow(dd))
  dd$y <- 1 - 0.9 * dd$x + 0.7 * dd$w + a + 0.5 * ft + v + rnorm(nrow(dd))
  if (unbal) { dd <- dd[-sample(nrow(dd), round(0.2 * nrow(dd))), ]; dd <- dd[ave(dd$t, dd$id, FUN = length) >= 2, ] }
  dd[order(dd$id, dd$t), ]
}
reb_t_B <- function() reb_t_cached("B", {
  B <- reb_t_mk(40, 8, 11)
  set.seed(21); B$z2 <- 0.5 * B$z + rnorm(nrow(B)) * (1 + abs(B$w))         # block E5
  set.seed(22); B$zw <- 0.02 * B$x + rnorm(nrow(B))                         # block E6
  B
})
reb_t_U <- function() reb_t_cached("U", reb_t_mk(40, 8, 12, unbal = TRUE))
## the audit's design of TP-REB-40(b) and the panel mk2 of TP-REB-40(e)
reb_t_x1 <- function(seed, delta, n = 3000) {
  set.seed(seed); z1 <- rnorm(n); z2 <- rnorm(n); u <- rnorm(n); v1 <- 0.6 * u + rnorm(n); v2 <- -0.4 * u + rnorm(n)
  x1 <- z1 + z2 + v1; x2 <- z1 + (1 + delta) * z2 + v2; y <- -0.8 * x1 + 0.3 * x2 + u
  data.frame(y, x1, x2, z1, z2)
}
reb_t_mk2 <- function(N, TT, seed, delta) {
  set.seed(seed); dd <- expand.grid(t = 1:TT, id = 1:N); a <- rnorm(N)[dd$id]; ft <- rnorm(TT)[dd$t]; n <- nrow(dd)
  dd$z1 <- rnorm(n) + 0.3 * ft; dd$z2 <- rnorm(n); u <- rnorm(n)
  dd$x1 <- dd$z1 + dd$z2 + 0.5 * a + 0.6 * u + rnorm(n); dd$x2 <- dd$z1 + (1 + delta) * dd$z2 + 0.3 * ft - 0.4 * u + rnorm(n)
  dd$y <- 1 - 0.8 * dd$x1 + 0.3 * dd$x2 + a + 0.5 * ft + u; dd[order(dd$id, dd$t), ]
}
reb_t_iv2 <- function(s, fe = "none", vcov = "HC1", ...) {
  suppressWarnings(reb_iv(s, "y", c("x1", "x2"), instruments = c("z1", "z2"), fe = fe, vcov = vcov, ...))
}
## Cragg-Donald minimum-eigenvalue form (classical variance) on transformed data, written from section 7.3
reb_t_cd <- function(s, id = NULL, time = NULL, fe = "none") {
  tr <- function(v) .reb_within(v, id, time, fe)
  X <- cbind(tr(s$x1), tr(s$x2)); Z <- cbind(tr(s$z1), tr(s$z2))
  if (fe == "none") { Z <- cbind(1, Z) }
  k_abs <- switch(fe, none = 0, twoway = length(unique(id)) + length(unique(time)) - 1)
  P <- solve(crossprod(Z), crossprod(Z, X)); R <- X - Z %*% P
  ie <- if (fe == "none") 2:3 else 1:2
  Pi <- P[ie, , drop = FALSE]
  Zt <- if (fe == "none") qr.resid(qr(Z[, 1, drop = FALSE]), Z[, ie]) else Z
  Sig <- crossprod(R) / (nrow(Z) - ncol(Z) - k_abs)
  min(Re(eigen(solve(Sig) %*% t(Pi) %*% crossprod(Zt) %*% Pi, only.values = TRUE)$values)) / 2
}

## legacy data and fits (TP-REB-01; behind skip_on_cran)
reb_t_legacy <- function() reb_t_cached("legacy", {
  d <- reb_legacy$simulate_panel(); d$maturity2 <- d$maturity^2; d
})
reb_t_legacy_iv <- function() reb_t_cached("legacy_iv", suppressMessages(
  reb_iv(reb_t_legacy(), y = "ln_tokens", endog = "ln_price",
         exog = c("maturity", "maturity2", "ln_eff", "agent_autonomy"), instruments = "ln_price_list",
         id = "developer_id", time = "year", fe = "twoway")))
reb_t_legacy_el <- function() reb_t_cached("legacy_el", suppressMessages(
  reb_elasticities(reb_t_legacy(), tokens = "tokens", price = "price_token", efficiency = "efficiency",
                   shifters = c("maturity", "maturity2", "agent_autonomy"), id = "developer_id", time = "year",
                   fe = "twoway", method = "iv", instruments = "ln_price_list")))

## the withdrawn v0.1 two-lines procedure (break chosen and tested on the same sample), rebuilt in the
## tests from the internal steps for the negative control of TP-REB-37(c) only; not package code.
reb_t_twolines_v01 <- function(y, x, C = NULL, id = NULL, time = NULL, fe = "none", vcov = "cluster", cl = id) {
  sel <- .reb_tl_select(y, x, C, id, time, fe, vcov, cl, "inverted", 20L)
  if (sel$status != "ok") return(list(status = "not_testable", reject = FALSE))
  .reb_tl_test(y, x, C, id, time, fe, vcov, cl, sel$xc, "inverted", 0.05)
}

## ================================================================================================
## 13.1 Port and engine
## ================================================================================================

test_that("TP-REB-01: port of the Inference Economy helpers on the legacy data", {
  skip_on_cran()
  d <- reb_t_legacy()
  expect_message(f <- reb_iv(d, y = "ln_tokens", endog = "ln_price",
                             exog = c("maturity", "maturity2", "ln_eff", "agent_autonomy"),
                             instruments = "ln_price_list", id = "developer_id", time = "year", fe = "twoway"),
                 class = "reb_instrument_level")
  reb_t_close(f$coefficients[c("ln_price", "ln_eff", "maturity", "maturity2")],
              c(-0.868733539540289, 1.09908123128356, 1.99953709186906, -1.50441677475918), 1e-8)
  reb_t_close(sqrt(diag(f$vcov))[c("ln_price", "ln_eff")], c(0.0262989384436859, 0.0189222065604519), 1e-8)
  reb_t_close(f$iv$F_robust, 34553.0279265059, 1e-8)
  o <- suppressMessages(reb_elasticities(d, tokens = "tokens", price = "price_token", efficiency = "efficiency",
                                         shifters = c("maturity", "maturity2", "agent_autonomy"),
                                         id = "developer_id", time = "year", fe = "twoway"))
  reb_t_close(o$coefficients["ln_P"], -0.502560025037249, 1e-8)
  reb_t_close(sqrt(o$vcov["ln_P", "ln_P"]), 0.0138788075718829, 1e-8)
  sh <- sd(log(d$price_token * d$tokens / d$software_output))
  reb_t_close(sh, 0.6091, 1e-4)
  expect_gt(sh, 0)
})

test_that("TP-REB-02: cluster, HC1, HC3 and Newey-West variances", {
  set.seed(31); n <- 120; xs <- as.numeric(arima.sim(list(ar = 0.6), n)); es <- as.numeric(arima.sim(list(ar = 0.5), n))
  ys <- 2 - 1.1 * xs + es
  ts <- data.frame(t = 1:n, tok = exp(ys), pr = exp(xs))
  f_nw <- suppressMessages(reb_elasticities(ts, "tok", "pr", time = "t"))
  f_h1 <- suppressMessages(reb_elasticities(ts, "tok", "pr", vcov = "HC1"))
  f_h3 <- suppressMessages(reb_elasticities(ts, "tok", "pr", vcov = "HC3"))
  expect_identical(f_nw$vcov_type, "NW")
  reb_t_close(f_nw$coefficients["ln_P"], -1.05108074, 1e-7)
  reb_t_close(c(f_nw$table$se[1], f_h1$table$se[1], f_h3$table$se[1]), c(0.07998505, 0.07774764, 0.07902696), 1e-7)
  ## (c) reference distribution of the Newey-West fit: t with n - k_reg = 118
  expect_equal(f_nw$df, 118)
  reb_t_close(qt(0.975, f_nw$df), 1.980272, 1e-6)
  B <- reb_t_B(); U <- reb_t_U()
  skip_if_not_installed("sandwich")
  l <- lm(ys ~ xs)
  reb_t_close(f_nw$vcov, sandwich::NeweyWest(l, lag = 4, prewhite = FALSE, adjust = TRUE), 1e-10)
  reb_t_close(f_h1$vcov, sandwich::vcovHC(l, type = "HC1"), 1e-10)
  reb_t_close(f_h3$vcov, sandwich::vcovHC(l, type = "HC3"), 1e-10)
  skip_if_not_installed("plm")
  for (s in list(B, U)) {
    f <- .reb_engine(s$y, as.matrix(s[c("x", "w")]), NULL, s$id, s$t, "twoway", "cluster")
    m <- plm::plm(y ~ x + w, data = s, index = c("id", "t"), model = "within", effect = "twoways")
    reb_t_close(f$V, plm::vcovHC(m, type = "sss")[c("x", "w"), c("x", "w")], 1e-10)
  }
})

test_that("TP-REB-03: engine identities on balanced and unbalanced panels", {
  for (s in list(reb_t_B(), reb_t_U())) {
    f <- .reb_engine(s$y, as.matrix(s[c("x", "w")]), NULL, s$id, s$t, "twoway", "cluster")
    l <- lm(y ~ x + w + factor(id) + factor(t), s)
    reb_t_close(f$coef, coef(l)[c("x", "w")], 1e-10)
    fi <- reb_iv(s, "y", "x", "w", "z", id = "id", time = "t", fe = "twoway")
    xh <- fitted(lm(x ~ z + w + factor(id) + factor(t), s)); l2 <- lm(s$y ~ xh + s$w + factor(s$id) + factor(s$t))
    reb_t_close(fi$coefficients, coef(l2)[2:3], 1e-10)
    rf <- lm(y ~ z + w + factor(id) + factor(t), s); fs <- lm(x ~ z + w + factor(id) + factor(t), s)
    reb_t_close(fi$coefficients["x"], coef(rf)["z"] / coef(fs)["z"], 1e-10)
  }
  U <- reb_t_U()
  cf <- U$x - ave(U$x, U$id) - ave(U$x, U$t) + mean(U$x)
  dev <- max(abs(cf - .reb_within(U$x, U$id, U$t, "twoway")))
  expect_gt(dev, 1e-2)
  reb_t_close(dev, 0.216, 1e-3)
  ## External cross-check of reb_iv (tests only): ivreg with sandwich (fe = "none"; cluster, HC1,
  ## HC3, classical) and fixest (two-way effects, unit clusters, absorbed effects not counted).
  skip_if_not_installed("ivreg")
  skip_if_not_installed("sandwich")
  for (s in list(reb_t_B(), reb_t_U())) {
    m <- ivreg::ivreg(y ~ x + w | z + w, data = s)
    fc <- reb_iv(s, "y", "x", "w", "z", id = "id", vcov = "cluster")
    reb_t_close(fc$coefficients, coef(m), 1e-10)
    reb_t_close(fc$vcov, sandwich::vcovCL(m, cluster = ~id, type = "HC1"), 1e-12)
    reb_t_close(reb_iv(s, "y", "x", "w", "z", vcov = "HC1")$vcov, sandwich::vcovHC(m, type = "HC1"), 1e-12)
    reb_t_close(reb_iv(s, "y", "x", "w", "z", vcov = "HC3")$vcov, sandwich::vcovHC(m, type = "HC3"), 1e-12)
    reb_t_close(reb_iv(s, "y", "x", "w", "z", vcov = "classical")$vcov, vcov(m), 1e-12)
  }
  skip_if_not_installed("fixest")
  for (s in list(reb_t_B(), reb_t_U())) {
    ft <- reb_iv(s, "y", "x", "w", "z", id = "id", time = "t", fe = "twoway")
    fx <- fixest::feols(y ~ w | id + t | x ~ z, data = s, cluster = ~id, ssc = fixest::ssc(K.fixef = "none"))
    reb_t_close(ft$coefficients, coef(fx)[c("fit_x", "w")], 1e-10)
    reb_t_close(ft$vcov, vcov(fx)[c("fit_x", "w"), c("fit_x", "w")], 1e-9)        # fixest demeans iteratively
    reb_t_rel(ft$iv$F_robust, fixest::fitstat(fx, "ivwald1")[[1]]$stat, 1e-8)
  }
})

test_that("TP-REB-04: results do not depend on the row order", {
  s <- reb_t_sim("tokens_not_dollars"); set.seed(7); sp <- s[sample(nrow(s)), ]
  a <- reb_t_est(s); b <- reb_t_est(sp)
  reb_t_close(b$coefficients, a$coefficients, 1e-12); reb_t_close(b$vcov, a$vcov, 1e-12)
  reb_t_close(b$theta, a$theta, 1e-12); reb_t_close(b$iv$F_eff, a$iv$F_eff, 1e-12)
  a2 <- suppressMessages(reb_iv(s, "ln_T", "ln_P", "shifter", "ln_Plist", id = "id", time = "time", fe = "twoway"))
  b2 <- suppressMessages(reb_iv(sp, "ln_T", "ln_P", "shifter", "ln_Plist", id = "id", time = "time", fe = "twoway"))
  reb_t_close(b2$coefficients, a2$coefficients, 1e-12); reb_t_close(b2$iv$AR$lo, a2$iv$AR$lo, 1e-12)
  reb_t_close(unlist(reb_backfire(b)[c("statistic", "p_value")]), unlist(reb_backfire(a)[c("statistic", "p_value")]), 1e-12)
  k1 <- reb_t_sim("tkc_inverted_u"); set.seed(99); kk <- k1[sample(nrow(k1)), ]
  ua <- reb_utest(k1, "ln_T", "age", "ln_P", id = "id", time = "time", fe = "unit")
  ub <- reb_utest(kk, "ln_T", "age", "ln_P", id = "id", time = "time", fe = "unit")
  reb_t_close(c(ub$t_lo, ub$t_hi, ub$fieller$lo, ub$fieller$hi), c(ua$t_lo, ua$t_hi, ua$fieller$lo, ua$fieller$hi), 1e-12)
  oa <- reb_twolines(k1, "ln_T", "age", "ln_P", id = "id", time = "time", fe = "unit")
  ob <- reb_twolines(kk, "ln_T", "age", "ln_P", id = "id", time = "time", fe = "unit")
  reb_t_close(c(ob$xc, ob$t1, ob$t2, ob$p_value), c(oa$xc, oa$t1, oa$t2, oa$p_value), 6e-14)
})

## ================================================================================================
## 13.2 Elasticities
## ================================================================================================

test_that("TP-REB-05: exact recovery without shocks", {
  sx <- reb_sim("tokens_not_dollars", seed = 1, sd_u = 0, sd_price = 0, load = 0)
  f <- reb_t_est(sx, iv = FALSE)
  reb_t_close(f$theta, c(0.8, 0.5, 0.3), 1e-10)
  expect_identical(names(f$theta), c("epsilon", "xi", "eta_E"))
})

test_that("TP-REB-06: declaring the price index", {
  sx <- reb_sim("tokens_not_dollars", seed = 1, sd_u = 0, sd_price = 0, load = 0)
  ft <- suppressMessages(reb_elasticities(sx, "tokens", "price_task", "efficiency", shifters = "shifter", id = "id",
                                          time = "time", fe = "twoway", price_index = "task"))
  reb_t_close(ft$theta, c(0.8, 0.5, 0.3), 1e-10)
  fm <- suppressMessages(reb_elasticities(sx, "tokens", "price_task", "efficiency", shifters = "shifter", id = "id",
                                          time = "time", fe = "twoway", price_index = "matched"))
  reb_t_close(fm$theta["xi"], -0.3, 1e-10)
  for (pidx in c("hedonic", "frontier")) {
    expect_error(reb_elasticities(sx, "tokens", "price", "efficiency", id = "id", time = "time", fe = "twoway",
                                  price_index = pidx), class = "reb_error_index")
    expect_error(reb_elasticities(sx, "tokens", "price", id = "id", time = "time", fe = "twoway",
                                  price_index = pidx), class = "reb_error_index")
  }
})

test_that("TP-REB-07: OLS and IV in the default cells", {
  exp_tab <- rbind(
    tokens_not_dollars = c(0.48398252, 0.83579819, 0.03847232, 0.48088425, 0.04841996, 0.31668244, 0.02704163),
    double_backfire    = c(1.34199126, 1.51789910, 0.01923616, -0.00955788, 0.02420998, 0.50834122, 0.01352081),
    no_backfire        = c(0.24531003, 0.71439759, 0.05129643, 0.07451233, 0.06455995, -0.21109008, 0.03605550),
    knife_edge         = c(0.68398252, 1.03579819, 0.03847232, -0.01911575, 0.04841996, 0.01668244, 0.02704163))
  ses <- NULL
  for (cl in rownames(exp_tab)) {
    o <- reb_t_est(reb_t_sim(cl), iv = FALSE); i <- reb_t_iv(cl)
    expect_equal(i$df, 299)
    got <- c(o$theta["epsilon"], i$theta["epsilon"], i$table$se[1], i$theta["xi"], i$table$se[2],
             i$theta["eta_E"], i$table$se[3])
    reb_t_close(got, exp_tab[cl, ], 1e-6)
    ses <- rbind(ses, i$table$se / reb_truth(reb_t_sim(cl))$load_B)
  }
  reb_t_close(sweep(ses, 2, ses[1, ]), matrix(0, 4, 3), 1e-10)                # se proportional to load_B
  s <- reb_t_sim("tokens_not_dollars")
  expect_message(i <- reb_elasticities(s, "tokens", "price", "efficiency", shifters = "shifter",
                                                         id = "id", time = "time", fe = "twoway", method = "iv",
                                                         instruments = "ln_Plist"),
                 class = "reb_instrument_level")
  reb_t_close(i$iv$F_robust, 19875.1056, 1e-3)
  expect_equal(unname(i$iv$n_instrument_values), 80L)
  expect_equal(i$iv$n_clusters, 300L)
  expect_true("reb_instrument_level" %in% i$notes)
})

test_that("TP-REB-08: structural map and delta method", {
  i <- reb_t_iv("tokens_not_dollars")
  A <- rbind(c(-1, 0), c(1, 1), c(0, 1))
  J <- numDeriv::jacobian(function(b) .reb_map(c(ln_P = b[1], ln_E = b[2]), i$vcov)$theta,
                          unname(i$coefficients[c("ln_P", "ln_E")]))
  reb_t_close(J, A, 1e-8)
  V <- i$vcov
  reb_t_close(i$theta_vcov["xi", "xi"], V["ln_P", "ln_P"] + V["ln_E", "ln_E"] + 2 * V["ln_P", "ln_E"], 1e-12)
  reb_t_close(i$theta_vcov[1, 1] + i$theta_vcov[2, 2] + 2 * i$theta_vcov[1, 2], V["ln_E", "ln_E"], 1e-12)
  skip_on_cran()
  L <- reb_t_legacy_el()
  reb_t_close(L$theta, c(0.868733540, 1.230347692, 1.099081231), 1e-8)
  reb_t_close(L$table$se, c(0.026298938, 0.034995251, 0.018922207), 1e-8)
  reb_t_close(c(L$theta["xi"], L$table$se[2]), c(1.23034769174327, 0.0349952508498382), 1e-8)
})

test_that("TP-REB-09: hand example of the two maps", {
  Vh <- matrix(c(0.0025, -0.0010, -0.0010, 0.0100), 2, dimnames = list(c("ln_P", "ln_E"), c("ln_P", "ln_E")))
  m <- .reb_map(c(ln_P = -0.90, ln_E = 0.25), Vh, "matched")
  reb_t_close(m$theta, c(0.90, 0.35, 0.25), 1e-6)
  reb_t_close(sqrt(diag(m$V)), c(0.050000, 0.102470, 0.100000), 1e-6)
  reb_t_close(m$V["epsilon", "xi"], -0.0015, 1e-6)
  k <- .reb_map(c(ln_P = -0.90, ln_E = -0.65), Vh, "task")
  reb_t_close(k$theta, c(0.90, 0.35, 0.25), 1e-6)
  reb_t_close(sqrt(diag(k$V)), c(0.050000, 0.100000, 0.120416), 1e-6)
})

test_that("TP-REB-10: omitted efficiency and the sources of the bias", {
  s <- reb_t_sim("tokens_not_dollars")
  ou <- function(s, eff = TRUE) suppressMessages(reb_elasticities(s, "tokens", "price", if (eff) "efficiency",
                                                                  shifters = "shifter", id = "id", time = "time",
                                                                  fe = "unit"))
  long <- ou(s); short <- ou(s, FALSE)
  reb_t_close(c(-long$coefficients["ln_P"], -short$coefficients["ln_P"]), c(1.039802, 1.475586), 1e-5)
  aux <- .reb_engine(log(s$efficiency), cbind(ln_P = log(s$price), shifter = s$shifter), NULL, s$id, s$time, "unit", "cluster")
  reb_t_close(aux$coef["ln_P"], -0.671561, 1e-5)
  reb_t_close(short$coefficients["ln_P"], long$coefficients["ln_P"] + long$coefficients["ln_E"] * aux$coef["ln_P"], 1e-10)
  m7 <- function(...) -ou(reb_sim("tokens_not_dollars", seed = 1, ...))$coefficients["ln_P"]
  reb_t_close(c(m7(g_B = 0), m7(load = 0), m7(g_B = 0, load = 0)), c(0.676258, 1.167005, 0.801611), 1e-5)
})

test_that("TP-REB-11: a power proxy of E", {
  s <- reb_t_sim("tokens_not_dollars"); s2 <- s; s2$efficiency <- s$efficiency^2.5
  i <- reb_t_iv("tokens_not_dollars"); i2 <- reb_t_est(s2)
  tt <- function(f) unname(f$theta["eta_E"] / f$table$se[3])
  reb_t_close(c(tt(i), tt(i2)), c(11.71092473, 11.71092473), 1e-7)
  reb_t_close(c(i2$theta["eta_E"], i2$theta["xi"]), c(0.126673, 0.290875), 1e-5)
  b_tok <- reb_backfire(i2, type = "token")
  reb_t_close(b_tok$statistic, 11.71092473, 1e-7)
})

test_that("TP-REB-12: a unit value is not a price index", {
  s <- reb_t_sim("tokens_not_dollars"); s$puv <- s$spend / s$tokens
  expect_warning(fT <- reb_elasticities(s, "tokens", "puv", id = "id", time = "time", fe = "twoway",
                                        price_index = "unit_value"), class = "reb_unit_value")
  fS <- suppressWarnings(reb_elasticities(s, "spend", "puv", id = "id", time = "time", fe = "twoway",
                                          price_index = "unit_value"))
  reb_t_close(fT$coefficients["ln_P"], -0.55852755, 1e-8)
  reb_t_close(fT$coefficients["ln_P"], fS$coefficients["ln_P"] - 1, 1e-10)
  expect_true(all(is.na(fT$theta)))
  expect_identical(fT$estimand, "unit-value slope; not an elasticity")
  expect_error(reb_backfire(fT), class = "reb_error_index")
  set.seed(5); lt <- rnorm(200)
  cs <- data.frame(tok = exp(lt), puv = 50 / exp(lt))
  fC <- suppressWarnings(reb_elasticities(cs, "tok", "puv", price_index = "unit_value"))
  reb_t_close(fC$coefficients["ln_P"], -1, 1e-10)
})

## ================================================================================================
## 13.3 Backfire tests
## ================================================================================================

test_that("TP-REB-13: backfire tests in the default cells", {
  ex <- rbind(
    tokens_not_dollars = c(11.71092, 1.255e-26, -4.26805, 1.000, 1.325e-05, 4.26805, 1.325e-05, 1),
    double_backfire    = c(37.59694, 1.225e-115, 26.92321, 3.304e-82, 1.000, -26.92321, 1.000, 0),
    no_backfire        = c(-5.85459, 1.000, -5.56769, 1.000, 2.874e-08, -5.85459, 1.000, 0),
    knife_edge         = c(0.61692, 0.2689, 0.93049, 0.1764, 0.8236, -0.93049, 0.8236, 0))
  for (cl in rownames(ex)) {
    b <- reb_backfire(reb_t_iv(cl))
    expect_s3_class(b, "reb_backfire")
    r <- function(nm) b[b$test == nm, ]
    reb_t_close(c(r("token")$statistic, r("spend_price")$statistic, r("tokens_not_dollars")$statistic),
                ex[cl, c(1, 3, 6)], 1e-4)
    reb_t_rel(c(r("token")$p_value, r("spend_price")$p_value, r("spend_price_reverse")$p_value,
                r("tokens_not_dollars")$p_value), ex[cl, c(2, 4, 5, 7)], 1e-3)
    expect_identical(r("tokens_not_dollars")$reject, as.logical(ex[cl, 8]))
    expect_equal(unique(b$df), 299)
    reb_t_close(r("spend_efficiency")$statistic, r("token")$statistic, 0)
  }
  expect_output(print(reb_backfire(reb_t_iv("knife_edge"))), "not rejected")
})

test_that("TP-REB-14: hand example and the legacy fit", {
  Vh <- matrix(c(0.0025, -0.0010, -0.0010, 0.0100), 2, dimnames = list(c("ln_P", "ln_E"), c("ln_P", "ln_E")))
  m <- .reb_map(c(ln_P = -0.90, ln_E = 0.25), Vh)
  hf <- structure(list(theta = m$theta, theta_vcov = m$V, df = 49, price_index = "matched"), class = c("reb_fit", "ie_fit"))
  b <- reb_backfire(hf); r <- function(nm) b[b$test == nm, ]
  reb_t_close(c(r("token")$statistic, r("token")$p_value), c(2.5, 0.007908), 1e-6)
  reb_t_close(c(r("spend_price")$statistic, r("spend_price")$p_value), c(-2.0, 0.974470), 1e-6)
  reb_t_close(r("spend_price_reverse")$p_value, 0.025530, 1e-6)
  reb_t_close(c(r("tokens_not_dollars")$statistic, r("tokens_not_dollars")$p_value), c(2.0, 0.025530), 1e-6)
  expect_true(r("tokens_not_dollars")$reject)
  skip_on_cran()
  L <- reb_t_legacy_el()
  b1 <- reb_backfire(L, type = "token", threshold = 1, df = Inf)
  reb_t_close(b1$statistic, 5.236240867, 1e-8)
  reb_t_close(b1$statistic, 5.23624086688926, 1e-8)
  reb_t_rel(b1$p_value, 8.194003e-08, 1e-6)
  expect_match(paste(capture.output(print(b1)), collapse = " "), "not a backfire[[:space:]]+condition")
  b0 <- reb_backfire(L)
  expect_equal(unique(b0$df), 9999)
  reb_t_close(c(b0$statistic[b0$test == "token"], b0$statistic[b0$test == "spend_price"]),
              c(58.0842001, -4.9913216), 1e-6)
})

## ================================================================================================
## 13.4 Decomposition
## ================================================================================================

test_that("TP-REB-15: arithmetic on the OpenRouter figures (data, grade P; calibrated epsilon)", {
  dT <- log(44); dP <- log(7.6) - log(44)
  for (e in c(0.5, 1)) {
    r <- reb_decompose(dlnT = dT, dlnP = dP, epsilon = e, price_index = "unit_value")
    expect_s3_class(r, "reb_decomposition")
    ch <- attr(r, "changes")
    reb_t_close(c(ch$dlnT, ch$dlnSpend, ch$dlnP), c(3.784190, 2.028148, -1.756041), 1e-6)
    arc <- r$value[r$term == "arc"]
    reb_t_close(c(arc, 1 + ch$dlnSpend / -ch$dlnP), c(2.154955, 2.154955), 1e-6)
    pr <- r$value[r$term == "price_response"]; co <- r$value[r$term == "composite"]
    reb_t_close(c(pr, co), if (e == 0.5) c(0.878021, 2.906169) else c(1.756041, 2.028148), 1e-6)
    expect_false(any(r$identified[r$term %in% c("price_response", "composite")]))
    expect_true(all(r$basis == "calibration"))
  }
  ra <- reb_decompose(dlnT = dT, dlnP = dP, epsilon = dT / -dP, price_index = "unit_value")
  reb_t_close(ra$value[ra$term %in% c("price_response", "composite")], c(3.784190, 0), 1e-6)
  expect_output(print(ra), "not evidence of epsilon > 1")
  rm <- reb_decompose(dlnT = dT, dlnP = dP, epsilon = 1, price_index = "unit_value", dlnP_matched = -0.07,
                      matched_index = "other")
  reb_t_close(rm$value[match(c("price_response", "composite", "mix"), rm$term)], c(0.07, 3.714190, -1.686041), 1e-6)
  expect_identical(rm$index[rm$term == "mix"], "other")
  expect_error(reb_decompose(dlnT = dT, dlnP = dP, epsilon = 1, price_index = "unit_value", dlnP_matched = -0.07),
               class = "reb_error_input")
})

test_that("TP-REB-16: hand example of the decomposition", {
  Vh <- matrix(c(0.0025, -0.0010, -0.0010, 0.0100), 2, dimnames = list(c("ln_P", "ln_E"), c("ln_P", "ln_E")))
  V2 <- .reb_map(c(ln_P = -0.90, ln_E = 0.25), Vh)$V[1:2, 1:2]
  r <- reb_decompose(dlnT = 1.2, dlnP = -0.5, dlnE = 0.4, epsilon = 0.90, xi = 0.35, vcov = V2)
  expect_identical(r$term, c("demand_shift", "cheaper_tasks", "scope", "mechanical_saving"))
  reb_t_close(r$value, c(0.65, 0.81, 0.14, -0.40), 1e-8)
  reb_t_close(r$se, c(0.051234754, 0.045, 0.040987803, 0), 1e-8)
  r2 <- reb_decompose(dlnT = 1.2, dlnP = -0.5, epsilon = 0.90, vcov = V2)
  expect_identical(r2$term, c("price_response", "composite"))
  reb_t_close(c(r2$value, r2$se), c(0.45, 0.75, 0.025, 0.025), 1e-8)
  expect_identical(r2$identified, c(TRUE, FALSE))
})

reb_t_changes <- function() reb_t_cached("changes", {
  s <- reb_t_sim("tokens_not_dollars"); t <- reb_truth(s)
  f <- function(v) tapply(v, s$id, function(z) z[length(z)] - z[1])
  list(dlT = mean(f(log(s$tokens))), dlP = mean(f(log(s$price))), dlE = mean(f(log(s$efficiency))),
       dlB = mean(f(t$ln_B)), dlS = mean(f(log(s$spend))))
})

test_that("TP-REB-17: exact four terms with the true elasticities", {
  ch <- reb_t_changes()
  r <- reb_decompose(dlnT = ch$dlT, dlnP = ch$dlP, dlnE = ch$dlE, epsilon = 0.8, xi = 0.5)
  reb_t_close(r$value, c(0.546398316, 1.288396802, 0.366879597, -0.733759194), 1e-8)
  reb_t_close(sum(r$value), ch$dlT, 1e-10)
  reb_t_close(r$value[1], ch$dlB, 1e-10)
  reb_t_close(attr(r, "changes")$dlnSpend, ch$dlS, 1e-10)
  expect_true(all(r$identified)); expect_true(all(r$basis == "calibration"))
})

test_that("TP-REB-18: E not observed", {
  ch <- reb_t_changes(); t <- reb_truth(reb_t_sim("tokens_not_dollars"))
  r <- reb_decompose(dlnT = ch$dlT, dlnP = ch$dlP, epsilon = 0.8)
  reb_t_close(r$value, c(0.70138945, 0.76652607), 1e-8)
  reb_t_close(r$value[2], ch$dlB + t$eta_E * ch$dlE, 1e-8)
  rk <- reb_decompose(dlnT = ch$dlT, dlnP = ch$dlP - ch$dlE, epsilon = 0.8, price_index = "task")
  expect_identical(rk$term, c("cheaper_tasks", "composite"))
  reb_t_close(rk$value, c(1.28839680, 0.17951872), 1e-8)
  reb_t_close(rk$value[2], ch$dlB + (t$xi - 1) * ch$dlE, 1e-8)
})

test_that("TP-REB-19: additivity over sub-periods; the arc value", {
  s <- reb_t_sim("tokens_not_dollars")
  g <- function(a, b) { ff <- function(v) mean(tapply(v, s$id, function(z) z[b] - z[a]))
    c(ff(log(s$tokens)), ff(log(s$price)), ff(log(s$efficiency))) }
  h1 <- g(1, 10); h2 <- g(10, 20)
  r <- reb_decompose(dlnT = c(h1[1], h2[1]), dlnP = c(h1[2], h2[2]), dlnE = c(h1[3], h2[3]), epsilon = 0.8, xi = 0.5,
                     labels = c("1-10", "10-20"))
  ch <- reb_t_changes()
  whole <- reb_decompose(dlnT = ch$dlT, dlnP = ch$dlP, dlnE = ch$dlE, epsilon = 0.8, xi = 0.5)
  reb_t_close(r$value[r$label == "1-10"] + r$value[r$label == "10-20"], whole$value, 1e-10)
  reb_t_close(r$value[r$label == "total"], whole$value, 1e-10)
  ra <- reb_decompose(dlnT = c(h1[1], h2[1]), dlnP = c(h1[2], h2[2]), epsilon = 0.8, price_index = "unit_value")
  arc <- ra$value[ra$term == "arc"]
  reb_t_close(arc, c(1.913628, 1.497187, 1.674294), 1e-6)
  w <- c(h1[2], h2[2]) / (h1[2] + h2[2])
  reb_t_close(w, c(0.425289, 0.574711), 1e-6)
  reb_t_close(sum(w * arc[1:2]), arc[3], 1e-10)
  reb_t_close(ch$dlT / -ch$dlP, 1.674294, 1e-6)
})

test_that("TP-REB-20: unit value and mix (arithmetic test values)", {
  p0 <- c(10, 2, 0.5); q0 <- c(50, 30, 0); p1 <- c(10, 1.8, 0.4); q1 <- c(60, 150, 800)
  Puv0 <- sum(p0 * q0) / sum(q0); Puv1 <- sum(p1 * q1) / sum(q1)
  reb_t_close(c(Puv0, Puv1, log(Puv1 / Puv0)), c(7.000000, 1.178218, -1.781907), 1e-6)
  las <- log(sum(q0 * p1) / sum(q0 * p0)); jev <- mean(log(p1 / p0))
  reb_t_close(c(las, jev), c(-0.010772, -0.109501), 1e-6)
  dT <- log(sum(q1) / sum(q0)); dP <- log(Puv1 / Puv0)
  rl <- reb_decompose(dlnT = dT, dlnP = dP, epsilon = 1, price_index = "unit_value", dlnP_matched = las,
                      matched_index = "laspeyres_q0")
  rj <- reb_decompose(dlnT = dT, dlnP = dP, epsilon = 1, price_index = "unit_value", dlnP_matched = jev,
                      matched_index = "jevons")
  reb_t_close(c(rl$value[rl$term == "mix"], rj$value[rj$term == "mix"]), c(-1.771135, -1.672406), 1e-6)
  expect_identical(c(rl$index[rl$term == "mix"], rj$index[rj$term == "mix"]), c("laspeyres_q0", "jevons"))
  expect_true(all(is.na(rl$index[rl$term != "mix"])))
  reb_t_close(rl$value[rl$term == "arc"], 1.4230, 1e-4)
  expect_true(all(p1 / p0 >= 0.8 - 1e-12))                                     # no price fell by more than 20%
  expect_lt(Puv1 / Puv0, 0.18)                                                 # the unit value fell by 83%
  expect_output(print(rl), "laspeyres_q0")
})

test_that("TP-REB-21: standard errors of the decomposition", {
  i <- reb_t_iv("tokens_not_dollars"); ch <- reb_t_changes()
  r <- reb_decompose(i, dlnT = ch$dlT, dlnP = ch$dlP, dlnE = ch$dlE)
  expect_true(all(r$basis == "estimate"))
  reb_t_close(r$se, c(0.038023, 0.061960, 0.035529, 0), 1e-6)
  V2 <- i$theta_vcov[1:2, 1:2]
  gnum <- numDeriv::jacobian(function(th) reb_decompose(dlnT = ch$dlT, dlnP = ch$dlP, dlnE = ch$dlE, epsilon = th[1],
                                                        xi = th[2])$value, unname(i$theta[1:2]))
  reb_t_close(r$se, sqrt(diag(gnum %*% V2 %*% t(gnum))), 1e-8)
})

## ================================================================================================
## 13.5 Instrumental variables
## ================================================================================================

test_that("TP-REB-22: weak-instrument diagnostics", {
  B <- reb_t_B(); U <- reb_t_U()
  fB <- reb_iv(B, "y", "x", "w", "z", id = "id", time = "t", fe = "twoway")
  fU <- reb_iv(U, "y", "x", "w", "z", id = "id", time = "t", fe = "twoway")
  reb_t_close(c(fB$coefficients["x"], fB$table$se[1], fB$iv$F_robust, fB$iv$F_eff),
              c(-0.76573272, 0.11381434, 144.909330, 144.909330), 1e-6)
  reb_t_close(c(fU$coefficients["x"], fU$table$se[1], fU$iv$F_robust, fU$iv$F_eff),
              c(-1.08719333, 0.15328518, 77.482698, 77.482698), 1e-6)
  f2 <- reb_iv(B, "y", "x", "w", c("z", "z2"), id = "id", time = "t", fe = "twoway")
  reb_t_close(c(f2$iv$F_robust, f2$iv$F_eff), c(72.296574, 59.826512), 1e-5)
  reb_t_close(f2$iv$rank$rank_F, f2$iv$F_robust, 1e-10)
  reb_t_close(f2$iv$rank$rank_W, 144.593149, 1e-5)
  expect_equal(f2$iv$rank$rank_df, 2L)
  expect_true(f2$iv$partial_r2 > 0 && f2$iv$partial_r2 < 1)
  skip_on_cran()
  L <- reb_t_legacy_iv()
  reb_t_close(L$iv$rank$rank_F, L$iv$F_robust, 1e-10 * L$iv$F_robust)
  reb_t_close(L$iv$rank$rank_F, 34553.0279265, 1e-6)
})

test_that("TP-REB-23: Anderson-Rubin set", {
  B <- reb_t_B(); U <- reb_t_U()
  for (k in 1:2) {
    s <- list(B, U)[[k]]
    f <- reb_iv(s, "y", "x", "w", "z", id = "id", time = "t", fe = "twoway")
    ar <- f$iv$AR
    expect_identical(ar$type, "bounded")
    reb_t_close(c(ar$lo, ar$hi), list(c(-1.000966, -0.533891), c(-1.468982, -0.821368))[[k]], 1e-6)
    q <- function(b0) (ar$reduced_form - b0 * ar$first_stage)^2 - ar$crit^2 * (ar$Vrr - 2 * b0 * ar$Vrp + b0^2 * ar$Vpp)
    reb_t_close(c(q(ar$lo), q(ar$hi)), c(0, 0), 1e-8)
    expect_lt(q(f$coefficients["x"]), 0)
  }
  expect_warning(fw <- reb_iv(B, "y", "x", "w", "zw", id = "id", time = "t", fe = "twoway"),
                 class = "reb_weak_instrument")
  reb_t_close(fw$iv$F_robust, 0.0034, 1e-4)
  reb_t_close(fw$iv$AR$crit^2, 4.0913, 1e-4)
  expect_identical(fw$iv$AR$type, "whole_line")
  skip_on_cran()
  L <- reb_t_legacy_iv()
  reb_t_close(c(L$iv$AR$lo, L$iv$AR$hi), c(-0.920352, -0.817244), 1e-6)
  tb <- L$table[L$table$parameter == "ln_price", ]
  reb_t_close(c(tb$lower, tb$upper), c(-0.920285, -0.817182), 1e-6)
})

test_that("TP-REB-24: the instrument level (legacy fit)", {
  skip_on_cran()
  d <- reb_t_legacy()
  expect_message(L <- reb_iv(d, y = "ln_tokens", endog = "ln_price",
                             exog = c("maturity", "maturity2", "ln_eff", "agent_autonomy"),
                             instruments = "ln_price_list", id = "developer_id", time = "year", fe = "twoway"),
                 class = "reb_instrument_level")
  expect_equal(unname(L$iv$n_instrument_values), 30L)
  expect_equal(L$iv$n_clusters, 10000L)
})

## ================================================================================================
## 13.6 Shape tests
## ================================================================================================

test_that("TP-REB-25: worked example of the Lind-Mehlum test", {
  u <- .reb_utest_core(0.30, -0.025, 0.0016, -0.00012, 0.00001, 0, 11, "inverted", 0.05, 199)
  reb_t_close(c(u$t_lo, u$t_hi, u$t_slm, u$extremum), c(7.5, -7.340253, 7.340253, 6), 1e-6)
  expect_true(u$reject)
  reb_t_close(c(u$fieller_test$lo, u$fieller_test$hi), c(5.572491, 6.427509), 1e-6)
  reb_t_close(c(u$fieller$lo, u$fieller$hi), c(5.484847, 6.515153), 1e-6)
  expect_equal(c(u$fieller_test$conf, u$fieller$conf), c(0.90, 0.95))
  u2 <- .reb_utest_core(0.30, -0.025, 0.0016, -0.00012, 0.00001, 0, 6.2, "inverted", 0.05, 199)
  reb_t_close(c(u2$t_hi, u2$p_value), c(-0.786646, 0.216212), 1e-6)
  expect_false(u2$reject)
  expect_gt(u2$fieller_test$hi, 6.2)
})

test_that("TP-REB-26: the test rejects iff the Fieller set at 1 - 2 alpha is inside the range", {
  set.seed(41); agree <- 0; nrej <- 0; R <- 20000
  for (r in seq_len(R)) {
    b1 <- rnorm(1, 0.3, 0.3); b2 <- rnorm(1, -0.03, 0.03); L <- matrix(rnorm(4), 2) * 0.03
    V <- crossprod(L) + diag(c(1e-5, 1e-7))
    lo <- runif(1, 0, 3); hi <- lo + runif(1, 2, 12); al <- sample(c(0.01, 0.05, 0.10), 1); df <- sample(c(15, 60, Inf), 1)
    for (sh in c("inverted", "u")) {
      o <- .reb_utest_core(b1, b2, V[1, 1], V[1, 2], V[2, 2], lo, hi, sh, al, df)
      inside <- o$fieller_test$type == "bounded" && o$fieller_test$lo > lo && o$fieller_test$hi < hi &&
        ((sh == "inverted") == (b2 < 0))
      agree <- agree + (inside == o$reject); nrej <- nrej + o$reject
    }
  }
  expect_equal(agree, 2 * R)
  expect_equal(nrej, 746)
})

test_that("TP-REB-27: Lind-Mehlum test on the legacy fit", {
  skip_on_cran()
  d <- reb_t_legacy()
  u <- suppressMessages(reb_utest(d, y = "ln_tokens", x = "maturity", controls = c("ln_eff", "agent_autonomy"),
                                  id = "developer_id", time = "year", fe = "twoway", endog = "ln_price",
                                  instruments = "ln_price_list", df = Inf))
  reb_t_close(u$range, c(0.047426, 0.997527), 1e-6)
  reb_t_close(c(u$slope_lo, u$slope_hi), c(1.856841, -1.001857), 1e-6)
  reb_t_close(c(u$t_lo, u$t_hi), c(58.62994, -28.35847), 1e-5)
  reb_t_close(u$t_slm, 28.3584662824228, 1e-6)
  reb_t_close(u$extremum, 0.664556, 1e-6)
  reb_t_close(c(u$fieller_test$lo, u$fieller_test$hi, u$fieller$lo, u$fieller$hi),
              c(0.653249, 0.676238, 0.651122, 0.678522), 1e-6)
})

test_that("TP-REB-28: age, period and cohort", {
  k1 <- reb_t_sim("tkc_inverted_u")
  expect_lt(max(abs(.reb_within(k1$age, k1$id, k1$time, "twoway"))), 1e-9)
  reb_t_close(sd(.reb_within(k1$age^2, k1$id, k1$time, "twoway")), 8.7451, 1e-4)
  msg <- "absorbed by the fixed effects: age"
  expect_error(reb_utest(k1, "ln_T", "age", id = "id", time = "time", fe = "twoway"),                    # (a)
               class = "reb_not_identified", regexp = msg)
  expect_error(.reb_tl_check(k1$age, NULL, k1$id, k1$time, "twoway", "age"),                             # (b)
               class = "reb_not_identified", regexp = msg)
  expect_error(reb_twolines(k1, "ln_T", "age", id = "id", time = "time", fe = "twoway"),                 # (c)
               class = "reb_not_identified", regexp = msg)
  expect_error(reb_twolines(k1, "ln_T", "age", id = "id", time = "time", fe = "twoway", max_cells = 5),  # (d)
               class = "reb_not_identified", regexp = msg)
  expect_error(reb_twolines(k1, "ln_T", "age", "cohort", id = "id", time = "time", fe = "time"),         # (e)
               class = "reb_not_identified", regexp = "collinear: age, cohort")
  expect_error(reb_twolines(k1, "ln_T", "age", "ln_P", id = "id", time = "time", fe = "twoway"),
               class = "reb_not_identified", regexp = "absorbed by the fixed effects: age, ln_P")
})

test_that("TP-REB-29: Lind-Mehlum test on the TKC cells", {
  ex <- list(
    tkc_inverted_u = list(pj = c(0.17130, -0.01395, 6.1412), b = c(0.1708262, -0.0139775), t = c(27.56956, -21.87855),
                          p = 2.547e-64, f = c(6.11077, 6.00934, 6.21750)),
    tkc_monotone = list(pj = c(0.27130, -0.01395, 9.7263), b = c(0.2708262, -0.0139775), t = c(43.70851, -5.87119),
                        p = 5.747e-09, f = c(9.68796, 9.41656, 9.99452)),
    tkc_plateau = list(pj = c(0.24421, -0.01749, 6.9828), b = c(0.2468142, -0.0175421), t = c(39.32429, -22.00566),
                       p = 8.730e-65, f = c(7.03491, 6.92651, 7.15174)))
  x <- 0:11
  for (cl in names(ex)) {
    k <- reb_t_sim(cl); e <- ex[[cl]]
    pj <- coef(lm(reb_truth(k)$profile ~ x + I(x^2)))
    reb_t_close(c(pj[2:3], -pj[2] / (2 * pj[3])), e$pj, 1e-4)
    u <- reb_utest(k, "ln_T", "age", "ln_P", id = "id", time = "time", fe = "unit", range = c(0, 11))
    expect_equal(u$df, 299)
    reb_t_close(u$fit$coefficients[c("age", "age^2")], e$b, 1e-5)
    reb_t_close(c(u$t_lo, u$t_hi), e$t, 1e-4)
    reb_t_rel(u$p_value, e$p, 0.05)
    reb_t_close(c(u$extremum, u$fieller_test$lo, u$fieller_test$hi), e$f, 1e-5)
    expect_true(u$reject)
  }
  expect_output(print(u), "not evidence of an inverted U")
})

test_that("TP-REB-30: split-sample two-lines test on the TKC cells", {
  ex <- list(
    tkc_inverted_u = list(xf = 5, z = c(17.47753, 8.972525), q = 0.3392252, xc = 5, b = c(0.118989, -0.045256),
                          se = c(0.006501, 0.004895), t = c(18.3018, -9.2449), p = 1.145e-16, rej = TRUE),
    tkc_monotone = list(xf = 10, z = c(50.80996, 0.2673111), q = 0.005233466, xc = 10, b = c(0.125160, 0.039456),
                        se = c(0.002470, 0.037844), t = c(50.6805, 1.0426), p = 0.8506, rej = FALSE),
    tkc_plateau = list(xf = 5, z = c(28.35196, 0.1587791), q = 0.005569095, xc = 5, b = c(0.191476, -0.000974),
                       se = c(0.006637, 0.004969), t = c(28.8506, -0.1960), p = 0.4225, rej = FALSE))
  for (cl in names(ex)) {
    k <- reb_t_sim(cl); e <- ex[[cl]]
    o <- reb_twolines(k, "ln_T", "age", "ln_P", id = "id", time = "time", fe = "unit")
    expect_identical(o$status, "ok")
    expect_identical(o$split$unit, "cluster")
    expect_equal(unlist(o$split[c("n_select", "n_test", "rows_select", "rows_test")]),
                 c(n_select = 150, n_test = 150, rows_select = 1800, rows_test = 1800))
    if (cl != "tkc_monotone") expect_equal(o$selection$flat_cells, c(6, 7)) else expect_equal(o$selection$flat_cells, c(11, 12))
    expect_equal(o$selection$n_flat, 300L)
    expect_equal(o$selection$xc_first, e$xf)
    reb_t_close(c(o$selection$z1_first, o$selection$z2_first), e$z, 1e-3)
    reb_t_close(o$selection$robin_hood_prob, e$q, 1e-5)
    expect_equal(o$xc, e$xc)
    reb_t_close(c(o$b1, o$b2, o$se1, o$se2), c(e$b, e$se), 1e-5)
    reb_t_close(c(o$t1, o$t2), e$t, 1e-3)
    reb_t_rel(o$p_value, e$p, 0.05)
    expect_identical(o$reject, e$rej)
    expect_equal(o$df, 149)
    if (cl == "tkc_inverted_u") {
      reb_t_close(o$selection$profile, c(0.000, 0.258, 0.446, 0.527, 0.535, 0.602, 0.612, 0.543, 0.503, 0.438,
                                         0.425, 0.331), 1e-3)
    }
  }
  expect_output(print(o), "not rejected")
})

test_that("TP-REB-31: the effects matter (tkc_calendar)", {
  k <- reb_t_sim("tkc_calendar")
  uu <- reb_utest(k, "ln_T", "age", "ln_P", id = "id", time = "time", fe = "unit")
  reb_t_close(c(uu$t_lo, uu$t_hi), c(27.4558, -21.9058), 1e-3); expect_true(uu$reject)
  tu <- reb_twolines(k, "ln_T", "age", "ln_P", id = "id", time = "time", fe = "unit")
  expect_equal(tu$xc, 5); reb_t_close(c(tu$t1, tu$t2), c(18.2114, -9.3387), 1e-3)
  reb_t_rel(tu$p_value, 6.557e-17, 0.05); expect_true(tu$reject)
  ut <- reb_utest(k, "ln_T", "age", id = "id", time = "time", fe = "time")
  reb_t_close(ut$t_hi, -2.9966, 1e-3); reb_t_rel(ut$p_value, 0.0015, 0.05); expect_true(ut$reject)
  tt <- reb_twolines(k, "ln_T", "age", id = "id", time = "time", fe = "time")
  expect_equal(tt$xc, 10); reb_t_close(c(tt$b2, tt$t2), c(0.061682, 1.2737), c(1e-3))
  reb_t_close(tt$b2, 0.061682, 1e-5)
  reb_t_rel(tt$p_value, 0.8976, 0.05); expect_false(tt$reject)
})

test_that("TP-REB-32: cross-section, binning and invariance", {
  set.seed(51); xx <- runif(400, 0, 10); yy <- -0.08 * (xx - 6)^2 + rnorm(400, 0, 0.8)
  o <- reb_twolines(data.frame(xx, yy), "yy", "xx", fe = "none", vcov = "HC3")
  expect_identical(o$split$unit, "row")
  expect_equal(c(o$split$n_select, o$split$n_test), c(200, 200))
  expect_length(o$selection$profile, 20L)
  expect_equal(o$selection$flat_cells, c(13, 13)); expect_equal(o$selection$n_flat, 10L)
  reb_t_close(c(o$selection$xc_first, o$selection$robin_hood_prob, o$xc), c(5.747308, 0.355549, 5.704563), 1e-5)
  reb_t_close(c(o$b1, o$b2), c(0.482155, -0.291357), 1e-5)
  reb_t_close(c(o$t1, o$t2), c(9.9024, -3.5239), 1e-3)
  expect_equal(o$df, 196); reb_t_rel(o$p_value, 2.646e-04, 0.05); expect_true(o$reject)
  o2 <- reb_twolines(data.frame(xx = 5 * xx, yy = 3 + 2 * yy), "yy", "xx", fe = "none", vcov = "HC3")
  reb_t_close(c(o2$xc / 5, o2$t1, o2$t2), c(o$xc, o$t1, o$t2), 1e-8)
})

## ================================================================================================
## 13.7 Simulator
## ================================================================================================

test_that("TP-REB-33: the simulator is consistent with C3", {
  foc_T <- function(P, E, a, sigma, eta, A, H, BY) {           # token demand of one task line from the FOC
    r <- 1 - 1 / sigma
    Yf <- function(T) if (abs(r) < 1e-12) A * H^(1 - a) * (E * T)^a else A * ((1 - a) * H^r + a * (E * T)^r)^(1 / r)
    dY <- function(T) if (abs(r) < 1e-12) a * Yf(T) / T else A^r * a * E^r * T^(r - 1) * Yf(T)^(1 - r)
    exp(uniroot(function(lT) { T <- exp(lT); log((Yf(T) / BY)^(-1 / eta) * dY(T)) - log(P) }, c(-80, 80), tol = 1e-14)$root)
  }
  cells <- c("tokens_not_dollars", "double_backfire", "no_backfire", "knife_edge", "legacy_ie")
  eps_exp <- c(0.8, 1.5, 2 / 3, 1, 0.85)
  for (j in seq_along(cells)) {
    t <- reb_truth(reb_sim(cells[j], n_units = 2, n_periods = 2, seed = 1, A = 1.3, H = 0.7))
    reb_t_close(t$epsilon, eps_exp[j], 1e-6)
    P <- 1.7; E <- 1.4; BY <- 2.5; h <- 1e-5
    ft <- function(P, E) foc_T(P, E, t$a, t$sigma_HT, t$eta, 1.3, 0.7, BY)
    closed <- exp(t$const_B + t$load_B * log(BY) - t$epsilon * log(P) + (t$epsilon - 1) * log(E))
    reb_t_rel(ft(P, E), closed, 1e-8)
    eP <- -(log(ft(P * exp(h), E)) - log(ft(P * exp(-h), E))) / (2 * h)
    eE <- (log(ft(P, E * exp(h))) - log(ft(P, E * exp(-h)))) / (2 * h)
    reb_t_close(c(eP, eE), c(t$epsilon, t$epsilon - 1), 1e-5)
  }
})

test_that("TP-REB-34: checksums of the simulator", {
  ex <- rbind(
    tokens_not_dollars = c(6000, -416.82415266, -0.8176238566, -0.7461980538, -0.23539861),
    double_backfire    = c(6000, -3566.59129681, -1.6667537089, -0.7461980538, -0.88016120),
    no_backfire        = c(6000, -567.88418922, -0.6741130071, -0.7461980538, -0.03660594),
    knife_edge         = c(6000, -3252.44893717, -1.2992191178, -0.7461980538, -0.59717159),
    legacy_ie          = c(6000, 2462.68010732, -0.6463609612, -0.7461980538, -0.08317073),
    tkc_inverted_u     = c(3600, 129.90546059, -0.8115261369, 0.6933914030, 0.86284262),
    tkc_monotone       = c(3600, 1612.79613583, -0.9597725394, 0.6933914030, 0.86284262),
    tkc_calendar       = c(3600, -1072.76705341, -0.8930267164, 0.6933914030, 0.86284262),
    tkc_plateau        = c(3600, 1948.17079169, -0.9597725394, 0.6933914030, 1.09350225))
  for (cl in rownames(ex)) {
    s <- reb_sim(cl, seed = 1); n <- nrow(s)
    expect_s3_class(s, "reb_sim")
    expect_equal(n, unname(ex[cl, 1]))
    reb_t_close(c(sum(log(s$tokens)), mean(reb_truth(s)$ln_B)), ex[cl, c(2, 5)], 1e-6)
    reb_t_close(c(log(s$tokens[1]), log(s$price[n])), ex[cl, 3:4], 1e-9)
  }
  s0 <- reb_sim("tokens_not_dollars", seed = 1, sd_u = 0, sd_price = 0, sd_E = 0, sd_mu = 0, sd_gE = 0)
  s1 <- reb_sim("tokens_not_dollars", seed = 1)
  expect_identical(s0$provider, s1$provider); expect_identical(s0$shifter, s1$shifter)
  expect_equal(range(s1$time), c(1L, 20L))
  ## seed = NULL leaves the generator alone; a seed restores the caller's state
  set.seed(123); r0 <- runif(1); set.seed(123); invisible(reb_sim("knife_edge", n_units = 5, n_periods = 3, seed = 9))
  expect_identical(runif(1), r0)
  expect_output(print(s1), "simulation")
})

test_that("TP-REB-35: reb_truth by cell", {
  rb <- c("tokens_not_dollars", "double_backfire", "no_backfire", "knife_edge", "legacy_ie")
  flags <- rbind(c(TRUE, FALSE, TRUE), c(TRUE, TRUE, TRUE), c(FALSE, FALSE, FALSE), c(FALSE, FALSE, FALSE), c(TRUE, FALSE, TRUE))
  for (j in seq_along(rb)) {
    t <- reb_truth(reb_sim(rb[j], n_units = 3, n_periods = 2, seed = 1))
    expect_s3_class(t, "reb_truth")
    expect_identical(c(t$token_backfire, t$spend_backfire_price, t$spend_backfire_efficiency), flags[j, ])
    reb_t_close(c(t$load_B, t$const_B),
                c(c(1, 0.5, 1.333333, 1, 1.1)[j], c(-0.554518, -1.039721, -0.462098, -0.916291, -0.434202)[j]), 1e-6)
  }
  tk <- c("tkc_inverted_u", "tkc_monotone", "tkc_calendar", "tkc_plateau")
  tr <- lapply(tk, function(cl) reb_truth(reb_sim(cl, n_units = 3, seed = 1)))
  expect_equal(vapply(tr, `[[`, 0, "x_0"), c(3, 3, 3, 0.5))
  reb_t_close(tr[[1]]$extremum, 5.021929, 1e-6)
  expect_true(all(is.na(vapply(tr[2:4], `[[`, 0, "extremum"))))
  expect_identical(vapply(tr, `[[`, NA, "inverted_u_in_age"), c(TRUE, FALSE, FALSE, FALSE))
  pe <- vapply(tr, `[[`, 0, "path_extremum")
  reb_t_close(pe[c(1, 3)], c(5.021929, 5.021929), 1e-6); expect_true(all(is.na(pe[c(2, 4)])))
  sh <- vapply(tr, `[[`, 0, "slope_hi")
  reb_t_close(sh[1:3], c(-0.064775, 0.035225, 0.010225), 1e-6)
  reb_t_close(sh[4], 6.6947e-10, 1e-12)
  expect_output(print(tr[[1]]), "simulation inputs")
})

## ================================================================================================
## 13.8 Monte Carlo (skip_on_cran; reduced replications unless AINFERECON_FULL_MC=true)
## ================================================================================================

test_that("TP-REB-36: recovery and size of the elasticity tests (Monte Carlo)", {
  skip_on_cran()
  full <- reb_t_full_mc()
  one <- function(cell, r) {
    s <- reb_sim(cell, seed = 1000 + r); s$ln_Plist <- log(s$price_list)
    f <- reb_t_est(s); b <- reb_backfire(f)
    c(f$theta, se = f$table$se, rej = b$reject[match(c("token", "spend_price", "spend_price_reverse", "tokens_not_dollars"), b$test)],
      df = f$df)
  }
  if (!full) {
    ## first 500 replications of the knife edge: the v0.1 reference run (ratio 0.912, eps < 1 rate 0.078)
    M <- do.call(rbind, lapply(1:500, function(r) one("knife_edge", r)))
    reb_t_close(mean(M[, "se1"]) / sd(M[, "epsilon"]), 0.912, 5e-4)
    expect_equal(mean(M[, "rej3"]), 0.078)
  } else {
    for (cell in c("tokens_not_dollars", "knife_edge", "no_backfire")) {
      M <- do.call(rbind, lapply(1:2000, function(r) one(cell, r)))
      tr <- reb_truth(reb_sim(cell, n_units = 2, n_periods = 2, seed = 1)); th <- c(tr$epsilon, tr$xi, tr$eta_E)
      crit <- qt(0.975, M[1, "df"])
      for (j in 1:3) {
        e <- M[, j]; se <- M[, 3 + j]
        expect_lt(abs(mean(e) - th[j]), 0.01)
        cov95 <- mean(abs(e - th[j]) <= crit * se); ratio <- mean(se) / sd(e)
        expect_true(cov95 >= 0.92 && cov95 <= 0.98); expect_true(ratio >= 0.9 && ratio <= 1.1)
      }
      rr <- colMeans(M[, c("rej1", "rej2", "rej3", "rej4")])
      if (cell == "knife_edge") {
        expect_true(all(rr[1:3] >= 0.03 & rr[1:3] <= 0.07))
        reb_t_close(rr, c(0.0575, 0.0465, 0.0585, 0.0040), 1e-12)
      }
      if (cell == "tokens_not_dollars") reb_t_close(rr, c(1, 0, 0.9945, 0.9945), 1e-12)
    }
  }
})

test_that("TP-REB-37: size and power of the shape tests (Monte Carlo)", {
  skip_on_cran()
  full <- reb_t_full_mc()
  panel <- list(
    P1 = list(cell = "tkc_inverted_u", par = NULL, args = list(), fe = "unit", seed = 3000L, null = FALSE),
    P2 = list(cell = "tkc_monotone", par = NULL, args = list(), fe = "unit", seed = 3000L, null = TRUE),
    P3 = list(cell = "tkc_plateau", par = list(x_0 = 3), args = list(), fe = "unit", seed = 3000L, null = TRUE),
    P6 = list(cell = "tkc_calendar", par = NULL, args = list(), fe = "time", seed = 3000L, null = TRUE),
    P7 = list(cell = "tkc_plateau", par = list(x_0 = 1), args = list(), fe = "unit", seed = 6000L, null = TRUE),
    P8 = list(cell = "tkc_plateau", par = NULL, args = list(), fe = "unit", seed = 6000L, null = TRUE),
    P9 = list(cell = "tkc_monotone", par = NULL, args = list(b_max = 0), fe = "unit", seed = 9000L, null = TRUE),
    P10 = list(cell = "tkc_plateau", par = NULL, args = list(b_max = 0), fe = "unit", seed = 9000L, null = TRUE))
  xsec <- list(
    C1 = list(f = function(x) pmin(x, 4) / 4, sd = 0.3, n = 400L, seed = 100000L),
    C2 = list(f = function(x) pmin(x, 4) / 4, sd = 0.3, n = 2000L, seed = 110000L),
    C3 = list(f = function(x) 0.05 * x, sd = 0.3, n = 400L, seed = 120000L),
    C4 = list(f = function(x) 0.05 * x, sd = 0.3, n = 2000L, seed = 130000L),
    C5 = list(f = function(x) 0 * x, sd = 0.3, n = 400L, seed = 140000L),
    C6 = list(f = function(x) 0 * x, sd = 0.3, n = 2000L, seed = 150000L),
    C7 = list(f = function(x) 1.2 * (1 - exp(-x / 3)), sd = 0.3, n = 400L, seed = 160000L))
  one_panel <- function(dg, r, v01 = FALSE) {
    s <- do.call(reb_sim, c(list(cell = dg$cell, seed = dg$seed + r, par = dg$par), dg$args))
    s$ln_T <- log(s$tokens); s$ln_P <- log(s$price); ctrl <- if (dg$fe == "unit") "ln_P"
    o2 <- reb_twolines(s, "ln_T", "age", ctrl, id = "id", time = "time", fe = dg$fe)
    u <- reb_utest(s, "ln_T", "age", ctrl, id = "id", time = "time", fe = dg$fe, range = c(0, 11))
    c(v02 = o2$reject, lm = u$reject)
  }
  one_xsec <- function(dg, r, v01 = FALSE) {
    set.seed(dg$seed + r); x <- runif(dg$n, 0, 10); y <- dg$f(x) + rnorm(dg$n, 0, dg$sd)
    o2 <- reb_twolines(data.frame(x, y), "y", "x", fe = "none", vcov = "HC3")
    o1 <- if (v01) reb_t_twolines_v01(y, x, fe = "none", vcov = "HC3", cl = NULL)$reject else NA
    c(v02 = o2$reject, v01 = isTRUE(o1))
  }
  band <- function(R) 0.05 + 3 * sqrt(0.05 * 0.95 / R)
  if (!full) {
    P1 <- do.call(rbind, lapply(1:30, function(r) one_panel(panel$P1, r)))
    expect_gte(mean(P1[, "v02"] & P1[, "lm"]), 0.95)                          # (a)
    P8 <- do.call(rbind, lapply(1:150, function(r) one_panel(panel$P8, r)))
    expect_lte(mean(P8[, "v02"]), band(150))                                  # (b), reduced replications
    C1 <- do.call(rbind, lapply(1:1000, function(r) one_xsec(xsec$C1, r, v01 = TRUE)))
    expect_lte(mean(C1[, "v02"]), band(1000))                                 # (b)
    expect_gt(mean(C1[, "v01"]), 0.10)                                        # (c) negative control
  } else {
    R <- 4000L
    ref <- c(P2 = 0.0012, P3 = 0.0065, P6 = 0.0052, P7 = 0.0318, P8 = 0.0435, P9 = 0.0030, P10 = 0.0052,
             C1 = 0.0475, C2 = 0.0450, C3 = 0.0265, C4 = 0.0163, C5 = 0.0018, C6 = 0.0037, C7 = 0.0295)
    P1 <- do.call(rbind, lapply(seq_len(R), function(r) one_panel(panel$P1, r)))
    expect_gte(mean(P1[, "v02"] & P1[, "lm"]), 0.95)
    for (nm in setdiff(names(panel), "P1")) {
      M <- do.call(rbind, lapply(seq_len(R), function(r) one_panel(panel[[nm]], r)))
      rate <- mean(M[, "v02"]); expect_lte(rate, 0.07)
      if (nm %in% c("P7", "P8")) expect_lte(rate, 0.0603)
      reb_t_close(rate, ref[nm], 5.1e-5)                # spec table rounded to 4 decimals
    }
    for (nm in names(xsec)) {
      M <- do.call(rbind, lapply(seq_len(R), function(r) one_xsec(xsec[[nm]], r, v01 = nm %in% c("C1", "C2"))))
      rate <- mean(M[, "v02"]); expect_lte(rate, 0.07)
      if (nm %in% c("C1", "C2")) { expect_lte(rate, 0.0603); expect_gt(mean(M[, "v01"]), 0.10) }
      reb_t_close(rate, ref[nm], 5.1e-5)                # spec table rounded to 4 decimals
    }
  }
})

test_that("TP-REB-38: clustering level with common demand shocks (Monte Carlo)", {
  skip_on_cran()
  full <- reb_t_full_mc()
  one <- function(r, sdc) {
    s <- reb_sim("tokens_not_dollars", seed = 2000 + r, sd_common = sdc)
    s$ln_Plist <- log(s$price_list); s$cell <- interaction(s$provider, s$time, drop = TRUE)
    a <- reb_t_est(s); b <- reb_t_est(s, cluster = "cell", vcov = "cluster")
    cv <- function(f) abs(f$theta[1] - 0.8) <= qt(0.975, f$df) * f$table$se[1]
    c(cov_unit = unname(cv(a)), cov_cell = unname(cv(b)), G = b$n_clusters)
  }
  R <- if (full) 500L else 100L
  M <- do.call(rbind, lapply(seq_len(R), function(r) one(r, 0.15)))
  expect_equal(unique(M[, "G"]), 80)
  expect_lt(mean(M[, "cov_unit"]), 0.6)
  expect_gt(mean(M[, "cov_cell"]), 0.8)
  if (full) {
    reb_t_close(c(mean(M[, "cov_unit"]), mean(M[, "cov_cell"])), c(0.364, 0.878), 1e-12)
    M0 <- do.call(rbind, lapply(seq_len(R), function(r) one(r, 0)))
    reb_t_close(c(mean(M0[, "cov_unit"]), mean(M0[, "cov_cell"])), c(0.962, 0.896), 1e-12)
  }
})

## ================================================================================================
## 13.9 Validation
## ================================================================================================

test_that("TP-REB-39: every condition class is raised and caught by class", {
  s <- reb_sim("tokens_not_dollars", n_units = 40, n_periods = 5, seed = 2); s$ln_Plist <- log(s$price_list)
  el <- function(d = s, ...) reb_elasticities(d, "tokens", "price", "efficiency", id = "id", time = "time", fe = "unit", ...)
  ## reb_error_input
  expect_error(reb_elasticities(s, "tokens", "nope", id = "id", time = "time"), class = "reb_error_input")
  s_chr <- s; s_chr$price <- as.character(s_chr$price)
  expect_error(el(s_chr), class = "reb_error_input")
  expect_error(el(rbind(s, s[1, ])), class = "reb_error_input")
  s0 <- s; s0$tokens[3] <- 0
  expect_error(el(s0), class = "reb_error_input", regexp = "dem_twopart")
  sn <- s; sn$price[2] <- -1
  expect_error(el(sn), class = "reb_error_input")
  expect_error(reb_elasticities(s, "tokens", "price", vcov = "cluster"), class = "reb_error_input")
  expect_error(el(vcov = "HC3"), class = "reb_error_input")
  expect_error(reb_elasticities(s, "tokens", "price", id = "id", time = "time", vcov = "NW"), class = "reb_error_input")
  ts <- data.frame(t = c(1:10, 12:20), tok = exp(rnorm(19)), pr = exp(rnorm(19)))
  expect_error(suppressMessages(reb_elasticities(ts, "tok", "pr", time = "t")), class = "reb_error_input")
  expect_error(el(method = "iv"), class = "reb_error_input")
  expect_error(reb_iv(reb_t_B(), "y", c("x", "w", "z"), instruments = c("z", "z2", "zw")), class = "reb_error_input")
  k <- reb_sim("tkc_plateau", n_units = 40, seed = 1); k$ln_T <- log(k$tokens)
  kt <- k[k$id == 1, ]
  expect_error(reb_twolines(kt, "ln_T", "age", time = "time"), class = "reb_error_input")
  expect_error(reb_twolines(k, "ln_T", "age", id = "id", time = "time", fe = "unit", vcov = "NW"), class = "reb_error_input")
  expect_error(reb_decompose(dlnT = 1, dlnP = -1, epsilon = 1, price_index = "unit_value", dlnP_matched = -0.1),
               class = "reb_error_input")
  expect_error(el(price_index = "blended"), class = "reb_error_input")          # renamed "unit_value" (X-02)
  ## reb_error_index
  expect_error(el(price_index = "hedonic"), class = "reb_error_index")
  expect_error(reb_elasticities(s, "tokens", "price", id = "id", time = "time", fe = "unit", price_index = "frontier"),
               class = "reb_error_index")
  uvf <- suppressWarnings(el(price_index = "unit_value"))
  expect_error(reb_backfire(uvf), class = "reb_error_index")
  expect_message(nE <- reb_elasticities(s, "tokens", "price", id = "id", time = "time", fe = "unit"),
                 class = "reb_no_efficiency")
  expect_true(is.na(nE$theta["xi"]))
  expect_error(reb_backfire(nE, type = "token"), class = "reb_error_index")
  expect_identical(reb_backfire(nE)$test, c("spend_price", "spend_price_reverse"))
  ## reb_not_identified: a price common to all units is absorbed by period effects
  sc <- s; sc$price <- exp(ave(log(s$price), s$time))
  expect_error(reb_elasticities(sc, "tokens", "price", "efficiency", id = "id", time = "time", fe = "twoway"),
               class = "reb_not_identified", regexp = "ln_P")
  ## reb_underidentified
  expect_error(reb_iv(reb_t_B(), "y", c("x", "w"), instruments = "z", id = "id", time = "t", fe = "twoway"),
               class = "reb_underidentified")
  ## warnings
  expect_warning(el(price_index = "unit_value"), class = "reb_unit_value")
  expect_warning(reb_iv(reb_t_B(), "y", "x", "w", "zw", id = "id", time = "t", fe = "twoway"), class = "reb_weak_instrument")
  s20 <- reb_sim("tokens_not_dollars", n_units = 20, n_periods = 5, seed = 3)
  expect_warning(el(s20), class = "reb_few_clusters")
  expect_warning(reb_twolines(k, "ln_T", "age", id = "id", time = "time", fe = "unit"), class = "reb_few_clusters")
  ## messages
  expect_message(el(spend = "spend"), class = "reb_unit_value_suspect")
  expect_message(el(method = "iv", instruments = "ln_Plist"), class = "reb_instrument_level")
  ## the withdrawn classes are never raised
  cls <- character(0)
  withCallingHandlers(invisible(el(price_index = "unit_value")),
                      condition = function(c) { cls <<- c(cls, class(c)); if (inherits(c, "warning")) invokeRestart("muffleWarning") })
  expect_false(any(c("reb_blended_price", "reb_index_approximate") %in% cls))
})

## ================================================================================================
## 13.10 New test points (v0.2)
## ================================================================================================

test_that("TP-REB-40: rank of the first stage with two endogenous regressors", {
  ## (b) the audit's design, HC1
  s <- reb_t_x1(101, 0.03)
  expect_warning(f <- reb_iv(s, "y", c("x1", "x2"), instruments = c("z1", "z2"), vcov = "HC1"),
                 class = "reb_weak_instrument")
  reb_t_rel(f$iv$F_eff, c(2327.6077, 2621.6162), 1e-6)
  rk <- f$iv$rank
  reb_t_rel(c(rk$rank_W, rk$rank_F, rk$rank_p), c(4.399932, 2.199966, 0.0359403699), 1e-6)
  expect_equal(rk$rank_df, 1L)
  reb_t_rel(rk$direction, c(0.710452, -0.703746), 1e-6)
  expect_true(all(f$iv$F_robust > 2000))
  expect_true(rk$rank_F <= min(f$iv$F_robust))
  s1 <- reb_t_x1(101, 1)
  expect_no_warning(f1 <- reb_iv(s1, "y", c("x1", "x2"), instruments = c("z1", "z2"), vcov = "HC1"))
  reb_t_rel(f1$iv$rank$rank_F, 170.504937, 1e-6)
  ## (c) grid-and-optimize against a grid of 200,001 directions (vectorised W for two instruments)
  for (dd in list(s, s1)) {
    X <- cbind(x1 = dd$x1, x2 = dd$x2); Z <- cbind(z1 = dd$z1, z2 = dd$z2)
    eng <- .reb_engine(dd$y, X, Z, fe = "none", vcov = "HC1")
    r <- .reb_rank_diag(eng, c("x1", "x2"), c("z1", "z2"))
    phis <- seq(0, pi, length.out = 200001); c1 <- cos(phis); s2 <- sin(phis); V <- r$V_blocks; P <- r$Pi_fs
    S11 <- c1^2 * V[[1]][[1]][1, 1] + c1 * s2 * (V[[1]][[2]][1, 1] + V[[2]][[1]][1, 1]) + s2^2 * V[[2]][[2]][1, 1]
    S12 <- c1^2 * V[[1]][[1]][1, 2] + c1 * s2 * (V[[1]][[2]][1, 2] + V[[2]][[1]][1, 2]) + s2^2 * V[[2]][[2]][1, 2]
    S22 <- c1^2 * V[[1]][[1]][2, 2] + c1 * s2 * (V[[1]][[2]][2, 2] + V[[2]][[1]][2, 2]) + s2^2 * V[[2]][[2]][2, 2]
    m1 <- P[1, 1] * c1 + P[1, 2] * s2; m2 <- P[2, 1] * c1 + P[2, 2] * s2
    W <- (S22 * m1^2 - 2 * S12 * m1 * m2 + S11 * m2^2) / (S11 * S22 - S12^2)
    wb <- min(W)
    expect_lte(r$rank_W, wb * (1 + 1e-12))
    expect_lt(abs(r$rank_W / wb - 1), 1e-6)
  }
  ## (d) classical variance: the Cragg-Donald minimum-eigenvalue form
  fc <- reb_t_iv2(s, vcov = "classical"); fc1 <- reb_t_iv2(s1, vcov = "classical")
  reb_t_rel(c(fc$iv$rank$rank_F, fc1$iv$rank$rank_F), c(reb_t_cd(s), reb_t_cd(s1)), 1e-9)
  reb_t_rel(c(fc$iv$rank$rank_F, fc1$iv$rank$rank_F), c(2.1288119151, 167.0670571179), 1e-9)
  ## (e) a panel with two-way effects and unit clusters
  p0 <- reb_t_mk2(200, 6, 61, 0.03); p1 <- reb_t_mk2(200, 6, 61, 1)
  expect_warning(g0 <- reb_iv(p0, "y", c("x1", "x2"), instruments = c("z1", "z2"), id = "id", time = "t", fe = "twoway"),
                 class = "reb_weak_instrument")
  reb_t_rel(g0$iv$F_eff, c(679.8361, 792.3856), 1e-6)
  reb_t_close(c(g0$iv$rank$rank_F, g0$iv$rank$rank_p), c(0.000939, 0.9654), 1e-4)
  reb_t_close(c(g0$coefficients["x1"], g0$table$se[1]), c(-6.80, 147), 0.5)
  g1 <- suppressWarnings(reb_iv(p1, "y", c("x1", "x2"), instruments = c("z1", "z2"), id = "id", time = "t", fe = "twoway"))
  reb_t_rel(g1$iv$rank$rank_F, 41.644140, 1e-6)
  gc0 <- reb_t_iv2(p0, fe = "twoway", vcov = "classical", id = "id", time = "t")
  gc1 <- reb_t_iv2(p1, fe = "twoway", vcov = "classical", id = "id", time = "t")
  reb_t_rel(c(gc0$iv$rank$rank_F, gc1$iv$rank$rank_F),
            c(reb_t_cd(p0, p0$id, p0$t, "twoway"), reb_t_cd(p1, p1$id, p1$t, "twoway")), 1e-9)
  reb_t_rel(c(gc0$iv$rank$rank_F, gc1$iv$rank$rank_F), c(0.0010511529, 48.2440549509), 1e-7)
  ## (a) one endogenous regressor: rank_F = F_robust (also TP-REB-22)
  f2 <- reb_iv(reb_t_B(), "y", "x", "w", c("z", "z2"), id = "id", time = "t", fe = "twoway")
  reb_t_close(f2$iv$rank$rank_F, 72.296574, 1e-5)
  ## (g) more than two endogenous regressors
  expect_error(reb_iv(p0, "y", c("x1", "x2", "z1"), instruments = c("z1", "z2")), class = "reb_error_input")
  ## (f) Monte Carlo, 300 replications (seeds 101 to 400)
  skip_on_cran()
  mc <- function(dl) t(vapply(101:400, function(sd) {
    w <- FALSE
    ff <- withCallingHandlers(reb_iv(reb_t_x1(sd, dl), "y", c("x1", "x2"), instruments = c("z1", "z2"), vcov = "HC1"),
                              reb_weak_instrument = function(c) { w <<- TRUE; invokeRestart("muffleWarning") })
    c(w = w, rank_F = ff$iv$rank$rank_F, Fmin = min(ff$iv$F_eff))
  }, numeric(3)))
  M0 <- mc(0.03); M1 <- mc(1)
  expect_gte(mean(M0[, "w"]), 0.95); expect_lte(mean(M1[, "w"]), 0.05)
  reb_t_close(c(mean(M0[, "rank_F"]), mean(M1[, "rank_F"])), c(0.783, 143.813), 5e-4)
  expect_gte(min(M0[, "Fmin"]), 1900)
})

test_that("TP-REB-41: leverage guard under HC3", {
  set.seed(1); x <- c(runif(60, 0, 10), 10.5, 11); y <- rnorm(62); xc <- sort(x)[60]
  g <- .reb_tl_test(y, x, fe = "none", vcov = "HC3", cl = NULL, xc = xc)
  expect_identical(g$status, "not_testable")
  expect_identical(g$reason, "leverage 1 under HC3")
  expect_false(g$reject)
  fa <- .reb_engine(y, cbind(xlow = (x - xc) * (x <= xc), xhigh = (x - xc) * (x > xc), high = as.numeric(x > xc)),
                    NULL, fe = "none", vcov = "HC3", cl = NULL)
  reb_t_close(fa$h[order(x)][61:62], c(1, 1), 1e-8)
  ## at leverage 1 the residual is 0 and the HC3 weight e / (1 - h) is 0 / 0 up to rounding, so the engine's
  ## HC3 standard error is NaN, Inf or an arbitrary finite number depending on the platform (GitHub Actions,
  ## 5 Dec 2026: not finite on Windows, above 1e6 on Ubuntu R 4.5.3, a smaller finite value on Ubuntu R-devel).
  ## No value is asserted: the guard above, which declares the test not testable, is what protects users.
})

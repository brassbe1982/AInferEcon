# Layer dem_: copula two-part token demand (construct C5), part 3 of 3: means, elasticities, model
# selection, intraclass correlations, the simulator and the design truths.
# Implements the frozen specification DEM v1.0 (02_Monograph/specs/DEM_v1.0.md), sections 7 to 11.
# Base R, stats and numDeriv. Internal helpers are prefixed `.dem_`.
# Labels: simulator defaults are simulation inputs [sim]; no number in this file is an estimate from data.

## ===========================================================================================
## Mean specification: the parameters the means need (section 7)
## ===========================================================================================

.dem_mspec <- function(fam, theta, link, margin, beta, s, gamma, re = FALSE, sigma_mu = 0, gamma_mu = 0) {
  list(fam = fam, theta = theta, link = link, margin = margin, beta = beta, s = s, gamma = gamma,
       re = isTRUE(re), sigma_mu = sigma_mu, gamma_mu = gamma_mu)
}
.dem_mspec_par <- function(par, m) {
  p <- .dem_unpack(unname(par), m)
  .dem_mspec(m$fam, p$theta, m$link, m$margin, p$beta, p$s, p$gamma, m$re,
             if (m$re) p$sigma_mu else 0, if (m$re) p$gamma_mu else 0)
}
## Gaussian copula with probit and lognormal margins: closed forms (P-D6, P-D14, P-D19)
.dem_is_gpl <- function(ms) {
  identical(ms$fam$origin, "AInferEcon") && ms$fam$base == "gaussian" &&
    ms$link == "probit" && ms$margin == "lognormal"
}
.dem_is_indep <- function(ms) identical(ms$fam$origin, "AInferEcon") && ms$fam$base == "independence"

.dem_latent <- function(xb, ms) if (ms$margin == "lognormal") exp(xb + ms$s^2 / 2) else exp(xb)

## stats::integrate with the tolerance of 7.1 (rel.tol 1e-10, 2000 subdivisions); if integrate() stops with a
## roundoff error, the relative tolerance is relaxed to 1e-8, then 1e-6, then 1e-4
.dem_integrate <- function(f, lower, upper) {
  for (tol in c(1e-10, 1e-8, 1e-6)) {
    v <- tryCatch(stats::integrate(f, lower, upper, rel.tol = tol, abs.tol = 0, subdivisions = 2000L)$value,
                  error = function(e) NULL)
    if (!is.null(v)) return(v)
  }
  stats::integrate(f, lower, upper, rel.tol = 1e-4, abs.tol = 0, subdivisions = 2000L)$value
}

## SBP(x, z) = E[T | x, z] / E[T_lat | x] at one participation index c (P-D5)
.dem_sbp1 <- function(c0, ms) {
  if (.dem_is_gpl(ms)) return(stats::pnorm(c0 + ms$theta * ms$s))
  if (.dem_is_indep(ms)) return(.dem_F1(c0, ms$link))
  a1 <- .dem_part_ua(c0, ms$link)
  fam <- ms$fam; th <- ms$theta; s <- ms$s
  if (ms$margin == "lognormal") {
    f <- function(t) exp(stats::dnorm(t, s, 1, log = TRUE) +
                           fam$log_h(.dem_rep_ua(a1, length(t)), .dem_ua_z(t), th)$lhc)
    .dem_integrate(f, -Inf, Inf)
  } else {
    nu <- s
    fg <- function(w) exp(stats::dgamma(w, nu + 1, rate = nu, log = TRUE) +
                            fam$log_h(.dem_rep_ua(a1, length(w)),
                                      .dem_ua(stats::pgamma(w, nu, rate = nu, log.p = TRUE),
                                              stats::pgamma(w, nu, rate = nu, lower.tail = FALSE, log.p = TRUE)), th)$lhc)
    .dem_integrate(fg, 0, Inf)
  }
}
.dem_sbp <- function(zg, ms) vapply(zg, .dem_sbp1, numeric(1), ms = ms)

## E[ln T | T > 0, x, z] at one row (7.1)
.dem_logpart1 <- function(x0, c0, ms) {
  if (.dem_is_gpl(ms)) return(x0 + ms$theta * ms$s * .dem_imr(c0))
  fam <- ms$fam; th <- ms$theta; s <- ms$s
  if (ms$margin == "lognormal" && ms$link == "probit" && is.function(fam$cond_mean))
    return(x0 + s * fam$cond_mean(c0, th, TRUE))
  a1 <- .dem_part_ua(c0, ms$link)
  pr <- .dem_F1(c0, ms$link)
  if (ms$margin == "lognormal") {
    f <- function(t) t * exp(stats::dnorm(t, log = TRUE) +
                               fam$log_h(.dem_rep_ua(a1, length(t)), .dem_ua_z(t), th)$lhc)
    x0 + s * .dem_integrate(f, -Inf, Inf) / pr
  } else {
    nu <- s
    f <- function(t) {                                   # in t = log(Gm): no log singularity at Gm = 0
      w <- exp(t)
      # log of the gamma(nu, rate nu) density at w = exp(t) times the Jacobian w, written in t so that it
      # stays finite when exp(t) underflows and nu < 1 (G3 audit M-1; dgamma(0, nu < 1) is +Inf)
      t * exp(nu * log(nu) - lgamma(nu) + nu * t - nu * w +
                fam$log_h(.dem_rep_ua(a1, length(w)),
                          .dem_ua(stats::pgamma(w, nu, rate = nu, log.p = TRUE),
                                  stats::pgamma(w, nu, rate = nu, lower.tail = FALSE, log.p = TRUE)), th)$lhc)
    }
    x0 + .dem_integrate(f, -Inf, Inf) / pr
  }
}
.dem_logpart <- function(xb, zg, ms) mapply(.dem_logpart1, xb, zg, MoreArgs = list(ms = ms))

## means without the random intercept (or with mu = 0); `sbp` computes SBP at a vector of indices (the exact
## .dem_sbp by default; only the delta method of dem_elasticity passes the interpolant of .dem_sbp_engine)
.dem_means0 <- function(xb, zg, ms, type, sbp = .dem_sbp) {
  switch(type,
    participation = .dem_F1(zg, ms$link),
    latent = .dem_latent(xb, ms),
    unconditional = .dem_latent(xb, ms) * sbp(zg, ms),
    conditional = .dem_latent(xb, ms) * sbp(zg, ms) / .dem_F1(zg, ms$link),
    log_participants = .dem_logpart(xb, zg, ms))
}

## means with the random intercept integrated out (re = "marginal"): ratios of marginal integrals (D-19).
## SBP at every (node, row) pair comes from one call of `sbp` (column i of SB holds row i): the same values
## and the same arithmetic as one call per row
.dem_means_re <- function(xb, zg, ms, type, force_quad = FALSE, nq = 40L, sbp = .dem_sbp) {
  smu <- ms$sigma_mu; gmu <- ms$gamma_mu
  if (type == "latent") return(exp(smu^2 / 2) * .dem_latent(xb, ms))
  if (.dem_is_gpl(ms) && !force_quad) {
    su <- ms$s; rho <- ms$theta
    q <- sqrt(1 + gmu^2 * smu^2); cs <- zg / q; rs <- (gmu * smu^2 + rho * su) / q
    ET <- exp(xb + (su^2 + smu^2) / 2) * stats::pnorm(cs + rs)
    return(switch(type, participation = stats::pnorm(cs), unconditional = ET,
                  conditional = ET / stats::pnorm(cs), log_participants = xb + rs * .dem_imr(cs)))
  }
  gh <- .dem_gh_nodes(nq); mu <- sqrt(2) * smu * gh$x; w <- gh$w / sqrt(pi)
  SB <- if (type %in% c("unconditional", "conditional")) {
    gm <- gmu * mu; K <- length(mu)
    matrix(sbp(rep(zg, each = K) + rep(gm, times = length(zg)), ms), K, length(zg))
  }
  vapply(seq_along(xb), function(i) {
    pr <- .dem_F1(zg[i] + gmu * mu, ms$link)
    P <- sum(w * pr)
    if (type == "participation") return(P)
    if (type %in% c("unconditional", "conditional")) {
      E <- sum(w * exp(mu) * .dem_latent(xb[i], ms) * SB[, i])
      return(if (type == "unconditional") E else E / P)
    }
    lp <- .dem_logpart(xb[i] + mu, zg[i] + gmu * mu, ms)
    sum(w * lp * pr) / P
  }, numeric(1))
}

.dem_means <- function(xb, zg, ms, type, re = "marginal", force_quad = FALSE) {
  if (ms$re && re == "marginal") .dem_means_re(xb, zg, ms, type, force_quad) else .dem_means0(xb, zg, ms, type)
}

## design matrices of a fit for newdata
.dem_newX <- function(object, newdata) {
  if (is.null(newdata)) return(list(X = object$X, Z = object$Z))
  if (!is.data.frame(newdata)) .dem_stop("'newdata' must be a data frame.")
  tx <- stats::delete.response(object$terms$x); tz <- object$terms$z
  mx <- stats::model.frame(tx, newdata, xlev = object$xlevels$x, na.action = stats::na.pass)
  mz <- stats::model.frame(tz, newdata, xlev = object$xlevels$z, na.action = stats::na.pass)
  list(X = stats::model.matrix(tx, mx), Z = stats::model.matrix(tz, mz))
}

## ===========================================================================================
## dem_mean (7.1)
## ===========================================================================================

#' Expected token demand implied by a copula two-part fit
#'
#' Model-implied means, for each row of the estimation sample or of
#' `newdata`: the participation probability, the latent mean `E[T_lat | x]`,
#' the unconditional mean `E[T | x, z] = E[T_lat | x] SBP(x, z)`, the
#' conditional mean among participants and the mean log tokens of
#' participants. For the Gaussian copula with probit and lognormal margins
#' closed forms are used; otherwise `SBP` (participation
#' probability under the size-biased intensity law) and the participants' mean
#' log tokens are computed by `stats::integrate()`.
#'
#' With a random intercept, `re = "marginal"` integrates the cluster effect
#' out (40-node Gauss-Hermite, or closed forms in the
#' Gaussian / probit / lognormal case). The conditional quantities are ratios
#' of two marginal integrals, `E[T 1{d = 1}] / Pr(d = 1)`, never the average
#' over clusters of the cluster-conditional ratio. `re = "zero"` sets the
#' cluster effect to 0.
#'
#' @param object A [dem_twopart()] fit.
#' @param newdata Optional data frame with the covariates of both equations.
#' @param type `"unconditional"`, `"participation"`, `"conditional"`,
#'   `"latent"` or `"log_participants"`.
#' @param re `"marginal"` or `"zero"` (random-intercept fits only).
#' @return A numeric vector of class `"dem_mean"` with attributes `type` and
#'   `re`.
#' @family dem
#' @examples
#' sim <- dem_sim(400, family = "gaussian", tau = 0.3, seed = 1)
#' fit <- dem_twopart(T ~ ln_P + x1, ~ ln_P + x1 + z1, data = sim, n_starts = 1L,
#'                    control = list(allow_few_starts = TRUE))
#' nd <- data.frame(x1 = 0, ln_P = 0, z1 = 0)
#' dem_mean(fit, nd, type = "participation")
#' dem_mean(fit, nd, type = "conditional")
#' @export
dem_mean <- function(object, newdata = NULL,
                     type = c("unconditional", "participation", "conditional", "latent", "log_participants"),
                     re = c("marginal", "zero")) {
  if (!inherits(object, "dem_twopart")) .dem_stop("'object' must be a dem_twopart fit.")
  type <- match.arg(type); re <- match.arg(re)
  D <- .dem_newX(object, newdata)
  ms <- .dem_mspec_par(object$par, object$model)
  xb <- drop(D$X %*% ms$beta); zg <- drop(D$Z %*% ms$gamma)
  out <- .dem_means(xb, zg, ms, type, re)
  structure(as.numeric(out), type = type, re = re, class = "dem_mean")
}

#' @export
print.dem_mean <- function(x, ...) .ie_wrap_print(x, function() {
  cat("dem_mean (type ", attr(x, "type"), ", re ", attr(x, "re"), ")\n", sep = "")
  print(as.numeric(x))
  invisible(x)
})

## ===========================================================================================
## Elasticities (7.2)
## ===========================================================================================

## per-row elasticities; bP, gP the coefficients on ln P; slopes = FALSE skips beta_P^part; `sbp` as in
## .dem_means0 (the exact .dem_sbp except inside the delta method of dem_elasticity)
.dem_elas_rows <- function(xb, zg, ms, bP, gP, re = "marginal", slopes = TRUE, h = 1e-4, sbp = .dem_sbp) {
  use_re <- ms$re && re == "marginal"
  n <- length(xb)
  if (!use_re) {
    ET <- .dem_means0(xb, zg, ms, "unconditional", sbp)
    if (.dem_is_gpl(ms)) {
      ext <- -gP * .dem_imr(zg + ms$theta * ms$s)
      sl <- if (slopes) bP + ms$theta * ms$s * gP * .dem_imrp(zg) else rep(NA_real_, n)
    } else {
      dl <- (log(sbp(zg + h, ms)) - log(sbp(zg - h, ms))) / (2 * h)
      ext <- -gP * dl
      sl <- if (slopes) (.dem_logpart(xb + bP * h, zg + gP * h, ms) - .dem_logpart(xb - bP * h, zg - gP * h, ms)) / (2 * h)
            else rep(NA_real_, n)
    }
    tot <- -bP + ext
  } else {
    ET <- .dem_means_re(xb, zg, ms, "unconditional", sbp = sbp)
    Ep <- .dem_means_re(xb + bP * h, zg + gP * h, ms, "unconditional", sbp = sbp)
    Em <- .dem_means_re(xb - bP * h, zg - gP * h, ms, "unconditional", sbp = sbp)
    tot <- -(log(Ep) - log(Em)) / (2 * h)
    ext <- tot + bP
    sl <- if (slopes) (.dem_means_re(xb + bP * h, zg + gP * h, ms, "log_participants") -
                         .dem_means_re(xb - bP * h, zg - gP * h, ms, "log_participants")) / (2 * h)
          else rep(NA_real_, n)
  }
  data.frame(intensive = rep(-bP, n), extensive = ext, total = tot, slope_participants = sl, ET = ET)
}

.dem_price_coefs <- function(m, ms, price) {
  ix <- match(price, m$xnames); iz <- match(price, m$znames)
  if (is.na(ix) && is.na(iz)) .dem_stop("'", price, "' is not a column of the intensity or participation model matrix.")
  if (is.na(ix)) message("'", price, "' is not in the intensity equation: its coefficient is 0")
  if (is.na(iz)) message("'", price, "' is not in the participation equation: its coefficient is 0")
  list(ix = ix, iz = iz)
}

## rows of dem_elasticity at the internal parameter vector par (price coefficients located by pc)
.dem_elas_par <- function(par, m, D, pc, slopes = TRUE, sbp = .dem_sbp) {
  ms <- .dem_mspec_par(par, m)
  bP <- if (is.na(pc$ix)) 0 else ms$beta[pc$ix]; gP <- if (is.na(pc$iz)) 0 else ms$gamma[pc$iz]
  .dem_elas_rows(drop(D$X %*% ms$beta), drop(D$Z %*% ms$gamma), ms, bP, gP, slopes = slopes, sbp = sbp)
}

## ---- SBP by Chebyshev interpolation of ln SBP, for the delta method of dem_elasticity ------------------
## numDeriv::jacobian evaluates the aggregate elasticity at 1 + 8 k parameter vectors (Richardson, r = 4), each
## needing SBP at 3 indices per row (3 x 40 with the random intercept), one integrate() per index. SBP(c)
## depends on the parameters only through c and (theta, s), and (theta, s) is unchanged by every perturbation
## of beta, gamma, sigma_mu and gamma_mu. For a given (theta, s) the engine interpolates ln SBP on a fixed
## interval [a, b] covering every index the jacobian needs, through exact values (.dem_sbp) at the Chebyshev
## points of the second kind, and checks the interpolant against exact values off those points (absolute error
## of ln SBP at most tol). Indices outside [a, b], a non-finite value or a failed check fall back to the exact
## integral. Point estimates never use the engine.

## Chebyshev points of the second kind on [a, b] (N + 1 points; the points of degree N are among those of 2N)
.dem_cheb_pts <- function(N, a, b) (a + b) / 2 + (b - a) / 2 * cos(pi * (0:N) / N)
## coefficients of the degree-N interpolant through the values fv at .dem_cheb_pts(N, a, b)
.dem_cheb_coef <- function(fv) {
  N <- length(fv) - 1L
  w <- rep(1, N + 1L); w[c(1L, N + 1L)] <- 0.5
  cf <- (2 / N) * drop(cos(pi * outer(0:N, 0:N) / N) %*% (w * fv))
  cf[c(1L, N + 1L)] <- cf[c(1L, N + 1L)] / 2
  cf
}
## the interpolant at x in [a, b] (Clenshaw recurrence)
.dem_cheb_eval <- function(cf, x, a, b) {
  u <- (2 * x - a - b) / (b - a)
  b1 <- b2 <- 0
  for (k in length(cf):2L) { b0 <- cf[k] + 2 * u * b1 - b2; b2 <- b1; b1 <- b0 }
  cf[1L] + u * b1 - b2
}

## Returns a function(x, ms) with the interface of .dem_sbp, for the jacobian at par. The (theta, s) of par (the
## base) gets an adaptive degree: 32, 64, 128 or 256, accepted when the degree-N interpolant reproduces the
## exact values at the N new points of degree 2N within tol (the degree-2N interpolant is then used). Every
## other (theta, s) uses that degree, checked at 6 points half-way between interpolation points, and only when
## a parameter vector needs more indices (n_eval) than the interpolant costs; otherwise it is exact.
.dem_sbp_engine <- function(par, m, D, pc, h = 1e-4, nq = 40L, tol = 1e-10, N0 = 32L, Nmax = 256L) {
  ms0 <- .dem_mspec_par(par, m)
  if (.dem_is_gpl(ms0) || .dem_is_indep(ms0) || !nrow(D$Z)) return(.dem_sbp)
  zg <- drop(D$Z %*% ms0$gamma)
  gP <- if (is.na(pc$iz)) 0 else ms0$gamma[pc$iz]
  sh <- c(0, 0); n_eval <- 3 * length(zg)
  if (ms0$re) {                                          # the Gauss-Hermite shifts of .dem_means_re
    sh <- range(ms0$gamma_mu * sqrt(2) * ms0$sigma_mu * .dem_gh_nodes(nq)$x)
    n_eval <- n_eval * nq
  }
  lo <- min(zg) + sh[1] - h * (1 + abs(gP)); hi <- max(zg) + sh[2] + h * (1 + abs(gP))
  pad <- 0.02 * (hi - lo) + 0.01                         # room for the jacobian's perturbations of gamma
  a <- lo - pad; b <- hi + pad
  if (!is.finite(a) || !is.finite(b)) return(.dem_sbp)
  key_of <- function(ms) paste(sprintf("%a", c(ms$theta, ms$s)), collapse = "|")
  base <- key_of(ms0)
  cache <- new.env(parent = emptyenv())
  Nfix <- NA_integer_
  lsbp <- function(x, ms) log(.dem_sbp(x, ms))
  build_base <- function(ms) {
    N <- N0; fv <- lsbp(.dem_cheb_pts(N, a, b), ms)
    while (2L * N <= Nmax) {
      if (!all(is.finite(fv))) return(NULL)
      x2 <- .dem_cheb_pts(2L * N, a, b); new <- seq(2L, 2L * N, by = 2L)
      fnew <- lsbp(x2[new], ms)
      if (!all(is.finite(fnew))) return(NULL)
      err <- max(abs(.dem_cheb_eval(.dem_cheb_coef(fv), x2[new], a, b) - fnew))
      f2 <- numeric(2L * N + 1L); f2[new] <- fnew; f2[-new] <- fv
      N <- 2L * N; fv <- f2
      if (isTRUE(err <= tol)) { Nfix <<- N; return(.dem_cheb_coef(fv)) }
    }
    NULL
  }
  build_other <- function(ms) {
    fv <- lsbp(.dem_cheb_pts(Nfix, a, b), ms)
    if (!all(is.finite(fv))) return(NULL)
    cf <- .dem_cheb_coef(fv)
    xc <- (a + b) / 2 + (b - a) / 2 * cos(pi * (round(seq(0, Nfix - 1L, length.out = 6L)) + 0.5) / Nfix)
    if (!isTRUE(max(abs(.dem_cheb_eval(cf, xc, a, b) - lsbp(xc, ms))) <= tol)) return(NULL)
    cf
  }
  function(x, ms) {
    key <- key_of(ms)
    e <- cache[[key]]
    if (is.null(e)) {
      cf <- if (identical(key, base)) build_base(ms) else
        if (!is.na(Nfix) && n_eval > Nfix + 7L) build_other(ms)
      e <- list(cf = cf)
      assign(key, e, envir = cache)
    }
    if (is.null(e$cf)) return(.dem_sbp(x, ms))
    inr <- !is.na(x) & x >= a & x <= b
    out <- numeric(length(x))
    out[inr] <- exp(.dem_cheb_eval(e$cf, x[inr], a, b))
    if (!all(inr)) out[!inr] <- .dem_sbp(x[!inr], ms)
    out
  }
}

## delta-method standard error of the aggregate elasticity (numDeriv::jacobian on the internal scale); with
## fast = FALSE every SBP is its own integral (the reference of the tests)
.dem_elas_se <- function(object, D, pc, fast = TRUE) {
  V <- object$vcov_internal[[object$vcov_type]]
  if (is.null(V)) return(NA_real_)
  m <- object$model
  sbp <- if (fast) .dem_sbp_engine(object$par, m, D, pc) else .dem_sbp
  fa <- function(par) { r <- .dem_elas_par(par, m, D, pc, slopes = FALSE, sbp = sbp); sum(r$ET * r$total) / sum(r$ET) }
  J <- numDeriv::jacobian(fa, unname(object$par))
  sqrt(max(drop(J %*% V %*% t(J)), 0))
}

#' Price elasticity of expected token demand and its two margins
#'
#' For each row, the own-price elasticity of `E[T | x, z]` (a positive number
#' when demand falls with price), split into an intensive margin `-beta_P` and
#' an extensive margin `-gamma_P d ln SBP / d(z'gamma)`, the slope of the
#' participants' mean log tokens in ln P (`slope_participants`), and the expected demand `ET`. The aggregate
#' elasticity is the `E[T]`-weighted mean of the unit elasticities, equal to
#' `-d ln sum E[T_i] / d ln P` for a common shift of ln P. With a random
#' intercept the elasticity is the derivative of the marginal mean, by central
#' differences in ln P.
#'
#' The participants' slope differs from `beta_P` under selection: with
#' `rho > 0`, `gamma_P < 0` and `beta_P < 0` it exceeds `beta_P`, it turns
#' positive once the selection term exceeds `|beta_P|`, and it is farther from
#' zero than `beta_P` only when that term exceeds `2 |beta_P|`.
#'
#' @param object A [dem_twopart()] fit.
#' @param price Name of the ln P column; it must be a column of the intensity
#'   or the participation model matrix (or both). A missing coefficient is 0.
#' @param newdata Optional data frame of rows.
#' @param aggregate Compute the aggregate elasticity?
#' @param se Delta-method standard error of the aggregate elasticity
#'   (`numDeriv::jacobian` on the internal scale, with the fit's variance).
#'   For copulas without closed forms, the jacobian evaluates the
#'   participation term through a Chebyshev interpolant of its logarithm in
#'   the participation index, checked against the exact integrals (absolute
#'   error at most 1e-10) and replaced by them where the check fails. The
#'   point estimates are always computed with the exact integrals.
#' @return A data frame of class `c("dem_elasticity", "data.frame")` with
#'   columns `intensive`, `extensive`, `total`, `slope_participants` and `ET`,
#'   and attributes `aggregate` (estimate and, with `se = TRUE`, standard
#'   error) and `price`.
#' @family dem
#' @examples
#' sim <- dem_sim(400, family = "gaussian", tau = 0.3, seed = 1)
#' fit <- dem_twopart(T ~ ln_P + x1, ~ ln_P + x1 + z1, data = sim, n_starts = 1L,
#'                    control = list(allow_few_starts = TRUE))
#' el <- dem_elasticity(fit, "ln_P", newdata = sim$data[1:5, ])
#' el
#' attr(el, "aggregate")
#' @export
dem_elasticity <- function(object, price, newdata = NULL, aggregate = TRUE, se = TRUE) {
  if (!inherits(object, "dem_twopart")) .dem_stop("'object' must be a dem_twopart fit.")
  if (!is.character(price) || length(price) != 1L) .dem_stop("'price' must be a column name.")
  m <- object$model
  D <- .dem_newX(object, newdata)
  pc <- .dem_price_coefs(m, NULL, price)
  out <- .dem_elas_par(object$par, m, D, pc)
  agg <- NULL
  if (aggregate) {
    a <- sum(out$ET * out$total) / sum(out$ET)
    agg <- c(estimate = a)
    if (se) agg <- c(agg, se = .dem_elas_se(object, D, pc))
  }
  structure(out, aggregate = agg, price = price, class = c("dem_elasticity", "data.frame"))
}

## ===========================================================================================
## dem_select (section 9)
## ===========================================================================================

.dem_lr_indep <- function(ll_fam, ll_ind, fam) {
  LR <- max(0, 2 * (ll_fam - ll_ind))
  one_signed <- !is.null(fam$sign) && !is.na(fam$sign) && fam$sign != 0
  p <- if (!one_signed) stats::pchisq(LR, 1, lower.tail = FALSE) else if (LR > 0) 0.5 * stats::pchisq(LR, 1, lower.tail = FALSE) else 1
  c(LR = LR, p = p)
}

## Vuong (1989) statistics of fit A against fit B (section 9, step 3)
.dem_vuong <- function(llA, llB, nparA, nparB, cl = NULL) {
  dll <- llA - llB
  if (!is.null(cl)) dll <- as.vector(rowsum(dll, cl, reorder = TRUE))
  n <- length(dll)
  sdl <- sqrt(mean(dll^2) - mean(dll)^2)
  c(sum_dll = sum(dll), sdl = sdl, statistic = sum(dll) / (sqrt(n) * sdl),
    statistic_bic = (sum(dll) - (nparA - nparB) * log(n) / 2) / (sqrt(n) * sdl))
}

#' Compare copula families by information criteria, LR and Vuong tests
#'
#' Fits [dem_twopart()] for each family (and each margin combination) with the
#' same formulas, ranks the regular, non-boundary fits by AIC or BIC,
#' tests each family against independence by a likelihood ratio (chi-square
#' with 1 df for two-sided families, the 50:50 mixture of chi-square 0 and 1
#' for one-signed families), and computes Vuong statistics of the best family
#' against every other regular, non-boundary fit.
#'
#' Every built-in dependent family contains the independence copula, so every
#' pair of families is overlapping in Vuong's (1989) sense, and the N(0, 1)
#' reference holds only when the two pseudo-true distributions differ. The
#' two-sided p-value is therefore printed only when **both** families reject
#' independence at 5% by their own LR test; otherwise the statistic is given
#' without a p-value. This pretest is not exact: the size of the combined
#' procedure is not controlled.
#'
#' In BIC, n is the number of units, or of clusters with the random intercept
#' (the same n as `nobs()`).
#'
#' @param formula,participation,data As in [dem_twopart()].
#' @param families `NULL` (every registered family with at most one
#'   parameter, independence included) or a character vector of names.
#' @param part_link,int_margin Margins; vectors compare margins too, since
#'   log-likelihoods are on the scale of y = ln T.
#' @param criterion `"AIC"` or `"BIC"`.
#' @param vuong Compute Vuong statistics?
#' @param ... Passed to [dem_twopart()] (for example `cluster`, `random`,
#'   `n_starts`, `control`).
#' @return An object of class `"dem_select"`: a list with `table` (family,
#'   rotation, margins, logLik, npar, AIC, BIC, tau_K, regular, boundary, LR
#'   and its p-value against independence, and dAIC or dBIC), `fits`, `best`
#'   (row of the best fit), `vuong` (data frame: sum of `dll`, `sdl`, the
#'   statistic, its BIC-corrected version, the p-value or `NA` and the
#'   reason) and `lr_indep`.
#' @family dem
#' @examples
#' \donttest{
#' sim <- dem_sim(500, family = "clayton", tau = 0.4, seed = 2)
#' sel <- dem_select(T ~ ln_P + x1, ~ ln_P + x1 + z1, data = sim,
#'                   families = c("independence", "gaussian", "clayton"),
#'                   n_starts = 1L, control = list(allow_few_starts = TRUE))
#' sel
#' }
#' @export
dem_select <- function(formula, participation, data, families = NULL, part_link = "probit",
                       int_margin = "lognormal", criterion = c("AIC", "BIC"), vuong = TRUE, ...) {
  criterion <- match.arg(criterion)
  if (is.null(families)) {
    reg <- ie_copulas()
    skip <- reg$name[reg$npar > 1L]
    if (length(skip)) message("skipping family ", paste(skip, collapse = ", "), ": dem_twopart() supports one-parameter families")
    families <- reg$name[reg$npar <= 1L]
  }
  if (!is.character(families) || !length(families)) .dem_stop("'families' must be NULL or a character vector.")
  if (!all(part_link %in% c("probit", "logit"))) .dem_stop("'part_link' must be \"probit\" and/or \"logit\".")
  if (!all(int_margin %in% c("lognormal", "gamma"))) .dem_stop("'int_margin' must be \"lognormal\" and/or \"gamma\".")
  combos <- expand.grid(family = families, part_link = part_link, int_margin = int_margin, stringsAsFactors = FALSE)
  if (!any(families == "independence")) {
    ind <- unique(combos[, c("part_link", "int_margin")]); ind$family <- "independence"
    combos_ind <- ind[, c("family", "part_link", "int_margin")]
  } else combos_ind <- NULL
  wexcl <- FALSE
  fit1 <- function(f, l, g) {
    withCallingHandlers(
      dem_twopart(formula, participation, data, family = f, part_link = l, int_margin = g, ...),
      warning = function(w) {
        if (grepl("No variable of the participation equation", conditionMessage(w))) {
          wexcl <<- TRUE; invokeRestart("muffleWarning")
        }
      })
  }
  fits <- lapply(seq_len(nrow(combos)), function(i) fit1(combos$family[i], combos$part_link[i], combos$int_margin[i]))
  names(fits) <- paste(combos$family, combos$part_link, combos$int_margin, sep = "/")
  extra <- if (!is.null(combos_ind)) lapply(seq_len(nrow(combos_ind)), function(i)
    fit1("independence", combos_ind$part_link[i], combos_ind$int_margin[i])) else list()
  if (wexcl) .dem_warn("No variable of the participation equation is excluded from the intensity equation: ",
                       "the dependence parameter is identified by functional form only. ",
                       "Report results with an exclusion restriction if one is available.")
  ind_fit <- function(l, g) {
    k <- which(combos$family == "independence" & combos$part_link == l & combos$int_margin == g)
    if (length(k)) return(fits[[k]])
    k <- which(combos_ind$part_link == l & combos_ind$int_margin == g)
    extra[[k]]
  }
  tab <- do.call(rbind, lapply(seq_along(fits), function(i) {
    ft <- fits[[i]]; nobs_i <- stats::nobs(ft)
    lr <- if (combos$family[i] == "independence") c(LR = NA_real_, p = NA_real_) else
      .dem_lr_indep(ft$loglik, ind_fit(combos$part_link[i], combos$int_margin[i])$loglik, ft$family)
    if (isTRUE(ft$flags$boundary)) lr <- c(LR = 0, p = 1)
    tk <- if ("tau_K" %in% names(ft$coefficients)) ft$coefficients[["tau_K"]] else 0
    data.frame(family = ft$family$name, rotation = ft$family$rotation, part_link = combos$part_link[i],
               int_margin = combos$int_margin[i], logLik = ft$loglik, npar = ft$npar,
               AIC = -2 * ft$loglik + 2 * ft$npar, BIC = -2 * ft$loglik + ft$npar * log(nobs_i),
               tau_K = tk, regular = ft$regular, boundary = isTRUE(ft$flags$boundary),
               LR_indep = lr[["LR"]], p_indep = lr[["p"]], stringsAsFactors = FALSE)
  }))
  ok <- tab$regular & !tab$boundary
  crit <- tab[[criterion]]
  best <- if (any(ok)) which(ok)[which.min(crit[ok])] else NA_integer_
  tab[[paste0("d", criterion)]] <- if (is.na(best)) NA_real_ else crit - crit[best]
  V <- NULL
  if (vuong && !is.na(best)) {
    others <- setdiff(which(ok), best)
    fb <- fits[[best]]
    cl <- if (!isTRUE(fb$random) && !is.null(fb$vc_cl)) fb$vc_cl else NULL
    V <- do.call(rbind, lapply(others, function(j) {
      fj <- fits[[j]]
      v <- .dem_vuong(fb$ll_i, fj$ll_i, fb$npar, fj$npar, cl)
      pA <- tab$p_indep[best]; pB <- tab$p_indep[j]
      both <- isTRUE(pA < 0.05) && isTRUE(pB < 0.05)
      data.frame(model_A = names(fits)[best], model_B = names(fits)[j], sum_dll = v[["sum_dll"]], sdl = v[["sdl"]],
                 statistic = v[["statistic"]], statistic_bic = v[["statistic_bic"]],
                 p_value = if (both) 2 * stats::pnorm(-abs(v[["statistic"]])) else NA_real_,
                 note = if (both) "" else "no p-value: a family does not reject independence",
                 stringsAsFactors = FALSE)
    }))
  }
  lr <- tab[, c("family", "part_link", "int_margin", "LR_indep", "p_indep")]
  ord <- order(!ok, crit)
  structure(list(table = tab[ord, , drop = FALSE], fits = fits, best = if (is.na(best)) NULL else names(fits)[best],
                 vuong = V, lr_indep = lr, criterion = criterion),
            class = "dem_select")
}

#' @export
print.dem_select <- function(x, ...) .ie_wrap_print(x, function() {
  cat("dem_select: ranking by ", x$criterion, " among regular, non-boundary fits; best: ",
      if (is.null(x$best)) "none" else x$best, "\n", sep = "")
  tb <- x$table
  num <- vapply(tb, is.numeric, logical(1))
  tb[num] <- lapply(tb[num], signif, digits = 7)
  print(tb, row.names = FALSE)
  if (!is.null(x$vuong)) {
    cat("\nVuong statistics (p-value only when both families reject independence at 5%):\n")
    vv <- x$vuong; num <- vapply(vv, is.numeric, logical(1)); vv[num] <- lapply(vv[num], signif, digits = 6)
    print(vv, row.names = FALSE)
  }
  invisible(x)
})

## ===========================================================================================
## dem_icc (section 8)
## ===========================================================================================

.dem_icc_core <- function(smu, su2, gmu, link) {
  v1 <- if (link == "probit") 1 else pi^2 / 3
  c(ICC_y = smu^2 / (smu^2 + su2), ICC_d = gmu^2 * smu^2 / (gmu^2 * smu^2 + v1),
    ICC_dy = gmu * smu^2 / sqrt((gmu^2 * smu^2 + v1) * (smu^2 + su2)))
}
.dem_anova_icc <- function(v, g) {
  g <- factor(g); k <- nlevels(g); N <- length(v); ni <- tabulate(g)
  mb <- tapply(v, g, mean)
  MSB <- sum(ni * (mb - mean(v))^2) / (k - 1); MSW <- sum((v - mb[g])^2) / (N - k)
  n0 <- (N - sum(ni^2) / N) / (k - 1)
  sb2 <- max((MSB - MSW) / n0, 0)
  icc <- if (is.finite(sb2 + MSW) && (sb2 + MSW) > 0) sb2 / (sb2 + MSW) else NA_real_
  c(icc = icc, n0 = n0)
}

#' Intraclass correlations of token demand
#'
#' For a [dem_twopart()] fit with the random intercept, the model-based
#' latent-scale intraclass correlations:
#' `ICC_y = sigma_mu^2 / (sigma_mu^2 + sigma_u^2)` (log intensity),
#' `ICC_d = gamma_mu^2 sigma_mu^2 / (gamma_mu^2 sigma_mu^2 + Var(e_1))`
#' (participation index; Var(e_1) = 1 for probit, pi^2/3 for logit) and
#' `ICC_dy`, the correlation of one buyer's participation index with another
#' buyer's log intensity, with delta-method standard errors. The copula
#' parameter does not enter: it acts within a buyer.
#'
#' For a data frame, the descriptive one-way ANOVA intraclass correlation (the
#' unbalanced-groups estimator, Donner 1986 / Searle, Casella and McCulloch
#' 1992 \[to be verified\]) of the residual of ln T among participants and of
#' the participation indicator. It is labelled "descriptive; ignores
#' selection": under selection the participants-only ICC of ln T is biased.
#'
#' @param object A `dem_twopart` fit with `random = TRUE`, or a data frame.
#' @param tokens Name of the token column (data-frame method).
#' @param cluster Name of the cluster column (data-frame method).
#' @param formula Optional one-sided formula of covariates; the residual of
#'   ln T is taken from it (data-frame method). Without it, the residual is
#'   ln T minus its mean among participants.
#' @param beta Optional coefficients for `formula` (one per column of its
#'   model matrix); without them, OLS among participants.
#' @param ... Unused.
#' @return Model method: a data frame with columns `icc`, `estimate` and `se`.
#'   Data-frame method: a data frame with columns `quantity`, `icc`, `n0` and
#'   `type` (`"descriptive; ignores selection"`).
#' @family dem
#' @examples
#' sim <- dem_sim(1000, family = "gaussian", tau = 0.3, n_clusters = 100, seed = 3)
#' dem_icc(sim$data, tokens = "T", cluster = "cluster", formula = ~ ln_P + x1)
#' @export
dem_icc <- function(object, ...) UseMethod("dem_icc")

#' @rdname dem_icc
#' @export
dem_icc.dem_twopart <- function(object, ...) {
  if (!isTRUE(object$random)) .dem_stop("dem_icc needs random = TRUE")
  m <- object$model
  f <- function(par) {
    p <- .dem_unpack(par, m)
    su2 <- if (m$margin == "lognormal") p$s^2 else trigamma(p$s)
    .dem_icc_core(p$sigma_mu, su2, p$gamma_mu, m$link)
  }
  est <- f(unname(object$par))
  J <- numDeriv::jacobian(f, unname(object$par))
  V <- object$vcov_internal[[object$vcov_type]]
  se <- sqrt(pmax(diag(J %*% V %*% t(J)), 0))
  data.frame(icc = names(est), estimate = unname(est), se = se, stringsAsFactors = FALSE)
}

#' @rdname dem_icc
#' @export
dem_icc.data.frame <- function(object, tokens, cluster, formula = NULL, beta = NULL, ...) {
  for (a in c(tokens, cluster)) if (!(a %in% names(object))) .dem_stop("column '", a, "' not found.")
  Tk <- object[[tokens]]; g <- object[[cluster]]
  if (!is.numeric(Tk) || any(!is.finite(Tk)) || any(Tk < 0)) .dem_stop("the token column must be finite and >= 0.")
  d <- as.integer(Tk > 0); ip <- d == 1
  ly <- log(Tk[ip])
  if (is.null(formula)) {
    r <- ly - mean(ly)
  } else {
    X <- stats::model.matrix(formula, object)[ip, , drop = FALSE]
    b <- if (is.null(beta)) stats::lm.fit(X, ly)$coefficients else beta
    if (length(b) != ncol(X)) .dem_stop("'beta' must have one value per column of the model matrix (", ncol(X), ").")
    r <- ly - drop(X %*% b)
  }
  a <- .dem_anova_icc(r, g[ip])
  b <- if (length(unique(d)) > 1L) .dem_anova_icc(d, g) else c(icc = NA_real_, n0 = NA_real_)
  data.frame(quantity = c("ln T residual, participants", "participation indicator d"),
             icc = c(a[["icc"]], b[["icc"]]), n0 = c(a[["n0"]], b[["n0"]]),
             type = "descriptive; ignores selection", stringsAsFactors = FALSE)
}

#' @export
dem_icc.default <- function(object, ...) .dem_stop("dem_icc() needs a dem_twopart fit or a data frame.")

## ===========================================================================================
## dem_sim and dem_truth (section 11)
## ===========================================================================================

.dem_sim_par <- function(par, exclusion, int_margin) {
  if (!is.list(par)) .dem_stop("'par' must be a list.")
  known <- c("beta", "gamma", "sigma_u", "shape", "sigma_mu", "gamma_mu", "sd_lnP")
  bad <- setdiff(names(par), known)
  if (length(bad)) .dem_stop("unknown element(s) of 'par': ", paste(bad, collapse = ", "), ". Known: ", paste(known, collapse = ", "), ".")
  def <- list(beta = c(13, -0.8, 0.5), gamma = if (exclusion) c(0.3, -0.6, 0.4, 0.8) else c(0.3, -0.6, 0.4),
              sigma_u = 1.2, shape = 1.5, sigma_mu = 0.5, gamma_mu = 0.6, sd_lnP = 0.5)
  p <- utils::modifyList(def, par)
  if (length(p$beta) != 3L) .dem_stop("par$beta must have 3 values (on 1, ln_P, x1).")
  if (length(p$gamma) != if (exclusion) 4L else 3L)
    .dem_stop("par$gamma must have ", if (exclusion) 4L else 3L, " values (on 1, ln_P, x1", if (exclusion) ", z1", ").")
  p
}

.dem_theta_for <- function(fam, tau, theta, tau_missing) {
  if (fam$npar == 0L) return(numeric(0))
  if (!is.null(theta)) {
    if (!is.numeric(theta) || length(theta) != 1L || !is.finite(theta)) .dem_stop("'theta' must be a finite number.")
    return(theta)
  }
  if (tau_missing && fam$sign != 0) tau <- fam$sign * abs(tau)
  dem_copula(fam$name, tau = tau)$theta
}

#' Simulate token demand from the copula two-part model
#'
#' Draws a data set from the copula two-part model with a known truth. The
#' order of the draws is fixed, so results are reproducible: `x1 = rnorm(n)`;
#' `ln_P = sd_lnP * rnorm(n)`; `z1 = rnorm(n)` (drawn even when
#' `exclusion = FALSE`); `u2 = runif(n)`; `u3 = runif(n)` and
#' `u1 = hinv(u3 | u2)`; with `n_clusters`, `cluster = sort(rep(1:n_clusters,
#' length.out = n))` and `mu_g = sigma_mu * rnorm(n_clusters)`. Then
#' `d = 1{z'gamma + gamma_mu mu_g + F_1^{-1}(u1) > 0}`, the latent log
#' intensity `y_lat = x'beta + mu_g + sigma_u qnorm(u2)` (lognormal) or
#' `x'beta + mu_g + log(qgamma(u2, nu, rate = nu))` (gamma), and
#' `T = d exp(y_lat)`.
#'
#' Defaults (all simulation inputs, none calibrated to data):
#' `beta = (13, -0.8, 0.5)` on (1, ln_P, x1), `gamma = (0.3, -0.6, 0.4, 0.8)`
#' on (1, ln_P, x1, z1), `sigma_u = 1.2`, `shape = 1.5`, `tau_K = 0.3` with the
#' sign the rotation requires, `sigma_mu = 0.5`, `gamma_mu = 0.6`,
#' `sd_lnP = 0.5`. The median latent intensity is then e^13, about 442,000
#' tokens per buyer-period, and the population participation rate is
#' `Phi(0.3 / sqrt(1.89)) = 0.586`.
#'
#' @param n Number of buyer-periods.
#' @param family,rotation Copula family and rotation (see [dem_copula()]).
#' @param tau Kendall's tau of the copula (ignored when `theta` is given or
#'   for independence). When `tau` is not supplied, 0.3 takes the sign the
#'   family requires.
#' @param theta Copula parameter on the natural scale (overrides `tau`).
#' @param part_link `"probit"` or `"logit"`.
#' @param int_margin `"lognormal"` or `"gamma"`.
#' @param n_clusters `NULL` or the number of clusters of the random intercept.
#' @param exclusion Include the excluded participation shifter z1 in the
#'   participation index?
#' @param par Named list of overrides: `beta`, `gamma`, `sigma_u`, `shape`,
#'   `sigma_mu`, `gamma_mu`, `sd_lnP`.
#' @param seed `NULL` (use and advance the caller's stream) or a seed; the
#'   caller's random-number state is restored on exit.
#' @return An object of class `"dem_sim"`: a list with `data` (columns `id`,
#'   `cluster`, `x1`, `ln_P`, `z1`, `d`, `T`, `y_lat`; `y_lat` is for tests
#'   only), `family`, `rotation`, `theta`, `tau_K`, `par` and `seed`.
#' @family dem
#' @examples
#' sim <- dem_sim(1000, family = "clayton", tau = 0.4, seed = 20261203)
#' head(sim$data)
#' mean(sim$data$d)
#' @export
dem_sim <- function(n, family = "gaussian", rotation = 0, tau = 0.3, theta = NULL, part_link = "probit",
                    int_margin = "lognormal", n_clusters = NULL, exclusion = TRUE, par = list(), seed = NULL) {
  if (!is.numeric(n) || length(n) != 1L || n < 1 || n != round(n)) .dem_stop("'n' must be a whole number >= 1.")
  part_link <- match.arg(part_link, c("probit", "logit"))
  int_margin <- match.arg(int_margin, c("lognormal", "gamma"))
  if (!is.logical(exclusion) || length(exclusion) != 1L || is.na(exclusion)) .dem_stop("'exclusion' must be TRUE or FALSE.")
  if (!is.null(n_clusters) && (!is.numeric(n_clusters) || length(n_clusters) != 1L || n_clusters < 1 ||
                               n_clusters != round(n_clusters))) .dem_stop("'n_clusters' must be NULL or a whole number >= 1.")
  fam <- .dem_family(family, rotation)
  if (fam$npar > 1L) .dem_stop("dem_sim() supports one-parameter families.")
  p <- .dem_sim_par(par, exclusion, int_margin)
  th <- .dem_theta_for(fam, tau, theta, missing(tau))
  draw <- function() {
    x1 <- stats::rnorm(n); ln_P <- p$sd_lnP * stats::rnorm(n); z1 <- stats::rnorm(n)
    u2 <- stats::runif(n); w <- stats::runif(n)
    u1 <- if (fam$npar == 0L && identical(fam$base, "independence")) w else fam$hinv(w, u2, th)
    cl <- rep(1L, n); mu <- rep(0, n)
    if (!is.null(n_clusters)) {
      cl <- sort(rep(seq_len(n_clusters), length.out = n))
      mug <- p$sigma_mu * stats::rnorm(n_clusters); mu <- mug[cl]
    }
    list(x1 = x1, ln_P = ln_P, z1 = z1, u1 = u1, u2 = u2, cl = cl, mu = mu)
  }
  dr <- if (is.null(seed)) draw() else .dem_with_seed(seed, draw())
  X <- cbind(1, dr$ln_P, dr$x1)
  Z <- if (exclusion) cbind(1, dr$ln_P, dr$x1, dr$z1) else cbind(1, dr$ln_P, dr$x1)
  e1 <- if (part_link == "probit") stats::qnorm(dr$u1) else stats::qlogis(dr$u1)
  zg <- drop(Z %*% p$gamma) + if (!is.null(n_clusters)) p$gamma_mu * dr$mu else 0
  d <- as.integer(zg + e1 > 0)
  xb <- drop(X %*% p$beta) + dr$mu
  ylat <- if (int_margin == "lognormal") xb + p$sigma_u * stats::qnorm(dr$u2) else
    xb + log(stats::qgamma(dr$u2, p$shape, rate = p$shape))
  dat <- data.frame(id = seq_len(n), cluster = dr$cl, x1 = dr$x1, ln_P = dr$ln_P, z1 = dr$z1, d = d,
                    T = ifelse(d == 1, exp(ylat), 0), y_lat = ylat)
  tk <- if (fam$npar == 0L) 0 else fam$tau(th)
  structure(list(data = dat, family = fam$name, rotation = fam$rotation, theta = th, tau_K = tk,
                 par = c(p, list(part_link = part_link, int_margin = int_margin, n_clusters = n_clusters,
                                 exclusion = exclusion)),
                 seed = seed),
            class = "dem_sim")
}

#' @export
print.dem_sim <- function(x, ...) .ie_wrap_print(x, function() {
  cat(sprintf("dem_sim: n = %d, family %s (tau_K = %.4g), %s / %s, participants %d (simulation)\n", nrow(x$data), x$family,
              x$tau_K, x$par$part_link, x$par$int_margin, sum(x$data$d)))
  print(utils::head(x$data))
  invisible(x)
})

#' Design truths of the copula two-part simulator
#'
#' Returns the quantities that a fit of [dem_twopart()] should recover on data
#' from [dem_sim()]: the natural parameters, the mean participation
#' probability, the mean expected demand, the aggregate price elasticity of
#' expected demand (with ln P as the price) and, with clusters, the
#' intraclass correlations. All are simulation truths (labelled simulation, not data).
#'
#' @param x A `dem_sim` object, or `NULL` with `family`, `par` and `newdata`.
#' @param family Family name (rotation in the name, e.g. `"clayton90"`), used
#'   when `x` is `NULL`.
#' @param par List of parameters when `x` is `NULL`: as in [dem_sim()], plus
#'   `tau` or `theta`, `part_link`, `int_margin` and `exclusion`. Supplying
#'   `sigma_mu` or `gamma_mu` adds the random intercept.
#' @param newdata Rows (columns `x1`, `ln_P` and, with the exclusion, `z1`)
#'   at which the truths are evaluated; with a `dem_sim` object, its data by
#'   default.
#' @return A list with `par` (natural coefficients including `theta` and
#'   `tau_K`), `participation` (mean over rows of the participation
#'   probability; marginal with the random intercept), `ET` (mean of
#'   `E[T_i | x_i, z_i]`), `elasticity` (the aggregate elasticity), `rows`
#'   (per-row intensive, extensive and total elasticities, participants'
#'   slope and `E[T]`), `icc` (with clusters), `family` and `rotation`.
#' @family dem
#' @examples
#' sim <- dem_sim(200, family = "gaussian", tau = 0.3, seed = 1)
#' tr <- dem_truth(sim)
#' tr$par
#' tr$elasticity
#' dem_truth(family = "clayton", par = list(tau = 0.4),
#'           newdata = data.frame(x1 = 0, ln_P = 0, z1 = 0))$elasticity
#' @export
dem_truth <- function(x = NULL, family = NULL, par = list(), newdata = NULL) {
  if (!is.null(x)) {
    if (!inherits(x, "dem_sim")) .dem_stop("'x' must be a dem_sim object.")
    fam <- .dem_family(x$family)
    p <- x$par; th <- x$theta
    re <- !is.null(p$n_clusters)
    if (is.null(newdata)) newdata <- x$data
    link <- p$part_link; margin <- p$int_margin; exclusion <- p$exclusion
  } else {
    if (is.null(family)) .dem_stop("give a dem_sim object or 'family'.")
    if (is.null(newdata)) .dem_stop("'newdata' is required when 'x' is NULL.")
    fam <- .dem_family(family)
    link <- if (is.null(par$part_link)) "probit" else par$part_link
    margin <- if (is.null(par$int_margin)) "lognormal" else par$int_margin
    exclusion <- if (is.null(par$exclusion)) TRUE else par$exclusion
    re <- !is.null(par$sigma_mu) || !is.null(par$gamma_mu)
    tau <- if (is.null(par$tau)) 0.3 else par$tau
    th <- .dem_theta_for(fam, tau, par$theta, is.null(par$tau))
    p <- .dem_sim_par(par[setdiff(names(par), c("tau", "theta", "part_link", "int_margin", "exclusion"))],
                      exclusion, margin)
  }
  if (!is.data.frame(newdata)) .dem_stop("'newdata' must be a data frame.")
  X <- cbind(1, newdata$ln_P, newdata$x1)
  Z <- if (exclusion) cbind(1, newdata$ln_P, newdata$x1, newdata$z1) else cbind(1, newdata$ln_P, newdata$x1)
  s <- if (margin == "lognormal") p$sigma_u else p$shape
  ms <- .dem_mspec(fam, th, link, margin, p$beta, s, p$gamma, re, p$sigma_mu, p$gamma_mu)
  xb <- drop(X %*% p$beta); zg <- drop(Z %*% p$gamma)
  rows <- .dem_elas_rows(xb, zg, ms, p$beta[2], p$gamma[2])
  pr <- .dem_means(xb, zg, ms, "participation")
  gnames <- c("(Intercept)", "ln_P", "x1", if (exclusion) "z1")
  nat <- c(stats::setNames(p$beta, paste0("beta:", c("(Intercept)", "ln_P", "x1"))),
           if (margin == "lognormal") c(sigma_u = p$sigma_u) else c(shape = p$shape, sigma_u = sqrt(trigamma(p$shape))),
           stats::setNames(p$gamma, paste0("gamma:", gnames)),
           if (fam$npar == 1L) c(theta = th, tau_K = fam$tau(th)),
           if (re) c(sigma_mu = p$sigma_mu, gamma_mu = p$gamma_mu))
  icc <- if (re) .dem_icc_core(p$sigma_mu, if (margin == "lognormal") p$sigma_u^2 else trigamma(p$shape), p$gamma_mu, link) else NULL
  list(par = nat, participation = mean(pr), ET = mean(rows$ET),
       elasticity = sum(rows$ET * rows$total) / sum(rows$ET), rows = rows, icc = icc,
       family = fam$name, rotation = fam$rotation)
}

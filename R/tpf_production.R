# Layer tpf_: CES token production with test-time compute (construct C3).
# Implements the frozen specification TPF v1.0 (02_Monograph/specs/TPF_v1.0.md, frozen at
# G1/G2 on 2 Dec 2026). Reference code: 02_Monograph/audit/scripts_AGT_TPF_spec/TPF_ref.R and
# 02_Monograph/audit/scripts_v02_AGT_TPF/TPF_v02_testpoints.R. Imports: stats, utils, numDeriv.
# Internal helpers are prefixed `.tpf_`.
#
# Labels used in the documentation: "calibration" (a value chosen to make an example or a test
# point concrete), "simulation" (input or output of a simulator), "data" (with the grade of
# facts_verification.md). No parameter of this layer (sigma_HT, a, alpha_T, eta, psi, psi0) has
# an estimate on real data: "sigma_HT has no estimate".
#
# Units (U1): H in hours per period, T in tokens per period, E in successful tasks per 10^6
# tokens, so T_S = E * T / 10^6 is in successful tasks per period. w in USD per hour, P in USD
# per 10^6 tokens, P_S = P / E in USD per successful task. Thinking: T_th in tokens, p_out in
# USD per 10^6 tokens, c0 in USD per attempt.

## ===========================================================================
## Internal helpers
## ===========================================================================

.tpf_stop <- function(...) stop(..., call. = FALSE)
.tpf_warn <- function(...) warning(..., call. = FALSE)

## Numeric argument check (U5). `len = NULL` allows any positive length. Bounds are closed
## unless `lo_open` / `hi_open`.
.tpf_chk <- function(x, nm, len = 1L, lo = -Inf, hi = Inf, lo_open = FALSE, hi_open = FALSE,
                     allow_inf = FALSE) {
  if (!is.numeric(x) || length(x) == 0L || anyNA(x) ||
      (!is.null(len) && length(x) != len)) {
    .tpf_stop("'", nm, "' must be a numeric ",
              if (identical(len, 1L)) "scalar" else "vector", " without NA.")
  }
  if (!allow_inf && any(!is.finite(x))) .tpf_stop("'", nm, "' must be finite.")
  bad <- (if (lo_open) x <= lo else x < lo) | (if (hi_open) x >= hi else x > hi)
  if (any(bad)) {
    .tpf_stop("'", nm, "' must lie in ", if (lo_open) "(" else "[", format(lo), ", ",
              format(hi), if (hi_open) ")" else "]", ".")
  }
  invisible(x)
}

.tpf_level <- function(level) {
  .tpf_chk(level, "level", lo = 0, hi = 1, lo_open = TRUE, hi_open = TRUE)
}

## Seed convention of the package (U6): with `seed`, evaluate `expr` after set.seed(seed) and
## restore the caller's random-number state on exit; with `seed = NULL`, use the caller's stream.
.tpf_with_seed <- function(seed, expr) {
  if (is.null(seed)) return(expr)
  genv <- globalenv()
  had <- exists(".Random.seed", envir = genv, inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = genv, inherits = FALSE) else NULL
  on.exit({
    if (had) {
      assign(".Random.seed", old, envir = genv)
    } else if (exists(".Random.seed", envir = genv, inherits = FALSE)) {
      rm(".Random.seed", envir = genv)
    }
  })
  set.seed(seed)
  expr
}

## ---- CES in stable form (4.1) -------------------------------------------------------------
## L(lr; a, r) = (1/r) ln[(1 - a) + a exp(r lr)], never forming H^r or T_S^r; exact at r = 0.
.tpf_L <- function(lr, a, r) {
  if (r == 0) return(a * lr)
  out <- numeric(length(lr))
  pos <- r * lr > 0
  out[!pos] <- log1p(a * expm1(r * lr[!pos])) / r
  out[pos] <- lr[pos] + log1p((1 - a) * expm1(-r * lr[pos])) / r
  out
}

## L and its derivatives in its weight (alpha0 in the regression) and in r (4.5.1).
## Series for |r| < 1e-6.
.tpf_dL <- function(d, a, r) {
  if (abs(r) < 1e-6) {
    k2 <- a * (1 - a)
    k3 <- k2 * (1 - 2 * a)
    return(list(L = a * d + k2 * r * d^2 / 2 + k3 * r^2 * d^3 / 6,
                da = d + r * d^2 * (1 - 2 * a) / 2 + r^2 * d^3 * (1 - 6 * a + 6 * a^2) / 6,
                dr = k2 * d^2 / 2 + k3 * r * d^3 / 3))
  }
  L <- .tpf_L(d, a, r)
  pos <- r * d > 0
  qq <- mm <- numeric(length(d))
  e1 <- expm1(r * d[!pos])
  den <- 1 + a * e1
  qq[!pos] <- e1 / den
  mm[!pos] <- exp(r * d[!pos]) / den
  e2 <- expm1(-r * d[pos])
  den2 <- exp(-r * d[pos]) - a * e2
  qq[pos] <- -e2 / den2
  mm[pos] <- 1 / den2
  list(L = L, da = qq / r, dr = -L / r + a * d * mm / r)
}

## Regression function and analytic Jacobian of the normalised CES in intensive form,
## th = (cn, logit alpha0, ln sigma_HT).
.tpf_nls_fJ <- function(th, dr) {
  a0 <- stats::plogis(th[2])
  r <- 1 - exp(-th[3])
  z <- .tpf_dL(dr, a0, r)
  list(f = th[1] + z$L, J = cbind(1, z$da * a0 * (1 - a0), z$dr * (1 - r)))
}

## HC1 and cluster sandwich (U7). `bread` is the inverse of the Hessian-type matrix, `sc` the
## matrix of scores (one row per observation).
.tpf_sandwich <- function(bread, sc, cl, n, k) {
  if (is.null(cl)) {
    meat <- crossprod(sc)
    cc <- n / (n - k)
    df <- n - k
  } else {
    S <- rowsum(sc, cl)
    G <- nrow(S)
    meat <- crossprod(S)
    cc <- G / (G - 1) * (n - 1) / (n - k)
    df <- G - 1
  }
  list(V = cc * bread %*% meat %*% bread, df = df)
}

## ---- elasticities (4.2) -------------------------------------------------------------------
.tpf_eps_one <- function(aT, s, eta, eH) {
  aH <- 1 - aT
  if (is.infinite(eta)) {
    eps <- (s + aT * eH) / aH
    ew <- -aT / aH
    eh <- eH * ew
  } else if (is.infinite(eH)) {
    eps <- aH * s + aT * eta
    ew <- 0
    eh <- aT * (s - eta)
  } else {
    D <- eH + aH * eta + aT * s
    eps <- aT * eta + aH * s - aH * aT * (s - eta)^2 / D
    ew <- aT * (s - eta) / D
    eh <- eH * ew
  }
  c(eps, ew, eh, 1 / (aH / s + aT / eta), aH * s + aT * eta)
}

## ---- thinking budget (4.4) ----------------------------------------------------------------
.tpf_ttc_opt <- function(psi0, psi, c0, p_out) {
  na <- NA_real_
  if (psi <= 0 || (c0 == 0 && psi <= 1)) {
    return(list(case = "corner", T_star = 0, S_star = na, share = na, spend = na,
                cost_per_success = na, dlnT_dlnp = na, dlnT_dlnc0 = na, dlnT_dpsi0 = na,
                below_one_token = NA, lt = -Inf, oms = na, sh1 = na))
  }
  if (c0 == 0) {
    S <- 1 - 1 / psi
    oms <- 1 / psi
    lt <- (stats::qlogis(S) - psi0) / psi
    share <- 1
    sh1 <- 0
  } else {
    g <- function(lt) {
      x <- p_out * exp(lt) / 1e6
      x / (c0 + x) - psi * stats::plogis(-(psi0 + psi * lt))
    }
    lt0 <- log(1e6 * c0 / p_out)
    lt <- stats::uniroot(g, c(lt0 - 80, lt0 + 80), tol = 1e-14, extendInt = "upX")$root
    S <- stats::plogis(psi0 + psi * lt)
    oms <- stats::plogis(-(psi0 + psi * lt))
    x <- p_out * exp(lt) / 1e6
    share <- x / (c0 + x)
    sh1 <- c0 / (c0 + x)
  }
  spend <- p_out * exp(lt) / 1e6
  ss <- share * sh1
  den <- ss + psi^2 * S * oms
  list(case = "interior", T_star = exp(lt), S_star = S, share = share, spend = spend,
       cost_per_success = (c0 + spend) / S, dlnT_dlnp = -ss / den, dlnT_dlnc0 = ss / den,
       dlnT_dpsi0 = -psi * S * oms / den, below_one_token = exp(lt) < 1, lt = lt, oms = oms,
       sh1 = sh1, den = den)
}

## ---- simulator defaults (section 5; simulation inputs) --------------------------------------
.tpf_defaults <- list(
  cost_min = list(a = 0.3, sigma = 0.6, mean_rel = 0, sd_rel = 0.8, meanlog_w = log(50),
                  sdlog_w = 0.2, meanlog_E = log(2), sdlog_E = 0.3, meanlog_H = log(160),
                  sdlog_H = 0.3, sd_A = 0.2, sd_u = 0.1, sd_v = 0.05),
  hours_fixed = list(a = 0.3, sigma = 0.6, meanlog_PS = log(0.2), sdlog_PS = 0.5,
                     meanlog_E = log(2), sdlog_E = 0.3, meanlog_H = log(160), sdlog_H = 0.3,
                     sd_A = 0.4, sd_v = 0.05),
  ttc = list(psi0 = -6, psi = 0.8, T_min = 1e3, T_max = 1e5))

.tpf_par <- function(design, par) {
  if (!is.list(par)) .tpf_stop("'par' must be a list.")
  def <- .tpf_defaults[[design]]
  if (length(par)) {
    nm <- names(par)
    if (is.null(nm) || any(!nzchar(nm))) .tpf_stop("'par' must be a named list.")
    bad <- setdiff(nm, names(def))
    if (length(bad)) {
      .tpf_stop("Unknown element(s) of 'par' for design \"", design, "\": ",
                paste(bad, collapse = ", "), ". Allowed: ", paste(names(def), collapse = ", "), ".")
    }
  }
  p <- utils::modifyList(def, par)
  for (k in names(p)) .tpf_chk(p[[k]], paste0("par$", k))
  if (design != "ttc") {
    .tpf_chk(p$a, "par$a", lo = 0, hi = 1, lo_open = TRUE, hi_open = TRUE)
    .tpf_chk(p$sigma, "par$sigma", lo = 0, lo_open = TRUE)
    for (k in grep("^sd", names(p), value = TRUE)) .tpf_chk(p[[k]], paste0("par$", k), lo = 0)
  } else {
    .tpf_chk(p$T_min, "par$T_min", lo = 0, lo_open = TRUE)
    .tpf_chk(p$T_max, "par$T_max", lo = p$T_min, lo_open = TRUE)
  }
  p
}

## ---- price index rule (U4) ---------------------------------------------------------------
.tpf_price_index <- function(price_index, method) {
  if (is.null(price_index)) {
    .tpf_stop("'price_index' is required for method = \"", method, "\" and has no default ",
              ": one of \"matched\" or \"task\".")
  }
  ok <- c("matched", "task", "hedonic", "frontier", "unit_value")
  if (!is.character(price_index) || length(price_index) != 1L || !(price_index %in% ok)) {
    .tpf_stop("'price_index' must be one of ", paste0("\"", ok, "\"", collapse = ", "), ".")
  }
  if (price_index %in% c("hedonic", "frontier")) {
    .tpf_stop("price_index = \"", price_index, "\" cannot be combined with E: quality would be ",
              "counted twice. Use a matched-model price (\"matched\") ",
              "or a price per successful task (\"task\").")
  }
  price_index
}

## ===========================================================================
## 4.1 tpf_ces
## ===========================================================================

#' CES token production: output, shares and marginal products
#'
#' Evaluates the constant-returns CES technology of hours and tokens,
#' Y = A X with X = ((1 - a) H^r + a (T_S)^r)^(1/r), where the effective
#' tokens are the successful tasks they deliver, T_S = E T / 10^6, and
#' r = 1 - 1/sigma_HT (Cobb-Douglas at sigma_HT = 1, handled exactly).
#'
#' The function uses a numerically stable form:
#' with the log input ratio lr = ln(T_S/H),
#' ln X = ln H + (1/r) log1p(a expm1(r lr)) (or its mirror image when
#' r lr > 0), so it never forms H^r or T_S^r. It is finite for T_S/H between
#' 1e-300 and 1e300 at sigma_HT from 0.2 to 3 and exact at sigma_HT = 1
#' (the naive formula at r = 1e-12 is off by 1e-2).
#'
#' The output elasticity of tokens is alpha_T = plogis(qlogis(a) + r lr), so the
#' token share rises with T_S/H if and only if sigma_HT > 1. The marginal
#' product of an hour, Y_H = alpha_H Y / H, is the wage of a competitive firm
#' with product price 1 (the wage of [gro_output()] without capital).
#'
#' **Units.** `H` in hours, `T` in tokens, `E` in successful tasks per
#' 10^6 tokens (required: it fixes the unit of T_S; `E = 1e6` reproduces
#' T_S = T). sigma_HT and alpha_T do not depend on units; the weight `a` and
#' the level `A` do, and so do `Y`, `Y_H`, `Y_TS` and `MRTS`.
#'
#' @param H Human hours per period (positive).
#' @param T Tokens per period (positive).
#' @param E Successful tasks per 10^6 tokens (positive). Required, no default.
#' @param A Hicks-neutral productivity (positive); defaults to 1, a scale.
#' @param a CES weight on T_S, in (0, 1). Depends on the units of H and T_S.
#' @param sigma_HT Elasticity of substitution between hours and effective
#'   tokens, in (0, Inf).
#' @return A list of class `tpf_ces` with `Y`, `X`, `T_S`, `alpha_T`,
#'   `alpha_H`, `Y_H` (marginal product of an hour), `Y_TS` (of a successful
#'   task), `Y_T_per_M` (of 10^6 tokens, E times `Y_TS`), `MRTS` (`Y_H/Y_TS`),
#'   `sigma_HT`, `r` (the CES exponent), `a` and `A`. `H`, `T`, `E` and `A`
#'   are recycled to a common length.
#' @family tpf
#' @examples
#' # Calibration values (not data): 160 hours, 2e7 tokens, 2 tasks per 1e6 tokens
#' tpf_ces(H = 160, T = 2e7, E = 2, a = 0.3, sigma_HT = 0.5)
#' tpf_ces(H = 160, T = 2e7, E = 2, a = 0.3, sigma_HT = 1)$alpha_T
#' @export
tpf_ces <- function(H, T, E, A = 1, a, sigma_HT) {
  if (missing(H) || missing(T)) .tpf_stop("'H' and 'T' are required.")
  if (missing(E)) {
    .tpf_stop("'E' is required and has no default: successful tasks per 10^6 tokens ",
              "(use E = 1e6 for T_S = T).")
  }
  if (missing(a) || missing(sigma_HT)) .tpf_stop("'a' and 'sigma_HT' are required.")
  .tpf_chk(H, "H", len = NULL, lo = 0, lo_open = TRUE)
  .tpf_chk(T, "T", len = NULL, lo = 0, lo_open = TRUE)
  .tpf_chk(E, "E", len = NULL, lo = 0, lo_open = TRUE)
  .tpf_chk(A, "A", len = NULL, lo = 0, lo_open = TRUE)
  .tpf_chk(a, "a", lo = 0, hi = 1, lo_open = TRUE, hi_open = TRUE)
  .tpf_chk(sigma_HT, "sigma_HT", lo = 0, lo_open = TRUE)
  lens <- c(length(H), length(T), length(E), length(A))
  n <- max(lens)
  if (any(lens != 1L & lens != n)) {
    .tpf_stop("'H', 'T', 'E' and 'A' must have length 1 or a common length.")
  }
  H <- rep_len(H, n); T <- rep_len(T, n); E <- rep_len(E, n); A <- rep_len(A, n)
  r <- 1 - 1 / sigma_HT
  T_S <- E * T / 1e6
  lr <- log(T_S) - log(H)
  lnX <- log(H) + .tpf_L(lr, a, r)
  X <- exp(lnX)
  Y <- A * X
  aT <- stats::plogis(stats::qlogis(a) + r * lr)
  aH <- 1 - aT
  Y_H <- aH * Y / H
  Y_TS <- aT * Y / T_S
  structure(list(Y = Y, X = X, T_S = T_S, alpha_T = aT, alpha_H = aH, Y_H = Y_H, Y_TS = Y_TS,
                 Y_T_per_M = E * Y_TS, MRTS = Y_H / Y_TS, sigma_HT = sigma_HT, r = r, a = a,
                 A = A),
            class = "tpf_ces")
}

#' @export
print.tpf_ces <- function(x, digits = 6, ...) .ie_wrap_print(x, function() {
  cat("CES token production (tpf_ces): sigma_HT = ", format(x$sigma_HT, digits = digits),
      ", r = ", format(x$r, digits = digits), ", a = ", format(x$a, digits = digits), "\n",
      sep = "")
  tab <- data.frame(T_S = x$T_S, Y = x$Y, alpha_T = x$alpha_T, Y_H = x$Y_H, Y_TS = x$Y_TS,
                    Y_T_per_M = x$Y_T_per_M, MRTS = x$MRTS)
  print(format(tab, digits = digits), row.names = FALSE)
  cat("Units: T_S in successful tasks; Y_TS per task; Y_T_per_M per 10^6 tokens. a, A, Y and the ",
      "marginal products depend on the units of H and T_S; sigma_HT and alpha_T do not.\n", sep = "")
  invisible(x)
})

## ===========================================================================
## 4.2 tpf_elasticity
## ===========================================================================

#' Own-price and cross elasticities of token demand (Hicks's general formula)
#'
#' Elasticities with respect to the price of a successful task P_S = P/E in an
#' industry with CES technology, product demand of elasticity `eta` and hours
#' supplied with elasticity `eps_H`. With
#' alpha_H = 1 - alpha_T and sigma = sigma_HT,
#'
#' epsilon = alpha_T eta + alpha_H sigma - alpha_H alpha_T (sigma - eta)^2 /
#' (eps_H + alpha_H eta + alpha_T sigma),
#'
#' which equals Hicks's (1932) general formula and rises with `eps_H`. Its
#' limits are three special cases: hours fixed (`eps_H = 0`),
#' epsilon = 1/(alpha_H/sigma + alpha_T/eta); hours elastic at a given wage
#' (`eps_H = Inf`), epsilon = alpha_H sigma + alpha_T eta; and a price-taking
#' industry (`eta = Inf`), epsilon = (sigma + alpha_T eps_H)/alpha_H, which is
#' sigma/(1 - alpha_T) at `eps_H = 0`. Both `eta` and `eps_H` infinite is an
#' error (indeterminate scale).
#'
#' Cross elasticities: d ln w/d ln P_S = alpha_T (sigma - eta)/(eps_H +
#' alpha_H eta + alpha_T sigma) (-alpha_T/alpha_H if `eta = Inf`, 0 if
#' `eps_H = Inf`), and d ln H/d ln P_S = eps_H times that (alpha_T (sigma -
#' eta) if `eps_H = Inf`). So for `eps_H > 0` a token price cut raises hours if
#' and only if eta > sigma_HT, whatever sigma_HT is relative to 1; at
#' `eps_H = 0` hours do not move. For `eps_H < Inf` it raises the wage if and
#' only if eta > sigma_HT. sigma_HT = 1 is the threshold only when product
#' demand is unit-elastic (eta = 1).
#'
#' At a given E the elasticities with respect to P_S equal those with respect
#' to P. `el_eff` is d ln T/d ln E at a given P and a fixed weight a
#' (epsilon - 1).
#'
#' **alpha_T** is the output elasticity of tokens at the evaluated point. A
#' token share of cost or of revenue is a valid proxy for it only at the token
#' first-order condition. The formula is local: along a price path the share
#' moves.
#'
#' **No defaults that carry economics.** `eta` and `eps_H` are
#' required: epsilon is not identified from token data alone.
#'
#' @param sigma_HT Elasticity of substitution, in (0, Inf). May be omitted when
#'   `ces` is given (then taken from it).
#' @param eta Elasticity of product demand, between 0 and `Inf` inclusive (`Inf` allowed).
#'   Required, no default.
#' @param eps_H Supply elasticity of hours, between 0 and `Inf` inclusive (0: hours fixed;
#'   `Inf`: hours elastic at a given wage). Required, no default.
#' @param alpha_T Output elasticity of tokens at the evaluated point, in
#'   (0, 1). Give `alpha_T` or `ces`, not both.
#' @param ces A [tpf_ces()] object; `alpha_T` is taken from it.
#' @return A list of class `tpf_elasticity` with `epsilon`, `el_wage`,
#'   `el_hours`, `el_eff`, `limits` (list with `hours_fixed` and
#'   `hours_elastic`) and `inputs` (a data frame). Arguments are recycled to a
#'   common length.
#' @references Hicks, J. R. (1932). The Theory of Wages. Macmillan, London.
#' @family tpf
#' @examples
#' # Calibration values (not data)
#' tpf_elasticity(sigma_HT = 2, eta = 0.8, eps_H = 0.5, alpha_T = 0.4)
#' # Le Chatelier: epsilon rises with eps_H
#' tpf_elasticity(2, 0.8, c(0, 0.5, 2, 10, Inf), alpha_T = 0.4)$epsilon
#' @export
tpf_elasticity <- function(sigma_HT, eta, eps_H, alpha_T = NULL, ces = NULL) {
  if (missing(eta)) {
    .tpf_stop("'eta' (elasticity of product demand) is required and has no default ",
              "(state the value you assume).")
  }
  if (missing(eps_H)) {
    .tpf_stop("'eps_H' (supply elasticity of hours) is required and has no default ",
              "(state the value you assume).")
  }
  if (!is.null(alpha_T) && !is.null(ces)) .tpf_stop("Give 'alpha_T' or 'ces', not both.")
  if (!is.null(ces)) {
    if (!inherits(ces, "tpf_ces")) .tpf_stop("'ces' must be a tpf_ces object.")
    alpha_T <- ces$alpha_T
    if (missing(sigma_HT)) {
      sigma_HT <- ces$sigma_HT
    } else if (!isTRUE(all.equal(sigma_HT, ces$sigma_HT))) {
      .tpf_stop("'sigma_HT' differs from the sigma_HT of 'ces'.")
    }
  }
  if (is.null(alpha_T)) .tpf_stop("Give 'alpha_T' or 'ces'.")
  if (missing(sigma_HT)) .tpf_stop("'sigma_HT' is required.")
  .tpf_chk(sigma_HT, "sigma_HT", len = NULL, lo = 0, lo_open = TRUE)
  .tpf_chk(eta, "eta", len = NULL, lo = 0, allow_inf = TRUE)
  .tpf_chk(eps_H, "eps_H", len = NULL, lo = 0, allow_inf = TRUE)
  .tpf_chk(alpha_T, "alpha_T", len = NULL, lo = 0, hi = 1, lo_open = TRUE, hi_open = TRUE)
  lens <- c(length(sigma_HT), length(eta), length(eps_H), length(alpha_T))
  n <- max(lens)
  if (any(lens != 1L & lens != n)) {
    .tpf_stop("'sigma_HT', 'eta', 'eps_H' and 'alpha_T' must have length 1 or a common length.")
  }
  sigma_HT <- rep_len(sigma_HT, n); eta <- rep_len(eta, n); eps_H <- rep_len(eps_H, n)
  alpha_T <- rep_len(alpha_T, n)
  if (any(is.infinite(eta) & is.infinite(eps_H))) {
    .tpf_stop("'eta' and 'eps_H' cannot both be infinite: the scale of the industry is ",
              "indeterminate.")
  }
  m <- vapply(seq_len(n), function(i) .tpf_eps_one(alpha_T[i], sigma_HT[i], eta[i], eps_H[i]),
              numeric(5))
  m <- matrix(m, nrow = 5)
  structure(list(epsilon = m[1, ], el_wage = m[2, ], el_hours = m[3, ], el_eff = m[1, ] - 1,
                 limits = list(hours_fixed = m[4, ], hours_elastic = m[5, ]),
                 inputs = data.frame(alpha_T = alpha_T, sigma_HT = sigma_HT, eta = eta,
                                     eps_H = eps_H)),
            class = "tpf_elasticity")
}

#' @export
print.tpf_elasticity <- function(x, digits = 6, ...) .ie_wrap_print(x, function() {
  cat("Elasticities with respect to the price of a successful task P_S (tpf_elasticity)\n")
  tab <- cbind(x$inputs, epsilon = x$epsilon, el_wage = x$el_wage, el_hours = x$el_hours,
               el_eff = x$el_eff, eps_hours_fixed = x$limits$hours_fixed,
               eps_hours_elastic = x$limits$hours_elastic)
  print(format(tab, digits = digits), row.names = FALSE)
  cat("alpha_T is the output elasticity of tokens at the evaluated point; a cost or revenue ",
      "share is a valid proxy only at the token first-order condition.\n", sep = "")
  invisible(x)
})

## ===========================================================================
## 4.3 tpf_ttc
## ===========================================================================

#' Test-time compute: success probability and cost per success
#'
#' The success probability of an attempt with `T_th` thinking tokens is
#' logistic in ln T_th (an assumption):
#' S(T_th) = plogis(psi0 + psi ln T_th), with elasticity
#' d ln S/d ln T_th = psi (1 - S). With `c0` and `p_out`, the cost of an
#' attempt is c0 + p_out T_th / 10^6 USD, the cost per success is that cost over
#' S (attempts are independent and repeated until success, an assumption), and
#' `share` is the thinking share of the attempt's cost.
#'
#' @param T_th Thinking tokens per attempt (positive; vector allowed).
#' @param psi0,psi Logit intercept and slope (per log thinking token).
#' @param c0 Cost of the other tokens of an attempt, USD (non-negative), or
#'   `NULL`.
#' @param p_out Output price paid by thinking tokens, USD per 10^6 tokens
#'   (positive), or `NULL`. Give both `c0` and `p_out` or neither.
#' @return A list of class `tpf_ttc` with `T_th`, `S`, `elasticity` and, with
#'   `c0` and `p_out`, `cost_attempt`, `cost_per_success` and `share`.
#' @family tpf
#' @examples
#' # Calibration values (not data); p_out = 20 USD per 1e6 output tokens (price, grade P)
#' tpf_ttc(T_th = c(1e3, 1e4), psi0 = -6, psi = 0.8, c0 = 0.05, p_out = 20)
#' @export
tpf_ttc <- function(T_th, psi0, psi, c0 = NULL, p_out = NULL) {
  .tpf_chk(T_th, "T_th", len = NULL, lo = 0, lo_open = TRUE)
  .tpf_chk(psi0, "psi0")
  .tpf_chk(psi, "psi")
  if (xor(is.null(c0), is.null(p_out))) .tpf_stop("Give both 'c0' and 'p_out', or neither.")
  lin <- psi0 + psi * log(T_th)
  S <- stats::plogis(lin)
  out <- list(T_th = T_th, S = S, elasticity = psi * stats::plogis(-lin))
  if (!is.null(c0)) {
    .tpf_chk(c0, "c0", lo = 0)
    .tpf_chk(p_out, "p_out", lo = 0, lo_open = TRUE)
    spend <- p_out * T_th / 1e6
    out$cost_attempt <- c0 + spend
    out$cost_per_success <- out$cost_attempt / S
    out$share <- spend / out$cost_attempt
  }
  out$psi0 <- psi0
  out$psi <- psi
  structure(out, class = "tpf_ttc")
}

#' @export
print.tpf_ttc <- function(x, digits = 6, ...) .ie_wrap_print(x, function() {
  cat("Test-time compute (tpf_ttc): logit S = ", format(x$psi0, digits = digits), " + ",
      format(x$psi, digits = digits), " ln T_th\n", sep = "")
  tab <- data.frame(T_th = x$T_th, S = x$S, elasticity = x$elasticity)
  if (!is.null(x$cost_attempt)) {
    tab$cost_attempt <- x$cost_attempt
    tab$cost_per_success <- x$cost_per_success
    tab$share <- x$share
  }
  print(format(tab, digits = digits), row.names = FALSE)
  invisible(x)
})

## ===========================================================================
## 4.4 tpf_ttc_optimum
## ===========================================================================

#' Cost-minimising thinking budget
#'
#' Minimises the cost per success (c0 + p_out T_th / 10^6)/S(T_th) over
#' T_th > 0.
#'
#' * With c0 > 0 and psi > 0 the minimiser is unique and interior: the thinking
#'   share of an attempt's cost equals psi (1 - S). It is found by
#'   [stats::uniroot()] in ln T_th with `extendInt = "upX"` and `tol = 1e-14`,
#'   so a root is found for extreme `psi0`. A root below one token sets
#'   `below_one_token = TRUE` with a warning: budgets are whole tokens, so
#'   T* < 1 means "do not think".
#' * With c0 = 0: if psi > 1, S* = 1 - 1/psi and the share is 1; otherwise the
#'   cost per success falls towards T_th -> 0 (`case = "corner"`,
#'   `T_star = 0`).
#' * With psi <= 0: `case = "corner"`, `T_star = 0`.
#'
#' Comparative statics, with den = share (1 - share) + psi^2 S (1 - S):
#' d ln T*/d ln p_out = -share (1 - share)/den, in (-1, 0), so thinking spend
#' rises with p_out; d ln T*/d ln c0 = share (1 - share)/den; d ln T*/d psi0 =
#' -psi S (1 - S)/den. Only c0/p_out matters.
#'
#' With `fit` (a [tpf_fit()] object of method "ttc"), (psi0, psi) and their
#' covariance come from the fit; `se_ln_T_star` is the delta-method standard
#' error with the gradient of ln T* in (psi0, psi),
#' (-psi S (1 - S), (1 - S) - psi S (1 - S) ln T*)/den (returned as
#' `grad_ln_T_star`), and `ci_T_star` = exp(ln T* -/+ crit se), with the normal
#' quantile for "model" variance and t with n_clu - 1 df for "cluster".
#'
#' @param c0 Cost of the other tokens of an attempt, USD (non-negative).
#' @param p_out Output price paid by thinking tokens, USD per 10^6 tokens
#'   (positive).
#' @param psi0,psi Logit intercept and slope; omit when `fit` is given.
#' @param fit Optional [tpf_fit()] object of method "ttc".
#' @param level Confidence level of `ci_T_star`.
#' @return A list of class `tpf_ttc_optimum` with `case` ("interior" or
#'   "corner"), `T_star` (tokens), `S_star`, `share`, `spend` (USD,
#'   p_out T*/10^6), `cost_per_success` (USD), `dlnT_dlnp`, `dlnT_dlnc0`,
#'   `dlnT_dpsi0`, `below_one_token`, `psi0`, `psi`, `c0`, `p_out` and, with
#'   `fit`, `se_ln_T_star`, `ci_T_star`, `grad_ln_T_star` and `level`. At a
#'   corner the values other than `T_star` are `NA`.
#' @family tpf
#' @examples
#' # Calibration values (psi0, psi, c0) and a list price (grade P): p_out = 20 USD per 1e6
#' tpf_ttc_optimum(c0 = 0.05, p_out = 20, psi0 = -6, psi = 0.8)
#' @export
tpf_ttc_optimum <- function(c0, p_out, psi0 = NULL, psi = NULL, fit = NULL, level = 0.95) {
  .tpf_chk(c0, "c0", lo = 0)
  .tpf_chk(p_out, "p_out", lo = 0, lo_open = TRUE)
  .tpf_level(level)
  V <- NULL
  if (!is.null(fit)) {
    if (!inherits(fit, "tpf_fit") || !identical(fit$method, "ttc")) {
      .tpf_stop("'fit' must be a tpf_fit object of method \"ttc\".")
    }
    if (!is.null(psi0) || !is.null(psi)) .tpf_stop("Give 'fit' or ('psi0', 'psi'), not both.")
    psi0 <- fit$psi0
    psi <- fit$psi
    V <- fit$vcov
  }
  if (is.null(psi0) || is.null(psi)) .tpf_stop("Give 'psi0' and 'psi', or 'fit'.")
  .tpf_chk(psi0, "psi0")
  .tpf_chk(psi, "psi")
  o <- .tpf_ttc_opt(psi0, psi, c0, p_out)
  if (isTRUE(o$below_one_token)) {
    .tpf_warn("The optimal thinking budget is below one token (T* = ", format(o$T_star),
              "): budgets are whole tokens, so the optimum is not to think.")
  }
  out <- list(case = o$case, T_star = o$T_star, S_star = o$S_star, share = o$share,
              spend = o$spend, cost_per_success = o$cost_per_success,
              dlnT_dlnp = o$dlnT_dlnp, dlnT_dlnc0 = o$dlnT_dlnc0, dlnT_dpsi0 = o$dlnT_dpsi0,
              below_one_token = o$below_one_token, psi0 = psi0, psi = psi, c0 = c0,
              p_out = p_out)
  if (!is.null(fit)) {
    if (o$case == "interior") {
      S <- o$S_star
      g <- c(-psi * S * o$oms, o$oms - psi * S * o$oms * o$lt) / o$den
      names(g) <- c("psi0", "psi")
      se <- sqrt(drop(t(g) %*% V %*% g))
      crit <- stats::qt(1 - (1 - level) / 2, fit$df)
      out$se_ln_T_star <- se
      out$ci_T_star <- exp(o$lt + c(-1, 1) * crit * se)
      out$grad_ln_T_star <- g
    } else {
      out$se_ln_T_star <- NA_real_
      out$ci_T_star <- c(NA_real_, NA_real_)
      out$grad_ln_T_star <- c(psi0 = NA_real_, psi = NA_real_)
    }
    out$level <- level
  }
  structure(out, class = "tpf_ttc_optimum")
}

#' @export
print.tpf_ttc_optimum <- function(x, digits = 6, ...) .ie_wrap_print(x, function() {
  cat("Cost-minimising thinking budget (tpf_ttc_optimum)\n")
  cat("  psi0 = ", format(x$psi0, digits = digits), ", psi = ", format(x$psi, digits = digits),
      ", c0 = ", format(x$c0, digits = digits), " USD, p_out = ",
      format(x$p_out, digits = digits), " USD per 10^6 tokens\n", sep = "")
  cat("  case: ", x$case, "\n", sep = "")
  if (x$case == "corner") {
    cat("  T* = 0: cost per success falls as thinking tokens fall (do not think).\n")
    return(invisible(x))
  }
  cat("  T* = ", format(x$T_star, digits = digits), " tokens",
      if (isTRUE(x$below_one_token)) " (below one token: do not think)" else "", "\n", sep = "")
  cat("  S* = ", format(x$S_star, digits = digits), ", thinking share of cost = ",
      format(x$share, digits = digits), "\n", sep = "")
  cat("  spend = ", format(x$spend, digits = digits), " USD, cost per success = ",
      format(x$cost_per_success, digits = digits), " USD\n", sep = "")
  cat("  d ln T*/d ln p_out = ", format(x$dlnT_dlnp, digits = digits), ", d ln T*/d ln c0 = ",
      format(x$dlnT_dlnc0, digits = digits), ", d ln T*/d psi0 = ",
      format(x$dlnT_dpsi0, digits = digits), "\n", sep = "")
  if (!is.null(x$se_ln_T_star)) {
    cat("  se(ln T*) = ", format(x$se_ln_T_star, digits = digits), ", ",
        format(100 * x$level), "% interval for T*: [", format(x$ci_T_star[1], digits = digits),
        ", ", format(x$ci_T_star[2], digits = digits), "]\n", sep = "")
  }
  invisible(x)
})

## ===========================================================================
## 4.5 tpf_fit
## ===========================================================================

#' Estimate the CES token technology or the thinking logit
#'
#' Four estimators. They are tested on simulation only: no firm data on token
#' spend, hours, output and prices exist, so sigma_HT has no estimate.
#'
#' **`method = "nls"`: the normalised CES in intensive form.** With
#' k0 = mean(ln(T_S/H)) and dr = ln(T_S/H) - k0, the regression is
#' ln(Y/H) = cn + L(dr; alpha0, r) + e, with alpha0 the token share at the
#' normalisation point (unit-free) and th = (cn, logit alpha0, ln sigma_HT).
#' Least squares (Gaussian quasi-ML) from five starts (sigma_HT = 0.25, 0.5, 1,
#' 2, 4) by L-BFGS-B with the analytic gradient and ln sigma_HT bounded by
#' `log(bounds)`, then Gauss-Newton steps until the largest step is below 1e-13.
#' Sandwich variance with bread (J'J)^-1; the interval for sigma_HT is
#' exp(ln sigma_HT -/+ crit se), always positive. Structural values: logit a =
#' logit alpha0 - r k0 and ln A = cn - L(k0; a, r); a and ln A depend on the
#' units of H and T_S, sigma_HT and alpha0 do not. Diagnostics: fewer
#' than 3 distinct dr is an error ("sigma_HT not identified"); sd(dr) < 0.25
#' (calibration threshold) gives the warning "weakly identified" and
#' `weak = TRUE`; an estimate at a bound or rcond(J'J) < 1e-12 gives `NA`
#' standard errors and a warning. Identification needs dispersion of
#' the input ratio unrelated to productivity, which cost minimisation at
#' exogenous relative prices delivers. **With hours fixed in the short run and
#' heterogeneous productivity NLS is inconsistent** (probability limit about
#' 0.80 for sigma_HT = 0.6 in the `hours_fixed` design of [tpf_sim()],
#' simulation); use `method = "share"` there.
#'
#' **`method = "relative_demand"`.** OLS of ln(T_S/H) on (1, ln(w/P_S)): the
#' slope is sigma_HT and logit a = intercept/slope (delta method). Needs cost
#' minimisation over both inputs at exogenous relative prices (an assumption).
#'
#' **`method = "share"`: the token-share equation.** Under the token
#' first-order condition at the observed hours (an assumption), the token
#' share of revenue s = (token spend)/(revenue) equals alpha_T, so
#' logit(s) = logit alpha0 + r dr + e_sh; OLS of logit(s) on (1, dr) gives r,
#' sigma_HT = 1/(1 - r) (`NA` with a warning if r >= 1) and logit a =
#' logit alpha0 - r k0. The interval for sigma_HT is the image of the interval
#' for r, from 1/(1 - r_lo) to 1/(1 - r_hi) (upper end `Inf` if r_hi >= 1). A
#' cancels from the share, so the estimator is consistent with hours fixed and
#' heterogeneous productivity, up to a bias of order Var(e_out) from an output
#' error realised after the input choice. Not valid when firms have market
#' power in the product market (the revenue share is alpha_T over the markup),
#' when token prices are not the marginal cost of tokens (flat-rate
#' subscriptions), or when the token choice deviates from its first-order
#' condition (allocative error). Token spend must lie strictly
#' between 0 and revenue (error otherwise).
#'
#' **`price_index` (required, no default, for "relative_demand" and
#' "share").** "matched": the `P` column is a matched-model price per 10^6
#' tokens and P_S = P/E is formed (token spend P T/10^6). "task": the `P`
#' column is already a price per successful task, used as P_S (token spend
#' P_S T_S). "hedonic" and "frontier" are errors (quality would be counted
#' twice); "unit_value" gives a warning and no estimate. With a noisy E the
#' "matched" route moves the relative-demand slope towards 1; prefer "task".
#' T_S = E T/10^6 is always formed from `T` and `E`; the regression never uses
#' T in place of T_S.
#'
#' **`method = "ttc"`: the thinking logit.** Logit of `success` on
#' (1, ln T_th) by [stats::glm.fit()] (`epsilon = 1e-14`). Variance "model"
#' (inverse information, normal quantile) or "cluster" (attempts grouped by
#' task). **Identification assumes randomised thinking budgets.** On
#' observational budgets, which respond to task difficulty,
#' the slope is not psi and is reported as a descriptive slope.
#'
#' **Variance.** HC1: n/(n - k), t with n - k df. Cluster:
#' n_clu/(n_clu - 1) (n - 1)/(n - k), t with n_clu - 1 df. Rows with `NA` in a
#' used column are dropped and counted (`n_dropped`).
#'
#' @param data A data frame.
#' @param method One of "nls", "relative_demand", "share", "ttc".
#' @param Y,H,T,E,w,P Column names: output (or revenue in USD for "share"),
#'   hours, tokens, successful tasks per 10^6 tokens, wage (USD per hour) and
#'   token price (see `price_index`).
#' @param P_Y "share" only: name of a product-price column; `NULL` means `Y` is
#'   revenue in USD.
#' @param price_index "matched", "task", "hedonic", "frontier" or "unit_value"
#'   (see above). Required for "relative_demand" and "share".
#' @param T_th,success Column names of thinking tokens and the 0/1 outcome
#'   ("ttc").
#' @param cluster Optional column name of a cluster identifier.
#' @param vcov `NULL` (default: "cluster" if `cluster` is given, else "HC1" for
#'   "nls", "relative_demand" and "share" and "model" for "ttc"), "HC1",
#'   "cluster" or "model" ("ttc" only).
#' @param bounds Search interval for sigma_HT in "nls" (calibration default
#'   0.01 to 100). An estimate at a bound has no standard error.
#' @param level Confidence level of the intervals.
#' @param ... Not used; an argument named `price_concept` (an earlier name) is an
#'   error that names `price_index`.
#' @return A list of class `tpf_fit` with `method`, `coef` (matrix with columns
#'   estimate, se, lower, upper), `vcov` (of the parameters actually
#'   estimated: (cn, logit alpha0, ln sigma_HT) for "nls", (intercept, slope)
#'   for "relative_demand", (logit alpha0, r) for "share", (psi0, psi) for
#'   "ttc"), `vcov_type`, `df`, `n`, `n_dropped`, `n_clusters`, `level` and
#'   `call`, plus: "nls": `sigma_HT`, `r`, `alpha0`, `a`, `lnA`,
#'   `normalisation` (`H0`, `T_S0`, `k0`), `sd_dr`, `weak`, `n_distinct`,
#'   `rcond`, `at_bound`, `ssr`, `iterations`; "relative_demand": `sigma_HT`,
#'   `a`, `price_index`; "share": `r`, `sigma_HT`, `ci_sigma_HT`, `alpha0`,
#'   `a`, `k0`, `price_index`, `resid_sd`; "ttc": `psi0`, `psi`, `assumption`.
#'   Methods: `print`, `summary`, `coef`, `vcov`.
#' @family tpf
#' @examples
#' # Simulated data with known truth sigma_HT = 0.6, a = 0.3 (simulation)
#' d <- tpf_sim(500, "cost_min", seed = 1)$data
#' tpf_fit(d, "nls")
#' tpf_fit(d, "relative_demand", price_index = "matched")
#' h <- tpf_sim(500, "hours_fixed", seed = 1)$data
#' tpf_fit(h, "share", price_index = "matched")
#' @export
tpf_fit <- function(data, method = c("nls", "relative_demand", "share", "ttc"), Y = "Y",
                    H = "H", T = "T", E = "E", w = "w", P = "P", P_Y = NULL,
                    price_index = NULL, T_th = "T_th", success = "success", cluster = NULL,
                    vcov = NULL, bounds = c(0.01, 100), level = 0.95, ...) {
  cl <- match.call()
  dots <- names(match.call(expand.dots = FALSE)$...)
  if (length(dots) || ...length()) {
    if ("price_concept" %in% dots) {
      .tpf_stop("'price_concept' was renamed 'price_index'; ",
                "use price_index = \"matched\" or \"task\".")
    }
    .tpf_stop("Unused argument(s): ", paste(dots, collapse = ", "), ".")
  }
  method <- match.arg(method)
  if (!is.data.frame(data)) .tpf_stop("'data' must be a data frame.")
  .tpf_level(level)
  if (method %in% c("relative_demand", "share")) {
    price_index <- .tpf_price_index(price_index, method)
  } else if (!is.null(price_index)) {
    .tpf_stop("'price_index' applies to methods \"relative_demand\" and \"share\" only.")
  }
  if (!is.null(P_Y) && method != "share") .tpf_stop("'P_Y' applies to method \"share\" only.")
  if (!is.null(cluster) && (!is.character(cluster) || length(cluster) != 1L)) {
    .tpf_stop("'cluster' must be a column name.")
  }
  allowed <- if (method == "ttc") c("model", "cluster") else c("HC1", "cluster")
  if (is.null(vcov)) {
    vcov <- if (!is.null(cluster)) "cluster" else allowed[1]
  }
  if (!is.character(vcov) || length(vcov) != 1L || !(vcov %in% allowed)) {
    .tpf_stop("'vcov' must be one of ", paste0("\"", allowed, "\"", collapse = ", "),
              " for method \"", method, "\".")
  }
  if (vcov == "cluster" && is.null(cluster)) .tpf_stop("vcov = \"cluster\" needs 'cluster'.")
  vars <- switch(method,
                 nls = c(Y = Y, H = H, T = T, E = E),
                 relative_demand = c(H = H, T = T, E = E, w = w, P = P),
                 share = c(Y = Y, H = H, T = T, E = E, P = P,
                           if (!is.null(P_Y)) c(P_Y = P_Y)),
                 ttc = c(T_th = T_th, success = success))
  for (k in names(vars)) {
    if (!is.character(vars[[k]]) || length(vars[[k]]) != 1L) {
      .tpf_stop("'", k, "' must be a column name.")
    }
  }
  used <- c(unname(vars), if (vcov == "cluster") cluster)
  miss <- setdiff(used, names(data))
  if (length(miss)) .tpf_stop("Column(s) not in 'data': ", paste(miss, collapse = ", "), ".")
  ok <- stats::complete.cases(data[, used, drop = FALSE])
  n_dropped <- sum(!ok)
  dd <- lapply(vars, function(v) data[[v]][ok])
  for (k in names(dd)) {
    if (!is.numeric(dd[[k]])) .tpf_stop("Column '", vars[[k]], "' must be numeric.")
    if (k != "success" && any(!is.finite(dd[[k]]) | dd[[k]] <= 0)) {
      .tpf_stop("Column '", vars[[k]], "' must be positive and finite.")
    }
  }
  clv <- if (vcov == "cluster") data[[cluster]][ok] else NULL
  n <- sum(ok)
  if (n < 3L) .tpf_stop("Too few complete rows (", n, ").")
  if (method == "nls") {
    if (!is.numeric(bounds) || length(bounds) != 2L || anyNA(bounds) ||
        any(!is.finite(bounds)) || bounds[1] <= 0 || bounds[2] <= bounds[1]) {
      .tpf_stop("'bounds' must be two finite numbers with 0 < bounds[1] < bounds[2].")
    }
  }
  res <- switch(method,
                nls = .tpf_fit_nls(dd, clv, bounds, level),
                relative_demand = .tpf_fit_reldem(dd, clv, price_index, level),
                share = .tpf_fit_share(dd, clv, price_index, level),
                ttc = .tpf_fit_ttc(dd, clv, vcov, level))
  out <- c(list(method = method), res,
           list(vcov_type = vcov, n = n, n_dropped = n_dropped,
                n_clusters = if (is.null(clv)) NA_integer_ else length(unique(clv)),
                level = level, call = cl))
  structure(out, class = "tpf_fit")
}

## coef table helper
.tpf_ctab <- function(est, se, lower, upper, nm) {
  m <- cbind(estimate = est, se = se, lower = lower, upper = upper)
  rownames(m) <- nm
  m
}

.tpf_fit_nls <- function(dd, clv, bounds, level) {
  T_S <- dd$E * dd$T / 1e6
  y <- log(dd$Y / dd$H)
  lr <- log(T_S / dd$H)
  k0 <- mean(lr)
  dr <- lr - k0
  n_distinct <- length(unique(signif(dr, 12)))
  if (n_distinct < 3L) {
    .tpf_stop("sigma_HT not identified: fewer than 3 distinct input ratios T_S/H.")
  }
  sd_dr <- stats::sd(dr)
  weak <- sd_dr < 0.25
  if (weak) {
    .tpf_warn("sigma_HT weakly identified: sd of the centred log input ratio is ",
              format(sd_dr, digits = 4), " < 0.25; report the spread of T_S/H and the interval.")
  }
  ssr <- function(th) sum((y - .tpf_nls_fJ(th, dr)$f)^2)
  gr <- function(th) {
    z <- .tpf_nls_fJ(th, dr)
    -2 * drop(crossprod(z$J, y - z$f))
  }
  best <- NULL
  for (ls in log(c(0.25, 0.5, 1, 2, 4))) {
    o <- stats::optim(c(mean(y), 0, ls), ssr, gr, method = "L-BFGS-B",
                      lower = c(-Inf, -Inf, log(bounds[1])), upper = c(Inf, Inf, log(bounds[2])),
                      control = list(factr = 1, pgtol = 0, maxit = 5000))
    if (is.null(best) || o$value < best$value) best <- o
  }
  th <- best$par
  at_bound <- any(abs(th[3] - log(bounds)) < 1e-6)
  it <- 0L
  if (!at_bound) {
    for (it in 1:100) {
      z <- .tpf_nls_fJ(th, dr)
      AA <- crossprod(z$J)
      if (rcond(AA) < 1e-12) break
      step <- drop(solve(AA, crossprod(z$J, y - z$f)))
      th <- th + step
      if (max(abs(step)) < 1e-13) break
    }
  }
  z <- .tpf_nls_fJ(th, dr)
  e <- y - z$f
  n <- length(y)
  AA <- crossprod(z$J)
  rc <- rcond(AA)
  r <- 1 - exp(-th[3])
  a0 <- stats::plogis(th[2])
  la <- th[2] - r * k0
  a <- stats::plogis(la)
  lnA <- th[1] - .tpf_L(k0, a, r)
  sigma <- exp(th[3])
  pn <- c("cn", "logit_alpha0", "ln_sigma_HT")
  if (at_bound || rc < 1e-12) {
    .tpf_warn(if (at_bound) paste0("sigma_HT estimate at the search bound (", format(sigma),
                                   "); ") else "",
              "rcond(J'J) = ", format(rc, digits = 3), if (rc < 1e-12) " < 1e-12" else "",
              ": standard errors are NA.")
    V <- matrix(NA_real_, 3, 3, dimnames = list(pn, pn))
    df <- if (is.null(clv)) n - 3 else length(unique(clv)) - 1
    se <- rep(NA_real_, 4)
    lo <- hi <- rep(NA_real_, 4)
  } else {
    sv <- .tpf_sandwich(solve(AA), z$J * e, clv, n, 3)
    V <- sv$V
    dimnames(V) <- list(pn, pn)
    df <- sv$df
    crit <- stats::qt(1 - (1 - level) / 2, df)
    ga <- c(0, 1, -k0 * exp(-th[3]))
    se_la <- sqrt(drop(t(ga) %*% V %*% ga))
    se3 <- sqrt(V[3, 3])
    se2 <- sqrt(V[2, 2])
    se <- c(sigma * se3, a0 * (1 - a0) * se2, a * (1 - a) * se_la, NA_real_)
    lo <- c(exp(th[3] - crit * se3), stats::plogis(th[2] - crit * se2),
            stats::plogis(la - crit * se_la), NA_real_)
    hi <- c(exp(th[3] + crit * se3), stats::plogis(th[2] + crit * se2),
            stats::plogis(la + crit * se_la), NA_real_)
  }
  list(coef = .tpf_ctab(c(sigma, a0, a, lnA), se, lo, hi, c("sigma_HT", "alpha0", "a", "lnA")),
       vcov = V, df = df, sigma_HT = sigma, r = r, alpha0 = a0, a = a, lnA = lnA,
       normalisation = list(H0 = exp(mean(log(dd$H))), T_S0 = exp(mean(log(T_S))), k0 = k0),
       sd_dr = sd_dr, weak = weak, n_distinct = n_distinct, rcond = rc, at_bound = at_bound,
       ssr = sum(e^2), iterations = it, theta = stats::setNames(th, pn))
}

.tpf_unit_value <- function(method, price_index) {
  .tpf_warn("price_index = \"unit_value\" is spend per token across models, not a price index ",
            "(a quality-adjusted price): no estimate is returned.")
  na <- NA_real_
  base <- list(coef = .tpf_ctab(c(na, na), c(na, na), c(na, na), c(na, na),
                                c("sigma_HT", "a")),
               vcov = NULL, df = NA_real_, sigma_HT = na, a = na, price_index = price_index)
  if (method == "share") {
    base <- c(base, list(r = na, ci_sigma_HT = c(na, na), alpha0 = na, k0 = na, resid_sd = na))
  }
  base
}

.tpf_fit_reldem <- function(dd, clv, price_index, level) {
  if (price_index == "unit_value") return(.tpf_unit_value("relative_demand", price_index))
  T_S <- dd$E * dd$T / 1e6
  P_S <- if (price_index == "matched") dd$P / dd$E else dd$P
  yv <- log(T_S / dd$H)
  xv <- log(dd$w / P_S)
  if (length(unique(signif(xv, 12))) < 2L) {
    .tpf_stop("sigma_HT not identified: the relative price w/P_S does not vary.")
  }
  X <- cbind(1, xv)
  B <- solve(crossprod(X))
  b <- drop(B %*% crossprod(X, yv))
  e <- drop(yv - X %*% b)
  n <- length(yv)
  sv <- .tpf_sandwich(B, X * e, clv, n, 2)
  V <- sv$V
  dimnames(V) <- list(c("intercept", "slope"), c("intercept", "slope"))
  crit <- stats::qt(1 - (1 - level) / 2, sv$df)
  if (b[2] <= 0) .tpf_warn("The relative-demand slope is not positive: no sigma_HT in (0, Inf).")
  la <- b[1] / b[2]
  g <- c(1 / b[2], -b[1] / b[2]^2)
  se_la <- sqrt(drop(t(g) %*% V %*% g))
  a <- stats::plogis(la)
  se_s <- sqrt(V[2, 2])
  list(coef = .tpf_ctab(c(b[2], a), c(se_s, a * (1 - a) * se_la),
                        c(b[2] - crit * se_s, stats::plogis(la - crit * se_la)),
                        c(b[2] + crit * se_s, stats::plogis(la + crit * se_la)),
                        c("sigma_HT", "a")),
       vcov = V, df = sv$df, sigma_HT = unname(b[2]), a = unname(a), price_index = price_index)
}

.tpf_fit_share <- function(dd, clv, price_index, level) {
  if (price_index == "unit_value") return(.tpf_unit_value("share", price_index))
  T_S <- dd$E * dd$T / 1e6
  spend <- if (price_index == "matched") dd$P * dd$T / 1e6 else dd$P * T_S
  revenue <- if (is.null(dd$P_Y)) dd$Y else dd$P_Y * dd$Y
  s <- spend / revenue
  if (any(s <= 0 | s >= 1)) {
    .tpf_stop("Token spend must lie strictly between 0 and revenue: the token share of revenue ",
              "is outside (0, 1) in ", sum(s <= 0 | s >= 1), " row(s).")
  }
  lr <- log(T_S / dd$H)
  k0 <- mean(lr)
  dr <- lr - k0
  if (length(unique(signif(dr, 12))) < 2L) {
    .tpf_stop("sigma_HT not identified: the input ratio T_S/H does not vary.")
  }
  X <- cbind(1, dr)
  zz <- stats::qlogis(s)
  B <- solve(crossprod(X))
  b <- unname(drop(B %*% crossprod(X, zz)))
  e <- drop(zz - X %*% b)
  n <- length(zz)
  sv <- .tpf_sandwich(B, X * e, clv, n, 2)
  V <- sv$V
  dimnames(V) <- list(c("logit_alpha0", "r"), c("logit_alpha0", "r"))
  crit <- stats::qt(1 - (1 - level) / 2, sv$df)
  r <- b[2]
  se_r <- sqrt(V[2, 2])
  ci_r <- r + c(-1, 1) * crit * se_r
  sig <- 1 / (1 - r)
  if (r >= 1) {
    .tpf_warn("r_hat >= 1: the CES has no sigma_HT in (0, Inf); sigma_HT is NA.")
    sig <- NA_real_
  }
  ci_sig <- c(if (ci_r[1] < 1) 1 / (1 - ci_r[1]) else NA_real_,
              if (ci_r[2] < 1) 1 / (1 - ci_r[2]) else Inf)
  se_sig <- if (is.na(sig)) NA_real_ else se_r / (1 - r)^2
  a0 <- stats::plogis(b[1])
  se1 <- sqrt(V[1, 1])
  ga <- c(1, -k0)
  la <- b[1] - r * k0
  se_la <- sqrt(drop(t(ga) %*% V %*% ga))
  a <- stats::plogis(la)
  list(coef = .tpf_ctab(c(r, sig, a0, a),
                        c(se_r, se_sig, a0 * (1 - a0) * se1, a * (1 - a) * se_la),
                        c(ci_r[1], ci_sig[1], stats::plogis(b[1] - crit * se1),
                          stats::plogis(la - crit * se_la)),
                        c(ci_r[2], ci_sig[2], stats::plogis(b[1] + crit * se1),
                          stats::plogis(la + crit * se_la)),
                        c("r", "sigma_HT", "alpha0", "a")),
       vcov = V, df = sv$df, r = r, sigma_HT = sig, ci_sigma_HT = ci_sig, alpha0 = a0, a = a,
       k0 = k0, price_index = price_index, resid_sd = stats::sd(e))
}

.tpf_fit_ttc <- function(dd, clv, vcov, level) {
  yv <- dd$success
  if (any(!(yv %in% c(0, 1)))) .tpf_stop("'success' must be 0 or 1.")
  lt <- log(dd$T_th)
  if (length(unique(signif(lt, 12))) < 2L) {
    .tpf_stop("psi not identified: the thinking budget does not vary.")
  }
  X <- cbind(1, lt)
  g <- stats::glm.fit(X, yv, family = stats::binomial(),
                      control = list(epsilon = 1e-14, maxit = 100, trace = FALSE))
  if (!g$converged) .tpf_warn("The logit fit did not converge.")
  b <- unname(g$coefficients)
  mu <- stats::plogis(drop(X %*% b))
  Vm <- solve(crossprod(X * sqrt(mu * (1 - mu))))
  n <- length(yv)
  if (vcov == "model") {
    V <- Vm
    df <- Inf
  } else {
    sv <- .tpf_sandwich(Vm, X * (yv - mu), clv, n, 2)
    V <- sv$V
    df <- sv$df
  }
  dimnames(V) <- list(c("psi0", "psi"), c("psi0", "psi"))
  crit <- stats::qt(1 - (1 - level) / 2, df)
  se <- sqrt(diag(V))
  list(coef = .tpf_ctab(b, se, b - crit * se, b + crit * se, c("psi0", "psi")),
       vcov = V, df = df, psi0 = b[1], psi = b[2],
       assumption = "randomised thinking budgets")
}

.tpf_method_label <- c(nls = "normalised CES in intensive form, NLS",
                       relative_demand = "relative input demand, OLS",
                       share = "token-share equation, OLS",
                       ttc = "thinking logit, ML")

#' @export
print.tpf_fit <- function(x, digits = 6, ...) .ie_wrap_print(x, function() {
  cat("tpf_fit: ", .tpf_method_label[[x$method]], "\n", sep = "")
  cat("n = ", x$n, " (", x$n_dropped, " dropped for NA)",
      if (!is.na(x$n_clusters)) paste0(", ", x$n_clusters, " clusters") else "",
      "; variance ", x$vcov_type, "\n", sep = "")
  if (!is.null(x$price_index)) cat("price_index: ", x$price_index, "\n", sep = "")
  print(signif(x$coef, digits))
  if (x$method == "nls") {
    cat("sd(dr) = ", format(x$sd_dr, digits = 4), if (x$weak) " (weakly identified)" else "",
        "; at bound: ", x$at_bound, "; rcond = ", format(x$rcond, digits = 3), "\n", sep = "")
    cat("Needs input ratios unrelated to productivity (hours chosen at exogenous relative ",
        "prices). With hours fixed and heterogeneous productivity NLS is inconsistent: use ",
        "method = \"share\". a and lnA depend on the units of H and T_S.\n", sep = "")
  } else if (x$method == "share") {
    cat("Assumes the token first-order condition at the observed hours, with price-",
        "taking in the product market. a depends on the units of H and T_S.\n", sep = "")
  } else if (x$method == "relative_demand") {
    cat("Assumes cost minimisation over both inputs at exogenous relative prices.\n")
  } else {
    cat("Identification assumes randomised thinking budgets. On observational budgets ",
        "psi_hat is a descriptive slope, not the effect of thinking tokens.\n", sep = "")
  }
  invisible(x)
})

#' @export
summary.tpf_fit <- function(object, ...) {
  keep <- c("method", "coef", "vcov_type", "df", "n", "n_dropped", "n_clusters", "level",
            "price_index", "sd_dr", "weak", "at_bound", "rcond", "ssr", "iterations",
            "resid_sd", "assumption")
  structure(object[intersect(keep, names(object))], class = "summary.tpf_fit")
}

#' @export
print.summary.tpf_fit <- function(x, digits = 6, ...) .ie_wrap_print(x, function() {
  cat("Summary of tpf_fit (", .tpf_method_label[[x$method]], ")\n", sep = "")
  cat("n = ", x$n, ", dropped = ", x$n_dropped, ", variance ", x$vcov_type, ", df = ",
      format(x$df), ", level = ", format(x$level), "\n", sep = "")
  print(signif(x$coef, digits))
  extra <- intersect(c("price_index", "sd_dr", "weak", "at_bound", "rcond", "ssr",
                       "iterations", "resid_sd", "assumption"), names(x))
  for (k in extra) cat(k, ": ", format(x[[k]], digits = digits), "\n", sep = "")
  invisible(x)
})

#' @export
coef.tpf_fit <- function(object, ...) {
  stats::setNames(object$coef[, "estimate"], rownames(object$coef))
}

#' @export
vcov.tpf_fit <- function(object, ...) object$vcov

## ===========================================================================
## Section 5: tpf_sim and tpf_truth
## ===========================================================================

#' Simulate token-production or thinking-budget data with known truth
#'
#' Three designs. Every value is a simulation input or output, not data. With
#' `seed`, the draws start from `set.seed(seed)` and the caller's random-number
#' state is restored on exit; the draw order below is fixed.
#'
#' * `"cost_min"` (CES technology, cost minimisation at exogenous relative
#'   prices). Draws, each `rnorm(n, ., .)`: ln w; rel = ln(w/P_S); ln E; ln H;
#'   ln A (mean 0, s.d. `sd_A`); allocative error `e_alloc` (s.d. `sd_u`);
#'   output error `e_out` (s.d. `sd_v`). Then T_S = H exp(sigma logit a +
#'   sigma rel + e_alloc), P_S = w exp(-rel), P = P_S E, T = 10^6 T_S/E and
#'   Y = exp(ln A + ln H + L(ln(T_S/H); a, r) + e_out). Columns `firm`, `Y`,
#'   `H`, `T`, `E`, `T_S`, `w`, `P`, `P_S`. Defaults `a = 0.3`, `sigma = 0.6`,
#'   `mean_rel = 0`, `sd_rel = 0.8`, `meanlog_w = log(50)`, `sdlog_w = 0.2`,
#'   `meanlog_E = log(2)`, `sdlog_E = 0.3`, `meanlog_H = log(160)`,
#'   `sdlog_H = 0.3`, `sd_A = 0.2`, `sd_u = 0.1`, `sd_v = 0.05`.
#' * `"hours_fixed"` (a price-taking firm with product price 1 chooses T_S at
#'   fixed H). Draws: ln P_S, ln E, ln H, ln A (mean 0), `e_out`. The input
#'   ratio `ratio` = T_S/H solves the first-order condition in closed form
#'   (an error if a draw has no interior solution). `Y` is revenue, so this is
#'   the setting of the share equation; ln `ratio` moves with ln A, so NLS is
#'   inconsistent here. Columns `firm`, `Y`, `H`, `T`, `E`, `T_S`, `P`, `P_S`.
#'   Defaults `a = 0.3`, `sigma = 0.6`, `meanlog_PS = log(0.2)`,
#'   `sdlog_PS = 0.5`, `meanlog_E = log(2)`, `sdlog_E = 0.3`,
#'   `meanlog_H = log(160)`, `sdlog_H = 0.3`, `sd_A = 0.4`, `sd_v = 0.05`.
#' * `"ttc"` (randomised thinking budgets). Draws: ln T_th =
#'   `runif(n, log(T_min), log(T_max))`; success = `rbinom(n, 1, S(T_th))`.
#'   Columns `attempt`, `T_th`, `success`. Defaults `psi0 = -6`, `psi = 0.8`,
#'   `T_min = 1e3`, `T_max = 1e5`.
#'
#' @param n Number of firms or attempts.
#' @param design "cost_min", "hours_fixed" or "ttc".
#' @param par Named list overriding the defaults of the design.
#' @param seed Optional seed.
#' @return A list of class `tpf_sim` with `data`, `design`, `par` (all
#'   parameters) and `seed`.
#' @family tpf
#' @examples
#' x <- tpf_sim(200, "cost_min", seed = 1)
#' x
#' tpf_truth(x)
#' @export
tpf_sim <- function(n, design = c("cost_min", "hours_fixed", "ttc"), par = list(), seed = NULL) {
  design <- match.arg(design)
  .tpf_chk(n, "n", lo = 1)
  if (abs(n - round(n)) > 1e-8) .tpf_stop("'n' must be a whole number >= 1.")
  n <- as.integer(round(n))
  if (!is.null(seed)) .tpf_chk(seed, "seed")
  p <- .tpf_par(design, par)
  dat <- .tpf_with_seed(seed, switch(design,
    cost_min = .tpf_sim_cost_min(n, p),
    hours_fixed = .tpf_sim_hours_fixed(n, p),
    ttc = .tpf_sim_ttc(n, p)))
  structure(list(data = dat, design = design, par = p, seed = seed), class = "tpf_sim")
}

.tpf_sim_cost_min <- function(n, p) {
  r <- 1 - 1 / p$sigma
  lw <- stats::rnorm(n, p$meanlog_w, p$sdlog_w)
  rel <- stats::rnorm(n, p$mean_rel, p$sd_rel)
  lE <- stats::rnorm(n, p$meanlog_E, p$sdlog_E)
  lH <- stats::rnorm(n, p$meanlog_H, p$sdlog_H)
  lA <- stats::rnorm(n, 0, p$sd_A)
  e_alloc <- stats::rnorm(n, 0, p$sd_u)
  e_out <- stats::rnorm(n, 0, p$sd_v)
  H <- exp(lH)
  TS <- H * exp(p$sigma * stats::qlogis(p$a) + p$sigma * rel + e_alloc)
  E <- exp(lE)
  w <- exp(lw)
  PS <- w * exp(-rel)
  Y <- exp(lA + log(H) + .tpf_L(log(TS / H), p$a, r) + e_out)
  data.frame(firm = seq_len(n), Y = Y, H = H, T = 1e6 * TS / E, E = E, T_S = TS, w = w,
             P = PS * E, P_S = PS)
}

.tpf_sim_hours_fixed <- function(n, p) {
  r <- 1 - 1 / p$sigma
  lPS <- stats::rnorm(n, p$meanlog_PS, p$sdlog_PS)
  lE <- stats::rnorm(n, p$meanlog_E, p$sdlog_E)
  lH <- stats::rnorm(n, p$meanlog_H, p$sdlog_H)
  lA <- stats::rnorm(n, 0, p$sd_A)
  e_out <- stats::rnorm(n, 0, p$sd_v)
  A <- exp(lA)
  PS <- exp(lPS)
  H <- exp(lH)
  if (r == 0) {
    ratio <- (PS / (p$a * A))^(1 / (p$a - 1))
  } else {
    base <- ((PS / (p$a * A))^(r / (1 - r)) - p$a) / (1 - p$a)
    if (any(!is.finite(base) | base <= 0)) {
      .tpf_stop("Design \"hours_fixed\": ", sum(!is.finite(base) | base <= 0), " draw(s) have ",
                "no interior first-order solution (P_S on the wrong side of A a^(1/r)).")
    }
    ratio <- base^(-1 / r)
  }
  TS <- H * ratio
  E <- exp(lE)
  Y <- exp(lA + log(H) + .tpf_L(log(ratio), p$a, r) + e_out)
  data.frame(firm = seq_len(n), Y = Y, H = H, T = 1e6 * TS / E, E = E, T_S = TS, P = PS * E,
             P_S = PS)
}

.tpf_sim_ttc <- function(n, p) {
  lT <- stats::runif(n, log(p$T_min), log(p$T_max))
  s <- stats::rbinom(n, 1, stats::plogis(p$psi0 + p$psi * lT))
  data.frame(attempt = seq_len(n), T_th = exp(lT), success = s)
}

#' @export
print.tpf_sim <- function(x, n = 6L, ...) .ie_wrap_print(x, function() {
  cat("tpf_sim: design \"", x$design, "\", ", nrow(x$data), " rows (simulation)",
      if (!is.null(x$seed)) paste0(", seed ", x$seed) else "", "\n", sep = "")
  cat("par: ", paste0(names(x$par), " = ", vapply(x$par, function(v) format(v, digits = 6), ""),
                      collapse = ", "), "\n", sep = "")
  print(utils::head(x$data, n), row.names = FALSE)
  invisible(x)
})

#' True values of a tpf_sim design
#'
#' The truths of the [tpf_sim()] designs (simulation inputs and their
#' implications). `"cost_min"`: `design`, `a`, `sigma`, `r`, `alpha_T_med`
#' (= plogis(sigma logit a), the token share at relative price 1) and
#' `plim_noE` (= sigma - (sigma - 1) sdlog_E^2/(sd_rel^2 + sdlog_E^2), the
#' probability limit of the relative-demand slope when E is omitted).
#' `"hours_fixed"`: `design`, `a`, `sigma`, `r`. `"ttc"`: `design`, `psi0`,
#' `psi`.
#'
#' @param x Optional [tpf_sim()] object; its design and parameters are used.
#' @param design Design name, when `x` is not given.
#' @param par Named list overriding the parameters.
#' @return A named list.
#' @family tpf
#' @examples
#' tpf_truth(design = "cost_min")
#' tpf_truth(design = "ttc", par = list(psi = 1))
#' @export
tpf_truth <- function(x = NULL, design = NULL, par = list()) {
  if (!is.null(x)) {
    if (!inherits(x, "tpf_sim")) .tpf_stop("'x' must be a tpf_sim object.")
    if (!is.null(design) && !identical(design, x$design)) {
      .tpf_stop("'design' differs from the design of 'x'.")
    }
    design <- x$design
    if (!is.list(par)) .tpf_stop("'par' must be a list.")
    par <- utils::modifyList(x$par, par)
  }
  if (is.null(design)) .tpf_stop("Give 'x' or 'design'.")
  design <- match.arg(design, c("cost_min", "hours_fixed", "ttc"))
  p <- .tpf_par(design, par)
  switch(design,
         cost_min = {
           vE <- p$sdlog_E^2
           vr <- p$sd_rel^2
           list(design = design, a = p$a, sigma = p$sigma, r = 1 - 1 / p$sigma,
                alpha_T_med = stats::plogis(p$sigma * stats::qlogis(p$a)),
                plim_noE = p$sigma - (p$sigma - 1) * vE / (vr + vE))
         },
         hours_fixed = list(design = design, a = p$a, sigma = p$sigma, r = 1 - 1 / p$sigma),
         ttc = list(design = design, psi0 = p$psi0, psi = p$psi))
}

# ge_ layer: the compute-investment cycle as one companion matrix.
# Specification: 02_Monograph/specs/GE_v1.0.md, section 4.9, propositions
# P-G9 to P-G11, test points TP-G19 to TP-G24, TP-G36, TP-G37.
# Replaces the engine's cycle_roots() (E-GE-01); cycle_roots(delta, m) is
# ge_cycle(delta, 0, -m, 1). Base R only.

# Period of a root: 2 pi/|Arg| if |Arg| > 1e-10, else Inf (v0.2 rule, GE-15:
# a negative real root has period 2).
.ge_period <- function(r) {
  a <- abs(Arg(r))
  if (a > 1e-10) 2 * pi / a else Inf
}

# Largest loop gain compatible with stability, Lambda*(L_b), and the angular
# frequency omega* at which the dominant root reaches the unit circle (P-G10).
.ge_Lambda_max <- function(delta_q, rho_I, L_b) {
  th <- function(w, r) Arg(exp(1i * w) - r)
  w <- stats::uniroot(function(w) (L_b - 1) * w + th(w, 1 - delta_q) +
                        th(w, rho_I) - pi, c(1e-12, pi - 1e-12),
                      tol = 1e-15)$root
  c(omega = w, Lambda_max = Mod(exp(1i * w) - (1 - delta_q)) *
      Mod(exp(1i * w) - rho_I))
}

# Companion matrix of (4.9), dimension L_b + 1.
.ge_companion <- function(delta_q, rho_I, Lambda, L_b) {
  nn <- L_b + 1L
  M <- matrix(0, nn, nn)
  M[1, 1] <- 1 - delta_q + rho_I
  M[1, 2] <- M[1, 2] - rho_I * (1 - delta_q)
  M[1, nn] <- M[1, nn] - Lambda
  M[cbind(2:nn, 1:(nn - 1L))] <- 1
  M
}

#' Investment cycle: one companion matrix for any build lag
#'
#' Roots, modulus, period and stability of the linearised compute-investment
#' block:
#' \deqn{\hat K_{\tau+1} = (1 - \delta + \rho_I) \hat K_\tau -
#'   \rho_I (1 - \delta) \hat K_{\tau-1} - \Lambda \hat K_{\tau - L_b},}
#' with loop gain `Lambda = delta Psi_K (iota_Psi + iota_pi)` supplied by the
#' caller (the function does not compute it from its parts). The companion
#' matrix has dimension `L_b + 1`; its eigenvalues are the roots of
#' `lambda^(L_b - 1) (lambda - (1 - delta)) (lambda - rho_I) + Lambda = 0`.
#' With `L_b = 1` this is the quadratic of the original engine, trace
#' `1 - delta + rho_I` and determinant `rho_I (1 - delta) + Lambda`.
#'
#' **Units.** `delta_q` is the **quarterly** depreciation coefficient, that
#' is `ge_params()$delta/4 = 0.05`; passing the annual 0.20 by mistake gives
#' a different system.
#'
#' **Stability.** For `Lambda >= 0` the system is stable iff
#' `Lambda < Lambda_max`, where `Lambda_max = Lambda*(L_b)` is strictly
#' decreasing in `L_b` (for `L_b = 1`, `1 - rho_I (1 - delta_q)`). On the
#' whole real line it is stable iff
#' `-delta_q (1 - rho_I) < Lambda < Lambda_max`; a warning is given for
#' `Lambda < 0` (wrong sign of the restoring force).
#'
#' **Reading.** At the original engine's values (`delta_q = 0.05`,
#' `rho_I = 0.54`, `Lambda = 0.245`; *calibration*, not estimates) the
#' one-lag system is damped with an 11.55-quarter period, but at the
#' engine's own four-quarter build lag the same system is explosive
#' (modulus 1.0568). What is explosive is the original pair of coefficients
#' (0.95 on capital and 0.5 on investment); with the log-linearised weight
#' `delta_g = (g_Kc + delta)/(1 + g_Kc)` the system is damped at both lags.
#' The engine's investment block (orders usable `L_b + 1` quarters later)
#' is not this linear system.
#'
#' The period is `2 pi/|Arg(dominant root)|` when `|Arg| > 1e-10`, else
#' `Inf`; a negative real dominant root therefore has period 2.
#'
#' @param delta_q Quarterly depreciation coefficient, `0 < delta_q < 1`.
#' @param rho_I Persistence of the order rate, `0 <= rho_I < 1`. Default 0.
#' @param Lambda Loop gain, finite.
#' @param L_b Build lag in quarters, a whole number `>= 1`. Default 1.
#' @return An object of class `c("ge_cycle", "list")` with `companion`,
#'   `roots` (sorted by decreasing modulus, then decreasing imaginary part,
#'   then decreasing real part), `modulus` and `period` of the dominant
#'   root, `stable`, `oscillatory`, `Lambda_max`, `omega_star`,
#'   `Lambda_min = -delta_q (1 - rho_I)`, `poly` (coefficients of the
#'   characteristic polynomial in increasing powers, as for [polyroot()])
#'   and the inputs.
#' @family ge
#' @examples
#' ge_cycle(0.05, 0.54, 0.5 * 1 * (0.31 + 0.18), 1)   # one-lag quadratic
#' ge_cycle(0.05, 0.54, 0.245, 4)$modulus             # explosive at L_b = 4
#' ge_cycle(0.05, 0, 0.30, 1)$period                  # engine's cycle_roots(0.05, -0.30)
#' @export
ge_cycle <- function(delta_q, rho_I = 0, Lambda, L_b = 1L) {
  .cap_num(delta_q, "delta_q", lo = 0, hi = 1, lo_open = TRUE,
           hi_open = TRUE, len = 1L)
  .cap_num(rho_I, "rho_I", lo = 0, hi = 1, hi_open = TRUE, len = 1L)
  .cap_num(Lambda, "Lambda", len = 1L)
  .cap_num(L_b, "L_b", lo = 1, len = 1L)
  if (L_b != round(L_b)) .cap_stop("'L_b' must be a whole number >= 1.")
  L_b <- as.integer(L_b)
  Lmin <- -delta_q * (1 - rho_I)
  if (Lambda < 0) {
    warning("Lambda < 0: the restoring force has the wrong sign; the system ",
            "is stable only for Lambda > -delta_q (1 - rho_I) = ",
            format(Lmin), ".", call. = FALSE)
  }
  M <- .ge_companion(delta_q, rho_I, Lambda, L_b)
  ev <- eigen(M, only.values = TRUE)$values
  ev <- as.complex(ev)
  ev <- ev[order(-round(Mod(ev), 12), -Im(ev), -Re(ev))]
  dom <- ev[1L]
  per <- .ge_period(dom)
  lm <- .ge_Lambda_max(delta_q, rho_I, L_b)
  # lambda^(L_b - 1) (lambda^2 - (1 - delta_q + rho_I) lambda +
  #   rho_I (1 - delta_q)) + Lambda, increasing powers
  pol <- numeric(L_b + 2L)
  pol[L_b + 2L] <- 1
  pol[L_b + 1L] <- -(1 - delta_q + rho_I)
  pol[L_b] <- pol[L_b] + rho_I * (1 - delta_q)
  pol[1L] <- pol[1L] + Lambda
  structure(list(companion = M, roots = ev, modulus = Mod(dom),
                 period = per, stable = Mod(dom) < 1,
                 oscillatory = is.finite(per),
                 Lambda_max = unname(lm["Lambda_max"]),
                 omega_star = unname(lm["omega"]), Lambda_min = Lmin,
                 poly = pol, delta_q = delta_q, rho_I = rho_I,
                 Lambda = Lambda, L_b = L_b),
            class = c("ge_cycle", "list"))
}

#' @rdname ge_cycle
#' @param x An object of class `ge_cycle`.
#' @param ... Ignored.
#' @export
print.ge_cycle <- function(x, ...) .ie_wrap_print(x, function() {
  cat(sprintf(paste0("Investment cycle (ge_cycle): delta_q = %s, rho_I = %s,",
                     " Lambda = %s, L_b = %d\n"), format(x$delta_q),
              format(x$rho_I), format(x$Lambda), x$L_b))
  cat("  dominant root ", format(x$roots[1L], digits = 10), "; modulus ",
      format(x$modulus, digits = 10), "; period ",
      format(x$period, digits = 10), " quarters\n", sep = "")
  cat("  stable: ", x$stable, "; oscillatory: ", x$oscillatory,
      "; stability interval (", format(x$Lambda_min, digits = 6), ", ",
      format(x$Lambda_max, digits = 10), ")\n", sep = "")
  invisible(x)
})

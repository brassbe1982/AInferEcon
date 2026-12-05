# cap_ layer: compute capacity, latency rationing and the scarcity premium
# (construct C8 of the concept paper).
# Specification: 02_Monograph/specs/GE_v1.0.md (frozen at G1/G2, 3 Dec 2026),
# sections 3 and 4.1-4.3, test points TP-C01 to TP-C07.
# Base R and stats; numDeriv only for the derivative of a user-supplied delay
# function. Every number in the examples is a test point, not data.

## ---- internal helpers ------------------------------------------------------

.cap_stop <- function(...) stop(paste0(...), call. = FALSE)

# Numeric check: all values finite (unless inf_ok) and within bounds.
.cap_num <- function(x, name, lo = -Inf, hi = Inf, lo_open = FALSE,
                     hi_open = FALSE, inf_ok = FALSE, len = NULL) {
  ok <- is.numeric(x) && length(x) > 0L && !anyNA(x) &&
    (is.null(len) || length(x) == len)
  if (ok) {
    ok <- (inf_ok || all(is.finite(x))) &&
      all(if (lo_open) x > lo else x >= lo) &&
      all(if (hi_open) x < hi else x <= hi)
  }
  if (!isTRUE(ok)) {
    rng <- paste0(if (lo_open) "(" else "[", lo, ", ", hi,
                  if (hi_open) ")" else "]")
    .cap_stop("'", name, "' must be numeric",
              if (!is.null(len)) paste0(" of length ", len) else "",
              " with values in ", rng, ".")
  }
  invisible(x)
}

## ---- cap_capacity ----------------------------------------------------------

#' Token capacity of a compute stock
#'
#' Token throughput of a stock of accelerators, `T = chi * u * K_c`.
#' In the general equilibrium engine capacity is
#' `chi * K_c` (utilisation one) and `K_c` is measured in units of quarter-0
#' token capacity, so that `chi_0 = 1`.
#'
#' @param K_c Compute capital (accelerators, or units of quarter-0 capacity),
#'   `K_c >= 0`.
#' @param chi Tokens per accelerator-hour (or relative to quarter 0),
#'   `chi > 0`.
#' @param u Utilisation in `[0, 1]`. Default 1.
#' @return Numeric vector `chi * u * K_c` (recycled to a common length).
#' @family cap
#' @examples
#' cap_capacity(K_c = 1000, chi = 6, u = 0.8)   # test value: 4800
#' @export
cap_capacity <- function(K_c, chi, u = 1) {
  .cap_num(K_c, "K_c", lo = 0)
  .cap_num(chi, "chi", lo = 0, lo_open = TRUE)
  .cap_num(u, "u", lo = 0, hi = 1)
  chi * u * K_c
}

## ---- cap_serving_cost ------------------------------------------------------

#' Capacity cost of serving input and output tokens
#'
#' A request with `T_in` input and `T_out` output tokens needs
#' `T_in/chi_in + T_out/chi_out` accelerator-hours: prefill is bound by
#' compute and decode by memory bandwidth.
#' At rental price `R_c` per accelerator-hour and utilisation `u`,
#' `cost = (T_in/chi_in + T_out/chi_out) R_c / u`.
#'
#' Posted output prices are about five times input prices (data, grade
#' P). The function does not assume that this ratio equals
#' `chi_in/chi_out`; `ratio` reports the cost ratio only.
#'
#' @param T_in,T_out Input and output tokens, `>= 0`.
#' @param chi_in,chi_out Input and output tokens per accelerator-hour,
#'   `> 0`, in the same token unit as `T_in` and `T_out`.
#' @param R_c Rental price of one accelerator-hour, `> 0`.
#' @param u Utilisation in `(0, 1]`. Default 1.
#' @return An object of class `c("cap_serving_cost", "list")` with
#'   `hours`, `cost`, `cost_in = R_c/(u chi_in)` and
#'   `cost_out = R_c/(u chi_out)` (cost per token unit), and
#'   `ratio = chi_in/chi_out = cost_out/cost_in`.
#' @family cap
#' @examples
#' ## Test values (arbitrary values, not data)
#' cap_serving_cost(T_in = 2, T_out = 0.5, chi_in = 30, chi_out = 6,
#'                  R_c = 3, u = 0.8)
#' @export
cap_serving_cost <- function(T_in, T_out, chi_in, chi_out, R_c, u = 1) {
  .cap_num(T_in, "T_in", lo = 0)
  .cap_num(T_out, "T_out", lo = 0)
  .cap_num(chi_in, "chi_in", lo = 0, lo_open = TRUE)
  .cap_num(chi_out, "chi_out", lo = 0, lo_open = TRUE)
  .cap_num(R_c, "R_c", lo = 0, lo_open = TRUE)
  .cap_num(u, "u", lo = 0, hi = 1, lo_open = TRUE)
  hours <- T_in / chi_in + T_out / chi_out
  structure(list(hours = hours, cost = hours * R_c / u,
                 cost_in = R_c / (u * chi_in), cost_out = R_c / (u * chi_out),
                 ratio = chi_in / chi_out),
            class = c("cap_serving_cost", "list"))
}

#' @rdname cap_serving_cost
#' @param x An object of class `cap_serving_cost`.
#' @param ... Ignored.
#' @export
print.cap_serving_cost <- function(x, ...) .ie_wrap_print(x, function() {
  cat("Capacity cost of serving tokens (cap_serving_cost)\n")
  cat(sprintf("  accelerator-hours %s; cost %s\n", format(x$hours),
              format(x$cost)))
  cat(sprintf("  cost per input token %s, per output token %s (ratio %s)\n",
              format(x$cost_in), format(x$cost_out), format(x$ratio)))
  invisible(x)
})

## ---- cap_latency -----------------------------------------------------------

#' Delay function of utilisation
#'
#' Default delay per million tokens, `ell(u) = ell0/(1 - u)`, and its
#' derivative `ell0/(1 - u)^2`. Any increasing function with
#' `ell(u) -> Inf` as `u -> 1` can replace it in [cap_fullprice()].
#'
#' @param u Utilisation, `0 <= u < 1`.
#' @param ell0 Delay at zero utilisation, `> 0`. Default 1.
#' @param deriv If `TRUE`, return `ell'(u)` instead of `ell(u)`.
#' @return Numeric vector.
#' @family cap
#' @examples
#' cap_latency(0.5, 0.2)                 # 0.4
#' cap_latency(0.5, 0.2, deriv = TRUE)   # 0.8
#' @export
cap_latency <- function(u, ell0 = 1, deriv = FALSE) {
  .cap_num(u, "u", lo = 0, hi = 1, hi_open = TRUE)
  .cap_num(ell0, "ell0", lo = 0, lo_open = TRUE)
  if (!is.logical(deriv) || length(deriv) != 1L || is.na(deriv)) {
    .cap_stop("'deriv' must be TRUE or FALSE.")
  }
  if (deriv) ell0 / (1 - u)^2 else ell0 / (1 - u)
}

## ---- cap_fullprice ---------------------------------------------------------

#' Full price and rationing by latency under rigid posted prices
#'
#' With a posted price `P` that does not move, excess demand is rationed by
#' delay. The full price is `P_full = P + v ell(u)` and demand is
#' `T = B P_full^(-epsilon)`. Equilibrium utilisation `u*` solves
#' `B [P + v ell(u)]^(-epsilon) = u chi K_c` (found by [stats::uniroot()] on
#' `(1e-12, 1 - 1e-12)`). Then
#' `Psi = v [ell(u*) - ell(0)]`, `Omega = v u* ell'(u*)/P_full`,
#' `Psi_K = Omega/(1 + epsilon Omega)` and the elasticity of tokens with
#' respect to the posted price is `epsilon (P/P_full)/(1 + epsilon Omega)`,
#' below `epsilon`. Also `dPsi/d ln K_c = -P_full Psi_K`.
#'
#' The premium `Psi` is paid in delay: `Psi * T` is a resource cost, not
#' revenue (Barzel 1974). This is the measured regime for closed models,
#' whose posted prices are largely rigid (data, grade A: Demirer et al.
#' 2026, JEP, pp. 28, 32). The general equilibrium engine ([ge_solve()])
#' instead clears capacity by price.
#'
#' @param P Posted price, `> 0`.
#' @param v Value of time per unit of delay, `>= 0`.
#' @param B,epsilon,chi,K_c Demand shifter, demand elasticity, tokens per
#'   accelerator-hour and compute stock, all `> 0`. Ignored when `u` is
#'   given.
#' @param u Optional utilisation in `[0, 1)`. If given, only the full price
#'   at `u` is returned.
#' @param latency Delay function of `u`, increasing on `[0, 1)`. Default
#'   [cap_latency()]. Its derivative is analytic for `cap_latency` and taken
#'   with `numDeriv::grad()` otherwise.
#' @param ... Further arguments of `latency` (for example `ell0`).
#' @param tol Tolerance of [stats::uniroot()]. Default `1e-12`.
#' @return An object of class `c("cap_fullprice", "list")` with `u`,
#'   `P_full`, `Psi`, `Omega`, `Psi_K`, `elasticity_posted` and `T`; with `u`
#'   given, a list of class `cap_fullprice` with `P_full` only.
#' @family cap
#' @examples
#' ## Test values (arbitrary values, not data)
#' cap_fullprice(P = 1, v = 2, B = 10, epsilon = 1.4, chi = 5, K_c = 1,
#'               latency = cap_latency, ell0 = 0.2)
#' cap_fullprice(P = 1, v = 2, u = 0.5, ell0 = 0.2)$P_full
#' @export
cap_fullprice <- function(P, v, B = NULL, epsilon = NULL, chi = NULL,
                          K_c = NULL, u = NULL, latency = cap_latency, ...,
                          tol = 1e-12) {
  .cap_num(P, "P", lo = 0, lo_open = TRUE, len = 1L)
  .cap_num(v, "v", lo = 0, len = 1L)
  if (!is.function(latency)) .cap_stop("'latency' must be a function of u.")
  .cap_num(tol, "tol", lo = 0, lo_open = TRUE, len = 1L)
  ell <- function(x) latency(x, ...)
  if (!is.null(u)) {
    .cap_num(u, "u", lo = 0, hi = 1, hi_open = TRUE)
    return(structure(list(P_full = P + v * ell(u)),
                     class = c("cap_fullprice", "list")))
  }
  for (nm in c("B", "epsilon", "chi", "K_c")) {
    val <- get(nm)
    if (is.null(val)) {
      .cap_stop("Either 'u' or all of 'B', 'epsilon', 'chi' and 'K_c' ",
                "must be given; '", nm, "' is missing.")
    }
    .cap_num(val, nm, lo = 0, lo_open = TRUE, len = 1L)
  }
  grid <- c(0, 0.25, 0.5, 0.75, 0.9, 0.99, 1 - 1e-6)
  lg <- vapply(grid, function(x) as.numeric(ell(x))[1L], 0)
  if (any(!is.finite(lg)) || any(diff(lg) <= 0)) {
    .cap_stop("'latency' must return finite values that increase in u on ",
              "[0, 1).")
  }
  chiK <- chi * K_c
  f <- function(x) B * (P + v * ell(x))^(-epsilon) - x * chiK
  hi <- 1 - 1e-12
  if (!(f(hi) < 0)) {
    .cap_stop("Excess demand is not negative at u = 1 - 1e-12: the delay ",
              "does not grow enough to clear the market.")
  }
  us <- stats::uniroot(f, c(1e-12, hi), tol = tol)$root
  dl <- if (identical(latency, cap_latency)) {
    cap_latency(us, ..., deriv = TRUE)
  } else {
    if (!requireNamespace("numDeriv", quietly = TRUE)) {
      .cap_stop("Package 'numDeriv' is needed for the derivative of a ",
                "user-supplied delay function.")
    }
    numDeriv::grad(ell, us)
  }
  Pt <- P + v * ell(us)
  Om <- v * us * dl / Pt
  structure(list(u = us, P_full = Pt, Psi = v * (ell(us) - ell(0)),
                 Omega = Om, Psi_K = Om / (1 + epsilon * Om),
                 elasticity_posted = epsilon * (P / Pt) / (1 + epsilon * Om),
                 T = us * chiK),
            class = c("cap_fullprice", "list"))
}

#' @rdname cap_fullprice
#' @param x An object of class `cap_fullprice`.
#' @export
print.cap_fullprice <- function(x, ...) .ie_wrap_print(x, function() {
  cat("Full price under rigid posted prices (cap_fullprice)\n")
  v <- unlist(x)
  print(signif(v, 10))
  invisible(x)
})

## ---- cap_scarcity ----------------------------------------------------------

#' Scarcity premium: log premium of the engine, or the linear benchmark
#'
#' Two of the three definitions of the scarcity premium (the third, the
#' latency premium under rigid prices, is
#' [cap_fullprice()]). They must not be mixed:
#'
#' * `"premium"`: the log premium `ln(P/P_U)` of the general equilibrium
#'   engine, a rent to providers under flexible prices (column
#'   `scarcity_premium` of [ge_path()]).
#' * `"linear"`: the flexible-price linear benchmark of the original
#'   engine. The shortfall is a share of the Cournot output `T*` of
#'   `mkt_cournot(d0, d1, c, N)`, `dT = shortfall T*`; the premium is
#'   `Psi = d1 dT`, a rent; the welfare loss is
#'   `dW = dT (P* - c) + d1 dT^2/2`, the surplus forgone on the units between
#'   `T* - dT` and `T*`.
#'
#' Both describe the flexible-price regime, which the data reject for closed
#' models. The linear benchmark is a teaching benchmark.
#'
#' @param model `"premium"` or `"linear"`.
#' @param P,P_U Prices and unconstrained prices (`"premium"`), `> 0`, same
#'   length.
#' @param shortfall Capacity shortfall as a share of the Cournot output,
#'   `0 <= shortfall < 1` (`"linear"`).
#' @param d0,d1,c,N Linear inverse demand `P = d0 - d1 T`, marginal cost and
#'   number of providers (`"linear"`): `d1 > 0`, `d0 > c >= 0`, `N >= 1`.
#' @return For `"premium"`, the numeric vector `log(P/P_U)`. For
#'   `"linear"`, an object of class `c("cap_scarcity", "list")` with `dT`,
#'   `Psi`, `dW`, `dW_share` (share of first-best welfare), `P_K = P* + Psi`
#'   (the price that clears the reduced output) and
#'   `inv_elasticity = d1 T*/P*`.
#' @family cap
#' @examples
#' cap_scarcity("premium", P = c(7.5, 0.6), P_U = c(6, 0.6))
#' ## Calibration output of the teaching benchmark
#' cap_scarcity("linear", shortfall = 0.10, d0 = 5, d1 = 0.4, c = 0.5, N = 4)
#' @export
cap_scarcity <- function(model = c("premium", "linear"), P = NULL, P_U = NULL,
                         shortfall = NULL, d0 = NULL, d1 = NULL, c = NULL,
                         N = NULL) {
  model <- match.arg(model)
  if (model == "premium") {
    if (is.null(P) || is.null(P_U)) .cap_stop("'P' and 'P_U' are required.")
    .cap_num(P, "P", lo = 0, lo_open = TRUE)
    .cap_num(P_U, "P_U", lo = 0, lo_open = TRUE)
    if (length(P) != length(P_U)) {
      .cap_stop("'P' and 'P_U' must have the same length.")
    }
    return(log(P / P_U))
  }
  for (nm in c("shortfall", "d0", "d1", "c", "N")) {
    if (is.null(get(nm))) .cap_stop("'", nm, "' is required for 'linear'.")
  }
  .cap_num(shortfall, "shortfall", lo = 0, hi = 1, hi_open = TRUE, len = 1L)
  .cap_num(d1, "d1", lo = 0, lo_open = TRUE, len = 1L)
  .cap_num(c, "c", lo = 0, len = 1L)
  .cap_num(d0, "d0", lo = c, lo_open = TRUE, len = 1L)
  .cap_num(N, "N", lo = 1, len = 1L)
  cb <- mkt_cournot(d0, d1, c, N)
  Ps <- cb$P[1L]
  Ts <- cb$T[1L]
  WFB <- (d0 - c)^2 / (2 * d1)
  dT <- shortfall * Ts
  Psi <- d1 * dT
  dW <- dT * (Ps - c) + d1 * dT^2 / 2
  structure(list(dT = dT, Psi = Psi, dW = dW, dW_share = dW / WFB,
                 P_K = Ps + Psi, inv_elasticity = d1 * Ts / Ps),
            class = c("cap_scarcity", "list"))
}

#' @rdname cap_scarcity
#' @param x An object of class `cap_scarcity`.
#' @param ... Ignored.
#' @export
print.cap_scarcity <- function(x, ...) .ie_wrap_print(x, function() {
  cat("Scarcity premium, flexible-price linear benchmark (teaching only)\n")
  print(signif(unlist(x), 10))
  invisible(x)
})

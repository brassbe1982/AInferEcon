# Layer mkt_: market structure (construct C7).
# Implements the frozen specification MKT v1.0 (02_Monograph/specs/MKT_v1.0.md, 3 Dec 2026).
# Ports `cournot_linear()`, `lerner_ab()` and the inline HHI of the CompEcon engine
# (05_Data-and-results/replication/compecon_esm2/replication/R/ge_engine.R,
# MD5 6904db3a000bcf051dc28922386cb7e8). Base R, stats and utils only.
# Internal helpers are prefixed `.mkt_`.
#
# Labels used in the documentation: "calibration" (a value chosen in the CompEcon
# draft, or an output that follows from such values), "simulation" (output of a
# simulated data set), "test point" (an arbitrary value chosen to exercise a formula).
# No number in this layer is an estimate from data.

## ===========================================================================
## Internal helpers
## ===========================================================================

.mkt_stop <- function(...) stop(..., call. = FALSE)
.mkt_warn <- function(...) warning(..., call. = FALSE)

## Tolerance used to decide that a share difference is zero (s_F = 0, s = s_D, s_D = 1).
.mkt_tol <- 1e-12

## Numeric argument check. `len = NULL` allows any positive length.
.mkt_num <- function(x, nm, len = 1L, allow_inf = FALSE) {
  if (!is.numeric(x) || anyNA(x) || length(x) == 0L ||
      (!is.null(len) && length(x) != len)) {
    .mkt_stop("'", nm, "' must be a numeric ",
              if (!is.null(len) && len == 1L) "scalar" else "vector",
              if (!is.null(len) && len > 1L) paste0(" of length ", len) else "",
              " without NA.")
  }
  if (allow_inf) {
    if (any(is.nan(x)) || any(x == -Inf)) .mkt_stop("'", nm, "' must not be NaN or -Inf.")
  } else if (any(!is.finite(x))) {
    .mkt_stop("'", nm, "' must be finite.")
  }
  invisible(x)
}

.mkt_whole <- function(x, nm) {
  .mkt_num(x, nm, len = NULL)
  if (any(x < 1) || any(abs(x - round(x)) > 1e-8)) {
    .mkt_stop("'", nm, "' must be a whole number >= 1.")
  }
  invisible(x)
}

.mkt_logical <- function(x, nm, n) {
  if (!is.logical(x) || anyNA(x) || length(x) != n) {
    .mkt_stop("'", nm, "' must be a logical vector without NA, of the same length as the shares (", n, ").")
  }
  invisible(x)
}

## Seed convention of the package: with `seed`, run `expr` from set.seed(seed) and restore the
## caller's random-number state on exit; with `seed = NULL`, use and advance the caller's stream.
.mkt_with_seed <- function(seed, expr) {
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

## ---- Lerner indices (3.2, 3.2') -------------------------------------------------------
## Uncapped Lerner indices, no validation and no warning. With finite sigma_M, epsilon_F = 0
## and Cournot conduct this is, operation for operation, the engine's lerner_ab() without its
## cap, so that the capped value is bit-identical to the engine.
.mkt_lerner_core <- function(s, strategic, epsilon, sigma_M, kappa = 0, epsilon_F = 0,
                             conduct = "cournot") {
  if (conduct == "bertrand") {
    return(ifelse(strategic, 1 / (sigma_M * (1 - s) + epsilon * s), 0))
  }
  SF <- sum(s[strategic])                       # s_D (the engine's name SF)
  if (is.finite(sigma_M) && epsilon_F == 0) {   # the engine's lerner_ab(), verbatim
    st <- ifelse(strategic, s + kappa * (SF - s), 0)
    return(ifelse(strategic, st / epsilon + (1 - st) / sigma_M, 0))
  }
  sF <- 1 - SF
  st <- s + kappa * (SF - s)
  if (is.finite(sigma_M)) {
    eD <- if (is.infinite(epsilon_F)) {
      epsilon + sF * (sigma_M - epsilon)
    } else {
      epsilon + sF * epsilon_F * (sigma_M - epsilon) / (sigma_M + epsilon_F)
    }
    L <- 1 / sigma_M + (1 / epsilon - 1 / sigma_M) * st * epsilon / eD
  } else if (is.infinite(epsilon_F)) {
    L <- if (sF > 1e-8) rep(0, length(s)) else st / epsilon
  } else {
    L <- st / (epsilon + sF * epsilon_F)
  }
  ifelse(strategic, L, 0)
}

## Version without validation or warning for the GE solver (GE v1.0, 4.5): returns the capped
## indices and the logical vector L_capped (rows whose uncapped index exceeds L_max).
.mkt_lerner_ab_internal <- function(s, strategic, epsilon, sigma_M, kappa = 0, epsilon_F = 0,
                                    conduct = "cournot", L_max = 0.95) {
  L <- .mkt_lerner_core(s, strategic, epsilon, sigma_M, kappa, epsilon_F, conduct)
  list(L = pmin(L, L_max), L_capped = L > L_max)
}

## ---- conduct estimation (3.5) ----------------------------------------------------------
## Argument names avoid `s` (partial matching to `side` in numDeriv::jacobian; 1.3 item 5).
.mkt_eps_D <- function(epsF, sD, epsilon, sigma_M) {
  if (is.infinite(sigma_M)) {
    epsilon + (1 - sD) * epsF
  } else if (is.infinite(epsF)) {
    epsilon + (1 - sD) * (sigma_M - epsilon)
  } else {
    epsilon + (1 - sD) * epsF * (sigma_M - epsilon) / (sigma_M + epsF)
  }
}

## Regression function f(s, s_D; kappa, epsilon_F); `th` = c(kappa, epsilon_F).
.mkt_f <- function(th, sh, sD, epsilon, sigma_M) {
  st <- (1 - th[[1]]) * sh + th[[1]] * sD
  eD <- .mkt_eps_D(th[[2]], sD, epsilon, sigma_M)
  if (is.infinite(sigma_M)) st / eD else 1 / sigma_M + (1 / epsilon - 1 / sigma_M) * st * epsilon / eD
}

## Analytic Jacobian of f in (kappa, epsilon_F) (v0.2, R-1).
.mkt_jac <- function(th, sh, sD, epsilon, sigma_M) {
  st <- (1 - th[[1]]) * sh + th[[1]] * sD
  eD <- .mkt_eps_D(th[[2]], sD, epsilon, sigma_M)
  if (is.infinite(sigma_M)) {
    cbind(kappa = (sD - sh) / eD, epsilon_F = -(1 - sD) * st / eD^2)
  } else {
    sfac <- (1 / epsilon - 1 / sigma_M) * epsilon
    deD <- (1 - sD) * (sigma_M - epsilon) * sigma_M / (sigma_M + th[[2]])^2
    cbind(kappa = sfac * (sD - sh) / eD, epsilon_F = -sfac * st * deD / eD^2)
  }
}

## Rank and reciprocal condition number of a column-scaled matrix.
.mkt_rank_info <- function(M) {
  M <- as.matrix(M)
  nz <- sqrt(colSums(M^2))
  Ms <- sweep(M, 2, ifelse(nz > 0, nz, 1), "/")
  sv <- svd(Ms)$d
  if (max(sv) <= 0) return(c(rank = 0, rcond = 0))
  c(rank = sum(sv > 1e-10 * max(sv)), rcond = min(sv) / max(sv))
}

## HC1 and cluster sandwich variances (3.5, estimator step 4).
.mkt_sandwich <- function(G, e, cluster, k) {
  n <- nrow(G)
  A <- solve(crossprod(G))
  if (is.null(cluster)) {
    return(A %*% crossprod(G * e) %*% A * n / (n - k))
  }
  g <- rowsum(G * e, cluster)
  NG <- nrow(g)
  A %*% crossprod(g) %*% A * NG / (NG - 1) * (n - 1) / (n - k)
}

## ---- simulator (4.1) ---------------------------------------------------------------------
## One period of mkt_sim(): excess function Upsilon at the lower bracket end, the root and the
## implied shares (which may be non-positive; the caller checks, P-M10).
.mkt_sim_period <- function(cm, ratio, kappa, epsilon, epsilon_F) {
  N <- length(cm)
  ee <- epsilon + epsilon_F
  Ups <- function(P) {
    sD <- 1 - ratio * P^ee
    sD * (1 + (N - 1) * kappa) - (epsilon + (1 - sD) * epsilon_F) * sum(1 - cm / P)
  }
  lo <- max(cm) * (1 + 1e-10)
  hi <- ratio^(-1 / ee) * (1 - 1e-12)
  u_lo <- Ups(lo)
  if (!(u_lo > 0)) {
    return(list(root = FALSE, Upsilon_lo = u_lo, P = NA_real_, s_D = NA_real_,
                L = rep(NA_real_, N), s = rep(NA_real_, N)))
  }
  P <- stats::uniroot(Ups, c(lo, hi), tol = 1e-14)$root
  sD <- 1 - ratio * P^ee
  D <- epsilon + (1 - sD) * epsilon_F
  L <- 1 - cm / P
  s <- (L * D - kappa * sD) / (1 - kappa)
  list(root = TRUE, Upsilon_lo = u_lo, P = P, s_D = sD, L = L, s = s)
}

## ---- calibration constants of the CompEcon draft (calibration, not data) --------------------
## Spend shares, blended prices (USD per million tokens, 3:1 input:output), strategic flags,
## alpha = 0.42 (so epsilon = 1/(1 - 0.42)) and sigma_M = 3, as in the engine's
## default_providers() and default_params(). Used only by mkt_truth().
.mkt_cal <- function() {
  spend <- c(0.47, 0.27, 0.12, 0.04, 0.10)
  s0 <- spend / sum(spend)
  price <- c(6.00, 5.00, 2.50, 2.50, 0.60)
  q0 <- s0 / price
  list(s0 = s0, price = price, strategic = c(TRUE, TRUE, TRUE, TRUE, FALSE),
       epsilon = 1 / (1 - 0.42), sigma_M = 3, tokens = q0 / sum(q0))
}

## ===========================================================================
## mkt_cournot
## ===========================================================================

#' Symmetric Cournot benchmark (teaching only)
#'
#' Closed-form symmetric Cournot equilibrium with linear inverse demand
#' `P = d0 - d1 T` or iso-elastic demand `T = B P^(-epsilon)`.
#' The result is a **teaching benchmark**, not a description of the market for
#' tokens: the calibration has four asymmetric strategic providers and an
#' open-weight fringe. Its price is a calibration output at arbitrary demand
#' parameters, never a price of tokens.
#'
#' Linear demand: `P = (d0 + N c)/(N + 1)`, `T = N (d0 - c)/[d1 (N + 1)]`,
#' `L = (d0 - c)/(d0 + N c) = 1/(N epsilon)` with the point elasticity
#' `epsilon = P/(d1 T)` (reported as a positive number; the engine and the
#' manifest store it with a negative sign), and
#' `DWL/W_FB = 1/(N + 1)^2`. These are the formulas of the engine's
#' `cournot_linear()`. A linear demand has point elasticity `epsilon` at the
#' Cournot price if and only if `c/d0 = (N epsilon - 1)/[N (1 + epsilon)]`
#' (the condition for recalibrating `c/d0`).
#'
#' Iso-elastic demand: `L = 1/(N epsilon)`, `P = c/(1 - L)` (needs
#' `N epsilon > 1`) and, for `epsilon > 1`,
#' `DWL/W_FB = 1 - m^(-epsilon) (epsilon m - epsilon + 1)` with `m = P/c`.
#' For `epsilon <= 1` first-best surplus is infinite, so the welfare columns
#' are `NA` with a warning.
#'
#' At the illustrative values `d0 = 5`, `d1 = 0.4`, `c = 0.5`, `N = 4`
#' (calibration) the benchmark gives `P = 1.4`, `L = 0.643` and a loss share
#' of 4 percent (calibration outputs). A "Cournot loss of 18 percent" is not
#' produced by this formula at these values.
#'
#' @param d0,d1 Intercept and slope of the linear inverse demand
#'   (`d1 > 0`, `d0 > c`). Leave missing for iso-elastic demand.
#' @param c Marginal cost, a scalar (`c >= 0`; `c > 0` for iso-elastic demand).
#' @param N Number of symmetric providers: whole numbers `>= 1`; a vector gives
#'   one row per value.
#' @param demand `"linear"` (default) or `"isoelastic"`.
#' @param epsilon Own-price elasticity of iso-elastic demand (positive). Must be
#'   `NULL` for linear demand.
#' @param B Demand shifter of iso-elastic demand, `T = B P^(-epsilon)`.
#' @return A data frame of class `c("mkt_cournot", "data.frame")`, one row per
#'   `N`, with columns `N`, `P`, `T` (market tokens), `T_i`, `L` (Lerner
#'   index), `epsilon` (point elasticity at `P`, positive), `profit_i`, `DWL`,
#'   `W_FB` and `DWL_share`. Attributes `demand` and
#'   `status = "teaching benchmark"`. Engine columns map as `Q -> T`,
#'   `q_i -> T_i`, `lerner -> L`, `elasticity -> -epsilon`.
#' @family mkt
#' @examples
#' # Teaching benchmark at illustrative values (calibration)
#' mkt_cournot(5, 0.4, 0.5, 1:5)
#' # Iso-elastic benchmark (test point)
#' mkt_cournot(c = 1, N = 4, epsilon = 1.2, demand = "isoelastic")
#' @export
mkt_cournot <- function(d0, d1, c, N, demand = c("linear", "isoelastic"), epsilon = NULL, B = 1) {
  demand <- match.arg(demand)
  if (missing(N)) .mkt_stop("'N' (number of symmetric providers) is required.")
  if (missing(c)) .mkt_stop("'c' (marginal cost) is required.")
  .mkt_whole(N, "N")
  .mkt_num(c, "c")
  if (demand == "linear") {
    if (missing(d0) || missing(d1)) .mkt_stop("Linear demand needs 'd0' and 'd1' (P = d0 - d1 T).")
    if (!is.null(epsilon)) {
      .mkt_stop("'epsilon' must be NULL for linear demand: the point elasticity is an output.")
    }
    .mkt_num(d0, "d0")
    .mkt_num(d1, "d1")
    if (d1 <= 0) .mkt_stop("'d1' must be positive.")
    if (c < 0) .mkt_stop("'c' must be >= 0.")
    if (!(d0 > c)) .mkt_stop("Linear demand needs d0 > c (otherwise nothing is produced).")
    a <- d0
    b <- d1
    P <- (a + N * c) / (N + 1)
    Q <- N * (a - c) / (b * (N + 1))
    WFB <- (a - c)^2 / (2 * b)
    DWL <- (a - c)^2 / (2 * b * (N + 1)^2)
    out <- data.frame(N = N, P = P, T = Q, T_i = Q / N, L = (P - c) / P,
                      epsilon = P / (b * Q), profit_i = (a - c)^2 / (b * (N + 1)^2),
                      DWL = DWL, W_FB = WFB, DWL_share = DWL / WFB)
  } else {
    if (!missing(d0) || !missing(d1)) {
      .mkt_stop("Iso-elastic demand does not use 'd0' and 'd1'; leave them missing.")
    }
    if (is.null(epsilon)) .mkt_stop("Iso-elastic demand needs 'epsilon' (> 0).")
    .mkt_num(epsilon, "epsilon")
    .mkt_num(B, "B")
    if (epsilon <= 0) .mkt_stop("'epsilon' must be positive.")
    if (c <= 0) .mkt_stop("'c' must be positive for iso-elastic demand.")
    if (B <= 0) .mkt_stop("'B' must be positive.")
    if (any(N * epsilon <= 1)) {
      .mkt_stop("No interior equilibrium: iso-elastic Cournot needs N * epsilon > 1 (here N * epsilon = ",
                paste(format(N * epsilon), collapse = ", "), ").")
    }
    L <- 1 / (N * epsilon)
    P <- c / (1 - L)
    Tt <- B * P^(-epsilon)
    if (epsilon <= 1) {
      .mkt_warn("mkt_cournot(): epsilon <= 1, so first-best surplus is infinite; the welfare ",
                "columns are NA.")
      WFB <- DWL <- share <- rep(NA_real_, length(N))
    } else {
      m <- P / c
      WFB <- rep(B * c^(1 - epsilon) / (epsilon - 1), length(N))
      share <- 1 - m^(-epsilon) * (epsilon * m - epsilon + 1)
      DWL <- share * WFB
    }
    out <- data.frame(N = N, P = P, T = Tt, T_i = Tt / N, L = L,
                      epsilon = rep(epsilon, length(N)), profit_i = (P - c) * Tt / N,
                      DWL = DWL, W_FB = WFB, DWL_share = share)
  }
  attr(out, "demand") <- demand
  attr(out, "status") <- "teaching benchmark"
  class(out) <- c("mkt_cournot", "data.frame")
  out
}

#' @export
print.mkt_cournot <- function(x, ...) .ie_wrap_print(x, function() {
  dem <- attr(x, "demand")
  cat("Symmetric Cournot benchmark (", if (is.null(dem)) "linear" else dem,
      " demand): teaching benchmark; its outputs are calibration outputs, not market prices.\n",
      sep = "")
  y <- x
  class(y) <- "data.frame"
  attr(y, "demand") <- NULL
  attr(y, "status") <- NULL
  print(y, ...)
  invisible(x)
})

## ===========================================================================
## mkt_lerner_ab
## ===========================================================================

#' Lerner indices with conduct and a competitive fringe
#'
#' Lerner indices of strategic providers in the nested-CES model of
#' Atkeson and Burstein (2008), extended with a conduct parameter `kappa` and a
#' fringe whose supply elasticity is `epsilon_F`:
#'
#' `L_i = 1/sigma_M + (1/epsilon - 1/sigma_M) st_i epsilon/eps_D`, with
#' `st_i = s_i + kappa (s_D - s_i)` and
#' `eps_D = epsilon + s_F epsilon_F (sigma_M - epsilon)/(sigma_M + epsilon_F)`,
#' `s_D = sum(s[strategic])`, `s_F = 1 - s_D`. Fringe rows get `L_i = 0`.
#'
#' With `epsilon_F = 0` (the default) this is the engine's `lerner_ab()`,
#' `L_i = st_i/epsilon + (1 - st_i)/sigma_M`, and the values are identical bit
#' for bit to the engine's. `epsilon_F = Inf` is a fringe that supplies any
#' quantity at constant marginal cost (a robustness case). `sigma_M = Inf`
#' gives the homogeneous formula `L_i = st_i/(epsilon + s_F epsilon_F)` of
#' [mkt_dominant_fringe()]; with `sigma_M = Inf` and `epsilon_F = Inf` the
#' index is 0 when `s_F > 0` (`s_F > 1e-8` in floating point) and
#' `st_i/epsilon` otherwise.
#' `conduct = "bertrand"` gives `L_i = 1/[sigma_M (1 - s_i) + epsilon s_i]`
#' (price competition; only for `kappa = 0`, `epsilon_F = 0`, finite `sigma_M`).
#'
#' Shares are **revenue shares** and are used as given (no renormalisation).
#' The returned value is `min(L_i, L_max)`. For `kappa` in the unit interval and
#' `epsilon_F >= 0`, `L_i <= max(1/epsilon, 1/sigma_M)`, so the cap 0.95 binds
#' only if `epsilon` or `sigma_M` is below `1/0.95 = 1.0526`; the function then
#' warns and names the rows. A warning is also given when
#' `sigma_M <= epsilon` (markups fall with share; uniqueness of the equilibrium
#' is not guaranteed).
#'
#' At the illustrative calibration shares `(0.47, 0.27, 0.12, 0.04, 0.10)`,
#' `epsilon = 1/(1 - 0.42)` and `sigma_M = 3` (calibration) the indices are
#' 0.449, 0.400, 0.363, 0.343 and 0 (calibration outputs, not estimates).
#'
#' @param s Revenue shares, `s >= 0`, `sum(s) <= 1`.
#' @param strategic Logical vector: which rows are strategic providers (the
#'   others are the fringe).
#' @param epsilon Own-price elasticity of market token demand (positive).
#' @param sigma_M Elasticity of substitution across models (`> 0`, or `Inf`).
#' @param kappa Conduct parameter in the unit interval (0 Cournot, 1 joint pricing).
#' @param epsilon_F Supply elasticity of the fringe (`>= 0`, `Inf` allowed).
#' @param conduct `"cournot"` (default) or `"bertrand"`.
#' @param L_max Cap on the index, in `(0, 1]` or `Inf` (no cap).
#' @return A numeric vector of Lerner indices, same length and order as `s`,
#'   zero for non-strategic rows.
#' @references Atkeson, A. and Burstein, A. (2008). Pricing-to-market, trade
#'   costs, and international relative prices. American Economic Review 98(5),
#'   1998-2031.
#' @family mkt
#' @examples
#' # Illustrative calibration shares (calibration)
#' s0 <- c(0.47, 0.27, 0.12, 0.04, 0.10)
#' st <- c(TRUE, TRUE, TRUE, TRUE, FALSE)
#' mkt_lerner_ab(s0, st, 1 / (1 - 0.42), 3)
#' mkt_lerner_ab(s0, st, 1 / (1 - 0.42), 3, epsilon_F = Inf)
#' # Homogeneous limit (test point)
#' mkt_lerner_ab(c(0.35, 0.25, 0.15, 0.25), c(TRUE, TRUE, TRUE, FALSE), 1.2, Inf, 0.3, 2)
#' @export
mkt_lerner_ab <- function(s, strategic = rep(TRUE, length(s)), epsilon, sigma_M, kappa = 0,
                          epsilon_F = 0, conduct = c("cournot", "bertrand"), L_max = 0.95) {
  conduct <- match.arg(conduct)
  .mkt_num(s, "s", len = NULL)
  n <- length(s)
  .mkt_logical(strategic, "strategic", n)
  if (any(s < 0)) .mkt_stop("Shares 's' must be >= 0.")
  if (sum(s) > 1 + 1e-8) .mkt_stop("Shares 's' must sum to at most 1 (they are not renormalised).")
  .mkt_num(epsilon, "epsilon")
  if (epsilon <= 0) .mkt_stop("'epsilon' must be positive.")
  .mkt_num(sigma_M, "sigma_M", allow_inf = TRUE)
  if (sigma_M <= 0) .mkt_stop("'sigma_M' must be positive (or Inf).")
  .mkt_num(kappa, "kappa")
  if (kappa < 0 || kappa > 1) .mkt_stop("'kappa' must lie between 0 and 1.")
  .mkt_num(epsilon_F, "epsilon_F", allow_inf = TRUE)
  if (epsilon_F < 0) .mkt_stop("'epsilon_F' must be >= 0 (Inf allowed).")
  .mkt_num(L_max, "L_max", allow_inf = TRUE)
  if (!(L_max > 0 && (L_max <= 1 || is.infinite(L_max)))) {
    .mkt_stop("'L_max' must lie in (0, 1] or be Inf.")
  }
  if (conduct == "bertrand" && (kappa != 0 || epsilon_F != 0 || is.infinite(sigma_M))) {
    .mkt_stop("conduct = \"bertrand\" requires kappa = 0, epsilon_F = 0 and a finite sigma_M.")
  }
  if (sigma_M <= epsilon) {
    .mkt_warn("mkt_lerner_ab(): sigma_M <= epsilon, so markups fall with share and uniqueness ",
              "of the equilibrium is not guaranteed.")
  }
  L <- .mkt_lerner_core(s, strategic, epsilon, sigma_M, kappa, epsilon_F, conduct)
  capped <- which(L > L_max)
  if (length(capped)) {
    .mkt_warn("mkt_lerner_ab(): the cap L_max = ", format(L_max), " binds on row(s) ",
              paste(capped, collapse = ", "), " (uncapped L = ",
              paste(format(L[capped], digits = 6), collapse = ", "), "). ",
              "This happens only if epsilon or sigma_M is below 1/L_max.")
  }
  pmin(L, L_max)
}

## ===========================================================================
## mkt_dominant_fringe
## ===========================================================================

#' Dominant group with a competitive fringe (homogeneous good)
#'
#' Lerner indices of a strategic group facing market demand
#' `T = B P^(-epsilon)` and fringe supply `T_F = B_F P^(epsilon_F)`
#' (Landes and Posner 1981, with a conduct parameter):
#'
#' `L_i = [s_i + kappa (s_D - s_i)]/[epsilon + (1 - s_D) epsilon_F]`,
#' `L_D = s_D/[epsilon + (1 - s_D) epsilon_F]`.
#'
#' `L_D` is the Lerner index of the group if it priced jointly, for every
#' `kappa`: it equals every `L_i` when `kappa = 1` and is the index of a single
#' dominant firm with share `s_D`. For `kappa < 1` it is not the share-weighted
#' mean of the `L_i`. The default `kappa = 0` (Cournot within the
#' group) matches [mkt_lerner_ab()].
#'
#' **Share basis.** Shares must be shares of **quality-adjusted quantity**; with
#' one price they equal revenue shares. Raw token shares across models of
#' different quality are wrong here. The function cannot check the basis; the
#' return value records `basis = "quality-adjusted quantity"`.
#'
#' @param s Shares of the group members (`0 < s <= s_D`).
#' @param epsilon Own-price elasticity of market demand (positive).
#' @param epsilon_F Supply elasticity of the fringe (`>= 0`).
#' @param kappa Conduct parameter in the unit interval.
#' @param s_D Share of the group (`0 < s_D <= 1`); defaults to `sum(s)`.
#' @return A list of class `c("mkt_dominant_fringe", "list")` with `L`, `L_D`,
#'   `residual_elasticity = [epsilon + (1 - s_D) epsilon_F]/s_i`,
#'   `markup = 1/(1 - L)`, `basis = "quality-adjusted quantity"` and the inputs
#'   `s`, `s_D`, `epsilon`, `epsilon_F`, `kappa`. Stops if any `L_i >= 1` or
#'   `L_D >= 1` (no interior optimum).
#' @references Landes, W. M. and Posner, R. A. (1981). Market power in antitrust
#'   cases. Harvard Law Review 94(5), 937-996.
#' @family mkt
#' @examples
#' # Test point: shares (0.35, 0.25, 0.15), epsilon = 1.2, epsilon_F = 2
#' mkt_dominant_fringe(c(0.35, 0.25, 0.15), 1.2, 2)
#' mkt_dominant_fringe(c(0.35, 0.25, 0.15), 1.2, 2, kappa = 0.3)$L
#' @export
mkt_dominant_fringe <- function(s, epsilon, epsilon_F, kappa = 0, s_D = sum(s)) {
  .mkt_num(s, "s", len = NULL)
  .mkt_num(epsilon, "epsilon")
  .mkt_num(epsilon_F, "epsilon_F")
  .mkt_num(kappa, "kappa")
  .mkt_num(s_D, "s_D")
  if (!(s_D > 0 && s_D <= 1 + .mkt_tol)) .mkt_stop("'s_D' must satisfy 0 < s_D <= 1.")
  if (any(s <= 0) || any(s > s_D + .mkt_tol)) .mkt_stop("Shares must satisfy 0 < s <= s_D.")
  if (epsilon <= 0) .mkt_stop("'epsilon' must be positive.")
  if (epsilon_F < 0) .mkt_stop("'epsilon_F' must be >= 0.")
  if (kappa < 0 || kappa > 1) .mkt_stop("'kappa' must lie between 0 and 1.")
  eD <- epsilon + (1 - s_D) * epsilon_F
  L <- (s + kappa * (s_D - s)) / eD
  L_D <- s_D / eD
  if (any(L >= 1) || L_D >= 1) {
    .mkt_stop("No interior optimum: residual demand is inelastic at these shares (some L_i >= 1 or L_D >= 1).")
  }
  structure(list(L = L, L_D = L_D, residual_elasticity = eD / s, markup = 1 / (1 - L),
                 basis = "quality-adjusted quantity",
                 s = s, s_D = s_D, epsilon = epsilon, epsilon_F = epsilon_F, kappa = kappa),
            class = c("mkt_dominant_fringe", "list"))
}

#' @export
print.mkt_dominant_fringe <- function(x, digits = 6, ...) .ie_wrap_print(x, function() {
  cat("Dominant group with a competitive fringe (homogeneous good)\n")
  cat("  epsilon = ", format(x$epsilon), ", epsilon_F = ", format(x$epsilon_F),
      ", kappa = ", format(x$kappa), ", s_D = ", format(x$s_D, digits = digits), "\n", sep = "")
  cat("  share basis: ", x$basis, "\n", sep = "")
  print(data.frame(s = x$s, L = x$L, markup = x$markup,
                   residual_elasticity = x$residual_elasticity), digits = digits, row.names = FALSE)
  cat("  L_D (joint-pricing Lerner index of the group) = ", format(x$L_D, digits = digits), "\n", sep = "")
  invisible(x)
})

## ===========================================================================
## mkt_hhi
## ===========================================================================

#' Herfindahl-Hirschman index with an explicit share basis
#'
#' `HHI = sum(s_i^2)` with `s_i = shares_i/sum(shares)` after the fringe
#' treatment. `basis` is required: revenue shares and token
#' shares differ whenever prices differ, and the function cannot tell which was
#' passed. The basis and the fringe treatment are stored and printed with the
#' value.
#'
#' Fringe treatment: `"one"` counts every row as one seller (the engine's
#' `sum(eq$s[act]^2)`); `"atomistic"` keeps fringe rows in the denominator with
#' zero contribution (many small sellers); `"drop"` removes fringe rows and
#' renormalises the rest.
#'
#' The two indices are related by
#' `HHI_rev = HHI_tok * sum_i wt_i (P_i/P_avg)^2`, with token shares `t_i`,
#' `wt_i = t_i^2/sum(t^2)` and `P_avg = sum(t_i P_i)`. Equal prices imply
#' equal indices, but not conversely: token shares (0.4, 0.6) at prices
#' (2.25, 1) give revenue shares (0.6, 0.4) and both indices equal 0.52 (test
#' point). At the illustrative calibration the revenue index is 0.3198 and the
#' token index 0.2989 (fringe as one seller; calibration, not data).
#'
#' @param shares Non-negative shares (or quantities) with a positive sum;
#'   normalised to sum to one.
#' @param basis `"revenue"` or `"tokens"`. No default.
#' @param fringe `NULL` or a logical vector marking fringe rows.
#' @param fringe_as `"one"`, `"atomistic"` or `"drop"`.
#' @param scale `"unit"` (0 to 1) or `"points"` (0 to 10,000).
#' @return A number of class `c("mkt_hhi", "numeric")` with attributes
#'   `basis`, `fringe_as`, `scale` and `n_eff = 1/HHI` (unit scale).
#' @family mkt
#' @examples
#' # Illustrative calibration spend shares (calibration)
#' s0 <- c(0.47, 0.27, 0.12, 0.04, 0.10)
#' mkt_hhi(s0, "revenue")
#' mkt_hhi(s0, "revenue", fringe = c(FALSE, FALSE, FALSE, FALSE, TRUE),
#'         fringe_as = "atomistic")
#' @export
mkt_hhi <- function(shares, basis, fringe = NULL, fringe_as = c("one", "atomistic", "drop"),
                    scale = c("unit", "points")) {
  if (missing(basis) || is.null(basis)) {
    .mkt_stop("'basis' is required and has no default: use basis = \"revenue\" (spend shares) ",
              "or basis = \"tokens\" (token shares).")
  }
  if (!is.character(basis) || length(basis) != 1L || is.na(basis) ||
      !basis %in% c("revenue", "tokens")) {
    .mkt_stop("'basis' must be \"revenue\" or \"tokens\".")
  }
  fringe_as <- match.arg(fringe_as)
  scale <- match.arg(scale)
  .mkt_num(shares, "shares", len = NULL)
  if (any(shares < 0)) .mkt_stop("'shares' must be >= 0.")
  if (!(sum(shares) > 0)) .mkt_stop("'shares' must have a positive sum.")
  n <- length(shares)
  if (!is.null(fringe)) .mkt_logical(fringe, "fringe", n)
  fr <- if (is.null(fringe)) rep(FALSE, n) else fringe
  sn <- shares / sum(shares)
  h <- switch(fringe_as,
    one = sum(sn^2),
    atomistic = sum(sn[!fr]^2),
    drop = {
      x <- shares[!fr]
      if (!length(x) || !(sum(x) > 0)) .mkt_stop("fringe_as = \"drop\" leaves no positive share.")
      sum((x / sum(x))^2)
    })
  structure(if (scale == "points") 1e4 * h else h,
            basis = basis, fringe_as = fringe_as, scale = scale, n_eff = 1 / h,
            class = c("mkt_hhi", "numeric"))
}

#' @export
print.mkt_hhi <- function(x, digits = 6, ...) .ie_wrap_print(x, function() {
  fr <- switch(attr(x, "fringe_as"),
    one = "fringe rows counted as sellers",
    atomistic = "fringe atomistic (kept in the denominator, zero contribution)",
    drop = "fringe dropped and shares renormalised")
  cat("HHI = ", format(as.numeric(x), digits = digits), " (basis: ", attr(x, "basis"),
      " shares; ", fr, "; scale: ", attr(x, "scale"), "; n_eff = ",
      format(attr(x, "n_eff"), digits = digits), ")\n", sep = "")
  invisible(x)
})

## ===========================================================================
## mkt_conduct
## ===========================================================================

#' Estimate conduct and the fringe elasticity from observed margins
#'
#' Non-linear least squares of observed Lerner indices on the regression
#' function below, with `st = (1 - kappa) s + kappa s_D`:
#'
#' * `sigma_M = Inf` (homogeneous good): `f = st/eps_D`,
#'   `eps_D = epsilon + (1 - s_D) epsilon_F`;
#' * `sigma_M < Inf`: `f = 1/sigma_M + (1/epsilon - 1/sigma_M) st epsilon/eps_D`,
#'   `eps_D = epsilon + (1 - s_D) epsilon_F (sigma_M - epsilon)/(sigma_M + epsilon_F)`.
#'
#' A parameter given as a number is held fixed; `NULL` means estimated.
#'
#' **Estimator.** Start values come from the linear form when one exists (table
#' below), else from `start`, else `kappa = 0.5`, `epsilon_F = 1`. The sum of
#' squares is minimised with `stats::optim(method = "BFGS")`
#' (`reltol = 1e-15`, `maxit = 1000`) and polished with at most 50 Gauss-Newton
#' steps using the **analytic** Jacobian; `converged` is `TRUE` when
#' the largest step falls below 1e-12. The variance is HC1, or clustered when
#' `cluster` is given (factor `G/(G - 1) (n - 1)/(n - k)`). The estimator is
#' unconstrained; `in_bounds` reports `0 <= kappa <= 1` and `epsilon_F >= 0`
#' and an estimate outside is returned with a warning. A Wald test of
#' `kappa = 0` (Cournot) is at the boundary of the parameter space, so the test
#' is one-sided.
#'
#' **`method = "linear"`.** OLS without intercept of `y` on `X`:
#' `sigma_M = Inf`, both estimated: `y = epsilon L - s`,
#' `X = [s_D - s, -(1 - s_D) L]`; `kappa` only: `y = L eps_D - s`,
#' `X = s_D - s`; `epsilon_F` only: `y = epsilon L - s - kappa (s_D - s)`,
#' `X = -(1 - s_D) L`; finite `sigma_M`, `kappa` only:
#' `y = (L - 1/sigma_M) eps_D/(1 - epsilon/sigma_M) - s`, `X = s_D - s`;
#' finite `sigma_M` with `epsilon_F` estimated has no linear form (error).
#' `vcov` is the HC1 or cluster variance of this regression on its transformed
#' scale; `residuals`, `fitted` and `ssr` are on the margin scale for both
#' methods. The linear form is exact without noise; when `L` is a regressor
#' (both estimated, or `epsilon_F` only) it is inconsistent with noisy margins
#' (errors in variables).
#'
#' **Identification requirements.**
#' 1. Margins must be observed: marginal cost must be known from outside.
#'    Identification from prices and quantities alone needs demand rotation
#'    (Bresnahan 1982; Lau 1982) and is not in this version.
#' 2. `epsilon` must be known; changing it changes the estimates.
#' 3. Variation: with `epsilon` known, `(kappa, epsilon_F)` are
#'    identified by either variation of `s/s_D` (in a sample with some
#'    `s_D < 1`) or variation of `s_D` across periods (with some `s < s_D`);
#'    one is enough. Identification fails without either, and in a knife-edge
#'    case where the two offset exactly.
#' 4. A fringe and a group: `epsilon_F` is not identified when `s_D = 1` in
#'    every observation, `kappa` not when `s = s_D` in every observation (both
#'    are errors). In the differentiated model the fringe response is scaled by
#'    `(sigma_M - epsilon)/(sigma_M + epsilon_F)`, so `epsilon_F` is weakly
#'    identified near `sigma_M = epsilon`: at `sigma_M = 3` its standard error
#'    is about 4 times its homogeneous value in the package's simulation
#'    designs (simulation). The function warns when the reciprocal
#'    condition number of the column-scaled Jacobian at the estimate (`rcond`)
#'    is below 1e-8.
#' 5. The error must be measurement error of the margin, independent of the
#'    shares; then NLS is consistent. If cost is mismeasured by a shock that
#'    providers observe, shares are endogenous and instruments are needed.
#'
#' The rank check is applied, before estimation, to the column-scaled regressor
#' matrix `X` of the linear form when one exists, and otherwise to the
#' column-scaled Jacobian at the start values.
#'
#' A conduct parameter measures the marginal response of rivals that
#' rationalises the observed margins; it is not a test of collusion (Corts
#' 1999). Margins by provider are not observed for the token market, so the
#' function is tested on simulated data only and no estimate of conduct is
#' reported from data.
#'
#' @param L Observed Lerner indices (margins).
#' @param s Shares of the providers (`0 < s <= s_D`).
#' @param s_D Share of the strategic group in the observation's period
#'   (`s_D <= 1`).
#' @param epsilon Known own-price elasticity of market demand (positive).
#' @param sigma_M Known elasticity of substitution: `Inf` (homogeneous good) or
#'   a number above `max(epsilon, 1)`.
#' @param kappa Fixed conduct parameter, or `NULL` to estimate it.
#' @param epsilon_F Fixed fringe supply elasticity, or `NULL` to estimate it.
#' @param cluster Optional cluster identifier (for example the period).
#' @param method `"nls"` (default) or `"linear"`.
#' @param start Optional start values (used only when no linear form exists).
#' @return A list of class `c("mkt_conduct", "ie_fit")` with `coefficients`,
#'   `vcov`, `vcov_type` (`"HC1"` or `"cluster"`), `residuals`, `fitted`,
#'   `nobs`, `df.residual`, `ssr`, `converged`, `iterations`, `method`,
#'   `model` (`"homogeneous"` or `"ab"`), `fixed`, `start`, `in_bounds`,
#'   `rcond` and `call`.
#' @references Bresnahan, T. F. (1982). The oligopoly solution concept is
#'   identified. Economics Letters 10, 87-92.
#'   Corts, K. S. (1999). Conduct parameters and the measurement of market
#'   power. Journal of Econometrics 88, 227-250.
#'   Lau, L. J. (1982). On identifying the degree of competitiveness from
#'   industry price and output data. Economics Letters 10, 93-99.
#' @family mkt
#' @examples
#' # Simulated data with known truth kappa = 0.3, epsilon_F = 2 (simulation)
#' d <- mkt_sim(n_periods = 50, seed = 1)
#' fit <- mkt_conduct(d$L_obs, d$s, d$s_D, epsilon = 1.2, cluster = d$period)
#' fit
#' @export
mkt_conduct <- function(L, s, s_D, epsilon, sigma_M = Inf, kappa = NULL, epsilon_F = NULL,
                        cluster = NULL, method = c("nls", "linear"), start = NULL) {
  cl <- match.call()
  method <- match.arg(method)
  .mkt_num(L, "L", len = NULL)
  n <- length(L)
  .mkt_num(s, "s", len = n)
  .mkt_num(s_D, "s_D", len = n)
  if (any(s <= 0) || any(s > s_D + .mkt_tol) || any(s_D > 1 + .mkt_tol)) {
    .mkt_stop("Shares must satisfy 0 < s <= s_D <= 1.")
  }
  .mkt_num(epsilon, "epsilon")
  if (epsilon <= 0) .mkt_stop("'epsilon' must be positive.")
  .mkt_num(sigma_M, "sigma_M", allow_inf = TRUE)
  if (is.finite(sigma_M) && !(sigma_M > max(epsilon, 1))) {
    .mkt_stop("'sigma_M' must be Inf or larger than max(epsilon, 1).")
  }
  if (!is.null(kappa)) .mkt_num(kappa, "kappa")
  if (!is.null(epsilon_F)) {
    .mkt_num(epsilon_F, "epsilon_F")
    if (epsilon_F < 0) .mkt_stop("A fixed 'epsilon_F' must be >= 0.")
  }
  est <- c(kappa = is.null(kappa), epsilon_F = is.null(epsilon_F))
  k <- sum(est)
  if (k == 0L) .mkt_stop("At least one of 'kappa' and 'epsilon_F' must be NULL (estimated).")
  if (n <= k) .mkt_stop("The number of observations must exceed the number of estimated parameters.")
  if (!is.null(cluster) && (length(cluster) != n || anyNA(cluster))) {
    .mkt_stop("'cluster' must have one value per observation and no NA.")
  }
  if (!is.null(start)) {
    .mkt_num(start, "start", len = k)
    names(start) <- names(est)[est]
  }
  homog <- is.infinite(sigma_M)
  lin_ok <- homog || !est[["epsilon_F"]]
  if (method == "linear" && !lin_ok) {
    .mkt_stop("method = \"linear\": there is no linear form when sigma_M is finite and epsilon_F ",
              "is estimated; use method = \"nls\".")
  }
  ## identification errors (2.2, P-M9), before estimation
  if (est[["epsilon_F"]] && all(abs(1 - s_D) <= .mkt_tol)) {
    .mkt_stop("epsilon_F is not identified: no fringe in the sample (s_D = 1 in every observation).")
  }
  if (est[["kappa"]] && all(abs(s_D - s) <= .mkt_tol)) {
    .mkt_stop("kappa is not identified: one strategic provider in every period (s = s_D in every observation).")
  }
  full <- function(th) {
    v <- c(if (is.null(kappa)) NA_real_ else kappa, if (is.null(epsilon_F)) NA_real_ else epsilon_F)
    v[est] <- th
    v
  }
  fm <- function(th) .mkt_f(full(th), s, s_D, epsilon, sigma_M)
  jm <- function(th) .mkt_jac(full(th), s, s_D, epsilon, sigma_M)[, est, drop = FALSE]
  ## linear form (3.5, table)
  lin <- NULL
  if (lin_ok) {
    if (homog && all(est)) {
      y <- epsilon * L - s
      X <- cbind(kappa = s_D - s, epsilon_F = -(1 - s_D) * L)
    } else if (est[["kappa"]]) {
      eD <- .mkt_eps_D(epsilon_F, s_D, epsilon, sigma_M)
      y <- if (homog) L * eD - s else (L - 1 / sigma_M) * eD / (1 - epsilon / sigma_M) - s
      X <- cbind(kappa = s_D - s)
    } else {
      y <- epsilon * L - s - kappa * (s_D - s)
      X <- cbind(epsilon_F = -(1 - s_D) * L)
    }
    lin <- list(X = X, y = y)
  }
  th_start <- if (!is.null(start)) start else c(kappa = 0.5, epsilon_F = 1)[est]
  ## rank check (v1.0, closure check N-M2)
  rk <- .mkt_rank_info(if (lin_ok) lin$X else jm(th_start))
  if (rk[["rank"]] < k) {
    .mkt_stop("not identified: the sample has neither variation of s/s_D nor variation of s_D ",
              "(rank ", rk[["rank"]], " of ", k, ").")
  }
  if (lin_ok) {
    b <- drop(solve(crossprod(lin$X), crossprod(lin$X, lin$y)))
    names(b) <- colnames(lin$X)
    lin$b <- b
  }
  if (method == "linear") {
    th <- lin$b
    th0 <- th
    V <- .mkt_sandwich(lin$X, drop(lin$y - lin$X %*% th), cluster, k)
    conv <- TRUE
    iters <- 0L
  } else {
    th0 <- if (lin_ok) lin$b else th_start
    names(th0) <- names(est)[est]
    o <- stats::optim(th0, function(t) sum((L - fm(t))^2), method = "BFGS",
                      control = list(reltol = 1e-15, maxit = 1000))
    th <- o$par
    conv <- FALSE
    iters <- 0L
    for (it in 1:50) {
      J <- jm(th)
      step <- tryCatch(drop(solve(crossprod(J), crossprod(J, L - fm(th)))),
                       error = function(e) NULL)
      iters <- it
      if (is.null(step) || anyNA(step)) break
      th <- th + step
      if (max(abs(step)) < 1e-12) {
        conv <- TRUE
        break
      }
    }
    names(th) <- names(est)[est]
    V <- .mkt_sandwich(jm(th), L - fm(th), cluster, k)
  }
  names(th) <- names(est)[est]
  dimnames(V) <- list(names(th), names(th))
  fitted <- fm(th)
  res <- L - fitted
  rc <- .mkt_rank_info(jm(th))[["rcond"]]
  inb <- TRUE
  if (est[["kappa"]]) inb <- inb && th[["kappa"]] >= 0 && th[["kappa"]] <= 1
  if (est[["epsilon_F"]]) inb <- inb && th[["epsilon_F"]] >= 0
  if (!inb) {
    .mkt_warn("mkt_conduct(): the estimate lies outside 0 <= kappa <= 1, epsilon_F >= 0; ",
              "this is evidence against the model (the estimator is unconstrained).")
  }
  if (rc < 1e-8) {
    .mkt_warn("mkt_conduct(): weak identification: the reciprocal condition number of the ",
              "column-scaled Jacobian at the estimate is ", format(rc, digits = 3), " (< 1e-8).")
  }
  fixed <- list(epsilon = epsilon, sigma_M = sigma_M)
  if (!est[["kappa"]]) fixed$kappa <- kappa
  if (!est[["epsilon_F"]]) fixed$epsilon_F <- epsilon_F
  structure(list(coefficients = th, vcov = V,
                 vcov_type = if (is.null(cluster)) "HC1" else "cluster",
                 residuals = res, fitted = fitted, nobs = n, df.residual = n - k,
                 ssr = sum(res^2), converged = conv, iterations = iters, method = method,
                 model = if (homog) "homogeneous" else "ab", fixed = fixed, start = th0,
                 in_bounds = inb, rcond = rc, call = cl),
            class = c("mkt_conduct", "ie_fit"))
}

#' @export
print.mkt_conduct <- function(x, digits = 6, ...) .ie_wrap_print(x, function() {
  cat("Conduct estimation (", x$method, ", ", x$model, " model; ", x$nobs, " observations)\n", sep = "")
  fx <- x$fixed
  cat("  fixed: ", paste(names(fx), vapply(fx, format, ""), sep = " = ", collapse = ", "), "\n", sep = "")
  se <- sqrt(diag(x$vcov))
  tab <- data.frame(estimate = x$coefficients, std.error = se, row.names = names(x$coefficients))
  print(tab, digits = digits)
  cat("  variance: ", x$vcov_type, if (x$method == "linear") " (linear regression, transformed scale)", "\n", sep = "")
  cat("  ssr (margin scale) = ", format(x$ssr, digits = digits), "; converged = ", x$converged,
      "; in_bounds = ", x$in_bounds, "; rcond = ", format(x$rcond, digits = 3), "\n", sep = "")
  cat("  A Wald test of kappa = 0 is one-sided (boundary). Not a test of collusion.\n")
  invisible(x)
})

## ===========================================================================
## mkt_passthrough
## ===========================================================================

#' Cost pass-through
#'
#' Pass-through of marginal cost into prices.
#'
#' * `"ab"`: differentiated model of [mkt_lerner_ab()] with `epsilon_F = 0` at
#'   an **unconstrained** equilibrium. With `g_i = -ln(1 - L_i)`,
#'   `Gamma_ik = [(1/epsilon - 1/sigma_M)/(1 - L_i)] {(1 - kappa)(1 - sigma_M)
#'   s_i (1{i=k} - s_k) + kappa (1 - sigma_M) s_k (1{k strategic} - s_D)}` for
#'   strategic rows (0 for fringe rows), and
#'   `rate = d ln P/d ln c' = (I - Gamma)^(-1)`; rows of `rate` sum to one.
#'   `index_k = sum_i s_i rate_ik` is the effect on the CES price index. The
#'   `L_i` are uncapped (`L_max` does not apply); the function stops if a
#'   strategic `L_i >= 1` (possible only when `epsilon < 1`). With
#'   `kappa = 0` and `sigma_M > max(epsilon, 1)` every element of `rate` lies
#'   in the unit interval and the eigenvalues of `Gamma` are real and
#'   non-positive; otherwise this is not guaranteed and the function
#'   warns. Capacity-bound providers are outside this formula.
#' * `"constant_elasticity"`: `P = c/(1 - L)` with `L` fixed, so
#'   `dP/dc = 1/(1 - L)` and the log pass-through is one.
#' * `"linear"`: symmetric linear Cournot, `P = (d0 + sum c_i)/(N + 1)`: a
#'   common cost change passes through at `N/(N + 1)`, one provider's cost at
#'   `1/(N + 1)`. The price formula holds only when every provider is active.
#'
#' At the illustrative calibration shares with `sigma_M = 3` (calibration) own
#' pass-through ranges from 0.83 (largest provider) to 0.97 (calibration
#' outputs).
#'
#' @param model `"ab"`, `"constant_elasticity"` or `"linear"`.
#' @param s Revenue shares (`"ab"`), summing to one within 1e-8.
#' @param strategic Logical vector of strategic rows; `NULL` means every row
#'   is strategic.
#' @param epsilon Own-price elasticity of market demand (positive).
#' @param sigma_M Elasticity of substitution (finite, `> 1`).
#' @param kappa Conduct parameter in the unit interval.
#' @param L Lerner index (`"constant_elasticity"`), `0 <= L < 1`.
#' @param N Number of providers (`"linear"`).
#' @return A list of class `c("mkt_passthrough", "list")`. For `"ab"`: `rate`
#'   (matrix `d ln P_i/d ln c_k`), `Gamma`, `own = diag(rate)`, `index` and
#'   `spectral_radius` of `Gamma`, plus `L`. For the other models:
#'   `rate_common` and `rate_own` (absolute pass-through `dP/dc`).
#' @family mkt
#' @examples
#' # Illustrative calibration shares (calibration)
#' s0 <- c(0.47, 0.27, 0.12, 0.04, 0.10)
#' pt <- mkt_passthrough("ab", s = s0, strategic = c(TRUE, TRUE, TRUE, TRUE, FALSE),
#'                       epsilon = 1 / (1 - 0.42), sigma_M = 3)
#' pt$own
#' mkt_passthrough("linear", N = 4)$rate_common
#' @export
mkt_passthrough <- function(model = c("ab", "constant_elasticity", "linear"),
                            s = NULL, strategic = NULL, epsilon = NULL, sigma_M = NULL, kappa = 0,
                            L = NULL, N = NULL) {
  model <- match.arg(model)
  if (model == "constant_elasticity") {
    if (is.null(L)) .mkt_stop("model = \"constant_elasticity\" needs 'L'.")
    .mkt_num(L, "L", len = NULL)
    if (any(L < 0) || any(L >= 1)) .mkt_stop("'L' must satisfy 0 <= L < 1.")
    r <- 1 / (1 - L)
    return(structure(list(model = model, rate_common = r, rate_own = r, rate_log = rep(1, length(L))),
                     class = c("mkt_passthrough", "list")))
  }
  if (model == "linear") {
    if (is.null(N)) .mkt_stop("model = \"linear\" needs 'N'.")
    .mkt_whole(N, "N")
    return(structure(list(model = model, rate_common = N / (N + 1), rate_own = 1 / (N + 1), N = N),
                     class = c("mkt_passthrough", "list")))
  }
  if (is.null(s) || is.null(epsilon) || is.null(sigma_M)) {
    .mkt_stop("model = \"ab\" needs 's', 'epsilon' and 'sigma_M'.")
  }
  .mkt_num(s, "s", len = NULL)
  n <- length(s)
  if (any(s < 0) || abs(sum(s) - 1) > 1e-8) {
    .mkt_stop("model = \"ab\": 's' must be revenue shares >= 0 that sum to one (within 1e-8).")
  }
  if (is.null(strategic)) strategic <- rep(TRUE, n)
  .mkt_logical(strategic, "strategic", n)
  .mkt_num(epsilon, "epsilon")
  if (epsilon <= 0) .mkt_stop("'epsilon' must be positive.")
  .mkt_num(sigma_M, "sigma_M")
  if (sigma_M <= 1) .mkt_stop("model = \"ab\" needs a finite sigma_M > 1.")
  .mkt_num(kappa, "kappa")
  if (kappa < 0 || kappa > 1) .mkt_stop("'kappa' must lie between 0 and 1.")
  Lv <- .mkt_lerner_core(s, strategic, epsilon, sigma_M, kappa, 0)
  if (any(Lv[strategic] >= 1)) {
    .mkt_stop("pass-through undefined: some L_i >= 1, possible only when epsilon < 1 (rows ",
              paste(which(strategic & Lv >= 1), collapse = ", "), ").")
  }
  if (sigma_M <= epsilon || kappa > 0) {
    .mkt_warn("mkt_passthrough(): sigma_M <= epsilon or kappa > 0, so the sign results ",
              "(elements in [0, 1], real non-positive eigenvalues) are not guaranteed.")
  }
  SD <- sum(s[strategic])
  ds <- (1 - sigma_M) * (diag(s, n) - s %o% s)
  dSD <- (1 - sigma_M) * s * (as.numeric(strategic) - SD)
  dst <- (1 - kappa) * ds + kappa * matrix(dSD, n, n, byrow = TRUE)
  G <- ((1 / epsilon - 1 / sigma_M) / (1 - Lv)) * dst
  G[!strategic, ] <- 0
  rate <- solve(diag(n) - G)
  structure(list(model = model, rate = rate, Gamma = G, own = diag(rate),
                 index = drop(s %*% rate), spectral_radius = max(Mod(eigen(G, only.values = TRUE)$values)),
                 L = Lv),
            class = c("mkt_passthrough", "list"))
}

#' @export
print.mkt_passthrough <- function(x, digits = 6, ...) .ie_wrap_print(x, function() {
  cat("Cost pass-through, model \"", x$model, "\"\n", sep = "")
  if (x$model == "ab") {
    cat("  own pass-through (d ln P_i / d ln c_i): ", paste(format(x$own, digits = digits), collapse = " "), "\n", sep = "")
    cat("  effect on the CES price index:          ", paste(format(x$index, digits = digits), collapse = " "), "\n", sep = "")
    cat("  spectral radius of Gamma: ", format(x$spectral_radius, digits = digits), "\n", sep = "")
  } else {
    cat("  common-cost dP/dc: ", paste(format(x$rate_common, digits = digits), collapse = " "), "\n", sep = "")
    cat("  own-cost dP/dc_i:  ", paste(format(x$rate_own, digits = digits), collapse = " "), "\n", sep = "")
    if (x$model == "linear") cat("  (holds only when every provider is active)\n")
  }
  invisible(x)
})

## ===========================================================================
## mkt_sim
## ===========================================================================

#' Simulate a dominant group with a fringe (known conduct and fringe elasticity)
#'
#' Each period is one homogeneous-good market with `N` strategic providers and
#' a competitive fringe. Draw order (fixed, so that results are
#' reproducible): `ratio <- runif(n_periods, fringe_ratio[1],
#' fringe_ratio[2])` (fringe scale `B_F/B`), then log cost shocks
#' `matrix(rnorm(n_periods * N, 0, sd_c), n_periods, N)`, then margin
#' measurement errors `matrix(rnorm(n_periods * N, 0, sd_e), n_periods, N)`.
#' Costs are `c_i = c_bar_i exp(lc)`. With `s_D(P) = 1 - ratio P^(epsilon +
#' epsilon_F)` the price is the root of
#' `Upsilon(P) = s_D(P) [1 + (N - 1) kappa] - [epsilon + (1 - s_D) epsilon_F]
#' sum_i (1 - c_i/P)` on `(max c_i, ratio^(-1/(epsilon + epsilon_F)))`, found
#' by `stats::uniroot(tol = 1e-14)` with the lower end multiplied by
#' `1 + 1e-10` and the upper end by `1 - 1e-12`. Then `L_i = 1 - c_i/P`,
#' `s_i = [L_i (epsilon + (1 - s_D) epsilon_F) - kappa s_D]/(1 - kappa)`,
#' `T = B P^(-epsilon)` and `L_obs = L_i + e`.
#'
#' `Upsilon` is strictly decreasing, so each period has at most one root; the
#' function stops, naming the period, if there is no root or if the root
#' implies a non-positive share (not an interior equilibrium; possible
#' only when `kappa > 0`). With the defaults and `seed = 1` the data have 600
#' rows, `P` in `[1.3134, 1.6057]` and `s_D` in `[0.7057, 0.9060]`
#' (simulation). The generating values are simulation inputs, not estimates.
#' With `seed`, the caller's random-number state is restored on exit.
#'
#' @param n_periods Number of periods (markets).
#' @param N Number of strategic providers.
#' @param kappa Conduct parameter, `0 <= kappa < 1`.
#' @param epsilon_F Fringe supply elasticity (`>= 0`).
#' @param epsilon Own-price elasticity of market demand (positive).
#' @param c_bar Baseline marginal costs, length `N`.
#' @param sd_c Standard deviation of log cost shocks.
#' @param fringe_ratio Range `c(lower, upper)` of the fringe scale `B_F/B`.
#' @param sd_e Standard deviation of the margin measurement error.
#' @param B Demand shifter.
#' @param seed Optional seed.
#' @return A data frame of class `c("mkt_sim", "data.frame")` with columns
#'   `period`, `provider`, `P`, `c`, `s`, `s_D`, `T`, `L`, `L_obs`, ordered by
#'   period, then provider. Attribute `truth`: the generating parameters.
#' @family mkt
#' @examples
#' # Simulation with the default generating values (simulation inputs)
#' d <- mkt_sim(n_periods = 20, seed = 1)
#' head(d)
#' @export
mkt_sim <- function(n_periods = 200, N = 3, kappa = 0.3, epsilon_F = 2, epsilon = 1.2,
                    c_bar = c(1.00, 1.04, 1.08), sd_c = 0.02, fringe_ratio = c(0.02, 0.12),
                    sd_e = 0.01, B = 1, seed = NULL) {
  .mkt_whole(n_periods, "n_periods")
  .mkt_whole(N, "N")
  if (length(n_periods) != 1L || length(N) != 1L) .mkt_stop("'n_periods' and 'N' must be scalars.")
  .mkt_num(c_bar, "c_bar", len = NULL)
  if (length(c_bar) != N) .mkt_stop("length(c_bar) must equal N.")
  if (any(c_bar <= 0)) .mkt_stop("'c_bar' must be positive.")
  .mkt_num(kappa, "kappa")
  if (kappa < 0 || kappa >= 1) .mkt_stop("'kappa' must satisfy 0 <= kappa < 1.")
  .mkt_num(epsilon, "epsilon")
  if (epsilon <= 0) .mkt_stop("'epsilon' must be positive.")
  .mkt_num(epsilon_F, "epsilon_F")
  if (epsilon_F < 0) .mkt_stop("'epsilon_F' must be >= 0.")
  .mkt_num(fringe_ratio, "fringe_ratio", len = 2L)
  if (!(fringe_ratio[1] > 0 && fringe_ratio[1] <= fringe_ratio[2])) {
    .mkt_stop("'fringe_ratio' must satisfy 0 < fringe_ratio[1] <= fringe_ratio[2].")
  }
  .mkt_num(sd_c, "sd_c")
  .mkt_num(sd_e, "sd_e")
  if (sd_c < 0 || sd_e < 0) .mkt_stop("'sd_c' and 'sd_e' must be >= 0.")
  .mkt_num(B, "B")
  if (B <= 0) .mkt_stop("'B' must be positive.")
  if (!is.null(seed)) .mkt_num(seed, "seed")
  M <- as.integer(round(n_periods))
  N <- as.integer(round(N))
  dr <- .mkt_with_seed(seed, {
    ratio <- stats::runif(M, fringe_ratio[1], fringe_ratio[2])
    lc <- matrix(stats::rnorm(M * N, 0, sd_c), M, N)
    e <- matrix(stats::rnorm(M * N, 0, sd_e), M, N)
    list(ratio = ratio, lc = lc, e = e)
  })
  nr <- M * N
  P <- cc <- s <- sD <- Tt <- L <- Lobs <- numeric(nr)
  for (m in seq_len(M)) {
    cm <- c_bar * exp(dr$lc[m, ])
    r <- .mkt_sim_period(cm, dr$ratio[m], kappa, epsilon, epsilon_F)
    if (!r$root) {
      .mkt_stop("mkt_sim(): period ", m, ": no root of the excess function (Upsilon(max c_i) = ",
                format(r$Upsilon_lo, digits = 6), " <= 0).")
    }
    if (any(r$s <= 0)) {
      .mkt_stop("mkt_sim(): period ", m, ": the root P = ", format(r$P, digits = 10),
                " implies a non-positive share (s = ", paste(format(r$s, digits = 6), collapse = ", "),
                "); it is not an interior equilibrium.")
    }
    idx <- (m - 1L) * N + seq_len(N)
    P[idx] <- r$P
    cc[idx] <- cm
    s[idx] <- r$s
    sD[idx] <- r$s_D
    Tt[idx] <- B * r$P^(-epsilon)
    L[idx] <- r$L
    Lobs[idx] <- r$L + dr$e[m, ]
  }
  out <- data.frame(period = rep(seq_len(M), each = N), provider = rep(seq_len(N), M),
                    P = P, c = cc, s = s, s_D = sD, T = Tt, L = L, L_obs = Lobs)
  attr(out, "truth") <- list(n_periods = M, N = N, kappa = kappa, epsilon_F = epsilon_F,
                             epsilon = epsilon, c_bar = c_bar, sd_c = sd_c,
                             fringe_ratio = fringe_ratio, sd_e = sd_e, B = B, seed = seed)
  class(out) <- c("mkt_sim", "data.frame")
  out
}

#' @export
print.mkt_sim <- function(x, n = 6L, ...) .ie_wrap_print(x, function() {
  tr <- attr(x, "truth")
  cat("Simulated dominant group with a fringe (simulation): ", nrow(x), " rows",
      if (!is.null(tr)) paste0(", ", tr$n_periods, " periods x ", tr$N, " providers;",
                               " truth kappa = ", format(tr$kappa), ", epsilon_F = ", format(tr$epsilon_F),
                               ", epsilon = ", format(tr$epsilon)), "\n", sep = "")
  y <- x
  class(y) <- "data.frame"
  attr(y, "truth") <- NULL
  print(utils::head(y, n), ...)
  if (nrow(x) > n) cat("... ", nrow(x) - n, " more rows\n", sep = "")
  invisible(x)
})

## ===========================================================================
## mkt_truth
## ===========================================================================

#' Generating values, benchmark and claims of the market-structure layer
#'
#' Returns the generating values of [mkt_sim()], the teaching benchmark of
#' [mkt_cournot()], the calibration values used in the tests, and the
#' known-false claims that no output of this layer may reproduce.
#'
#' @return A list of class `c("mkt_truth", "list")` with elements
#'   * `sim`: default generating values of [mkt_sim()] (simulation inputs):
#'     `kappa = 0.3`, `epsilon_F = 2`, `epsilon = 1.2`, `c_bar`, `sd_c`,
#'     `fringe_ratio`, `sd_e`, `n_periods`, `N`, `B`;
#'   * `benchmark`: the linear benchmark at `d0 = 5`, `d1 = 0.4`, `c = 0.5`,
#'     `N = 4` with `P = 1.4`, `T = 9`, `L = 0.643`, `DWL_share = 0.04`
#'     (calibration output of a teaching benchmark; not a market price) and the
#'     full row in `outputs`;
#'   * `calibration`: HHI values on both bases and three fringe treatments,
#'     the ratio of the two indices, and the Lerner rows with `epsilon_F = 0`
#'     (manifest) and `epsilon_F = Inf` (robustness case), with their
#'     revenue-weighted means and implied marginal costs (calibration);
#'   * `not_reproduced`: a data frame with columns `claim`, `source` and
#'     `what_the_formulas_give`.
#' @family mkt
#' @examples
#' tr <- mkt_truth()
#' tr$sim$kappa
#' tr$not_reproduced$claim
#' @export
mkt_truth <- function() {
  cal <- .mkt_cal()
  bm <- mkt_cournot(5, 0.4, 0.5, 4)
  bm_row <- bm
  class(bm_row) <- "data.frame"
  attr(bm_row, "demand") <- NULL
  attr(bm_row, "status") <- NULL
  fr <- !cal$strategic
  h <- function(x, b, fa) as.numeric(mkt_hhi(x, b, fringe = fr, fringe_as = fa))
  Pv <- cal$price
  tk <- cal$tokens
  hfac <- sum((tk^2 / sum(tk^2)) * (Pv / sum(tk * Pv))^2)
  L0 <- mkt_lerner_ab(cal$s0, cal$strategic, cal$epsilon, cal$sigma_M)
  Linf <- mkt_lerner_ab(cal$s0, cal$strategic, cal$epsilon, cal$sigma_M, epsilon_F = Inf)
  lerner <- data.frame(epsilon_F = c(0, Inf),
                       L1 = c(L0[1], Linf[1]), L2 = c(L0[2], Linf[2]),
                       L3 = c(L0[3], Linf[3]), L4 = c(L0[4], Linf[4]),
                       mean_L = c(sum(cal$s0 * L0), sum(cal$s0 * Linf)),
                       row = c("manifest", "robustness (epsilon_F = Inf)"),
                       stringsAsFactors = FALSE)
  not_rep <- data.frame(
    claim = c("The market has N = 4 symmetric providers.",
              "The equilibrium token price is P* = $1.40.",
              "Market power plus compute scarcity costs 26-31% of welfare.",
              "The Cournot loss is 18%."),
    source = c("CompEcon draft section 3; March concept paper",
               "CompEcon draft section 11; manifest lin_P",
               "March concept paper (concept_v1_text.md, lines 125 and 297): an 18% Cournot loss plus scarcity premia of 8-13%",
               "March concept paper, Table 1"),
    what_the_formulas_give = c(
      "A teaching benchmark (mkt_cournot(), status 'teaching benchmark'); the calibration has four asymmetric strategic rows and a fringe, which are scenario values.",
      "1.40 is the output of the linear benchmark at d0 = 5, d1 = 0.4, c = 0.5, N = 4 (calibration output at arbitrary demand parameters), not a price of tokens.",
      "No formula returns it. The linear benchmark gives 4.0% from market power (N = 4) plus 3.84% from a 10% capacity shortfall = 7.84% of first-best welfare (calibration output).",
      "1/(N + 1)^2 = 4% at N = 4; 18% would need N = 1.357 (calibration output)."),
    stringsAsFactors = FALSE)
  structure(list(
    sim = list(kappa = 0.3, epsilon_F = 2, epsilon = 1.2, c_bar = c(1.00, 1.04, 1.08),
               sd_c = 0.02, fringe_ratio = c(0.02, 0.12), sd_e = 0.01,
               n_periods = 200, N = 3, B = 1, label = "simulation inputs"),
    benchmark = list(d0 = 5, d1 = 0.4, c = 0.5, N = 4, P = bm$P, T = bm$T, L = bm$L,
                     DWL_share = bm$DWL_share, outputs = bm_row,
                     label = "calibration output of a teaching benchmark; not a market price"),
    calibration = list(
      hhi = c(revenue_one = h(cal$s0, "revenue", "one"), tokens_one = h(tk, "tokens", "one"),
              revenue_atomistic = h(cal$s0, "revenue", "atomistic"),
              tokens_atomistic = h(tk, "tokens", "atomistic"),
              revenue_drop = h(cal$s0, "revenue", "drop"), tokens_drop = h(tk, "tokens", "drop")),
      hhi_ratio = hfac,
      lerner = lerner,
      implied_c = rbind(epsilon_F_0 = Pv * (1 - L0), epsilon_F_Inf = Pv * (1 - Linf)),
      epsilon_F_Inf = list(L = Linf, mean_L = sum(cal$s0 * Linf), implied_c = Pv * (1 - Linf)),
      inputs = cal,
      label = "calibration"),
    not_reproduced = not_rep),
    class = c("mkt_truth", "list"))
}

#' @export
print.mkt_truth <- function(x, ...) .ie_wrap_print(x, function() {
  cat("Market-structure layer: generating values and claims (mkt_truth)\n")
  cat("  sim (simulation inputs): kappa = ", format(x$sim$kappa), ", epsilon_F = ", format(x$sim$epsilon_F),
      ", epsilon = ", format(x$sim$epsilon), "\n", sep = "")
  cat("  benchmark (", x$benchmark$label, "): P = ", format(x$benchmark$P), ", L = ",
      format(x$benchmark$L, digits = 4), ", DWL share = ", format(x$benchmark$DWL_share), "\n", sep = "")
  cat("  calibration: HHI (revenue, fringe as one seller) = ",
      format(x$calibration$hhi[["revenue_one"]], digits = 4), "\n", sep = "")
  cat("  claims not to reproduce:\n")
  for (cl in x$not_reproduced$claim) cat("    - ", cl, "\n", sep = "")
  invisible(x)
})

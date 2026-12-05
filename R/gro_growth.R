# gro_ layer: token-augmented growth (construct C9 of the concept paper, built
# on the CES of construct C3).
# Specification: GRO v1.1 (in force from 4 Dec 2026; v1.0 frozen at G1/G2,
# 2 Dec 2026), sections 1 to 5, propositions P-R1 to P-R13, test points TP-R01
# to TP-R27. v1.1 adopts the knife-edge row (Theta = 1 under sigma_HT < 1) that
# this code implemented as a recorded deviation from v1.0.
# Base R and stats only: the RK4 solver is written here, with no ODE package.
# Every number in the examples is a test value of the spec [cal], not data.
# D-10: no growth number produced here is an estimate, a forecast or a
# prediction; it is an analytic result on labelled inputs [arith] or a
# simulation output [sim].

## ---- internal helpers ------------------------------------------------------

.gro_stop <- function(...) stop(paste0(...), call. = FALSE)

.gro_par_names <- c("alpha_K", "a", "sigma_HT", "s_K", "delta_K", "s_c", "s_Z",
                    "chi_u", "varsigma", "nu_A", "zeta", "A_Z", "g_H", "g_E",
                    "g_T", "g_chi", "g_zeta", "g_KcZ", "g_Z")
.gro_rate_names <- c("g_H", "g_E", "g_T", "g_chi", "g_zeta", "g_KcZ", "g_Z")

.gro_is_scalar <- function(x) is.numeric(x) && length(x) == 1L && !is.na(x)

.gro_flag <- function(x, name) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    .gro_stop("'", name, "' must be TRUE or FALSE.")
  }
  invisible(x)
}

# Positive (or non-negative) finite numeric setting of length one.
.gro_setting <- function(x, name, lo = 0, lo_open = TRUE) {
  ok <- .gro_is_scalar(x) && is.finite(x) && (if (lo_open) x > lo else x >= lo)
  if (!isTRUE(ok)) {
    .gro_stop("'", name, "' must be a finite number ",
              if (lo_open) ">" else ">=", " ", lo, ".")
  }
  invisible(x)
}

# Levels: numeric vectors, finite (V-R8), > 0 (or >= 0).
.gro_level <- function(x, name, zero_ok = FALSE) {
  if (!is.numeric(x) || length(x) == 0L || anyNA(x)) {
    .gro_stop("'", name, "' must be a numeric vector without NA.")
  }
  if (any(!is.finite(x))) .gro_stop("'", name, "' must be finite.")
  if (if (zero_ok) any(x < 0) else any(x <= 0)) {
    .gro_stop("'", name, "' must be ", if (zero_ok) ">= 0" else "> 0", ".")
  }
  invisible(x)
}

# Parameters: names, required entries, ranges (V-R1 to V-R3, V-R8), defaults
# (U-R3) and derived quantities (cd, r, nu_t).
.gro_par <- function(par, need = character(0), tokens = "exogenous",
                     ideas = FALSE) {
  if (!is.list(par) || (length(par) > 0L && is.null(names(par))) ||
      any(names(par) == "")) {
    .gro_stop("'par' must be a named list of parameters.")
  }
  bad <- setdiff(names(par), .gro_par_names)
  if (length(bad)) {
    .gro_stop("Unknown parameter name(s) in 'par': ",
              paste(bad, collapse = ", "), ".")
  }
  if (anyDuplicated(names(par))) .gro_stop("Duplicated names in 'par'.")
  for (nm in names(par)) {
    if (!.gro_is_scalar(par[[nm]])) {
      .gro_stop("'par$", nm, "' must be a single number.")
    }
  }
  cap <- identical(tokens, "capital")
  if (cap) {
    miss <- setdiff(c("s_c", "chi_u"), names(par))
    if (length(miss)) {
      .gro_stop("the capital regime needs ",
                paste0("par$", miss, collapse = " and "), ".")
    }
  }
  if (ideas) need <- c(need, "varsigma", "nu_A", "zeta", if (cap) "s_Z")
  miss <- setdiff(unique(need), names(par))
  if (length(miss)) {
    .gro_stop("Missing parameter(s) in 'par': ",
              paste(miss, collapse = ", "), ".")
  }
  for (nm in intersect(names(par), .gro_rate_names)) {
    if (!is.finite(par[[nm]])) {
      .gro_stop("the growth rate par$", nm, " must be finite.")
    }
  }
  if (!is.null(par$varsigma) && is.finite(par$varsigma) && par$varsigma >= 1) {
    .gro_stop("varsigma >= 1 (Romer's linear form or stronger) is ",
              "outside the semi-endogenous model.")
  }
  rng <- function(nm, ok, txt) {
    if (!is.null(par[[nm]]) && !isTRUE(ok(par[[nm]]))) {
      .gro_stop(txt, "par$", nm, " must be ", attr(ok, "lab"), ".")
    }
  }
  lab <- function(f, l) structure(f, lab = l)
  rng("a", lab(function(x) x > 0 && x < 1, "in (0, 1)"), "")
  rng("alpha_K", lab(function(x) x >= 0 && x < 1, "in the interval 0 <= alpha_K < 1"),
      "")
  rng("sigma_HT", lab(function(x) is.finite(x) && x > 0,
                      "a finite number > 0"), "")
  rng("s_c", lab(function(x) x > 0 && x < 1, "in (0, 1)"), "")
  rng("chi_u", lab(function(x) is.finite(x) && x > 0, "a finite number > 0"),
      "")
  rng("s_K", lab(function(x) x > 0 && x < 1, "in (0, 1)"), "")
  rng("delta_K", lab(function(x) is.finite(x) && x >= 0, "finite and >= 0"), "")
  rng("s_Z", lab(function(x) x >= 0 && x < 1, "in the interval 0 <= s_Z < 1"), "")
  rng("varsigma", lab(function(x) is.finite(x), "finite"), "")
  rng("nu_A", lab(function(x) is.finite(x) && x > 0, "a finite number > 0"), "")
  rng("zeta", lab(function(x) is.finite(x) && x >= 0, "finite and >= 0"), "")
  rng("A_Z", lab(function(x) is.finite(x) && x > 0, "a finite number > 0"), "")
  d <- list(sigma_HT = 1, A_Z = 1, s_Z = 0, g_H = 0, g_E = 0, g_T = 0, g_chi = 0,
            g_zeta = 0, g_KcZ = 0, g_Z = 0)
  p <- utils::modifyList(d, par)
  p$cd <- abs(p$sigma_HT - 1) <= 1e-12
  p$r <- if (p$cd) 0 else 1 - 1 / p$sigma_HT
  p$nu_t <- if (!is.null(p$nu_A) && !is.null(p$varsigma)) {
    p$nu_A / (1 - p$varsigma)
  } else NA_real_
  p
}

# The par list as returned to the user (without the derived entries).
.gro_par_out <- function(p) p[setdiff(names(p), c("cd", "r", "nu_t"))]

# ln X of the CES (M1), stable for every r: log1p/expm1 near r ln tph = 0,
# log-sum-exp otherwise (4.1). Vectorised.
.gro_lnX <- function(lnH, lnET, a, r) {
  d <- lnET - lnH
  if (r == 0) return(lnH + a * d)
  u <- r * d
  out <- numeric(length(u))
  sm <- abs(u) < 1
  out[sm] <- log1p(a * expm1(u[sm])) / r
  if (any(!sm)) {
    m <- pmax(0, u[!sm])
    out[!sm] <- (m + log((1 - a) * exp(-m) + a * exp(u[!sm] - m))) / r
  }
  lnH + out
}

.gro_alphaT <- function(lnH, lnET, a, r) stats::plogis(stats::qlogis(a) + r * (lnET - lnH))

# Asymptotic output elasticity of accumulated capital (4.4).
.gro_abar_inf <- function(p, cap) {
  if (!cap) return(p$alpha_K)
  if (p$cd) p$alpha_K + p$a * (1 - p$alpha_K) else if (p$sigma_HT > 1) 1 else p$alpha_K
}

# Initial levels for gro_transition (section 3, init) with defaults filled.
.gro_init <- function(init, cap, ideas, p) {
  if (!is.list(init) || is.null(names(init)) || any(names(init) == "")) {
    .gro_stop("'init' must be a named list of levels at tau = 0.")
  }
  bad <- setdiff(names(init), c("K", "H", "E", "T", "Z", "H_Z", "K_cZ"))
  if (length(bad)) {
    .gro_stop("Unknown name(s) in 'init': ", paste(bad, collapse = ", "), ".")
  }
  for (nm in names(init)) {
    x <- init[[nm]]
    if (!.gro_is_scalar(x)) .gro_stop("'init$", nm, "' must be a single number.")
    if (!is.finite(x)) .gro_stop("'init$", nm, "' must be finite.")
  }
  if (is.null(init$K) || is.null(init$H)) .gro_stop("'init' needs K and H.")
  if (is.null(init$E)) init$E <- 1
  if (cap && !is.null(init$T)) {
    .gro_stop("T is computed from K in the capital regime; do not give init$T.")
  }
  if (!cap && is.null(init$T)) .gro_stop("the exogenous regime needs init$T.")
  if (cap && !is.null(init$K_cZ)) {
    .gro_stop("init$K_cZ is computed from K in the capital regime (K_cZ = s_Z s_c K).")
  }
  for (nm in intersect(c("K", "H", "E", "T"), names(init))) {
    if (init[[nm]] <= 0) .gro_stop("'init$", nm, "' must be > 0.")
  }
  if (ideas) {
    if (is.null(init$Z) || is.null(init$H_Z)) {
      .gro_stop("With ideas = TRUE, 'init' needs Z and H_Z.")
    }
    if (!cap && is.null(init$K_cZ)) init$K_cZ <- 0
    if (init$H_Z < 0 || (!cap && init$K_cZ < 0)) {
      .gro_stop("'init$H_Z' and 'init$K_cZ' must be >= 0.")
    }
    agent <- if (cap) p$zeta * p$s_Z * p$s_c else p$zeta * init$K_cZ
    if (init$H_Z == 0 && agent == 0) {
      .gro_stop("ideas = TRUE needs a research input: R_Z(0) = 0.")
    }
  } else if (is.null(init$Z)) {
    init$Z <- 1
  }
  if (init$Z <= 0) .gro_stop("'init$Z' must be > 0.")
  init
}

# Light validation of init in gro_bgp: only presence and A_K use it.
.gro_init_bgp <- function(init) {
  if (is.null(init)) return(NULL)
  if (!is.list(init) || is.null(names(init)) || any(names(init) == "")) {
    .gro_stop("'init' must be NULL or a named list of levels at tau = 0.")
  }
  bad <- setdiff(names(init), c("K", "H", "E", "T", "Z", "H_Z", "K_cZ"))
  if (length(bad)) {
    .gro_stop("Unknown name(s) in 'init': ", paste(bad, collapse = ", "), ".")
  }
  for (nm in names(init)) {
    x <- init[[nm]]
    if (!.gro_is_scalar(x) || !is.finite(x) || x < 0) {
      .gro_stop("'init$", nm, "' must be a finite number >= 0.")
    }
  }
  init
}

# Presence of the research inputs (4.4, GR-10).
.gro_presence <- function(p, cap, ideas, init) {
  if (!ideas) return(list(hours = FALSE, agents = FALSE))
  if (is.null(init)) {
    return(list(hours = TRUE,
                agents = p$zeta > 0 && (!cap || p$s_Z * p$s_c > 0)))
  }
  list(hours = !is.null(init$H_Z) && init$H_Z > 0,
       agents = p$zeta > 0 && (if (cap) p$s_Z * p$s_c > 0 else
         (!is.null(init$K_cZ) && init$K_cZ > 0)))
}

# The growth map of 4.4 and its classification (steps 1 to 7 and the table),
# with the neutral-root rule and the knife-edge row of the GRO specification v1.1
# (slope_inf = 1 with c_inf < 0 and a continuum that ends at a root).
.gro_classify <- function(p, cap, ideas, has_hours, has_agents) {
  gmap <- function(g) {
    gR <- -Inf
    if (has_hours) gR <- max(gR, p$g_H)
    if (has_agents) gR <- max(gR, p$g_zeta + if (cap) g else p$g_KcZ)
    gZ <- if (!ideas) p$g_Z else if (gR == -Inf) 0 else p$nu_t * max(gR, 0)
    gT <- if (cap) p$g_chi + g else p$g_T
    gET <- p$g_E + gT
    gX <- if (p$cd) (1 - p$a) * p$g_H + p$a * gET else
      if (p$sigma_HT > 1) max(p$g_H, gET) else min(p$g_H, gET)
    c(gmap = gZ + p$alpha_K * g + (1 - p$alpha_K) * gX, gZ = gZ, gR = gR,
      gX = gX)
  }
  # step 5: Z unbounded (research hours only, capital regime, g_H = 0)
  Z_unb <- ideas && cap && has_hours && !has_agents && abs(p$g_H) <= 1e-14
  kinks <- numeric(0)
  if (cap && has_agents) {
    kinks <- c(kinks, -p$g_zeta)
    if (has_hours) kinks <- c(kinks, p$g_H - p$g_zeta)
  }
  if (cap && !p$cd) kinks <- c(kinks, p$g_H - p$g_E - p$g_chi)
  kinks <- sort(unique(kinks))
  m <- length(kinks)
  lo <- c(-Inf, kinks)
  hi <- c(kinks, Inf)
  roots <- numeric(0)
  rslope <- numeric(0)
  cont_int <- logical(m + 1L)
  sl <- ic <- numeric(m + 1L)
  for (i in seq_len(m + 1L)) {
    if (is.finite(lo[i]) && is.finite(hi[i])) {
      x1 <- lo[i]; x2 <- hi[i]
    } else if (is.finite(hi[i])) {
      x1 <- hi[i] - 2; x2 <- hi[i] - 1
    } else if (is.finite(lo[i])) {
      x1 <- lo[i] + 1; x2 <- lo[i] + 2
    } else {
      x1 <- 0; x2 <- 1
    }
    f1 <- gmap(x1)[["gmap"]]
    sl[i] <- (gmap(x2)[["gmap"]] - f1) / (x2 - x1)
    ic[i] <- f1 - sl[i] * x1
    if (abs(sl[i] - 1) > 1e-12) {
      g0 <- ic[i] / (1 - sl[i])
      if (g0 >= lo[i] - 1e-12 && g0 <= hi[i] + 1e-12 &&
          !any(abs(roots - g0) < 1e-12)) {
        roots <- c(roots, g0)
        rslope <- c(rslope, sl[i])
      }
    } else if (abs(ic[i]) <= 1e-14 && !Z_unb) {
      cont_int[i] <- TRUE
    }
  }
  # step 7: sign of h(g) = gmap(g) - g next to a root, read from the interval
  sgn_side <- function(i, side) {
    if (abs(sl[i] - 1) > 1e-12) return(side * sign(sl[i] - 1))
    if (abs(ic[i]) > 1e-14) return(sign(ic[i]))
    if (Z_unb) 1 else 0
  }
  rstable <- rep(FALSE, length(roots))
  for (k in seq_along(roots)) {
    g0 <- roots[k]
    iL <- max(which(lo < g0 - 1e-12 | (is.infinite(lo) & lo < 0)))
    iR <- min(which(hi > g0 + 1e-12 | (is.infinite(hi) & hi > 0)))
    sb <- sgn_side(iL, -1)
    sa <- sgn_side(iR, +1)
    rstable[k] <- if (sb > 0 && sa < 0) TRUE else
      if ((sb == 0 && sa < 0) || (sb < 0 && sa == 0)) NA else FALSE
  }
  n_stable <- sum(rstable %in% TRUE)
  n_neutral <- sum(is.na(rstable))
  s_inf <- sl[m + 1L]
  c_inf <- ic[m + 1L]
  c_zero <- abs(c_inf) <= 1e-14 && !Z_unb
  c_pos <- c_inf > 1e-14 || (abs(c_inf) <= 1e-14 && Z_unb)
  cont <- any(cont_int)
  nr <- length(roots)
  status <- if (s_inf > 1 + 1e-12) {
    if (n_stable > 0) "conditional" else if (n_neutral > 0) "undetermined" else
      "explosive_II"
  } else if (abs(s_inf - 1) <= 1e-12) {
    if (c_zero) {
      "level_dependent"
    } else if (c_pos) {
      if (n_stable > 0) "conditional" else "explosive_I"
    } else if (cont && nr >= 1L) {
      # deviation (closure check section 12): slope_inf = 1 with c_inf < 0 and
      # a continuum that ends at a root is "level_dependent", not "multiple"
      "level_dependent"
    } else if (n_stable == 1L && nr == 1L) {
      "finite"
    } else if (nr == 0L) "none" else "multiple"
  } else if (cont) {
    "level_dependent"
  } else if (n_stable == 1L && nr == 1L) {
    "finite"
  } else if (nr == 0L) "none" else "multiple"
  list(status = status, roots = roots, root_slopes = rslope,
       root_stable = rstable, continuum = cont, slope_inf = s_inf,
       c_inf = c_inf, Z_unbounded = Z_unb, gmap = gmap,
       stable = roots[rstable %in% TRUE])
}

## ---- gro_output ------------------------------------------------------------

#' Output, factor shares and the corrected wage of the growth model
#'
#' Evaluates the production block of the token-augmented growth model at
#' given levels: `Y = Z K_Y^alpha_K X^(1 - alpha_K)` with the CES composite
#' `X = ((1 - a) H^rho + a (E T)^rho)^(1/rho)`, where the CES exponent
#' `rho = 1 - 1/sigma_HT` (Cobb-Douglas when `sigma_HT` is within 1e-12 of 1).
#' The composite is computed in logs, stably for every intensity
#' (log1p/expm1 near Cobb-Douglas, log-sum-exp otherwise).
#'
#' Two token regimes (model M2): `"exogenous"` (`K_Y = K`, `T` given) and
#' `"capital"` (tokens produced from accumulated compute:
#' `K_Y = (1 - s_c) K`, `T = chi_u (1 - s_Z) s_c K`; `T` is then an output and
#' must not be given).
#'
#' The wage is the corrected marginal product of hours
#' `w = (1 - alpha_K)(1 - a) Z K_Y^alpha_K X^(1/sigma_HT - alpha_K) H^(-1/sigma_HT) = LS Y/H`.
#' The wage-level formula of an earlier draft model is known to be false and
#' is never evaluated.
#'
#' Units: `E` is in successful tasks per 10^6 tokens and `T` in tokens
#' per year, so `E T` is 10^6 times the composite `T_S` of [tpf_ces()]. With
#' `sigma_HT != 1` the weight `a` depends on these units. To set `a` from a
#' token share `alpha_T0` observed at a base intensity `tph0 = E T/H`, use
#' `a = plogis(qlogis(alpha_T0) - rho * log(tph0))`; the normalisation point
#' of [tpf_fit()] is `k0 = log(tph0) - log(1e6)`.
#'
#' @param K Capital (all capital, including compute, in the capital regime),
#'   `> 0`.
#' @param H Production hours, `> 0`.
#' @param T Tokens per year, `> 0`, in the exogenous regime; `NULL` in the
#'   capital regime.
#' @param Z Knowledge, `> 0`. Default 1.
#' @param E Efficiency (successful tasks per 10^6 tokens), `> 0`. Default 1.
#'   `K`, `H`, `T`, `Z` and `E` are recycled to a common length.
#' @param par Named list of parameters: `alpha_K` (`0 <= alpha_K < 1`), `a`
#'   (in (0, 1)), `sigma_HT` (default 1); in the capital regime also `s_c`,
#'   `chi_u` and `s_Z` (default 0). Other entries of the `gro_` parameter list
#'   (see [gro_bgp()]) are allowed and ignored. Unknown names are an error.
#' @param tokens `"exogenous"` (default) or `"capital"`.
#' @return An object of class `gro_output`: a list with `Y`, `X`, `T`, `K_Y`,
#'   `alpha_T`, `alpha_H`, `share_K` (= alpha_K), `share_T`
#'   (= (1 - alpha_K) alpha_T), `share_H` (= LS), `LS`, `w`, `MPK` (dY/dK; in
#'   the capital regime `(alpha_K + (1 - alpha_K) alpha_T) Y/K`), `MPT`,
#'   `tokens` and `par`.
#' @family gro
#' @examples
#' ## Test values (calibration): Y 4.84719403151, w 1.13666700039
#' B <- list(alpha_K = 0.33, a = 0.30, s_K = 0.20, delta_K = 0.05)
#' gro_output(K = 3, H = 2, T = 5, Z = 1.7, E = 1.2, par = B)
#' ## capital regime: T = chi_u (1 - s_Z) s_c K = 0.32
#' BC <- c(B, list(s_c = 0.10, s_Z = 0.20, chi_u = 1))
#' gro_output(K = 4, H = 1, E = 1.5, par = BC, tokens = "capital")$T
#' @export
gro_output <- function(K, H, T = NULL, Z = 1, E = 1, par,
                       tokens = c("exogenous", "capital")) {
  tokens <- match.arg(tokens)
  cap <- tokens == "capital"
  p <- .gro_par(par, need = c("alpha_K", "a"), tokens = tokens)
  if (cap && !is.null(T)) {
    .gro_stop("T is computed from K in the capital regime; set T = NULL.")
  }
  if (!cap && is.null(T)) .gro_stop("the exogenous regime needs T.")
  .gro_level(K, "K"); .gro_level(H, "H"); .gro_level(Z, "Z"); .gro_level(E, "E")
  if (!cap) .gro_level(T, "T")
  n <- max(length(K), length(H), length(Z), length(E), if (!cap) length(T) else 1L)
  K <- rep_len(K, n); H <- rep_len(H, n); Z <- rep_len(Z, n); E <- rep_len(E, n)
  lnK <- log(K)
  if (cap) {
    lnKY <- log1p(-p$s_c) + lnK
    lnT <- log(p$chi_u) + log1p(-p$s_Z) + log(p$s_c) + lnK
  } else {
    T <- rep_len(T, n)
    lnKY <- lnK
    lnT <- log(T)
  }
  lnH <- log(H)
  lnET <- log(E) + lnT
  lnX <- .gro_lnX(lnH, lnET, p$a, p$r)
  aT <- .gro_alphaT(lnH, lnET, p$a, p$r)
  aH <- stats::plogis(-(stats::qlogis(p$a) + p$r * (lnET - lnH)))
  aK <- p$alpha_K
  lnY <- log(Z) + aK * lnKY + (1 - aK) * lnX
  Y <- exp(lnY)
  w <- exp(log((1 - aK) * (1 - p$a)) + log(Z) + aK * lnKY +
             (1 / p$sigma_HT - aK) * lnX - (1 / p$sigma_HT) * lnH)
  Tv <- exp(lnT)
  out <- list(Y = Y, X = exp(lnX), T = Tv, K_Y = exp(lnKY), alpha_T = aT,
              alpha_H = aH, share_K = rep(aK, n), share_T = (1 - aK) * aT,
              share_H = (1 - aK) * aH, LS = (1 - aK) * aH, w = w,
              MPK = if (cap) (aK + (1 - aK) * aT) * Y / K else aK * Y / K,
              MPT = (1 - aK) * aT * Y / Tv, tokens = tokens,
              par = .gro_par_out(p))
  structure(out, class = c("gro_output", "list"))
}

#' @rdname gro_output
#' @param x An object of class `gro_output`.
#' @param ... Ignored.
#' @export
print.gro_output <- function(x, ...) .ie_wrap_print(x, function() {
  cat("Token-augmented output (gro_output), tokens:", x$tokens, "\n")
  f <- function(v) paste(format(v, digits = 6), collapse = " ")
  cat("  Y:", f(x$Y), "\n")
  cat("  X:", f(x$X), "  T:", f(x$T), "\n")
  cat("  shares K, T, H:", f(x$share_K[1]), f(x$share_T[1]), f(x$share_H[1]),
      if (length(x$Y) > 1L) "(first element)" else "", "\n")
  cat("  wage w (= LS Y/H):", f(x$w), "\n")
  cat("  sigma_HT =", format(x$par$sigma_HT), "\n")
  invisible(x)
})

## ---- gro_labour_share --------------------------------------------------------

#' Labour share, wage and their responses to tokens
#'
#' Returns the labour share `LS = (1 - alpha_K) alpha_H`, the corrected wage
#' and its elasticities with respect to tokens at given levels:
#' `e_wT_K = (1/sigma_HT - alpha_K) alpha_T`, the elasticity of `w` with respect
#' to tokens at given `K_Y` (in the capital regime with respect to `chi_u` at
#' given `K`, with the same value); `e_wT_KY = alpha_T/sigma_HT`, the
#' elasticity at a given K/Y; `e_LS_T = -rho alpha_T` with
#' `rho = 1 - 1/sigma_HT`; `sigma_wage_switch = 1/alpha_K`, the `sigma_HT`
#' above which tokens lower the wage at given capital; and `LS_inf`, the
#' labour share as `E T/H` grows without bound (`(1 - alpha_K)(1 - a)` if
#' `sigma_HT = 1`, `1 - alpha_K` if `sigma_HT < 1`, 0 if `sigma_HT > 1`).
#'
#' There are two thresholds, not one: the labour share falls with tokens if and
#' only if `sigma_HT > 1`, while the wage at given capital falls only if
#' `sigma_HT > 1/alpha_K`; at a given K/Y the wage rises for every `sigma_HT`
#' (a single threshold at `sigma_HT = 1` for both, as in an earlier draft
#' model, is false).
#'
#' @inheritParams gro_output
#' @return An object of class `gro_labour` with `LS`, `w`, `e_wT_K`,
#'   `e_wT_KY`, `e_LS_T`, `sigma_wage_switch`, `LS_inf`, `tokens` and `par`.
#' @family gro
#' @examples
#' B <- list(alpha_K = 0.33, a = 0.30, s_K = 0.20, delta_K = 0.05)
#' ## Test value at sigma_HT = 2 (calibration): e_wT_K 0.0724282446828
#' gro_labour_share(K = 3, H = 2, T = 5, Z = 1.7, E = 1.2,
#'                  par = c(B, list(sigma_HT = 2)))
#' @export
gro_labour_share <- function(K, H, T = NULL, Z = 1, E = 1, par,
                             tokens = c("exogenous", "capital")) {
  tokens <- match.arg(tokens)
  o <- gro_output(K = K, H = H, T = T, Z = Z, E = E, par = par, tokens = tokens)
  p <- .gro_par(par, need = c("alpha_K", "a"), tokens = tokens)
  aK <- p$alpha_K
  LS_inf <- if (p$cd) (1 - aK) * (1 - p$a) else if (p$sigma_HT < 1) 1 - aK else 0
  out <- list(LS = o$LS, w = o$w, e_wT_K = (1 / p$sigma_HT - aK) * o$alpha_T,
              e_wT_KY = o$alpha_T / p$sigma_HT, e_LS_T = -p$r * o$alpha_T + 0,
              sigma_wage_switch = if (aK > 0) 1 / aK else Inf, LS_inf = LS_inf,
              tokens = tokens, par = .gro_par_out(p))
  structure(out, class = c("gro_labour", "list"))
}

#' @rdname gro_labour_share
#' @param x An object of class `gro_labour`.
#' @param ... Ignored.
#' @export
print.gro_labour <- function(x, ...) .ie_wrap_print(x, function() {
  s <- x$par$sigma_HT
  sw <- x$sigma_wage_switch
  f <- function(v) paste(format(v, digits = 6), collapse = " ")
  cat("Labour share and wage responses (gro_labour), tokens:", x$tokens, "\n")
  cat("  LS:", f(x$LS), "  w:", f(x$w), "  LS_inf:", f(x$LS_inf), "\n")
  cat("  e_wT_K:", f(x$e_wT_K), "  e_wT_KY:", f(x$e_wT_KY), "  e_LS_T:",
      f(x$e_LS_T), "\n")
  d1 <- 1 / s - x$par$alpha_K
  cat("  Tokens", if (abs(d1) <= 1e-12) "leave the wage at given capital unchanged since" else
    if (d1 > 0) "raise the wage at given capital since" else
      "lower the wage at given capital since",
    sprintf("sigma_HT %s 1/alpha_K (= %s).\n",
            if (abs(d1) <= 1e-12) "=" else if (d1 > 0) "<" else ">", format(sw, digits = 6)))
  cat("  At a given K/Y tokens raise the wage (alpha_T/sigma_HT > 0).\n")
  cat("  The labour share", if (abs(s - 1) <= 1e-12) "does not change with tokens since sigma_HT = 1.\n" else
    if (s > 1) "falls with tokens since sigma_HT > 1.\n" else
      "rises with tokens since sigma_HT < 1.\n")
  invisible(x)
})

## ---- gro_bgp ---------------------------------------------------------------

#' Asymptotic balanced growth path and the explosion index Theta
#'
#' Classifies the long run of the token-augmented growth model and returns
#' its asymptotic balanced growth path (ABGP) analytically. The model is
#' `Y = Z K_Y^alpha_K X^(1 - alpha_K)` (CES composite of hours and effective
#' tokens), `dK/dtau = s_K Y - delta_K K`, and, with `ideas = TRUE`, the
#' semi-endogenous ideas equation `dZ/dtau = A_Z Z^varsigma R_Z^nu_A` with
#' `R_Z = H_Z + zeta K_cZ` and `varsigma < 1`. Time is in years and every
#' growth rate is a continuous rate per year.
#'
#' **Growth map.** A candidate common growth rate `g` of Y and K is mapped to
#' `gmap(g) = g_Z(g) + alpha_K g + (1 - alpha_K) g_X(g)`; an ABGP rate is a
#' fixed point. The map is piecewise linear; its roots, their slopes and their
#' stability (`root_stable`: TRUE stable, FALSE unstable, `NA` neutral, that is
#' at the end of a continuum with the map below the identity on the other
#' side) and its slope `slope_inf` and intercept `c_inf` on the last interval
#' give the status.
#'
#' **Theta trichotomy.** In the capital regime with agent compute in research,
#' `Theta = nu_tilde/(1 - abar_K_inf)` with `nu_tilde = nu_A/(1 - varsigma)`.
#' Under non-negative drivers: `Theta < 1` gives a unique ABGP, globally
#' asymptotically stable without research hours; `Theta > 1` a finite-time
#' singularity (Type II); `Theta = 1` a knife-edge (Type I with positive
#' drivers; level-dependent growth without them). The `Theta > 1` and
#' `Theta = 1` results are supported numerically, not proved.
#'
#' **Statuses.** `"finite"` (unique ABGP), `"level_dependent"` (the long-run
#' rate depends on levels), `"explosive_I"` (growth rates rise without bound,
#' no finite-time blow-up), `"explosive_II"` (finite-time singularity),
#' `"conditional"` (a stable ABGP next to an unstable root: starts beyond the
#' stable manifold of the saddle explode), `"undetermined"` (the growth
#' map does not decide: some starts may converge toward a neutral root and
#' others explode; run [gro_transition()] from stated levels), `"none"` and
#' `"multiple"` (not expected with non-negative drivers; returned with a
#' warning). `delta_K + g_Y* < 0` at a finite ABGP gives `"none"`;
#' `|delta_K + g_Y*| <= 1e-14` keeps the status with `KY = Inf` and a message.
#'
#' **Knife-edge row.** With `slope_inf = 1`, `c_inf < 0` and a continuum
#' that ends at a root (the knife-edge `Theta = 1` under `sigma_HT < 1` with a
#' neutral root), the status is `"level_dependent"`, which the transition
#' paths of [gro_transition()] confirm.
#'
#' **Presence of the research inputs.** With `init = NULL`
#' research hours are present, and agent compute is present iff `zeta > 0`
#' (and `s_Z s_c > 0` in the capital regime). With `init`, hours are present
#' iff `init$H_Z > 0`, and agent compute iff `init$K_cZ > 0` (exogenous regime)
#' or `zeta s_Z s_c > 0` (capital regime).
#'
#' **Convergence** (`sigma_HT = 1` only). `ev` are the eigenvalues of the
#' linearised (ln KY, ln g_Z) system, `conv_ev = -max(ev)`, and with both
#' research inputs present `conv = min(conv_ev, rmix)`, where the minority
#' input's share decays at `rmix = |g_A* - g_H|`; `hl = log(2)/conv`.
#' `conv_mode` names the binding mode ("K/Y", "ideas", "K/Y-ideas" or
#' "research mix"); a reported half-life should name it.
#'
#' **Level-dependent AK cases** (capital regime, `ideas = FALSE`,
#' `sigma_HT != 1`): with `init`, `A_K` (productivity of capital in the AK
#' limit, at tau = 0), `g_AK = s_K A_K - delta_K`, the rate of the hours
#' branch `g_hours = g_H - g_E - g_chi` (the kink of the growth map; with
#' `A_K` constant, `g_Z = -(1 - alpha_K)(g_E + g_chi)`), the long-run `g_Y`
#' (`max(g_AK, g_hours)` for `sigma_HT > 1`, `min(g_AK, g_hours)` for
#' `sigma_HT < 1`) and `ld_limit`. With `g_E + g_chi = 0`, `g_hours = g_H`.
#' For `sigma_HT < 1` the hours limit needs `delta_K + g_hours > 0`; otherwise
#' `K/Y` rises without bound, `g_K` tends to `-delta_K` and `g_Y` to
#' `(1 - alpha_K) g_hours - alpha_K delta_K`; `KY` is then `Inf` and a message
#' says so.
#'
#' **Units.** Every output of `gro_bgp` is asymptotic, and `A_Z` does not
#' enter its computations. Its outputs are unit-free, except the long-run
#' growth rates of the level-dependent cases: the AK `g_Y` needs `init` (the
#' levels of `Z` and `E`) and depends on them and on `chi_u`, and at the
#' knife-edge `Theta = 1` without drivers the long-run rate depends on `A_Z`,
#' `zeta`, `H`, `E` and `chi_u`; `gro_bgp` returns `g_Y` as `NA` there. A
#' long-run rate of a level-dependent case is reported together with the
#' levels it depends on. The print method states which case applies.
#'
#' The outputs are analytic results computed from the inputs; with calibrated
#' inputs they are calibration results, never estimates or forecasts. Only
#' `status` is a classification; `"undetermined"` is not a classification of
#' the economy.
#'
#' @param par Named list of parameters. Always `alpha_K` (`0 <= alpha_K < 1`),
#'   `a` (in (0, 1)), `s_K` (in (0, 1)) and `delta_K` (`>= 0`); `sigma_HT`
#'   (default 1). Capital regime: `s_c` (in (0, 1)), `chi_u` (`> 0`), `s_Z`
#'   (`0 <= s_Z < 1`; required with ideas, default 0 otherwise). Ideas:
#'   `varsigma` (`< 1`), `nu_A` (`> 0`), `zeta` (`>= 0`), `A_Z` (default 1).
#'   Growth rates per year (default 0): `g_H`, `g_E`, `g_T`, `g_chi`,
#'   `g_zeta`, `g_KcZ` and `g_Z` (used only when `ideas = FALSE`). No default
#'   is an economic value.
#' @param tokens `"exogenous"` (default) or `"capital"`.
#' @param ideas `TRUE` (default): knowledge follows the ideas equation;
#'   `FALSE`: `Z` grows at the exogenous rate `g_Z`.
#' @param init `NULL` or a named list of levels at tau = 0 (`K`, `H`, `E`,
#'   `T`, `Z`, `H_Z`, `K_cZ`); used for the presence rule and for `A_K`.
#' @return An object of class `gro_bgp`: a list with `status`, `g_Y`, `g_K`,
#'   `g_YH` (= g_Y - g_H), `g_Z`, `g_R`, `g_X`, `g_T`, `KY`, `research`
#'   ("agents", "hours", "none", "exogenous"), `has_hours`, `has_agents`,
#'   `Theta`, `abar_K_inf`, `LS_inf`, `drv`, `slope_inf`, `c_inf`, `roots`,
#'   `root_slopes`, `root_stable`, `continuum`, `Z_unbounded`, `ev`, `Jac`,
#'   `conv_ev`, `rmix`, `conv`, `conv_mode`, `conv_K`, `hl`, `A_K`, `g_AK`,
#'   `g_hours`, `ld_limit`, `message`, `tokens`, `ideas` and `par`. Quantities that do
#'   not exist for the status are `NA` (`Jac` is `NULL` outside the agents
#'   case).
#' @family gro
#' @examples
#' B  <- list(alpha_K = 0.33, a = 0.30, s_K = 0.20, delta_K = 0.05)
#' BC <- c(B, list(g_H = 0.01, g_E = 0.02, g_chi = 0.05, s_c = 0.10, s_Z = 0.20,
#'                 chi_u = 1, zeta = 0.5, varsigma = 0.5, nu_A = 0.1))
#' ## Test values (calibration): Theta 0.426439232409, g_Y 0.0697397769517
#' gro_bgp(BC, "capital")
#' ## Theta = 1 with positive drivers: "explosive_I"
#' gro_bgp(utils::modifyList(BC, list(nu_A = 0.2345)), "capital")$status
#' @export
gro_bgp <- function(par, tokens = c("exogenous", "capital"), ideas = TRUE,
                    init = NULL) {
  tokens <- match.arg(tokens)
  cap <- tokens == "capital"
  .gro_flag(ideas, "ideas")
  p <- .gro_par(par, need = c("alpha_K", "a", "s_K", "delta_K"),
                tokens = tokens, ideas = ideas)
  init <- .gro_init_bgp(init)
  pres <- .gro_presence(p, cap, ideas, init)
  has_hours <- pres$hours
  has_agents <- pres$agents
  if (ideas && !has_hours && !has_agents) {
    .gro_stop("ideas = TRUE needs a research input: R_Z(0) = 0.")
  }
  cl <- .gro_classify(p, cap, ideas, has_hours, has_agents)
  status <- cl$status
  msg <- character(0)
  abar_inf <- .gro_abar_inf(p, cap)
  Theta <- if (cap && has_agents) p$nu_t / (1 - abar_inf) else NA_real_
  drv <- NA_real_
  if (cap && p$cd) {
    LSi <- (1 - p$a) * (1 - p$alpha_K)
    drv <- LSi * p$g_H + p$a * (1 - p$alpha_K) * (p$g_E + p$g_chi) +
      (if (ideas && has_agents) p$nu_t * p$g_zeta else 0)
  }
  na <- NA_real_
  out <- list(status = status, g_Y = na, g_K = na, g_YH = na, g_Z = na,
              g_R = na, g_X = na, g_T = na, KY = na,
              research = if (ideas) NA_character_ else "exogenous",
              has_hours = has_hours, has_agents = has_agents, Theta = Theta,
              abar_K_inf = abar_inf, LS_inf = 1 - abar_inf, drv = drv,
              slope_inf = cl$slope_inf, c_inf = cl$c_inf, roots = cl$roots,
              root_slopes = cl$root_slopes, root_stable = cl$root_stable,
              continuum = cl$continuum, Z_unbounded = cl$Z_unbounded,
              ev = na, Jac = NULL, conv_ev = na, rmix = na, conv = na,
              conv_mode = NA_character_, conv_K = na, hl = na, A_K = na,
              g_AK = na, g_hours = na, ld_limit = NA_character_)
  if (status == "undetermined") {
    msg <- c(msg, "the growth map does not decide; run gro_transition from init")
  }
  if (status %in% c("finite", "conditional")) {
    g <- cl$stable[1]
    dg <- p$delta_K + g
    if (dg < -1e-14) {
      status <- "none"
      msg <- c(msg, "delta_K + g_Y* < 0: K/Y has no positive steady state")
    } else {
      ph <- cl$gmap(g)
      gZ <- ph[["gZ"]]
      out$g_Y <- g; out$g_K <- g; out$g_YH <- g - p$g_H; out$g_Z <- gZ
      out$g_R <- if (ideas) ph[["gR"]] else na
      out$g_X <- ph[["gX"]]
      out$g_T <- if (cap) p$g_chi + g else p$g_T
      if (abs(dg) <= 1e-14) {
        out$KY <- Inf
        msg <- c(msg, paste("delta_K + g_Y* = 0: K/Y rises without bound and",
                            "Y/K falls hyperbolically"))
      } else {
        out$KY <- p$s_K / dg
      }
      gA <- if (has_agents) p$g_zeta + (if (cap) g else p$g_KcZ) else na
      out$research <- if (!ideas) "exogenous" else
        if (has_agents && (!has_hours || gA > p$g_H)) "agents" else
          if (has_hours) "hours" else "none"
      if (p$cd) {
        LSi <- if (cap) (1 - p$a) * (1 - p$alpha_K) else 1 - p$alpha_K
        if (cap && ideas && out$research == "agents") {
          Jac <- matrix(c(-LSi * dg, -p$nu_A * dg, -gZ, -(1 - p$varsigma) * gZ),
                        2, 2)
          trJ <- -LSi * dg - (1 - p$varsigma) * gZ
          detJ <- dg * gZ * (1 - p$varsigma) * (LSi - p$nu_t)
          disc <- sqrt(max(trJ^2 - 4 * detJ, 0))
          ev <- sort(c(trJ - disc, trJ + disc) / 2)
          out$Jac <- Jac
          mode_ev <- "K/Y-ideas"
        } else if (ideas && gZ > 0) {
          ev <- sort(c(-LSi * dg, -(1 - p$varsigma) * gZ))
          mode_ev <- if (LSi * dg <= (1 - p$varsigma) * gZ) "K/Y" else "ideas"
        } else if (ideas) {
          ev <- -LSi * dg
          mode_ev <- "ideas"
        } else {
          ev <- -LSi * dg
          mode_ev <- "K/Y"
        }
        conv_ev <- if (ideas && gZ == 0) 0 else -max(ev)
        if (ideas && gZ == 0) {
          msg <- c(msg, "g_Z* = 0: Z converges hyperbolically (conv 0, hl Inf)")
        }
        rmix <- if (has_hours && has_agents) abs(gA - p$g_H) else na
        conv <- conv_ev
        mode <- mode_ev
        if (!is.na(rmix)) {
          if (rmix <= 1e-14) {
            if (cap) {
              conv <- na
              mode <- "kink"
              msg <- c(msg, paste("the stable root lies at the kink g = g_H - g_zeta:",
                                  "the linearisation does not apply (conv NA)"))
            }
          } else if (rmix < conv_ev) {
            conv <- rmix
            mode <- "research mix"
          }
        }
        out$ev <- ev; out$conv_ev <- conv_ev; out$rmix <- rmix
        out$conv <- conv; out$conv_mode <- mode; out$conv_K <- LSi * dg
        out$hl <- log(2) / conv
      }
    }
  }
  if (status == "level_dependent" && cap && !p$cd) {
    if (ideas) {
      msg <- c(msg, paste("level-dependent with ideas: the long-run rate depends",
                          "on the limit of Z; g_Y is NA"))
    } else if (is.null(init)) {
      msg <- c(msg, "g_AK, A_K and the long-run g_Y need init (levels of Z and E)")
    } else {
      Z0 <- if (is.null(init$Z)) 1 else init$Z
      E0 <- if (is.null(init$E)) 1 else init$E
      AK <- Z0 * (1 - p$s_c)^p$alpha_K *
        (p$a^(1 / p$r) * E0 * p$chi_u * (1 - p$s_Z) * p$s_c)^(1 - p$alpha_K)
      gAK <- p$s_K * AK - p$delta_K
      out$A_K <- AK
      out$g_AK <- gAK
      # Kink of the growth map: g_X = max(g_H, g_E + g_chi + g) (sigma_HT > 1) or the
      # min (sigma_HT < 1) switches branch at g = g_H - (g_E + g_chi). On the hours
      # branch A_K constant (g_Z = -(1 - alpha_K)(g_E + g_chi)) gives g = g_H - g_E - g_chi.
      gHk <- p$g_H - p$g_E - p$g_chi
      out$g_hours <- gHk
      if (p$sigma_HT > 1) {
        out$g_Y <- max(gAK, gHk)
        out$ld_limit <- if (gAK >= gHk) "AK" else "hours"
      } else {
        out$g_Y <- min(gAK, gHk)
        out$ld_limit <- if (gAK <= gHk) "AK_tokens_scarce" else "hours"
      }
      out$g_K <- out$g_Y
      # sigma_HT < 1, hours limit: the steady token intensity needs delta_K + g_hours > 0.
      # Otherwise ET/H -> Inf, Y/K -> 0, g_K -> -delta_K and
      # g_Y -> (1 - alpha_K) g_hours - alpha_K delta_K, with K/Y rising without bound
      # (equal to g_hours at delta_K + g_hours = 0). This also covers g_H < -delta_K.
      if (p$sigma_HT < 1 && out$ld_limit == "hours" && p$delta_K + gHk < -1e-14) {
        out$g_K <- -p$delta_K
        out$g_Y <- (1 - p$alpha_K) * gHk - p$alpha_K * p$delta_K
        out$KY <- Inf
        msg <- c(msg, "delta_K + g_hours < 0: K/Y rises without bound")
      }
      out$g_YH <- out$g_Y - p$g_H
    }
  }
  if (status %in% c("none", "multiple")) {
    if (status == "multiple") msg <- c(msg, "the growth map has several roots")
    if (status == "none" && !length(msg)) msg <- c(msg, "the growth map has no root")
    warning("gro_bgp: status \"", status, "\": ", paste(msg, collapse = "; "),
            call. = FALSE)
  }
  out$status <- status
  out$message <- if (length(msg)) paste(msg, collapse = "; ") else NA_character_
  out$tokens <- tokens
  out$ideas <- ideas
  out$par <- .gro_par_out(p)
  structure(out, class = c("gro_bgp", "list"))
}

.gro_status_meaning <- c(
  finite = "unique asymptotic balanced growth path",
  level_dependent = "the long-run growth rate depends on the levels of the exogenous inputs, and at the knife-edge also on A_Z",
  explosive_I = "growth rates rise without bound, no finite-time blow-up (Type I)",
  explosive_II = "finite-time singularity (Type II)",
  conditional = "a stable balanced growth path next to an unstable root (saddle)",
  undetermined = "the growth map does not decide; run gro_transition from init",
  none = "no root of the growth map",
  multiple = "several roots of the growth map")

## Closing line of print.gro_bgp (GRO specification v1.1, units): the outputs are unit-free
## except the long-run rates of the level-dependent cases.
.gro_bgp_units_note <- function(x) {
  if (identical(x$status, "level_dependent")) {
    paste0("  Asymptotic results computed from the inputs; not estimates. In this ",
           "level-dependent case the long-run growth rate is not unit-free: ",
           if (!is.na(x$g_Y)) "it depends on the levels of Z and E in 'init' and on chi_u." else
             paste0("it depends on the levels of the exogenous inputs (and at the knife-edge ",
                    "Theta = 1 on A_Z), so g_Y is not given."))
  } else {
    "  Asymptotic, unit-free results computed from the inputs; not estimates."
  }
}

#' @rdname gro_bgp
#' @param x An object of class `gro_bgp`.
#' @param ... Ignored.
#' @export
print.gro_bgp <- function(x, ...) .ie_wrap_print(x, function() {
  f <- function(v) paste(format(v, digits = 8), collapse = " ")
  cat("Asymptotic balanced growth (gro_bgp), tokens:", x$tokens,
      " ideas:", x$ideas, "\n")
  cat("  status:", x$status, "-", .gro_status_meaning[[x$status]], "\n")
  if (!is.na(x$Theta)) cat("  Theta:", f(x$Theta), "\n")
  if (!is.na(x$g_Y)) {
    cat("  g_Y:", f(x$g_Y), " g_YH:", f(x$g_YH), " g_Z:", f(x$g_Z),
        " KY:", f(x$KY), "\n")
    if (x$ideas && !is.na(x$research)) cat("  research:", x$research, "\n")
  }
  if (!is.na(x$ld_limit)) {
    cat("  A_K:", f(x$A_K), " g_AK:", f(x$g_AK), " g_hours:", f(x$g_hours),
        " ld_limit:", x$ld_limit, "\n")
  }
  if (!is.na(x$conv_mode)) {
    cat("  conv:", f(x$conv), " half-life:", f(x$hl), "years, mode:",
        x$conv_mode, "\n")
  }
  cat("  growth map: slope_inf", f(x$slope_inf), ", c_inf", f(x$c_inf),
      ", roots", if (length(x$roots)) f(x$roots) else "none", "\n")
  if (!is.na(x$message)) cat("  note:", x$message, "\n")
  cat(.gro_bgp_units_note(x), "\n", sep = "")
  invisible(x)
})

## ---- gro_transition --------------------------------------------------------

# Right-hand side of the log state (ln K, ln Z) (4.5). Levels are never formed.
.gro_rhs <- function(p, ini, cap, ideas) {
  a <- p$a; r <- p$r; aK <- p$alpha_K; sK <- p$s_K; dK <- p$delta_K
  lnH0 <- log(ini$H); gH <- p$g_H
  lnE0 <- log(ini$E); gE <- p$g_E
  if (cap) {
    cKY <- log1p(-p$s_c)
    cT <- log(p$chi_u) + log1p(-p$s_Z) + log(p$s_c)
    gTt <- p$g_chi
    cKcZ <- log(p$s_Z) + log(p$s_c)
    lnT0 <- 0; lnKcZ0 <- 0; gKcZ <- 0
  } else {
    cKY <- 0; cT <- 0; cKcZ <- 0
    lnT0 <- log(ini$T); gTt <- p$g_T
    lnKcZ0 <- if (ideas && ini$K_cZ > 0) log(ini$K_cZ) else -Inf
    gKcZ <- p$g_KcZ
  }
  if (ideas) {
    lnHZ0 <- log(ini$H_Z); lnAZ <- log(p$A_Z); vs1 <- p$varsigma - 1
    nu <- p$nu_A; lnzeta <- log(p$zeta); gz <- p$g_zeta
    lnZ0 <- 0; gZx <- 0
  } else {
    lnZ0 <- log(ini$Z); gZx <- p$g_Z
  }
  function(tau, y) {
    lnK <- y[1L]
    lnH <- lnH0 + gH * tau
    if (cap) {
      lnKY <- cKY + lnK
      lnET <- lnE0 + gE * tau + cT + gTt * tau + lnK
    } else {
      lnKY <- lnK
      lnET <- lnE0 + gE * tau + lnT0 + gTt * tau
    }
    if (r == 0) {
      lnXH <- a * (lnET - lnH)
    } else {
      u <- r * (lnET - lnH)
      if (abs(u) < 1) {
        lnXH <- log1p(a * expm1(u)) / r
      } else {
        m <- if (u > 0) u else 0
        lnXH <- (m + log((1 - a) * exp(-m) + a * exp(u - m))) / r
      }
    }
    lnZ <- if (ideas) y[2L] else lnZ0 + gZx * tau
    lnY <- lnZ + aK * lnKY + (1 - aK) * (lnH + lnXH)
    gK <- sK * exp(lnY - lnK) - dK
    if (!ideas) return(gK)
    lnHZ <- lnHZ0 + gH * tau
    lnAg <- lnzeta + gz * tau + (if (cap) cKcZ + lnK else lnKcZ0 + gKcZ * tau)
    mm <- if (lnHZ > lnAg) lnHZ else lnAg
    lnR <- if (mm == -Inf) -Inf else mm + log(exp(lnHZ - mm) + exp(lnAg - mm))
    c(gK, exp(lnAZ + vs1 * lnZ + nu * lnR))
  }
}

# Classical fixed-step RK4 on [0, n step], n = round(horizon/step), stopped
# when a growth rate is not finite or exceeds g_max in absolute value (4.5).
.gro_rk4 <- function(f, y0, horizon, step, g_max) {
  n <- round(horizon / step)
  d <- length(y0)
  Ym <- matrix(NA_real_, n + 1L, d)
  Ym[1L, ] <- y0
  k1 <- f(0, y0)
  if (any(!is.finite(k1)) || max(abs(k1)) > g_max) {
    return(list(tau = 0, Y = Ym[1L, , drop = FALSE], stopped = TRUE))
  }
  y <- y0
  last <- n
  stopped <- FALSE
  h2 <- step / 2
  h6 <- step / 6
  for (i in seq_len(n)) {
    tau <- (i - 1) * step
    k2 <- f(tau + h2, y + h2 * k1)
    k3 <- f(tau + h2, y + h2 * k2)
    k4 <- f(tau + step, y + step * k3)
    ynew <- y + h6 * (k1 + 2 * k2 + 2 * k3 + k4)
    gnew <- if (all(is.finite(ynew))) f(i * step, ynew) else NA_real_
    if (any(!is.finite(gnew)) || max(abs(gnew)) > g_max) {
      stopped <- TRUE
      last <- i - 1L
      break
    }
    y <- ynew
    Ym[i + 1L, ] <- y
    k1 <- gnew
  }
  list(tau = (0:last) * step, Y = Ym[seq_len(last + 1L), , drop = FALSE],
       stopped = stopped)
}

# Output columns at given points of the log state (exact rates of 2.2).
.gro_parts <- function(tau, lnK, lnZ, p, ini, cap, ideas) {
  lnH <- log(ini$H) + p$g_H * tau
  lnE <- log(ini$E) + p$g_E * tau
  if (cap) {
    lnKY <- log1p(-p$s_c) + lnK
    lnT <- log(p$chi_u) + p$g_chi * tau + log1p(-p$s_Z) + log(p$s_c) + lnK
    lnKcZ <- log(p$s_Z) + log(p$s_c) + lnK
  } else {
    lnKY <- lnK
    lnT <- log(ini$T) + p$g_T * tau
    lnKcZ <- if (ideas && ini$K_cZ > 0) log(ini$K_cZ) + p$g_KcZ * tau else
      rep(-Inf, length(tau))
  }
  if (!ideas) lnZ <- log(ini$Z) + p$g_Z * tau
  lnX <- .gro_lnX(lnH, lnE + lnT, p$a, p$r)
  aT <- .gro_alphaT(lnH, lnE + lnT, p$a, p$r)
  aH <- stats::plogis(-(stats::qlogis(p$a) + p$r * (lnE + lnT - lnH)))
  lnY <- lnZ + p$alpha_K * lnKY + (1 - p$alpha_K) * lnX
  gK <- p$s_K * exp(lnY - lnK) - p$delta_K
  if (ideas) {
    lnHZ <- log(ini$H_Z) + p$g_H * tau
    lnAg <- log(p$zeta) + p$g_zeta * tau + lnKcZ
    mm <- pmax(lnHZ, lnAg)
    lnR <- ifelse(mm == -Inf, -Inf, mm + log(exp(lnHZ - mm) + exp(lnAg - mm)))
    gZ <- exp(log(p$A_Z) + (p$varsigma - 1) * lnZ + p$nu_A * lnR)
    sA <- exp(lnAg - lnR)
    gKcZ <- if (cap) gK else p$g_KcZ
    gR <- (1 - sA) * p$g_H + sA * (p$g_zeta + gKcZ)
  } else {
    gZ <- rep(p$g_Z, length(tau)); gR <- rep(NA_real_, length(tau))
    sA <- rep(NA_real_, length(tau))
  }
  gT <- if (cap) p$g_chi + gK else p$g_T
  gY <- gZ + p$alpha_K * gK + (1 - p$alpha_K) * (aH * p$g_H + aT * (p$g_E + gT))
  LS <- (1 - p$alpha_K) * aH
  data.frame(tau = tau, K = exp(lnK), Z = exp(lnZ), Y = exp(lnY), H = exp(lnH),
             E = exp(lnE), T = exp(lnT), KY = exp(lnK - lnY), g_Y = gY,
             g_K = gK, g_Z = gZ, g_R = gR, s_A = sA, alpha_T = aT, LS = LS,
             w = LS * exp(lnY - lnH), lnY_per_H = lnY - lnH)
}

#' Transition path of the growth model by RK4 with an error check
#'
#' Solves the model of [gro_bgp()] from the levels `init` on the interval from
#' 0 to `horizon` years. The state is `(ln K, ln Z)` (`ln K`
#' alone when `ideas = FALSE`), and the right-hand side is evaluated in logs
#' only, so levels can exceed the double range while growth rates stay finite.
#'
#' **Solver.** Classical fixed-step RK4 written in base R (no ODE package).
#' A run with step `s` takes `n = round(horizon/s)` steps, so its last time is
#' `n s` (reported in `settings`). Error check by step doubling: the problem is
#' integrated with `step` and `step/2`, and `err` is the largest absolute
#' difference of the log state at the common grid points, divided by 15
#' (Richardson's estimate for the `step/2` run). If `err > tol`, the step is
#' halved, up to `max_halvings` times; the returned path is the `step/2` run of
#' the last pass, and `step` reports its step. If the tolerance is still not
#' met, `status` is `"tolerance_not_met"` with a warning; `tol_met` is
#' returned in every case.
#'
#' **Stop at `g_max`.** After each step the right-hand side is evaluated at
#' the new state; if a growth rate is not finite or exceeds `g_max` in
#' absolute value the step is rejected and integration stops with status
#' `"g_max_exceeded"` and `tau_stop`, the last accepted time (0 if the start
#' already exceeds `g_max`). This status is **not** a classification: it says
#' only that a growth rate passed `g_max`. The classification is `bgp$status`
#' (from [gro_bgp()] with the same `init`). A convergent
#' economy started far from its ABGP can exceed `g_max`; the message then says
#' to raise `g_max`. `tau_star_est`, the zero of the line through `1/g` at the
#' last two accepted points (`g` the larger of the two state growth rates), is
#' exact for the self-similar Type II path and indicative otherwise.
#' `gro_transition()` does not decide between Type I and Type II; `gro_bgp()`
#' does. Numerically, raising `g_max` moves `tau_stop` out by about
#' `log(10)/rate` per factor 10 under Type I and leaves `tau_star_est` nearly
#' unchanged under Type II.
#'
#' **Output.** Rows at the fine-grid points 1, 1 + k, 1 + 2k, ..., with
#' `k = max(1, round(out_step/step))`, plus the last point. Growth columns are
#' the exact instantaneous rates, not differences.
#'
#' **Units.** Every column, half-lives measured from
#' given levels, and the dates `tau_stop` and `tau_star_est` depend on the
#' units of `H_Z`, `zeta K_cZ`, `H` and `E T` and on `A_Z`: measuring the
#' research input in units u times smaller is the same economy only with
#' `A_Z` multiplied by `u^(-nu_A)`. In the ideas equation alone, rescaling `Z`
#' by c is equivalent to multiplying `A_Z` by `c^(1 - varsigma)` (the same
#' `g_Z` path), but `Z` also multiplies output, so `Y` differs. Report a
#' transition output with the unit normalisation and the value of `A_Z`.
#' Outputs are simulation results, never estimates.
#'
#' **Changing `sigma_HT`.** `sigma_HT` is constant (an assumption). A piecewise
#' constant `sigma_HT` can be studied by chaining runs: the levels of the last
#' row of one run (`K`, `Z`, `H`, `E`, `T`, and `H_Z` grown at `g_H`) are the
#' `init` of the next, with time restarted at 0.
#'
#' @inheritParams gro_bgp
#' @param init Named list of levels at tau = 0: `K`, `H` (`> 0`) and `E`
#'   (default 1). Exogenous regime: `T` (`> 0`), and with ideas `K_cZ`
#'   (`>= 0`, default 0). Ideas: `Z` (`> 0`) and `H_Z` (`>= 0`), with
#'   `R_Z(0) > 0`. Without ideas: `Z` (default 1). In the capital
#'   regime `T` and `K_cZ` are computed from `K` and must not be given.
#' @param horizon Length of the run in years, `> 0`. Default 100.
#' @param step Initial RK4 step in years, `> 0`. Default 0.05. (Not called h:
#'   h is the agent 50% time horizon.)
#' @param tol Tolerance on `err`, in log units, `> 0`. Default 1e-8.
#' @param max_halvings Maximum number of step halvings, a whole number
#'   `>= 0`. Default 8.
#' @param out_step Spacing of the output rows in years, `> 0`. Default 1.
#' @param g_max Stop when a growth rate exceeds this value per year in
#'   absolute value, `> 0`. Default 5.
#' @return An object of class `gro_path`: a list with `path` (data frame:
#'   `tau`, `K`, `Z`, `Y`, `H`, `E`, `T`, `KY`, `g_Y`, `g_K`, `g_Z`, `g_R`,
#'   `s_A`, `alpha_T`, `LS`, `w`, `lnY_per_H`), `status` ("ok",
#'   "tolerance_not_met", "g_max_exceeded"), `tol_met`, `err`, `step`,
#'   `halvings`, `tau_stop`, `tau_star_est`, `bgp` (the [gro_bgp()] object,
#'   the classification), `message` and `settings`.
#' @family gro
#' @examples
#' ## Test values (calibration); the path is a simulation output
#' BX <- list(alpha_K = 0.33, a = 0.30, s_K = 0.20, delta_K = 0.05,
#'            g_H = 0.01, g_E = 0.02, g_T = 0.20, g_Z = 0.01)
#' tr <- gro_transition(BX, init = list(K = 1, Z = 1, H = 1, E = 1, T = 1),
#'                      ideas = FALSE, horizon = 20, step = 0.1, out_step = 5)
#' tr$path[, c("tau", "KY", "g_Y")]
#' @export
gro_transition <- function(par, init, tokens = c("exogenous", "capital"),
                           ideas = TRUE, horizon = 100, step = 0.05, tol = 1e-8,
                           max_halvings = 8, out_step = 1, g_max = 5) {
  tokens <- match.arg(tokens)
  cap <- tokens == "capital"
  .gro_flag(ideas, "ideas")
  .gro_setting(horizon, "horizon"); .gro_setting(step, "step")
  .gro_setting(tol, "tol"); .gro_setting(out_step, "out_step")
  .gro_setting(g_max, "g_max")
  if (!.gro_is_scalar(max_halvings) || !is.finite(max_halvings) ||
      max_halvings < 0 || max_halvings != round(max_halvings)) {
    .gro_stop("'max_halvings' must be a whole number >= 0.")
  }
  if (missing(init)) .gro_stop("'init' is required.")
  p <- .gro_par(par, need = c("alpha_K", "a", "s_K", "delta_K"),
                tokens = tokens, ideas = ideas)
  ini <- .gro_init(init, cap, ideas, p)
  f <- .gro_rhs(p, ini, cap, ideas)
  y0 <- c(log(ini$K), if (ideas) log(ini$Z))
  st <- step
  halv <- 0L
  A <- .gro_rk4(f, y0, horizon, st, g_max)
  repeat {
    B <- .gro_rk4(f, y0, horizon, st / 2, g_max)
    nA <- length(A$tau)
    idx <- seq(1L, by = 2L, length.out = nA)
    idx <- idx[idx <= length(B$tau)]
    nn <- length(idx)
    err <- max(abs(A$Y[seq_len(nn), , drop = FALSE] - B$Y[idx, , drop = FALSE])) / 15
    if (!is.finite(err)) err <- Inf
    if (err <= tol || halv >= max_halvings) break
    st <- st / 2
    halv <- halv + 1L
    A <- B
  }
  hh <- st / 2
  status <- if (B$stopped) "g_max_exceeded" else if (err > tol) "tolerance_not_met" else "ok"
  if (status == "tolerance_not_met") {
    warning("gro_transition: err = ", format(err, digits = 3), " > tol = ",
            format(tol), " after ", halv, " halvings.", call. = FALSE)
  }
  nB <- length(B$tau)
  every <- max(1, round(out_step / hh))
  keep <- unique(c(seq(1L, nB, by = every), nB))
  path <- .gro_parts(B$tau[keep], B$Y[keep, 1L],
                     if (ideas) B$Y[keep, 2L] else NULL, p, ini, cap, ideas)
  rownames(path) <- NULL
  tau_star <- NA_real_
  if (B$stopped && nB >= 2L) {
    g2 <- vapply(c(nB - 1L, nB), function(i) max(f(B$tau[i], B$Y[i, ])),
                 numeric(1))
    den <- 1 / g2[1] - 1 / g2[2]
    if (is.finite(den) && den > 0) tau_star <- B$tau[nB] + (1 / g2[2]) * hh / den
  }
  bgp <- gro_bgp(par, tokens, ideas, ini)
  msg <- if (status == "g_max_exceeded" && bgp$status %in% c("finite", "conditional")) {
    "g_max exceeded; gro_bgp reports a stable ABGP: raise g_max to follow the transition"
  } else NA_character_
  out <- list(path = path, status = status, tol_met = err <= tol, err = err,
              step = hh, halvings = halv, tau_stop = B$tau[nB],
              tau_star_est = tau_star, bgp = bgp, message = msg,
              settings = list(horizon = horizon, step_init = step, tol = tol,
                              max_halvings = max_halvings, out_step = out_step,
                              g_max = g_max, n_steps = round(horizon / hh),
                              last_time = round(horizon / hh) * hh,
                              tokens = tokens, ideas = ideas, init = ini,
                              A_Z = p$A_Z))
  structure(out, class = c("gro_path", "list"))
}

#' @rdname gro_transition
#' @param x An object of class `gro_path`.
#' @param ... Ignored.
#' @export
print.gro_path <- function(x, ...) .ie_wrap_print(x, function() {
  cat("Transition path (gro_transition), tokens:", x$settings$tokens,
      " ideas:", x$settings$ideas, "\n")
  cat(sprintf("  solver status: %s (not a classification); err %s, tol_met %s, step %s, halvings %d\n",
              x$status, format(x$err, digits = 3), x$tol_met, format(x$step),
              x$halvings))
  cat("  classification (gro_bgp):", x$bgp$status, "\n")
  if (x$status == "g_max_exceeded") {
    cat("  tau_stop:", format(x$tau_stop), " tau_star_est:",
        format(x$tau_star_est, digits = 10), "\n")
  }
  if (!is.na(x$message)) cat("  note:", x$message, "\n")
  cols <- c("tau", "KY", "g_Y", "g_K", "g_Z")
  pth <- x$path[, cols]
  if (nrow(pth) > 6L) pth <- pth[c(1:3, (nrow(pth) - 2L):nrow(pth)), ]
  print(pth, digits = 6, row.names = FALSE)
  cat("  Simulation output at A_Z =", format(x$settings$A_Z),
      "and the stated levels (it depends on their units); not an estimate.\n")
  invisible(x)
})

#' @rdname gro_transition
#' @param object An object of class `gro_path`.
#' @export
summary.gro_path <- function(object, ...) {
  pth <- object$path
  L <- pth[nrow(pth), ]
  out <- list(status = object$status, bgp_status = object$bgp$status,
              tau_last = L$tau, g_Y_last = L$g_Y, KY_last = L$KY,
              g_Y_star = object$bgp$g_Y, gap_last = L$g_Y - object$bgp$g_Y,
              err = object$err, tol_met = object$tol_met, step = object$step,
              tau_stop = object$tau_stop, tau_star_est = object$tau_star_est,
              A_Z = object$settings$A_Z)
  structure(out, class = c("summary.gro_path", "list"))
}

#' @rdname gro_transition
#' @export
print.summary.gro_path <- function(x, ...) .ie_wrap_print(x, function() {
  cat("Summary of a gro_transition run (simulation)\n")
  cat("  solver status:", x$status, " classification (gro_bgp):", x$bgp_status, "\n")
  cat(sprintf("  last time %s: g_Y %s, K/Y %s; g_Y* %s (gap %s)\n",
              format(x$tau_last), format(x$g_Y_last, digits = 8),
              format(x$KY_last, digits = 8), format(x$g_Y_star, digits = 8),
              format(x$gap_last, digits = 3)))
  cat(sprintf("  err %s (tol_met %s), step %s, A_Z %s\n", format(x$err, digits = 3),
              x$tol_met, format(x$step), format(x$A_Z)))
  invisible(x)
})

## ---- gro_divide ------------------------------------------------------------

#' The Token Divide: output and wage gaps between two economies
#'
#' Two economies, A (the reference) and B, are identical except for token
#' access; they share parameters, hours, `s_K`, `delta_K` and the knowledge
#' path `Z` (an assumption). Gaps are A minus B in logs.
#'
#' `method = "analytic"`, exogenous regime (any `sigma_HT`): with `tgap` (log
#' gap in `E T/H`) or `lag` (`tgap = (g_E + g_T - g_H) lag` with
#' `lag_on = "intensity"`, or `(g_E + g_T) lag` with `lag_on = "level"`, the
#' definition of an earlier draft model), returns `ygap_long`, the gap in log
#' output per hour at equal K/Y; `ygap_impact = (1 - alpha_K) ygap_long` at
#' equal K; the wage gap `wgap_long`; `LS_gap`; `tph_direction` (sign of
#' `g_E + g_T - g_H`); and `ygap_limit`, the limit of the gap at equal K/Y as
#' tau grows, in that direction: `a tgap` under Cobb-Douglas; with rising
#' intensity `tgap` for `sigma_HT > 1` and 0 for `sigma_HT < 1`; with falling
#' intensity the reverse; with constant intensity `ygap_long`. The gap is
#' constant only under Cobb-Douglas, but it is also permanent under
#' `sigma_HT > 1` with rising intensity and under `sigma_HT < 1` with falling
#' intensity. Under Cobb-Douglas, `conv = (1 - alpha_K)(delta_K + g_Y*)` and
#' `hl` describe the move from impact to the long run (exact for K/Y,
#' approximately exponential for the log gap). A's intensity at date `tau` is
#' `E(0) T(0)/H(0) exp((g_E + g_T - g_H) tau)` from `init`, with base 1 when
#' `init` is `NULL`.
#'
#' `method = "analytic"`, capital regime (`sigma_HT = 1` only): with
#' `cgap` (log gap in `E chi_u`, tokens per unit of compute capital) or `lag`
#' (`cgap = (g_E + g_chi) lag`), returns `tgap_endog = cgap/(1 - a)`,
#' `ygap_long = a cgap/(1 - a)` (accumulation amplifies the gap by
#' `1/(1 - a)`), `ygap_impact = (1 - alpha_K) a cgap`, `ggap = 0` and
#' `conv = (1 - a)(1 - alpha_K)(delta_K + g_Y*)`.
#'
#' `method = "path"`: runs [gro_transition()] with `ideas = FALSE` for A from
#' `init` and for B from the same initial `K`, with B's `T(0)` scaled by
#' `exp(-tgap)` (exogenous regime) or its `chi_u` by `exp(-cgap)` (capital
#' regime), and returns the gap series on the common output rows. It is the
#' only method for the capital regime with `sigma_HT != 1`. Knowledge must be
#' common and exogenous: an `init` with research inputs (`H_Z` or
#' `K_cZ`) is an error. The path gaps are simulation outputs; the analytic
#' gaps are arithmetic on the inputs; none is an estimate.
#'
#' @inheritParams gro_bgp
#' @param init `NULL` or a named list of levels at tau = 0 (`K`, `H`, `E`,
#'   `T`, `Z`); required for `method = "path"`.
#' @param tgap,cgap,lag Exactly one is given: `tgap`, log gap in `E T/H`
#'   (exogenous regime); `cgap`, log gap in `E chi_u` (capital regime); `lag`,
#'   in years. Gaps may be negative (B ahead of A).
#' @param lag_on `"intensity"` (default) or `"level"`.
#' @param tau Date at which A's intensity is evaluated (analytic, exogenous
#'   regime). Default 0.
#' @param method `"analytic"` (default) or `"path"`.
#' @param horizon Length of the path runs in years. Default 100.
#' @return An object of class `gro_divide`. Analytic: `tgap` or `cgap`,
#'   `tgap_endog` (capital), `ygap_long`, `ygap_impact`, `wgap_long`,
#'   `LS_gap`, `tph_A`, `tph_direction`, `ygap_limit`, `ggap` (= 0), `conv`,
#'   `hl`. Path: `gaps` (data frame `tau`, `ygap`, `wgap`, `LS_A`, `LS_B`),
#'   `path_A`, `path_B`. Both carry `method` and `tokens`.
#' @family gro
#' @examples
#' BX <- list(alpha_K = 0.33, a = 0.30, s_K = 0.20, delta_K = 0.05,
#'            g_H = 0.01, g_E = 0.02, g_T = 0.20, g_Z = 0.01)
#' ## Test value (calibration): Cobb-Douglas gap a tgap = 0.15
#' gro_divide(BX, tgap = 0.5)
#' gro_divide(utils::modifyList(BX, list(sigma_HT = 2)), tgap = 0.5)$ygap_limit
#' @export
gro_divide <- function(par, init = NULL, tokens = c("exogenous", "capital"),
                       tgap = NULL, cgap = NULL, lag = NULL,
                       lag_on = c("intensity", "level"), tau = 0,
                       method = c("analytic", "path"), horizon = 100) {
  tokens <- match.arg(tokens)
  lag_on <- match.arg(lag_on)
  method <- match.arg(method)
  cap <- tokens == "capital"
  given <- !c(is.null(tgap), is.null(cgap), is.null(lag))
  if (sum(given) != 1L) .gro_stop("Give exactly one of 'tgap', 'cgap' and 'lag'.")
  for (nm in c("tgap", "cgap", "lag")) {
    v <- get(nm)
    if (!is.null(v) && (!.gro_is_scalar(v) || !is.finite(v))) {
      .gro_stop("'", nm, "' must be a finite number.")
    }
  }
  if (cap && !is.null(tgap)) .gro_stop("In the capital regime give 'cgap' or 'lag', not 'tgap'.")
  if (!cap && !is.null(cgap)) .gro_stop("In the exogenous regime give 'tgap' or 'lag', not 'cgap'.")
  if (!.gro_is_scalar(tau) || !is.finite(tau)) .gro_stop("'tau' must be a finite number.")
  p <- .gro_par(par, need = c("alpha_K", "a"), tokens = tokens)
  if (!is.null(lag)) {
    if (cap) cgap <- (p$g_E + p$g_chi) * lag else
      tgap <- (p$g_E + p$g_T - (if (lag_on == "intensity") p$g_H else 0)) * lag
  }
  aK <- p$alpha_K
  if (method == "path") {
    if (is.null(init)) .gro_stop("method = 'path' needs 'init'.")
    if (is.list(init) && (!is.null(init$H_Z) || !is.null(init$K_cZ))) {
      .gro_stop("method = 'path' needs ideas = FALSE: Z must be common ",
                "and exogenous; remove the research inputs from 'init'.")
    }
    .gro_setting(horizon, "horizon")
    initB <- init
    parB <- par
    if (cap) {
      parB$chi_u <- par$chi_u * exp(-cgap)
    } else {
      if (is.null(init$T)) .gro_stop("the exogenous regime needs init$T.")
      initB$T <- init$T * exp(-tgap)
    }
    pa <- gro_transition(par, init, tokens = tokens, ideas = FALSE, horizon = horizon)
    pb <- gro_transition(parB, initB, tokens = tokens, ideas = FALSE, horizon = horizon)
    ka <- round(pa$path$tau, 9)
    kb <- round(pb$path$tau, 9)
    common <- intersect(ka, kb)
    A <- pa$path[match(common, ka), ]
    Bp <- pb$path[match(common, kb), ]
    gaps <- data.frame(tau = A$tau, ygap = A$lnY_per_H - Bp$lnY_per_H,
                       wgap = log(A$w) - log(Bp$w), LS_A = A$LS, LS_B = Bp$LS)
    out <- list(method = method, tokens = tokens,
                tgap = if (cap) NA_real_ else tgap,
                cgap = if (cap) cgap else NA_real_, gaps = gaps,
                path_A = pa, path_B = pb)
    return(structure(out, class = c("gro_divide", "list")))
  }
  if (cap) {
    if (!p$cd) {
      .gro_stop("the analytic Token Divide in the capital regime needs ",
                "sigma_HT = 1; use method = 'path'.")
    }
    LSi <- (1 - p$a) * (1 - aK)
    gY <- (p$g_Z + LSi * p$g_H + p$a * (1 - aK) * (p$g_E + p$g_chi)) / LSi
    conv <- if (is.null(par$delta_K)) NA_real_ else LSi * (p$delta_K + gY)
    out <- list(method = method, tokens = tokens, cgap = cgap,
                tgap_endog = cgap / (1 - p$a), ygap_long = p$a * cgap / (1 - p$a),
                ygap_impact = (1 - aK) * p$a * cgap, ggap = 0, conv = conv,
                hl = log(2) / conv)
    return(structure(out, class = c("gro_divide", "list")))
  }
  dir <- p$g_E + p$g_T - p$g_H
  tph0 <- if (is.null(init)) 1 else {
    e0 <- if (is.null(init$E)) 1 else init$E
    if (is.null(init$T) || is.null(init$H)) .gro_stop("'init' needs H and T.")
    .gro_level(c(e0, init$T, init$H), "init$E, init$T and init$H")
    e0 * init$T / init$H
  }
  ltA <- log(tph0) + dir * tau
  ltB <- ltA - tgap
  lq <- stats::qlogis(p$a)
  yl <- .gro_lnX(0, ltA, p$a, p$r) - .gro_lnX(0, ltB, p$a, p$r)
  laHA <- stats::plogis(-(lq + p$r * ltA), log.p = TRUE)
  laHB <- stats::plogis(-(lq + p$r * ltB), log.p = TRUE)
  direction <- if (abs(dir) <= 1e-14) "constant" else if (dir > 0) "rising" else "falling"
  lim <- if (p$cd) p$a * tgap else if (direction == "constant") yl else
    if ((p$sigma_HT > 1) == (direction == "rising")) tgap else 0
  conv <- NA_real_
  if (p$cd && !is.null(par$delta_K)) {
    gY <- p$g_Z / (1 - aK) + (1 - p$a) * p$g_H + p$a * (p$g_E + p$g_T)
    conv <- (1 - aK) * (p$delta_K + gY)
  }
  out <- list(method = method, tokens = tokens, tgap = tgap, ygap_long = yl,
              ygap_impact = (1 - aK) * yl, wgap_long = yl + laHA - laHB,
              LS_gap = (1 - aK) * (exp(laHA) - exp(laHB)), tph_A = exp(ltA),
              tph_direction = direction, ygap_limit = lim, ggap = 0,
              conv = conv, hl = log(2) / conv)
  structure(out, class = c("gro_divide", "list"))
}

#' @rdname gro_divide
#' @param x An object of class `gro_divide`.
#' @param ... Ignored.
#' @export
print.gro_divide <- function(x, ...) .ie_wrap_print(x, function() {
  f <- function(v) format(v, digits = 8)
  cat("Token Divide (gro_divide), method:", x$method, " tokens:", x$tokens, "\n")
  if (x$method == "path") {
    cat("  gap", if (x$tokens == "capital") paste("cgap", f(x$cgap)) else
      paste("tgap", f(x$tgap)), "\n")
    g <- x$gaps
    if (nrow(g) > 6L) g <- g[c(1:3, (nrow(g) - 2L):nrow(g)), ]
    print(g, digits = 6, row.names = FALSE)
    cat("  Simulation output; not an estimate.\n")
    return(invisible(x))
  }
  if (x$tokens == "capital") {
    cat("  cgap", f(x$cgap), " tgap_endog", f(x$tgap_endog), "\n")
  } else {
    cat("  tgap", f(x$tgap), " tph_A", f(x$tph_A), " intensity", x$tph_direction, "\n")
  }
  cat("  ygap_long", f(x$ygap_long), " ygap_impact", f(x$ygap_impact), "\n")
  if (!is.null(x$wgap_long)) {
    cat("  wgap_long", f(x$wgap_long), " LS_gap", f(x$LS_gap), " ygap_limit",
        f(x$ygap_limit), "\n")
  }
  if (!is.na(x$conv)) cat("  conv", f(x$conv), " half-life", f(x$hl), "years\n")
  cat("  Analytic result computed from the inputs; not an estimate.\n")
  invisible(x)
})

## ---- gro_sim and gro_truth -------------------------------------------------

.gro_with_seed <- function(seed, expr) {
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

.gro_sim_defaults <- list(
  convergence = list(alpha_K = 0.33, a = 0.30, sigma_HT = 1, s_K = 0.20,
                     delta_K = 0.05, g_H = 0.01, g_E = 0.02, g_T = 0.20,
                     g_Z = 0.01, span = 20, sd_KY = 0.2, sd_noise = 0.02),
  divide = list(alpha_K = 0.33, a = 0.30, sigma_HT = 1, tokens = "exogenous",
                gap_max = 1, tph_A = 1, sd_noise = 0.05))

.gro_sim_par <- function(design, par) {
  if (is.null(par)) par <- list()
  if (!is.list(par) || (length(par) > 0L && (is.null(names(par)) || any(names(par) == "")))) {
    .gro_stop("'par' must be a named list.")
  }
  d <- .gro_sim_defaults[[design]]
  bad <- setdiff(names(par), names(d))
  if (length(bad)) {
    .gro_stop("Unknown name(s) in 'par' for design '", design, "': ",
              paste(bad, collapse = ", "), ".")
  }
  sp <- utils::modifyList(d, par)
  for (nm in setdiff(names(sp), "tokens")) {
    if (!.gro_is_scalar(sp[[nm]]) || !is.finite(sp[[nm]])) {
      .gro_stop("'par$", nm, "' must be a finite number.")
    }
  }
  if (design == "convergence") {
    if (abs(sp$sigma_HT - 1) > 1e-12) {
      .gro_stop("Design 'convergence' is Cobb-Douglas: sigma_HT must be 1.")
    }
    .gro_setting(sp$span, "par$span"); .gro_setting(sp$sd_KY, "par$sd_KY")
    .gro_setting(sp$sd_noise, "par$sd_noise", lo_open = FALSE)
  } else {
    if (!sp$tokens %in% c("exogenous", "capital")) {
      .gro_stop("'par$tokens' must be \"exogenous\" or \"capital\".")
    }
    if (sp$tokens == "capital" && abs(sp$sigma_HT - 1) > 1e-12) {
      .gro_stop("Design 'divide' in the capital regime is Cobb-Douglas: sigma_HT must be 1.")
    }
    .gro_setting(sp$gap_max, "par$gap_max"); .gro_setting(sp$tph_A, "par$tph_A")
    .gro_setting(sp$sd_noise, "par$sd_noise", lo_open = FALSE)
  }
  .gro_par(sp[intersect(names(sp), .gro_par_names)], need = c("alpha_K", "a"))
  sp
}

.gro_conv_bgp <- function(sp) {
  gro_bgp(sp[c("alpha_K", "a", "sigma_HT", "s_K", "delta_K", "g_H", "g_E", "g_T",
               "g_Z")], "exogenous", ideas = FALSE)
}

#' Simulate data with known truth from the growth model
#'
#' Two designs with closed-form truths.
#'
#' `"convergence"`: beta-convergence across economies that share the BGP of
#' [gro_bgp()] (exogenous regime, Cobb-Douglas, `Z` exogenous) and differ only
#' in their initial capital-output ratio, `KY0_i = KY* exp(sd_KY nrm_i)`.
#' Columns `economy`, `lnKY0`, `lnYH0` (= `(alpha_K/(1 - alpha_K)) ln KY0`),
#' `lnYHS` (log output per hour at tau = `span`, from the exact K/Y path,
#' plus classical noise `e_i`) and
#' `growth = (lnYHS - lnYH0)/span`; terms common to all economies are
#' dropped. Defaults (simulation inputs): `alpha_K` 0.33,
#' `a` 0.30, `sigma_HT` 1, `s_K` 0.20, `delta_K` 0.05, `g_H` 0.01, `g_E` 0.02,
#' `g_T` 0.20, `g_Z` 0.01, `span` 20, `sd_KY` 0.2, `sd_noise` 0.02. Draws, in
#' this order: `nrm = rnorm(n)`, then `e = rnorm(n, 0, sd_noise)`.
#'
#' `"divide"`: the Token Divide across economies B_i against a reference A at
#' equal K/Y and common Z. Draws, in this order: gaps `runif(n, 0, gap_max)`,
#' then `e = rnorm(n, 0, sd_noise)`. Exogenous regime: columns `economy`,
#' `tgap`, `lnYH = ln (X/H)(tph_A exp(-tgap)) - ln (X/H)(tph_A) + e`; capital
#' regime (Cobb-Douglas only): `economy`, `cgap`,
#' `lnYH = -a/(1 - a) cgap + e`. Defaults (simulation inputs): `alpha_K`
#' 0.33, `a` 0.30,
#' `sigma_HT` 1, `tokens` "exogenous", `gap_max` 1, `tph_A` 1, `sd_noise` 0.05.
#'
#' Every default is a simulation input, not data or an estimate.
#'
#' @param n Number of economies, a whole number `>= 2`.
#' @param design `"convergence"` (default) or `"divide"`.
#' @param par Named list of overrides of the design's defaults.
#' @param seed `NULL` (use and advance the caller's random stream) or a seed;
#'   with a seed the caller's random-number state is restored on exit.
#' @return An object of class `gro_sim`: a list with `data`, `design`, `par`
#'   (the full list of settings) and `seed`.
#' @family gro
#' @examples
#' s <- gro_sim(200, "convergence", seed = 1)
#' stats::coef(stats::lm(growth ~ lnYH0, data = s$data))
#' gro_truth(s)$slope_pop
#' @export
gro_sim <- function(n, design = c("convergence", "divide"), par = list(),
                    seed = NULL) {
  design <- match.arg(design)
  if (!.gro_is_scalar(n) || !is.finite(n) || n < 2 || n != round(n)) {
    .gro_stop("'n' must be a whole number >= 2.")
  }
  if (!is.null(seed) && (!.gro_is_scalar(seed) || !is.finite(seed))) {
    .gro_stop("'seed' must be NULL or a number.")
  }
  sp <- .gro_sim_par(design, par)
  data <- .gro_with_seed(seed, {
    if (design == "convergence") {
      b <- .gro_conv_bgp(sp)
      elK <- sp$alpha_K / (1 - sp$alpha_K)
      nrm <- stats::rnorm(n)
      e <- stats::rnorm(n, 0, sp$sd_noise)
      KY0 <- b$KY * exp(sp$sd_KY * nrm)
      KYS <- b$KY + (KY0 - b$KY) * exp(-b$conv * sp$span)
      lnYH0 <- elK * log(KY0)
      lnYHS <- b$g_YH * sp$span + elK * log(KYS) + e
      data.frame(economy = seq_len(n), lnKY0 = log(KY0), lnYH0 = lnYH0,
                 lnYHS = lnYHS, growth = (lnYHS - lnYH0) / sp$span)
    } else {
      gp <- stats::runif(n, 0, sp$gap_max)
      e <- stats::rnorm(n, 0, sp$sd_noise)
      if (sp$tokens == "capital") {
        data.frame(economy = seq_len(n), cgap = gp,
                   lnYH = -sp$a / (1 - sp$a) * gp + e)
      } else {
        r <- if (abs(sp$sigma_HT - 1) <= 1e-12) 0 else 1 - 1 / sp$sigma_HT
        lt <- log(sp$tph_A)
        data.frame(economy = seq_len(n), tgap = gp,
                   lnYH = .gro_lnX(0, lt - gp, sp$a, r) - .gro_lnX(0, lt, sp$a, r) + e)
      }
    }
  })
  structure(list(data = data, design = design, par = sp, seed = seed),
            class = c("gro_sim", "list"))
}

#' @rdname gro_sim
#' @param x An object of class `gro_sim`.
#' @param ... Ignored.
#' @export
print.gro_sim <- function(x, ...) .ie_wrap_print(x, function() {
  cat("Simulated growth data (gro_sim), design:", x$design, "\n")
  cat("  economies:", nrow(x$data), " seed:", if (is.null(x$seed)) "NULL" else
    format(x$seed), "\n")
  print(utils::head(x$data, 3), digits = 6, row.names = FALSE)
  cat("  Simulation inputs and outputs; not data, not estimates.\n")
  invisible(x)
})

#' True values of the gro_sim designs
#'
#' Returns the closed-form truths of a [gro_sim()] design, from a `gro_sim`
#' object or from a design and its overrides.
#'
#' `"convergence"`: `design`, `g_YH`, `conv`, `hl`, `KY` (from [gro_bgp()]),
#' `slope_lin = -(1 - exp(-conv span))/span` (the linearised
#' beta-convergence coefficient) and `slope_pop`, the population OLS slope of
#' `growth` on `lnYH0` (`Cov/Var` over `nrm ~ N(0, 1)` by
#' `stats::integrate()`, relative tolerance 1e-12). `"divide"`: `design`,
#' `slope_pop` (the population OLS slope of `lnYH` on the gap over the
#' uniform gap distribution; `-a` under Cobb-Douglas, `-a/(1 - a)` in the
#' capital regime) and `a`.
#'
#' @param x `NULL`, a `gro_sim` object, or a design name.
#' @param design `"convergence"` or `"divide"` when `x` is `NULL`.
#' @param par Overrides of the design's defaults when `x` is not a `gro_sim`
#'   object.
#' @return A named list (see Details). Values are truths computed from
#'   simulation inputs.
#' @family gro
#' @examples
#' gro_truth("convergence")   # slope_pop -0.0420336202813 (simulation)
#' gro_truth("divide", par = list(sigma_HT = 0.5))$slope_pop
#' @export
gro_truth <- function(x = NULL, design = NULL, par = NULL) {
  if (inherits(x, "gro_sim")) {
    design <- x$design
    sp <- x$par
  } else {
    if (is.character(x)) {
      if (!is.null(design) && !identical(design, x)) {
        .gro_stop("'x' and 'design' name different designs.")
      }
      design <- x
    } else if (!is.null(x)) {
      .gro_stop("'x' must be NULL, a gro_sim object or a design name.")
    }
    if (is.null(design) || length(design) != 1L ||
        !design %in% c("convergence", "divide")) {
      .gro_stop("'design' must be \"convergence\" or \"divide\".")
    }
    sp <- .gro_sim_par(design, par)
  }
  if (design == "convergence") {
    b <- .gro_conv_bgp(sp)
    conv <- b$conv
    span <- sp$span
    elK <- sp$alpha_K / (1 - sp$alpha_K)
    KYs <- b$KY
    l0 <- function(nrm) elK * (log(KYs) + sp$sd_KY * nrm)
    lS <- function(nrm) {
      elK * log(KYs + (KYs * exp(sp$sd_KY * nrm) - KYs) * exp(-conv * span))
    }
    gr <- function(nrm) (lS(nrm) - l0(nrm)) / span
    Ex <- function(fn) {
      stats::integrate(function(nrm) fn(nrm) * stats::dnorm(nrm), -Inf, Inf,
                       rel.tol = 1e-12)$value
    }
    mx <- Ex(l0)
    cv <- Ex(function(nrm) gr(nrm) * (l0(nrm) - mx))
    vx <- elK^2 * sp$sd_KY^2
    return(list(design = design, g_YH = b$g_YH, conv = conv, hl = log(2) / conv,
                KY = KYs, slope_lin = -(1 - exp(-conv * span)) / span,
                slope_pop = cv / vx))
  }
  if (sp$tokens == "capital") {
    return(list(design = design, slope_pop = -sp$a / (1 - sp$a), a = sp$a))
  }
  r <- if (abs(sp$sigma_HT - 1) <= 1e-12) 0 else 1 - 1 / sp$sigma_HT
  lt <- log(sp$tph_A)
  yfun <- function(gp) .gro_lnX(0, lt - gp, sp$a, r) - .gro_lnX(0, lt, sp$a, r)
  Ex <- function(fn) {
    stats::integrate(function(gp) fn(gp) / sp$gap_max, 0, sp$gap_max,
                     rel.tol = 1e-12)$value
  }
  mt <- sp$gap_max / 2
  vt <- sp$gap_max^2 / 12
  list(design = design, slope_pop = Ex(function(gp) yfun(gp) * (gp - mt)) / vt,
       a = sp$a)
}

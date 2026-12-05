# Layer dem_: copula two-part token demand (construct C5), part 1 of 3: the copula registry
# and the built-in families.
# Implements the frozen specification DEM v1.0 (02_Monograph/specs/DEM_v1.0.md), sections 3 and 10.
# Base R and stats only. Internal helpers are prefixed `.dem_`.
#
# The specification places `ie_register_copula()` and `ie_copulas()` in R/ie_core.R (plan section 2).
# They are written here, with the names and the contract of section 3.1, so that the core file is not
# edited by this work package; the registry is filled on first use instead of in `.onLoad()`.
#
# Conventions (section 2.3): u1 (or v) is the participation uniform, u2 (or u) the intensity uniform;
# h(v, u, theta) = C_{1|2}(v | u) = dC(v, u)/du = Pr(V <= v | U = u), RoyAI's `h(v, u, theta)`.
# A "two-tailed uniform" is list(lu = log u, ls = log(1 - u), z = normal score or NULL).
# Every number in this file is a numerical constant of the method; none is an estimate from data.

## ===========================================================================================
## Numerical helpers (section 3.3)
## ===========================================================================================

.dem_stop <- function(...) stop(..., call. = FALSE)
.dem_warn <- function(...) warning(..., call. = FALSE)

.dem_LCLAMP <- -700        # clamp of log u and log(1 - u) of h-function arguments
.dem_ZCLAMP <- 37.5        # clamp of normal scores of h-function arguments
.dem_CLA_SMALL <- 1e-10    # Clayton expansion below this theta (PanelAI erratum E-B2)
.dem_FRA_SMALL <- 1e-8     # Frank expansion below this |theta|
## Frank tau_K by its series theta/9 - theta^3/900 + theta^5/52920 below this |theta| (G3 audit m-5: the Debye
## form 1 - (4/theta)(1 - Deb_1) cancels near 0); tau_inv by the inverted series below |tau_K| = 1e-3
.dem_FRA_TAU_SMALL <- 1e-2

## softplus(x) = log(1 + e^x)
.dem_softplus <- function(x) {
  out <- x
  i <- which(!(x > 30))
  out[i] <- log1p(exp(x[i]))
  out
}
## log(e^t - 1), t > 0
.dem_logexpm1 <- function(t) {
  out <- t + log1p(-exp(-t))
  i <- which(!(t > 30))
  out[i] <- log(expm1(t[i]))
  out
}
## log(1 - e^a), a < 0 (two branches at -log 2)
.dem_log1mexp <- function(a) {
  out <- log1p(-exp(a))
  i <- which(a > -log(2))
  out[i] <- log(-expm1(a[i]))
  out
}
## log(softplus(t))
.dem_log_softplus <- function(t) {
  out <- t
  i <- which(!(t < -30))
  out[i] <- log(.dem_softplus(t[i]))
  out
}
.dem_logaddexp <- function(a, b) {
  m <- pmax(a, b)
  ifelse(is.finite(m), m + log1p(exp(-abs(a - b))), m)
}
## log(1 - exp(-exp(lx))), accurate for tiny exp(lx)
.dem_l1mee <- function(lx) {
  out <- lx - exp(lx) / 2
  i <- which(!(lx < -30))
  out[i] <- .dem_log1mexp(-exp(lx[i]))
  out
}
## DEM-K1: log(1 - h) from lh = log h (accurate when h < 1/2) or from lml = log(-log h)
.dem_lhc_from <- function(lh, lml) {
  out <- .dem_log1mexp(lh)
  i <- which(!(lh < log(0.5)))
  if (length(i)) {
    l <- lml[i]
    out[i] <- ifelse(l < -30, l - exp(l) / 2, log(-expm1(-exp(l))))
  }
  out
}
.dem_imr <- function(c) exp(stats::dnorm(c, log = TRUE) - stats::pnorm(c, log.p = TRUE))
.dem_imrp <- function(c) { l <- .dem_imr(c); -l * (c + l) }

## ---- two-tailed uniforms ----------------------------------------------------------------------
.dem_ua <- function(lu, ls, z = NULL) {
  lo <- which(lu < .dem_LCLAMP)
  if (length(lo)) { lu[lo] <- .dem_LCLAMP; ls[lo] <- .dem_log1mexp(.dem_LCLAMP) }
  hi <- which(ls < .dem_LCLAMP)
  if (length(hi)) { ls[hi] <- .dem_LCLAMP; lu[hi] <- .dem_log1mexp(.dem_LCLAMP) }
  list(lu = lu, ls = ls, z = z)
}
.dem_ua_u <- function(u) .dem_ua(log(u), log1p(-u))
.dem_ua_z <- function(z) {
  z <- pmin(pmax(z, -.dem_ZCLAMP), .dem_ZCLAMP)
  .dem_ua(stats::pnorm(z, log.p = TRUE), stats::pnorm(-z, log.p = TRUE), z)
}
.dem_flip <- function(a) list(lu = a$ls, ls = a$lu, z = if (!is.null(a$z)) -a$z)
.dem_zsc <- function(a) {
  if (!is.null(a$z)) return(a$z)
  ifelse(a$lu < a$ls, stats::qnorm(a$lu, log.p = TRUE), -stats::qnorm(a$ls, log.p = TRUE))
}
.dem_sub <- function(a, i) list(lu = a$lu[i], ls = a$ls[i], z = if (!is.null(a$z)) a$z[i])
.dem_rep_ua <- function(a, n) list(lu = rep_len(a$lu, n), ls = rep_len(a$ls, n),
                                   z = if (!is.null(a$z)) rep_len(a$z, n))

## ===========================================================================================
## Base (unrotated) tail-safe kernels: list(lh = log h, lhc = log(1 - h)) (section 3.3)
## ===========================================================================================

.dem_k_indep <- function(a1, a2, th) list(lh = a1$lu, lhc = a1$ls)

.dem_k_gauss <- function(a1, a2, rho) {
  s <- sqrt((1 - rho) * (1 + rho))
  m <- (.dem_zsc(a1) - rho * .dem_zsc(a2)) / s
  list(lh = stats::pnorm(m, log.p = TRUE), lhc = stats::pnorm(-m, log.p = TRUE))
}

.dem_k_clayton <- function(a1, a2, th) {
  n <- length(a1$lu)
  th <- rep_len(th, n)
  lh <- lhc <- numeric(n)
  s <- th < .dem_CLA_SMALL
  if (any(s)) {
    lu1 <- a1$lu[s]; ls1 <- a1$ls[s]; lu2 <- a2$lu[s]; ts <- th[s]
    lh[s] <- lu1 + log1p(ts * lu1 * (1 + lu2))
    r <- ifelse(ls1 < -30, 1, -lu1 / exp(ls1))
    lhc[s] <- ifelse(lh[s] < log(0.5), .dem_log1mexp(lh[s]),
                     ls1 + log1p(ts * exp(lu1) * r * (1 + lu2)))
  }
  b <- !s
  if (any(b)) {
    tb <- th[b]
    t <- tb * a2$lu[b] + .dem_logexpm1(-tb * a1$lu[b])
    lh[b] <- -(1 + 1 / tb) * .dem_softplus(t)
    lhc[b] <- .dem_lhc_from(lh[b], log1p(1 / tb) + .dem_log_softplus(t))
  }
  list(lh = lh, lhc = lhc)
}

.dem_k_gumbel <- function(a1, a2, th) {
  th <- pmax(rep_len(th, length(a1$lu)), 1)             # floor 1 (PanelAI erratum E-B1)
  am <- (th - 1) / th                                    # 1 - 1/theta without cancellation (D-12)
  x <- -a1$lu; y <- -a2$lu; ly <- log(y)
  lr <- th * (log(x) - ly)
  L <- .dem_softplus(lr); lL <- .dem_log_softplus(lr)
  lh <- -y * expm1(L / th) - am * L
  sx <- lL - log(th)
  t1 <- ly + ifelse(sx < -30, sx, log(expm1(exp(sx))))
  t2 <- ifelse(th > 1, log(am) + lL, -Inf)
  list(lh = lh, lhc = .dem_lhc_from(lh, .dem_logaddexp(t1, t2)))
}

## Frank, theta > 0, in log space (v0.2, D-06)
.dem_k_frank_pos <- function(a1, a2, t) {
  u1 <- exp(a1$lu); u2 <- exp(a2$lu); lt <- log(t)
  lt1 <- -t * u1 + .dem_l1mee(lt + a1$ls)               # log(e^{-t u1} - e^{-t})
  lpe <- .dem_l1mee(lt + a1$lu) - t * u2                 # log((1 - e^{-t u1}) e^{-t u2})
  Dl <- lt1 - lpe
  list(lh = -.dem_softplus(Dl), lhc = -.dem_softplus(-Dl))
}
.dem_k_frank <- function(a1, a2, th) {
  n <- length(a1$lu)
  th <- rep_len(th, n)
  lh <- lhc <- numeric(n)
  s <- which(abs(th) < .dem_FRA_SMALL)
  if (length(s)) {                                       # expansion in log space (v1.0, N-D3)
    u1 <- exp(a1$lu[s]); sv1 <- exp(a1$ls[s]); u2 <- exp(a2$lu[s]); sv2 <- exp(a2$ls[s])
    e <- (th[s] / 2) * (sv2 - u2)                        # (theta/2)(1 - 2 u2)
    lh[s] <- a1$lu[s] + log1p(e * sv1)
    lhc[s] <- a1$ls[s] + log1p(-e * u1)
  }
  p <- which(th >= .dem_FRA_SMALL)
  if (length(p)) {
    o <- .dem_k_frank_pos(.dem_sub(a1, p), .dem_sub(a2, p), th[p])
    lh[p] <- o$lh; lhc[p] <- o$lhc
  }
  m <- which(th <= -.dem_FRA_SMALL)                      # reflection C_{-t}(u1, u2) = u2 - C_t(1 - u1, u2)
  if (length(m)) {
    o <- .dem_k_frank_pos(.dem_flip(.dem_sub(a1, m)), .dem_sub(a2, m), -th[m])
    lh[m] <- o$lhc; lhc[m] <- o$lh
  }
  list(lh = lh, lhc = lhc)
}

.dem_k_joe <- function(a1, a2, th) {
  th <- pmax(rep_len(th, length(a1$lu)), 1)
  b1 <- th * a1$ls; b2 <- th * a2$ls                     # logs of (1 - u1)^theta, (1 - u2)^theta
  al <- (th - 1) / th
  lk <- .dem_logexpm1(-b2)
  lh <- .dem_log1mexp(b1) - al * .dem_softplus(b1 + lk)
  t1 <- ifelse(b1 < -30, b1, log(-.dem_log1mexp(b1)))
  t2 <- ifelse(al > 0, log(al) + .dem_log_softplus(b1 + lk), -Inf)
  list(lh = lh, lhc = .dem_lhc_from(lh, .dem_logaddexp(t1, t2)))
}

.dem_kernels <- list(independence = .dem_k_indep, gaussian = .dem_k_gauss, frank = .dem_k_frank,
                     clayton = .dem_k_clayton, gumbel = .dem_k_gumbel, joe = .dem_k_joe)

## Rotations in DEM argument order (section 3.4)
.dem_hfun <- function(a1, a2, base, rot, th) {
  f <- .dem_kernels[[base]]
  switch(as.character(rot),
    "0"   = f(a1, a2, th),
    "90"  = { o <- f(.dem_flip(a1), a2, th); list(lh = o$lhc, lhc = o$lh) },
    "180" = { o <- f(.dem_flip(a1), .dem_flip(a2), th); list(lh = o$lhc, lhc = o$lh) },
    "270" = f(a1, .dem_flip(a2), th))
}

## ===========================================================================================
## Inverse h-functions (sections 3.2, 3.4)
## ===========================================================================================

## Frank, theta > 0, w two-tailed (v1.0, N-D2)
.dem_hinv_frank_tt <- function(lw, lwc, u2, t) {
  lb <- -t * u2 + lwc
  pmin(pmax(-(.dem_logaddexp(lb, lw - t) - .dem_logaddexp(lw, lb)) / t, 0), 1)
}
## Clayton, in log space (G3 audit m-1): log v = -(1/theta) softplus(logexpm1(-theta/(1+theta) log w) - theta log u2).
## The closed form ((w^(-theta/(1+theta)) - 1) u2^(-theta) + 1)^(-1/theta) overflows once theta |log u2| > 709.8
## (|tau_K| >= 0.97) and returned v = 0. Arguments are logs, so the rotations never form 1 - w or 1 - u2.
.dem_hinv_clayton_l <- function(lw, lu2, th) {
  if (th < .dem_CLA_SMALL) return(lw)
  -.dem_softplus(.dem_logexpm1(-th / (1 + th) * lw) - th * lu2) / th
}
.dem_hinv_base <- function(w, u2, base, th) {
  switch(base,
    independence = w,
    gaussian = stats::pnorm(sqrt((1 - th) * (1 + th)) * stats::qnorm(w) + th * stats::qnorm(u2)),
    clayton = exp(.dem_hinv_clayton_l(log(w), log(u2), th)),
    frank = if (abs(th) < .dem_FRA_SMALL) w else {
      lw <- log(w); lwc <- log1p(-w)
      if (th > 0) .dem_hinv_frank_tt(lw, lwc, u2, th) else 1 - .dem_hinv_frank_tt(lwc, lw, u2, -th)
    },
    {                                                    # gumbel, joe: bisection
      lo <- rep(0, length(w)); hi <- rep(1, length(w))
      for (k in 1:80) {
        mid <- (lo + hi) / 2
        up <- exp(.dem_hfun(.dem_ua_u(mid), .dem_ua_u(u2), base, 0, th)$lh) < w
        lo[up] <- mid[up]; hi[!up] <- mid[!up]
      }
      (lo + hi) / 2
    })
}
.dem_hinv_rot <- function(w, u2, base, rot, th) {
  if (base == "clayton") {                               # w and u2 two-tailed (m-1; as Frank, N-D2)
    lw <- log(w); lwc <- log1p(-w); lu <- log(u2); luc <- log1p(-u2)
    return(switch(as.character(rot),
      "0"   = exp(.dem_hinv_clayton_l(lw, lu, th)),
      "90"  = -expm1(.dem_hinv_clayton_l(lwc, lu, th)),
      "180" = -expm1(.dem_hinv_clayton_l(lwc, luc, th)),
      "270" = exp(.dem_hinv_clayton_l(lw, luc, th))))
  }
  switch(as.character(rot),
    "0"   = .dem_hinv_base(w, u2, base, th),
    "90"  = 1 - .dem_hinv_base(1 - w, u2, base, th),
    "180" = 1 - .dem_hinv_base(1 - w, 1 - u2, base, th),
    "270" = .dem_hinv_base(w, 1 - u2, base, th))
}
## Default for a family without `hinv`: bisection on v in (0, 1), 60 halvings (section 3.1)
.dem_hinv_bisect <- function(h, w, u, theta, iter = 60L) {
  n <- max(length(w), length(u)); w <- rep_len(w, n); u <- rep_len(u, n)
  lo <- rep(0, n); hi <- rep(1, n)
  for (k in seq_len(iter)) {
    mid <- (lo + hi) / 2
    up <- h(mid, u, theta) < w
    lo[up] <- mid[up]; hi[!up] <- mid[!up]
  }
  (lo + hi) / 2
}

## ===========================================================================================
## Kendall's tau and its inverse (section 3.2, P-D11)
## ===========================================================================================

.dem_debye1 <- function(th) {
  if (abs(th) < 1e-10) return(1)
  stats::integrate(function(t) ifelse(t == 0, 1, t / expm1(t)), 0, th,
                   rel.tol = 1e-13, abs.tol = 0)$value / th
}
.dem_tau_base1 <- function(base, th) {
  switch(base,
    independence = 0,
    gaussian = 2 / pi * asin(th),
    clayton = th / (th + 2),
    gumbel = 1 - 1 / th,
    frank = if (abs(th) < .dem_FRA_TAU_SMALL) th / 9 - th^3 / 900 + th^5 / 52920 else   # series (m-5)
      1 - 4 / th * (1 - .dem_debye1(th)),
    joe = if (abs(th - 2) < 1e-8) 1 - (pi^2 / 6 - 1) else
      1 + 2 / (2 - th) * (digamma(2) - digamma(2 / th + 1)))
}
.dem_tau_base <- function(base, th) vapply(th, function(t) .dem_tau_base1(base, t), numeric(1))
.dem_tau_inv_base <- function(base, t) {
  switch(base,
    independence = numeric(0),
    gaussian = sin(pi * t / 2),
    clayton = 2 * t / (1 - t),
    gumbel = 1 / (1 - t),
    frank = if (abs(t) < .dem_FRA_TAU_SMALL / 10)          # inverted series (m-5): theta = 9t + 7.29t^3 + c5 t^5
      9 * t + 7.29 * t^3 + 9 * (1.9683 - 59049 / 52920) * t^5 else
      stats::uniroot(function(x) .dem_tau_base1("frank", x) - t,
                     if (t > 0) c(1e-8, 1e4) else c(-1e4, -1e-8), tol = 1e-13)$root,
    joe = stats::uniroot(function(x) .dem_tau_base1("joe", x) - t, c(1 + 1e-12, 1e4), tol = 1e-13)$root)
}
## Registry default for a missing tau_inv (section 3.1; v1.0, N-D1: tol = 1e-14)
.dem_tau_inv_default <- function(tau_f, linkinv, t) {
  linkinv(stats::uniroot(function(eta) tau_f(linkinv(eta)) - t, c(-1, 1),
                         extendInt = "yes", tol = 1e-14)$root)
}

## ===========================================================================================
## Built-in families (section 3.2)
## ===========================================================================================

.dem_builtin <- function(base, rot = 0) {
  force(base); force(rot)
  name <- if (rot == 0) base else paste0(base, rot)
  one <- base != "independence"
  sgn <- if (base %in% c("independence", "gaussian", "frank")) 0 else if (rot %in% c(90, 270)) -1 else 1
  links <- switch(base,
    independence = list(linkinv = function(eta) numeric(0), link = function(theta) numeric(0),
                        start = numeric(0), lower = -Inf, upper = Inf, indep = NA_real_),
    gaussian = list(linkinv = function(eta) tanh(eta), link = function(theta) atanh(theta),
                    start = 0, lower = -1, upper = 1, indep = 0),
    frank = list(linkinv = function(eta) eta, link = function(theta) theta,
                 start = 0, lower = -Inf, upper = Inf, indep = 0),
    clayton = list(linkinv = function(eta) exp(eta), link = function(theta) log(theta),
                   start = 1, lower = 0, upper = Inf, indep = 0),
    gumbel = list(linkinv = function(eta) 1 + exp(eta), link = function(theta) log(theta - 1),
                  start = 1.5, lower = 1, upper = Inf, indep = 1),
    joe = list(linkinv = function(eta) 1 + exp(eta), link = function(theta) log(theta - 1),
               start = 1.5, lower = 1, upper = Inf, indep = 1))
  log_h <- function(a1, a2, theta) .dem_hfun(a1, a2, base, rot, theta)
  h <- function(v, u, theta) {
    n <- max(length(v), length(u))
    exp(.dem_hfun(.dem_ua_u(rep_len(v, n)), .dem_ua_u(rep_len(u, n)), base, rot, theta)$lh)
  }
  hinv <- function(w, u, theta) {
    n <- max(length(w), length(u))
    .dem_hinv_rot(rep_len(w, n), rep_len(u, n), base, rot, theta)
  }
  tau <- function(theta) {
    if (!one) return(0)
    t0 <- .dem_tau_base(base, theta)
    if (rot %in% c(90, 270)) -t0 else t0
  }
  tau_inv <- function(tau) {
    if (!one) return(numeric(0))
    t <- if (rot %in% c(90, 270)) -tau else tau
    if (base %in% c("frank", "joe")) return(vapply(t, function(x) .dem_tau_inv_base(base, x), numeric(1)))  # N-3
    .dem_tau_inv_base(base, t)
  }
  cond_mean <- if (base == "gaussian") {
    function(c, theta, select = TRUE) {
      if (select) theta * .dem_imr(c) else -theta * .dem_imr(-c)
    }
  } else if (base == "independence") {
    function(c, theta, select = TRUE) rep(0, length(c))
  } else NULL
  structure(list(name = name, h = h, npar = if (one) 1L else 0L,
                 linkinv = links$linkinv, link = links$link, start = links$start,
                 par_names = if (one) "theta" else character(0),
                 tau = tau, cond_mean = cond_mean, hinv = hinv, log_h = log_h, tau_inv = tau_inv,
                 sign = sgn, indep = links$indep, lower = links$lower, upper = links$upper,
                 exchangeable = rot %in% c(0, 180),
                 base = base, rotation = rot, origin = "AInferEcon", tail_safe = TRUE),
            class = "ie_copula")
}

.dem_builtin_names <- function() {
  c("independence", "gaussian", "frank",
    paste0("clayton", c("", "90", "180", "270")), paste0("gumbel", c("", "90", "180", "270")),
    paste0("joe", c("", "90", "180", "270")))
}

## ===========================================================================================
## Registry (section 3.1)
## ===========================================================================================

.dem_registry <- new.env(parent = emptyenv())

.dem_reg <- function() {
  if (is.null(.dem_registry$families)) {
    fams <- list()
    for (b in c("independence", "gaussian", "frank")) fams[[b]] <- .dem_builtin(b, 0)
    for (b in c("clayton", "gumbel", "joe")) for (r in c(0, 90, 180, 270)) {
      f <- .dem_builtin(b, r); fams[[f$name]] <- f
    }
    .dem_registry$families <- fams
    .dem_registry$warned <- character(0)
  }
  .dem_registry
}

## Fill the optional fields of a registered family with their defaults (table of section 3.1)
.dem_complete <- function(fam) {
  if (inherits(fam, "ie_copula") && identical(fam$origin, "AInferEcon")) return(fam)
  origin <- if (inherits(fam, "roy_dependence")) "RoyAI" else if (!is.null(fam$origin)) fam$origin else "user"
  h <- fam$h
  out <- unclass(fam)
  out$npar <- as.integer(fam$npar)
  if (is.null(out$par_names)) out$par_names <- if (out$npar == 1L) "theta" else paste0("theta", seq_len(out$npar))
  out$tail_safe <- !is.null(fam$log_h)
  if (is.null(fam$hinv)) out$hinv <- function(w, u, theta) .dem_hinv_bisect(h, w, u, theta)
  if (is.null(fam$log_h)) {
    nm <- fam$name
    out$log_h <- function(a1, a2, theta) {
      reg <- .dem_reg()
      if (!(nm %in% reg$warned)) {
        message("family ", nm, " is not tail-safe")
        reg$warned <- c(reg$warned, nm)
      }
      hv <- h(exp(a1$lu), exp(a2$lu), theta)
      list(lh = log(hv), lhc = log1p(-hv))
    }
  }
  if (is.null(fam$tau_inv) && !is.null(fam$tau) && out$npar == 1L) {
    tf <- fam$tau; li <- fam$linkinv
    out$tau_inv <- function(tau) .dem_tau_inv_default(tf, li, tau)
  }
  if (is.null(fam$sign)) out$sign <- 0
  if (is.null(fam$indep)) out$indep <- NA_real_
  if (is.null(fam$lower)) out$lower <- -Inf
  if (is.null(fam$upper)) out$upper <- Inf
  if (is.null(fam$exchangeable)) out$exchangeable <- NA
  if (is.null(fam$base)) out$base <- fam$name
  if (is.null(fam$rotation)) out$rotation <- 0
  out$origin <- origin
  structure(out, class = c("ie_copula", setdiff(class(fam), "ie_copula")))
}

## Validation on registration (section 3.6); returns invisible TRUE or stops
.dem_validate <- function(fam) {
  req <- c("name", "h", "npar", "linkinv", "link", "start", "par_names")
  miss <- req[!req %in% names(fam) | vapply(req, function(r) is.null(fam[[r]]), logical(1))]
  if (length(miss)) .dem_stop("copula family is missing the required field(s): ", paste(miss, collapse = ", "), ".")
  if (!is.character(fam$name) || length(fam$name) != 1L || !nzchar(fam$name))
    .dem_stop("'name' must be a non-empty character string.")
  for (f in c("h", "linkinv", "link")) if (!is.function(fam[[f]])) .dem_stop("'", f, "' must be a function.")
  if (!is.numeric(fam$npar) || length(fam$npar) != 1L || !(fam$npar %in% 0:2))
    .dem_stop("'npar' must be 0, 1 or 2.")
  np <- as.integer(fam$npar)
  if (!is.numeric(fam$start) || length(fam$start) != np) .dem_stop("'start' must be numeric of length npar.")
  if (!is.character(fam$par_names) || length(fam$par_names) != np) .dem_stop("'par_names' must be character of length npar.")
  for (f in c("tau", "cond_mean", "hinv", "log_h", "tau_inv"))
    if (!is.null(fam[[f]]) && !is.function(fam[[f]])) .dem_stop("'", f, "' must be a function.")
  nm <- fam$name
  ## link and linkinv are mutual inverses
  for (eta in c(-1, 0, 1)) {
    e <- rep(eta, np)
    if (np && max(abs(fam$link(fam$linkinv(e)) - e)) > 1e-8)
      .dem_stop("family ", nm, ": link(linkinv(eta)) differs from eta at eta = ", eta, ".")
  }
  e0 <- if (np) fam$link(fam$start) else numeric(0)
  thetas <- if (np) list(fam$linkinv(e0), fam$linkinv(e0 - 0.5), fam$linkinv(e0 + 0.5)) else list(numeric(0))
  g9 <- c(0.01, 0.1, 0.2, 0.35, 0.5, 0.65, 0.8, 0.9, 0.99)
  G <- expand.grid(v = g9, u = g9)
  for (th in thetas) {
    hv <- fam$h(G$v, G$u, th)
    if (length(hv) != nrow(G) || any(!is.finite(hv)) || any(hv < 0) || any(hv > 1))
      .dem_stop("family ", nm, ": h(v, u, theta) is not in [0, 1] on the check grid.")
    M <- matrix(hv, length(g9))
    if (any(apply(M, 2, diff) < -1e-12))
      .dem_stop("family ", nm, ": h(v, u, theta) is not non-decreasing in v.")
    for (v in c(0.1, 0.5, 0.9)) {
      I <- stats::integrate(function(u) fam$h(rep(v, length(u)), u, th), 0, 1,
                            rel.tol = 1e-10, subdivisions = 1000L)$value
      if (abs(I - v) > 1e-6)
        .dem_stop("family ", nm, ": the integral of h(v, u, theta) over u is ", format(I, digits = 8),
                  " at v = ", v, " (must equal v; the arguments of h may be swapped: h(v, u, theta) = Pr(V <= v | U = u)).")
    }
    if (!is.null(fam$hinv)) {
      w <- fam$hinv(G$v, G$u, th)
      if (max(abs(fam$h(w, G$u, th) - G$v)) > 1e-8)
        .dem_stop("family ", nm, ": h(hinv(w, u), u) differs from w by more than 1e-8.")
    }
    if (!is.null(fam$log_h)) {
      o <- fam$log_h(.dem_ua_u(G$v), .dem_ua_u(G$u), th)
      if (max(abs(exp(o$lh) - hv)) > 1e-12 || max(abs(exp(o$lhc) - (1 - hv))) > 1e-12)
        .dem_stop("family ", nm, ": exp(log_h) differs from h by more than 1e-12.")
    }
  }
  invisible(TRUE)
}

#' Register a copula family for the dem_ layer
#'
#' Adds a dependence family to the copula registry used by [dem_twopart()],
#' [dem_select()] and [dem_copula()]. The contract of a family is
#' exactly the field list of RoyAI's `roy_dependence` objects, so a RoyAI
#' family registers unchanged; optional AInferEcon fields add a tail-safe
#' log-scale h-function and other conveniences.
#'
#' A family is a list with the required fields `name`, `h(v, u, theta)`
#' (the conditional distribution Pr(V <= v | U = u) on uniforms, `v` the
#' participation uniform and `u` the intensity uniform), `npar`, `linkinv`,
#' `link`, `start` and `par_names`, optionally `tau(theta)` and
#' `cond_mean(c, theta, select)`, plus the optional AInferEcon fields
#' `hinv(w, u, theta)`, `log_h(a1, a2, theta)` (returning `list(lh, lhc)` =
#' log h and log(1 - h) on two-tailed uniforms `list(lu, ls, z)`),
#' `tau_inv(tau)`, `sign`, `indep`, `lower`, `upper` and `exchangeable`.
#' Missing optional fields take these defaults: `hinv` by
#' bisection (60 halvings), `log_h` from the plain `h` (with a one-time message
#' that the family is not tail-safe), `tau_inv` by `uniroot()` on the link
#' scale.
#'
#' On registration the family is validated: required fields and their types,
#' `link(linkinv(eta)) = eta`, `h` in \[0, 1\] and non-decreasing in `v` on a
#' 9 x 9 grid, the normalisation `int h(v, u, theta) du = v` (which catches a
#' swapped argument order), and the optional `hinv` and `log_h` against `h`.
#'
#' The registry functions belong to the package core (`ie_`); in version
#' 0.0.0.9003 they are defined in the file of the `dem_` layer.
#'
#' @param family A list of class `"ie_copula"` or `"roy_dependence"` (RoyAI).
#' @param overwrite Replace a registered family of the same name?
#' @return `ie_register_copula()` returns the completed family invisibly.
#'   `ie_copulas()` returns a data frame with one row per registered family
#'   and columns `name`, `npar`, `sign`, `tail_safe` (whether a tail-safe
#'   `log_h` is present) and `origin` (`"AInferEcon"`, `"RoyAI"` or `"user"`).
#' @family dem
#' @examples
#' ie_copulas()
#' ## a RoyAI-style Gaussian family (tau-free, correlation parameter) under a new name
#' g <- structure(list(name = "my_gaussian", npar = 1L, par_names = "rho",
#'   h = function(v, u, theta) pnorm((qnorm(v) - theta * qnorm(u)) / sqrt(1 - theta^2)),
#'   linkinv = tanh, link = atanh, start = 0,
#'   tau = function(theta) 2 / pi * asin(theta)), class = "roy_dependence")
#' ie_register_copula(g, overwrite = TRUE)
#' ie_copulas()[ie_copulas()$name == "my_gaussian", ]
#' @export
ie_register_copula <- function(family, overwrite = FALSE) {
  if (!inherits(family, "ie_copula") && !inherits(family, "roy_dependence"))
    .dem_stop("'family' must be an object of class \"ie_copula\" or \"roy_dependence\".")
  if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite))
    .dem_stop("'overwrite' must be TRUE or FALSE.")
  .dem_validate(family)
  reg <- .dem_reg()
  if (!overwrite && !is.null(reg$families[[family$name]]))
    .dem_stop("copula family '", family$name, "' is already registered; use overwrite = TRUE.")
  fam <- .dem_complete(family)
  if (identical(fam$origin, "AInferEcon") && !(family$name %in% .dem_builtin_names())) fam$origin <- "user"
  fams <- reg$families
  fams[[fam$name]] <- fam
  reg$families <- fams
  reg$warned <- setdiff(reg$warned, fam$name)
  invisible(fam)
}

#' @rdname ie_register_copula
#' @export
ie_copulas <- function() {
  fams <- .dem_reg()$families
  data.frame(name = names(fams),
             npar = vapply(fams, function(f) as.integer(f$npar), integer(1)),
             sign = vapply(fams, function(f) as.numeric(f$sign), numeric(1)),
             tail_safe = vapply(fams, function(f) isTRUE(f$tail_safe), logical(1)),
             origin = vapply(fams, function(f) f$origin, character(1)),
             stringsAsFactors = FALSE, row.names = NULL)
}

## Resolve a family argument (name, ie_copula or roy_dependence) and a rotation to a registry entry
.dem_family <- function(family, rotation = 0) {
  if (!is.numeric(rotation) || length(rotation) != 1L || !(rotation %in% c(0, 90, 180, 270)))
    .dem_stop("'rotation' must be one of 0, 90, 180, 270.")
  reg <- .dem_reg()
  if (inherits(family, "ie_copula") || inherits(family, "roy_dependence")) {
    nm <- family$name
    old <- reg$families[[nm]]
    if (is.null(old)) {
      message("registering copula family '", nm, "'")
      ie_register_copula(family)
    } else if (!(identical(old$h, family$h) || identical(deparse(old$h), deparse(family$h)))) {
      .dem_stop("a different copula family named '", nm, "' is registered; rename the family or call ",
                "ie_register_copula(family, overwrite = TRUE).")
    }
    family <- nm
  }
  if (!is.character(family) || length(family) != 1L) .dem_stop("'family' must be a registered family name.")
  if (rotation != 0) {
    if (!(family %in% c("clayton", "gumbel", "joe")))
      .dem_stop("rotation is allowed only for the families clayton, gumbel and joe (got '", family, "').")
    family <- paste0(family, rotation)
  }
  fam <- reg$families[[family]]
  if (is.null(fam))
    .dem_stop("unknown copula family '", family, "'. Registered: ", paste(names(reg$families), collapse = ", "), ".")
  fam
}

## ===========================================================================================
## dem_copula (section 10)
## ===========================================================================================

#' A copula family bound to a parameter value
#'
#' Returns a registered copula family ([ie_copulas()]) bound to a value
#' of its parameter, given either on the natural scale (`theta`) or as
#' Kendall's tau (`tau`). The object carries the h-function, its inverse and a
#' simulator in DEM argument order: the first argument is the participation
#' uniform, the second (conditioning) argument the intensity uniform.
#'
#' Rotations by 90, 180 and 270 degrees are defined in DEM order and coincide
#' with VineCopula's rotated families. RoyAI writes its copula with the outcome
#' first, so RoyAI's "90-degree" Clayton and Gumbel are DEM's 270-degree
#' families.
#'
#' @param family A registered family name (see [ie_copulas()]), or an
#'   `ie_copula` / `roy_dependence` object.
#' @param rotation 0, 90, 180 or 270; allowed for `clayton`, `gumbel` and
#'   `joe` only. `family = "clayton90"` is the same as `family = "clayton",
#'   rotation = 90`.
#' @param theta Copula parameter on the natural scale.
#' @param tau Kendall's tau. Exactly one of `theta` and `tau` is given (none
#'   for the independence family).
#' @return An object of class `"dem_copula"`: a list with `family` (the
#'   registry entry), `rotation`, `theta`, `tau_K` and the functions
#'   `h(v, u)`, `hinv(w, u)` and `sim(n)`. `sim(n)` draws u2 and u3 from
#'   U(0, 1), in that order, and returns `u1 = hinv(u3, u2)` and `u2` (a
#'   two-column matrix); it uses the caller's random-number stream.
#' @family dem
#' @examples
#' cop <- dem_copula("clayton", tau = 0.4)
#' cop$theta
#' cop$h(c(0.2, 0.9), c(0.7, 0.1))
#' set.seed(1); head(cop$sim(5))
#' dem_copula("gumbel", rotation = 270, tau = -0.4)$theta
#' @export
dem_copula <- function(family, rotation = 0, theta = NULL, tau = NULL) {
  fam <- .dem_family(family, rotation)
  if (fam$npar == 0L) {
    th <- numeric(0); tk <- 0
  } else {
    if (fam$npar != 1L) .dem_stop("dem_copula() supports one-parameter families only.")
    if (is.null(theta) == is.null(tau)) .dem_stop("give exactly one of 'theta' and 'tau'.")
    if (!is.null(tau)) {
      if (!is.numeric(tau) || length(tau) != 1L || !is.finite(tau) || abs(tau) >= 1)
        .dem_stop("'tau' must be a number in (-1, 1).")
      if (fam$sign != 0 && sign(tau) != fam$sign) {
        b <- fam$base
        .dem_stop(fam$name, " allows tau_K ", if (fam$sign > 0) "> 0" else "< 0", "; use ",
                  if (b %in% c("clayton", "gumbel", "joe"))
                    paste0("rotation ", if (fam$sign > 0) "90 or 270 for tau_K < 0" else "0 or 180 for tau_K > 0")
                  else "another family", ".")
      }
      if (is.null(fam$tau_inv)) .dem_stop("family ", fam$name, " has no tau(); give 'theta'.")
      th <- fam$tau_inv(tau)
    } else {
      if (!is.numeric(theta) || length(theta) != 1L || !is.finite(theta)) .dem_stop("'theta' must be a finite number.")
      if (theta < fam$lower || theta > fam$upper)
        .dem_stop("'theta' must be in [", fam$lower, ", ", fam$upper, "] for family ", fam$name, ".")
      th <- theta
    }
    tk <- if (!is.null(fam$tau)) fam$tau(th) else NA_real_
  }
  out <- list(family = fam, rotation = fam$rotation, theta = th, tau_K = tk,
              h = function(v, u) fam$h(v, u, th),
              hinv = function(w, u) fam$hinv(w, u, th),
              sim = function(n) {
                u2 <- stats::runif(n); u3 <- stats::runif(n)
                cbind(u1 = fam$hinv(u3, u2, th), u2 = u2)
              })
  structure(out, class = "dem_copula")
}

#' @export
print.dem_copula <- function(x, ...) .ie_wrap_print(x, function() {
  cat("<dem_copula> family ", x$family$name, if (length(x$theta)) sprintf(", theta = %.6g", x$theta),
      sprintf(", tau_K = %.6g", x$tau_K), "\n", sep = "")
  invisible(x)
})

#' @export
print.ie_copula <- function(x, ...) .ie_wrap_print(x, function() {
  cat("<ie_copula> ", x$name, " (npar ", x$npar, ", sign ", x$sign, ", tail-safe ",
      isTRUE(x$tail_safe) || !is.null(x$log_h), ", origin ", if (is.null(x$origin)) "user" else x$origin, ")\n", sep = "")
  invisible(x)
})

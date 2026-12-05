# Layer reb_: rebound and Jevons (construct C6, hypothesis H-TKC).
# Implements the frozen specification REB v1.0 (02_Monograph/specs/REB_v1.0.md, 3 Dec 2026).
# Base R, stats, utils and numDeriv only. Internal helpers are prefixed `.reb_`.
# The engine ports the cluster_vcov, demean, fit_ols and fit_iv helpers of the Inference
# Economy draft with the changes of section 11 of the specification.

## ===========================================================================
## Conditions, arguments, seeds
## ===========================================================================

.reb_cond <- function(class, type, msg) {
  structure(class = c(class, paste0("reb_", type), type, "condition"),
            list(message = msg, call = NULL))
}
.reb_abort <- function(class, ...) stop(.reb_cond(class, "error", paste0(...)))
.reb_warn <- function(class, ...) warning(.reb_cond(class, "warning", paste0(...)))
.reb_inform <- function(class, ...) message(.reb_cond(class, "message", paste0(..., "\n")))
.reb_or <- function(a, b) if (is.null(a)) b else a

.reb_match <- function(arg, choices, name) {
  if (identical(arg, choices)) return(choices[1L])
  if (!is.character(arg) || length(arg) != 1L || is.na(arg) || !arg %in% choices) {
    .reb_abort("reb_error_input", "'", name, "' must be one of ",
               paste0("\"", choices, "\"", collapse = ", "), ".")
  }
  arg
}

.reb_chr <- function(x, name, null_ok = TRUE, len1 = TRUE) {
  if (is.null(x)) {
    if (null_ok) return(invisible(NULL))
    .reb_abort("reb_error_input", "'", name, "' is required.")
  }
  if (!is.character(x) || anyNA(x) || length(x) < 1L || (len1 && length(x) != 1L) || any(!nzchar(x))) {
    .reb_abort("reb_error_input", "'", name, "' must be ",
               if (len1) "one column name" else "a character vector of column names", ".")
  }
  invisible(x)
}

## Seed convention (X-05): with `seed`, run `expr` from set.seed(seed) and restore the caller's
## random-number state on exit; with `seed = NULL`, use and advance the caller's stream.
.reb_with_seed <- function(seed, expr) {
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

## ===========================================================================
## Data rules (section 1.4) and the variance choice (section 2.1)
## ===========================================================================

.reb_resolve_vcov <- function(vcov, id, time, cluster, fe, fun) {
  if (is.null(vcov)) {
    vcov <- if (!is.null(id) || !is.null(cluster)) "cluster" else if (!is.null(time)) "NW" else "HC1"
  }
  vcov <- .reb_match(vcov, c("cluster", "HC1", "HC3", "NW", "classical"), "vcov")
  if (vcov == "cluster" && is.null(id) && is.null(cluster)) {
    .reb_abort("reb_error_input", fun, "(): vcov = \"cluster\" needs 'id' or 'cluster'.")
  }
  if (vcov %in% c("HC1", "HC3", "NW") && fe != "none") {
    .reb_abort("reb_error_input", fun, "(): vcov = \"", vcov, "\" is allowed with fe = \"none\" only; ",
               "with fixed effects use the cluster-robust variance.")
  }
  if (fe %in% c("unit", "twoway") && is.null(id)) {
    .reb_abort("reb_error_input", fun, "(): fe = \"", fe, "\" needs 'id'.")
  }
  if (fe %in% c("time", "twoway") && is.null(time)) {
    .reb_abort("reb_error_input", fun, "(): fe = \"", fe, "\" needs 'time'.")
  }
  vcov
}

## Columns, estimation sample (no NA in any column used), uniqueness of (id, time), sort by id
## then time (rule 3).
.reb_prep <- function(data, num, id, time, cluster, fun) {
  if (!is.data.frame(data)) .reb_abort("reb_error_input", fun, "(): 'data' must be a data frame.")
  .reb_chr(id, "id"); .reb_chr(time, "time"); .reb_chr(cluster, "cluster")
  allc <- unique(c(num, id, time, cluster))
  miss <- setdiff(allc, names(data))
  if (length(miss)) {
    .reb_abort("reb_error_input", fun, "(): column(s) not found in 'data': ", paste(miss, collapse = ", "), ".")
  }
  for (nm in num) {
    if (!is.numeric(data[[nm]])) .reb_abort("reb_error_input", fun, "(): column '", nm, "' is not numeric.")
  }
  if (!is.null(time)) {
    tv <- data[[time]]
    ok <- inherits(tv, "Date") ||
      (is.numeric(tv) && all(is.na(tv) | (is.finite(tv) & abs(tv - round(tv)) < 1e-8)))
    if (!ok) .reb_abort("reb_error_input", fun, "(): 'time' must be integer-valued or a Date.")
  }
  keep <- stats::complete.cases(data[allc])
  d <- data[keep, allc, drop = FALSE]
  if (!nrow(d)) .reb_abort("reb_error_input", fun, "(): no row without missing values.")
  keys <- c(id, time)
  if (!is.null(time) && any(duplicated(d[keys]))) {
    .reb_abort("reb_error_input", fun, "(): the pair (id, time) is not unique.")
  }
  if (length(keys)) {
    o <- do.call(order, c(unname(as.list(d[keys])), list(method = "radix")))
    d <- d[o, , drop = FALSE]
  }
  rownames(d) <- NULL
  list(d = d, n_dropped = sum(!keep))
}

.reb_positive <- function(d, col, what, fun) {
  if (is.null(col)) return(invisible(NULL))
  v <- d[[col]]
  if (what == "tokens" && any(v == 0)) {
    .reb_abort("reb_error_input", fun, "(): column '", col, "' (tokens) contains zeros. Zero usage is the ",
               "business of the two-part model: use dem_twopart(). Rows are never dropped silently.")
  }
  if (any(!is.finite(v)) || any(v <= 0)) {
    .reb_abort("reb_error_input", fun, "(): column '", col, "' (", what,
               ") must be finite and strictly positive.")
  }
  invisible(NULL)
}

.reb_nw_check <- function(d, id, time, fun) {
  if (is.null(time)) .reb_abort("reb_error_input", fun, "(): vcov = \"NW\" needs 'time' (one sorted series).")
  if (!is.null(id) && length(unique(d[[id]])) > 1L) {
    .reb_abort("reb_error_input", fun, "(): vcov = \"NW\" is for one time series; the data hold ",
               length(unique(d[[id]])), " units.")
  }
  tv <- as.numeric(d[[time]])
  if (length(tv) > 1L) {
    dt <- diff(tv)
    gap <- if (inherits(d[[time]], "Date")) max(dt) > 1.15 * min(dt) else any(abs(dt - 1) > 1e-8)
    if (gap) .reb_abort("reb_error_input", fun, "(): vcov = \"NW\" needs a series with no gaps.")
  }
  invisible(NULL)
}

## ===========================================================================
## Engine (section 3): within transform, OLS / 2SLS, variance
## ===========================================================================

.reb_within <- function(v, id, time, fe, tol = 1e-12, maxit = 10000L) {
  switch(fe,
    none = v,
    unit = v - stats::ave(v, id),
    time = v - stats::ave(v, time),
    twoway = {
      if (length(v) == length(unique(id)) * length(unique(time))) {
        v - stats::ave(v, id) - stats::ave(v, time) + mean(v)          # balanced: exact (ported `demean`)
      } else {                                                          # unbalanced: alternating projections
        sc <- max(1, max(abs(v)))
        for (it in seq_len(maxit)) {
          v <- v - stats::ave(v, id)
          v <- v - stats::ave(v, time)
          if (max(abs(stats::ave(v, id))) <= tol * sc) break
        }
        if (max(abs(stats::ave(v, id))) > 1e-10 * sc || max(abs(stats::ave(v, time))) > 1e-10 * sc) {
          .reb_abort("reb_not_identified", "the two-way within transform did not converge.")
        }
        v
      }
    })
}

.reb_tr <- function(M, id, time, fe) {
  M <- as.matrix(M)
  out <- matrix(unlist(lapply(seq_len(ncol(M)), function(j) .reb_within(M[, j], id, time, fe))),
                nrow = nrow(M))
  dimnames(out) <- dimnames(M)
  out
}

.reb_nw_lag <- function(n, nw_lag) {
  L <- if (is.null(nw_lag)) floor(4 * (n / 100)^(2 / 9)) else as.integer(nw_lag)
  max(0L, min(as.integer(L), n - 1L))
}

.reb_vcov <- function(W, e, bread, type, cl = NULL, nw_lag = NULL, k_abs = 0) {
  n <- nrow(W); K <- ncol(W)
  switch(type,
    cluster = {                                                       # ported `cluster_vcov`
      G <- length(unique(cl)); S <- rowsum(W * e, cl)
      (G / (G - 1)) * ((n - 1) / (n - K)) * bread %*% crossprod(S) %*% bread },
    HC1 = (n / (n - K)) * bread %*% crossprod(W * e) %*% bread,
    HC3 = { h <- rowSums((W %*% bread) * W); bread %*% crossprod(W * (e / (1 - h))) %*% bread },
    NW = {
      L <- .reb_nw_lag(n, nw_lag)
      s <- W * e; M <- crossprod(s)
      for (l in seq_len(L)) {
        Gl <- crossprod(s[(l + 1):n, , drop = FALSE], s[1:(n - l), , drop = FALSE])
        M <- M + (1 - l / (L + 1)) * (Gl + t(Gl))
      }
      (n / (n - K)) * bread %*% M %*% bread },
    classical = sum(e^2) / (n - K - k_abs) * bread)
}

.reb_qr_short <- function(M) {
  nr <- sqrt(colSums(M^2))
  q <- qr(sweep(M, 2, nr, "/"), tol = 1e-9)
  if (q$rank < ncol(M)) colnames(M)[q$pivot[(q$rank + 1L):ncol(M)]] else character(0)
}

## X: n x k named regressors; Zx: NULL (OLS) or excluded instruments + exogenous columns of X.
.reb_engine <- function(y, X, Zx = NULL, id = NULL, time = NULL, fe = "none", vcov = "cluster",
                        cl = id, nw_lag = NULL) {
  X <- as.matrix(X)
  yt <- .reb_within(y, id, time, fe)
  Xt <- .reb_tr(X, id, time, fe)
  Zt <- if (!is.null(Zx)) .reb_tr(Zx, id, time, fe) else NULL
  cen <- sqrt(colSums(sweep(X, 2, colMeans(X))^2))
  absorbed <- sqrt(colSums(Xt^2)) <= 1e-8 * cen                       # rank rule 1
  if (any(absorbed)) {
    .reb_abort("reb_not_identified", "absorbed by the fixed effects: ",
               paste(colnames(X)[absorbed], collapse = ", "))
  }
  if (fe == "none") {
    Xt <- cbind(`(Intercept)` = 1, Xt)
    if (!is.null(Zt)) Zt <- cbind(`(Intercept)` = 1, Zt)
  }
  short <- .reb_qr_short(Xt)                                          # rank rule 2
  if (length(short)) {
    .reb_abort("reb_not_identified", "collinear regressors after the within transform: ",
               paste(short, collapse = ", "))
  }
  if (is.null(Zt)) {
    W <- Xt
  } else {
    if (ncol(Zt) < ncol(Xt)) {                                        # rank rule 3
      .reb_abort("reb_underidentified", "fewer instruments (", ncol(Zt), ") than regressors (", ncol(Xt), ").")
    }
    shortz <- .reb_qr_short(Zt)
    if (length(shortz)) {
      .reb_abort("reb_not_identified", "collinear instruments after the within transform: ",
                 paste(shortz, collapse = ", "))
    }
    W <- Zt %*% solve(crossprod(Zt), crossprod(Zt, Xt)); colnames(W) <- colnames(Xt)
  }
  bread <- solve(crossprod(W))
  b <- drop(bread %*% crossprod(W, yt)); names(b) <- colnames(Xt)
  e <- drop(yt - Xt %*% b)                                            # residuals use the actual regressors
  n <- length(yt); K <- ncol(Xt)
  k_abs <- switch(fe, none = 0, unit = length(unique(id)), time = length(unique(time)),
                  twoway = length(unique(id)) + length(unique(time)) - 1)
  V <- .reb_vcov(W, e, bread, vcov, cl, nw_lag, k_abs); dimnames(V) <- list(names(b), names(b))
  G <- if (vcov == "cluster") length(unique(cl)) else NA_integer_
  df <- if (vcov == "cluster") G - 1 else n - K - k_abs
  h <- if (vcov == "HC3") rowSums((W %*% bread) * W) else NULL
  list(coef = b, V = V, se = sqrt(diag(V)), resid = e, n = n, K = K, G = G, df = df, fe = fe,
       vcov = vcov, k_abs = k_abs, r2_within = 1 - sum(e^2) / sum((yt - mean(yt))^2),
       yt = yt, Xt = Xt, Zt = Zt, W = W, bread = bread, h = h, cl = cl, nw_lag = nw_lag)
}

## ===========================================================================
## Fieller set, weak-instrument diagnostics, rank statistic (sections 7.3 and 8.2)
## ===========================================================================

## Set of theta with (num - theta * den)^2 <= crit^2 (Vnn - 2 theta Vnd + theta^2 Vdd).
.reb_fieller <- function(num, den, Vnn, Vnd, Vdd, crit) {
  A <- den^2 - crit^2 * Vdd; B <- -2 * (num * den - crit^2 * Vnd); C <- num^2 - crit^2 * Vnn
  disc <- B^2 - 4 * A * C
  if (A > 0) {
    r <- sort((-B + c(-1, 1) * sqrt(max(disc, 0))) / (2 * A))
    list(type = "bounded", lo = r[1], hi = r[2])
  } else if (A < 0 && disc > 0) {
    r <- sort((-B + c(-1, 1) * sqrt(disc)) / (2 * A))
    list(type = "two_rays", lo = r[1], hi = r[2])                     # (-Inf, lo] U [hi, Inf)
  } else {
    list(type = "whole_line", lo = -Inf, hi = Inf)
  }
}

## Joint variance of the coefficient vectors of several regressions on the same Zt (residual
## columns R), with the factor of section 7.3 for the chosen type. Returns (j, l) -> KZ x KZ.
.reb_joint_vcov <- function(Zt, R, bz, type = "cluster", cl = NULL, nw_lag = NULL, k_abs = 0) {
  n <- nrow(Zt); KZ <- ncol(Zt); R <- as.matrix(R)
  switch(type,
    cluster = {
      G <- length(unique(cl)); cc <- (G / (G - 1)) * ((n - 1) / (n - KZ))
      S <- lapply(seq_len(ncol(R)), function(j) rowsum(Zt * R[, j], cl))
      function(j, l) cc * bz %*% crossprod(S[[j]], S[[l]]) %*% bz },
    HC1 = {
      S <- lapply(seq_len(ncol(R)), function(j) Zt * R[, j])
      function(j, l) (n / (n - KZ)) * bz %*% crossprod(S[[j]], S[[l]]) %*% bz },
    HC3 = {
      h <- rowSums((Zt %*% bz) * Zt)
      S <- lapply(seq_len(ncol(R)), function(j) Zt * (R[, j] / (1 - h)))
      function(j, l) bz %*% crossprod(S[[j]], S[[l]]) %*% bz },
    NW = {
      L <- .reb_nw_lag(n, nw_lag)
      S <- lapply(seq_len(ncol(R)), function(j) Zt * R[, j])
      function(j, l) {
        M <- crossprod(S[[j]], S[[l]])
        for (m in seq_len(L)) {
          M <- M + (1 - m / (L + 1)) *
            (crossprod(S[[j]][(m + 1):n, , drop = FALSE], S[[l]][1:(n - m), , drop = FALSE]) +
               crossprod(S[[j]][1:(n - m), , drop = FALSE], S[[l]][(m + 1):n, , drop = FALSE]))
        }
        (n / (n - KZ)) * bz %*% M %*% bz } },
    classical = function(j, l) (sum(R[, j] * R[, l]) / (n - KZ - k_abs)) * bz)
}

## Diagnostics for ONE endogenous regressor (section 7.3).
.reb_iv_diag <- function(eng, endog, excl, level = 0.95) {
  Zt <- eng$Zt; L <- length(excl); bz <- solve(crossprod(Zt))
  x <- eng$Xt[, endog]
  fs_all <- drop(bz %*% crossprod(Zt, x)); names(fs_all) <- colnames(Zt); ex <- drop(x - Zt %*% fs_all)
  rf_all <- drop(bz %*% crossprod(Zt, eng$yt)); names(rf_all) <- colnames(Zt); ey <- drop(eng$yt - Zt %*% rf_all)
  VV <- .reb_joint_vcov(Zt, cbind(ex, ey), bz, eng$vcov, eng$cl, eng$nw_lag, eng$k_abs)
  Vpp <- VV(1, 1); Vrr <- VV(2, 2); Vrp <- VV(2, 1)
  dimnames(Vpp) <- dimnames(Vrr) <- dimnames(Vrp) <- list(colnames(Zt), colnames(Zt))
  fs <- fs_all[excl]; Vfs <- Vpp[excl, excl, drop = FALSE]
  F_robust <- drop(t(fs) %*% solve(Vfs) %*% fs) / L
  other <- setdiff(colnames(Zt), excl)
  Zo <- Zt[, other, drop = FALSE]
  Ztil <- if (length(other)) {
    Zt[, excl, drop = FALSE] - Zo %*% solve(crossprod(Zo), crossprod(Zo, Zt[, excl, drop = FALSE]))
  } else Zt[, excl, drop = FALSE]
  Qzz <- crossprod(Ztil)
  F_eff <- drop(t(fs) %*% Qzz %*% fs) / sum(diag(Vfs %*% Qzz))
  ssr_r <- if (length(other)) sum((x - Zo %*% solve(crossprod(Zo), crossprod(Zo, x)))^2) else sum(x^2)
  out <- list(first_stage = fs, first_stage_se = sqrt(diag(Vfs)), F_robust = F_robust, F_eff = F_eff,
              partial_r2 = 1 - sum(ex^2) / ssr_r, AR = NULL)
  if (L == 1L) {                                                      # Anderson-Rubin set = Fieller set of rf/fs
    crit <- stats::qt(1 - (1 - level) / 2, eng$df)
    ar <- .reb_fieller(unname(rf_all[excl]), unname(fs), Vrr[excl, excl], Vrp[excl, excl], Vfs[1, 1], crit)
    out$AR <- c(ar, list(conf = level, crit = crit, reduced_form = unname(rf_all[excl]),
                         first_stage = unname(fs), Vrr = Vrr[excl, excl], Vrp = Vrp[excl, excl],
                         Vpp = Vfs[1, 1]))
  }
  out
}

## Minimum-distance rank statistic of the first stage (section 7.3, R-03).
.reb_rank_diag <- function(eng, endog, excl) {
  k <- length(endog); L <- length(excl)
  if (k > 2L) .reb_abort("reb_error_input", "more than two endogenous regressors are not supported.")
  Zt <- eng$Zt; X <- eng$Xt[, endog, drop = FALSE]
  bz <- solve(crossprod(Zt)); Pall <- bz %*% crossprod(Zt, X); R <- X - Zt %*% Pall
  ie <- match(excl, colnames(Zt)); Pi_fs <- Pall[ie, , drop = FALSE]
  dimnames(Pi_fs) <- list(excl, endog)
  VV <- .reb_joint_vcov(Zt, R, bz, eng$vcov, eng$cl, eng$nw_lag, eng$k_abs)
  Vb <- lapply(seq_len(k), function(j) lapply(seq_len(k), function(l) VV(j, l)[ie, ie, drop = FALSE]))
  W_at <- function(cv) {
    m <- drop(Pi_fs %*% cv); S <- matrix(0, L, L)
    for (j in seq_len(k)) for (l in seq_len(k)) S <- S + cv[j] * cv[l] * Vb[[j]][[l]]
    drop(crossprod(m, solve(S, m)))
  }
  if (k == 1L) {
    W <- W_at(1); dir <- 1
  } else {
    phi <- pi * (0:719) / 720
    w <- vapply(phi, function(p) W_at(c(cos(p), sin(p))), 0)
    m <- which.min(w)
    o <- stats::optimize(function(p) W_at(c(cos(p), sin(p))), c(phi[m] - pi / 720, phi[m] + pi / 720), tol = 1e-10)
    p <- if (o$objective < w[m]) o$minimum else phi[m]
    W <- min(o$objective, w[m]); dir <- c(cos(p), sin(p))
    dir <- dir * sign(dir[which(abs(dir) > 1e-12)[1]])
  }
  names(dir) <- endog
  list(rank_W = W, rank_F = W / L, rank_df = L - k + 1L,
       rank_p = stats::pchisq(W, L - k + 1L, lower.tail = FALSE), direction = dir,
       Pi_fs = Pi_fs, V_blocks = Vb, W_at = W_at)
}

## 2SLS with the diagnostics of section 7; shared by reb_iv, reb_elasticities and reb_utest.
.reb_iv_fit <- function(y, X, endog, Zexcl, id, time, fe, vcov, cl, nw_lag, level, fun) {
  k_end <- length(endog)
  if (k_end > 2L) {
    .reb_abort("reb_error_input", fun, "(): at most two endogenous regressors; got ", k_end, ".")
  }
  Zexcl <- as.matrix(Zexcl); excl <- colnames(Zexcl)
  if (length(excl) < k_end) {
    .reb_abort("reb_underidentified", fun, "(): fewer excluded instruments (", length(excl),
               ") than endogenous regressors (", k_end, ").")
  }
  exog <- setdiff(colnames(X), endog)
  Zx <- cbind(Zexcl, X[, exog, drop = FALSE])
  eng <- .reb_engine(y, X, Zx, id, time, fe, vcov, cl, nw_lag)
  dg <- lapply(endog, function(e) .reb_iv_diag(eng, e, excl, level)); names(dg) <- endog
  rk <- .reb_rank_diag(eng, endog, excl)
  fsm <- vapply(dg, function(z) unname(z$first_stage), numeric(length(excl)))
  fsm <- matrix(fsm, nrow = length(excl), dimnames = list(excl, endog))
  fse <- matrix(vapply(dg, function(z) unname(z$first_stage_se), numeric(length(excl))),
                nrow = length(excl), dimnames = list(excl, endog))
  niv <- vapply(excl, function(z) length(unique(Zexcl[, z])), 1L)
  iv <- list(endog = endog, instruments = excl, n_excl = length(excl),
             first_stage = fsm, first_stage_se = fse,
             F_robust = vapply(dg, `[[`, 0, "F_robust"), F_eff = vapply(dg, `[[`, 0, "F_eff"),
             partial_r2 = vapply(dg, `[[`, 0, "partial_r2"),
             n_clusters = if (vcov == "cluster") eng$G else NA_integer_, n_instrument_values = niv,
             AR = if (k_end == 1L) dg[[1]]$AR else NULL,
             rank = rk[c("rank_W", "rank_F", "rank_df", "rank_p", "direction")])
  notes <- character(0)
  weak <- if (k_end == 1L) iv$F_eff < 10 else iv$rank$rank_F < 10
  if (weak) {
    notes <- c(notes, "reb_weak_instrument")
    if (k_end == 1L) {
      .reb_warn("reb_weak_instrument", fun, "(): effective first-stage F = ", format(signif(iv$F_eff, 4)),
                " < 10 (rule of thumb). Report the Anderson-Rubin set, not the Wald interval.")
    } else {
      .reb_warn("reb_weak_instrument", fun, "(): rank statistic rank_F = ", format(signif(iv$rank$rank_F, 4)),
                " < 10 with two endogenous regressors. Per-regressor F statistics do not show ",
                "full rank; no interval of this layer is reliable.")
    }
  }
  if (vcov == "cluster" && any(niv < eng$G)) {
    notes <- c(notes, "reb_instrument_level")
    .reb_inform("reb_instrument_level", fun, "(): instrument(s) ",
                paste(excl[niv < eng$G], collapse = ", "), " take fewer distinct values (",
                paste(niv[niv < eng$G], collapse = ", "), ") than there are clusters (", eng$G,
                "). Unit clustering is valid only if demand shocks are independent within a cell of the ",
                "instrument: fit again with 'cluster' naming the instrument cells.")
  }
  list(eng = eng, iv = iv, notes = notes)
}

## ===========================================================================
## Structural map, backfire tests, decomposition (sections 4.3, 5, 6)
## ===========================================================================

.reb_map <- function(b, V, price_index = "matched", P = "ln_P", E = "ln_E") {
  A <- switch(price_index,
              matched = rbind(epsilon = c(-1, 0), xi = c(1, 1), eta_E = c(0, 1)),
              task    = rbind(epsilon = c(-1, 0), xi = c(0, 1), eta_E = c(-1, 1)))
  theta <- drop(A %*% b[c(P, E)]) + c(0, 1, 0); names(theta) <- rownames(A)
  Vt <- A %*% V[c(P, E), c(P, E)] %*% t(A); dimnames(Vt) <- list(names(theta), names(theta))
  list(theta = theta, V = Vt, A = unname(A))
}

.reb_backfire_core <- function(theta, Vt, df = Inf, alpha = 0.05, threshold = 0, need_E = TRUE) {
  se <- sqrt(diag(Vt)); names(se) <- names(theta)
  out <- list()
  t_sp <- unname((theta["epsilon"] - 1) / se["epsilon"])
  p_sp <- stats::pt(t_sp, df, lower.tail = FALSE); p_sp_less <- stats::pt(t_sp, df)
  if (need_E) {
    t_tok <- unname((theta["eta_E"] - threshold) / se["eta_E"])
    p_tok <- stats::pt(t_tok, df, lower.tail = FALSE)
    nul <- if (threshold == 0) "eta_E <= 0 (epsilon + xi <= 1)" else paste0("eta_E <= ", format(threshold))
    out$token <- data.frame(test = "token", null = nul, estimate = unname(theta["eta_E"]),
                            se = unname(se["eta_E"]), statistic = t_tok, df = df, p_value = p_tok)
    out$spend_efficiency <- data.frame(test = "spend_efficiency", null = nul, estimate = unname(theta["eta_E"]),
                                       se = unname(se["eta_E"]), statistic = t_tok, df = df, p_value = p_tok)
  }
  out$spend_price <- data.frame(test = "spend_price", null = "epsilon <= 1", estimate = unname(theta["epsilon"]),
                                se = unname(se["epsilon"]), statistic = t_sp, df = df, p_value = p_sp)
  out$spend_price_reverse <- data.frame(test = "spend_price_reverse", null = "epsilon >= 1",
                                        estimate = unname(theta["epsilon"]), se = unname(se["epsilon"]),
                                        statistic = -t_sp, df = df, p_value = p_sp_less)
  if (need_E) {
    out$tokens_not_dollars <- data.frame(test = "tokens_not_dollars",
                                         null = paste0("eta_E <= ", format(threshold), " or epsilon >= 1"),
                                         estimate = NA_real_, se = NA_real_, statistic = min(t_tok, -t_sp),
                                         df = df, p_value = max(p_tok, p_sp_less))
  }
  out <- do.call(rbind, unname(out))
  out$reject <- out$p_value < alpha
  out
}

.reb_dec_one <- function(dlnT, dlnP, dlnE, epsilon, xi, V, price_index, dlnP_matched, matched_index) {
  seps <- if (is.null(V)) NA_real_ else sqrt(V[1, 1])
  mk <- function(term, value, se, identified, index = NA_character_, share = TRUE) {
    data.frame(term = term, value = value, se = se, share = if (share) value / dlnT else NA_real_,
               identified = identified, index = index, stringsAsFactors = FALSE)
  }
  if (price_index != "unit_value" && !is.null(dlnE) && !is.null(xi) && is.finite(xi)) {
    g1 <- if (price_index == "matched") dlnE - dlnP else -dlnP           # d cheaper / d epsilon
    cheaper <- epsilon * g1; scope <- xi * dlnE; mech <- -dlnE
    dem <- dlnT - cheaper - scope - mech
    se <- if (is.null(V) || nrow(V) < 2L) c(NA_real_, abs(g1) * seps, NA_real_, 0) else {
      g <- c(-g1, -dlnE)
      c(sqrt(drop(t(g) %*% V[1:2, 1:2] %*% g)), abs(g1) * sqrt(V[1, 1]), abs(dlnE) * sqrt(V[2, 2]), 0)
    }
    return(mk(c("demand_shift", "cheaper_tasks", "scope", "mechanical_saving"),
              c(dem, cheaper, scope, mech), se, TRUE))
  }
  if (price_index == "unit_value") {
    arc <- dlnT / (-dlnP)
    if (!is.null(dlnP_matched)) {
      pr <- -epsilon * dlnP_matched
      return(rbind(mk("price_response", pr, abs(dlnP_matched) * seps, TRUE),
                   mk("composite", dlnT - pr, abs(dlnP_matched) * seps, FALSE),
                   mk("mix", dlnP - dlnP_matched, NA_real_, TRUE, matched_index, share = FALSE),
                   mk("arc", arc, NA_real_, FALSE, share = FALSE)))
    }
    pr <- -epsilon * dlnP
    return(rbind(mk("price_response", pr, abs(dlnP) * seps, FALSE),
                 mk("composite", dlnT - pr, abs(dlnP) * seps, FALSE),
                 mk("arc", arc, NA_real_, FALSE, share = FALSE)))
  }
  pr <- -epsilon * dlnP
  rbind(mk(if (price_index == "task") "cheaper_tasks" else "price_response", pr, abs(dlnP) * seps, TRUE),
        mk("composite", dlnT - pr, abs(dlnP) * seps, FALSE))
}

## ===========================================================================
## Shape tests (sections 8 and 9)
## ===========================================================================

.reb_utest_core <- function(b1, b2, V11, V12, V22, lo, hi, shape = "inverted", alpha = 0.05, df = Inf) {
  sg <- if (shape == "inverted") 1 else -1
  b1 <- unname(b1); b2 <- unname(b2); V11 <- unname(V11); V12 <- unname(V12); V22 <- unname(V22)
  sl <- function(m) c(b1 + 2 * b2 * m, sqrt(V11 + 4 * m * V12 + 4 * m^2 * V22))
  L <- sl(lo); H <- sl(hi); tL <- L[1] / L[2]; tH <- H[1] / H[2]
  pL <- stats::pt(sg * tL, df, lower.tail = FALSE); pH <- stats::pt(-sg * tH, df, lower.tail = FALSE)
  fi <- function(conf) {
    f <- .reb_fieller(-b1, 2 * b2, V11, -2 * V12, 4 * V22, stats::qt(1 - (1 - conf) / 2, df))
    f$conf <- conf
    f
  }
  list(slope_lo = L[1], se_lo = L[2], t_lo = tL, p_lo = pL, slope_hi = H[1], se_hi = H[2], t_hi = tH,
       p_hi = pH, t_slm = min(sg * tL, -sg * tH), p_value = max(pL, pH), reject = max(pL, pH) < alpha,
       extremum = -b1 / (2 * b2), fieller_test = fi(1 - 2 * alpha), fieller = fi(1 - alpha))
}

## Step 0 (R-01): rank rule 1 on x and on each control, then rank rule 2 on (x, controls), under
## the chosen effects, on the whole estimation sample.
.reb_tl_check <- function(x, C = NULL, id = NULL, time = NULL, fe = "none", xname = "x") {
  M0 <- cbind(x, C); colnames(M0)[1] <- xname
  Mt <- .reb_tr(M0, id, time, fe)
  absorbed <- sqrt(colSums(Mt^2)) <= 1e-8 * sqrt(colSums(sweep(M0, 2, colMeans(M0))^2))
  if (any(absorbed)) {
    .reb_abort("reb_not_identified", "absorbed by the fixed effects: ",
               paste(colnames(M0)[absorbed], collapse = ", "))
  }
  if (fe == "none") Mt <- cbind(`(Intercept)` = 1, Mt)
  if (qr(sweep(Mt, 2, sqrt(colSums(Mt^2)), "/"), tol = 1e-9)$rank < ncol(Mt)) {
    .reb_abort("reb_not_identified", "collinear: ", paste(colnames(M0), collapse = ", "))
  }
  invisible(TRUE)
}

## Steps 6 and 8 at a given break xc.
.reb_tl_test <- function(y, x, C = NULL, id = NULL, time = NULL, fe = "none", vcov = "cluster", cl = id, xc,
                         shape = "inverted", alpha = 0.05) {
  sg <- if (shape == "inverted") 1 else -1
  nt <- function(reason) list(status = "not_testable", reason = reason, reject = FALSE)
  nlo <- length(unique(x[x < xc])); nhi <- length(unique(x[x > xc])); at <- any(x == xc)
  if (nlo + at < 2 || nhi + at < 2) return(nt("fewer than two distinct x values on a line"))
  A <- cbind(xlow = ifelse(x <= xc, x - xc, 0), if (nhi >= 2) cbind(xhigh = ifelse(x > xc, x - xc, 0)),
             if (nhi >= 1) cbind(high = as.numeric(x > xc)))           # regression A: xc on line 1
  B <- cbind(if (nlo >= 2) cbind(xlow = ifelse(x < xc, x - xc, 0)), xhigh = ifelse(x >= xc, x - xc, 0),
             if (nlo >= 1) cbind(high = as.numeric(x >= xc)))          # regression B: xc on line 2
  fA <- tryCatch(.reb_engine(y, cbind(A, C), NULL, id, time, fe, vcov, cl), error = function(e) NULL)
  fB <- tryCatch(.reb_engine(y, cbind(B, C), NULL, id, time, fe, vcov, cl), error = function(e) NULL)
  if (is.null(fA) || is.null(fB)) return(nt("rank rules"))
  if (vcov == "HC3" && max(fA$h, fB$h) >= 1 - 1e-8) return(nt("leverage 1 under HC3"))   # R-04
  b1 <- unname(fA$coef["xlow"]); se1 <- unname(fA$se["xlow"])
  b2 <- unname(fB$coef["xhigh"]); se2 <- unname(fB$se["xhigh"])
  if (!all(is.finite(c(se1, se2))) || min(se1, se2) <= 0) return(nt("standard error not positive and finite"))
  t1 <- b1 / se1; t2 <- b2 / se2
  p1 <- stats::pt(sg * t1, fA$df, lower.tail = FALSE); p2 <- stats::pt(-sg * t2, fB$df, lower.tail = FALSE)
  list(status = "ok", reason = NA_character_, xc = xc, b1 = b1, se1 = se1, t1 = t1, p1 = p1, b2 = b2, se2 = se2,
       t2 = t2, p2 = p2, df = fA$df, p_value = max(p1, p2), reject = max(p1, p2) < alpha)
}

## Steps 1 to 7 on the selection half.
.reb_tl_select <- function(y, x, C = NULL, id = NULL, time = NULL, fe = "none", vcov = "cluster", cl = id,
                           shape = "inverted", max_cells = 20L) {
  sg <- if (shape == "inverted") 1 else -1
  ux <- sort(unique(x))
  cell <- if (length(ux) <= max_cells) match(x, ux) else {
    br <- unique(stats::quantile(x, seq(0, 1, length.out = max_cells + 1), type = 7, names = FALSE))
    as.integer(cut(x, br, include.lowest = TRUE, labels = FALSE))
  }
  cell <- match(cell, sort(unique(cell))); m <- max(cell)
  if (m < 3) return(list(status = "not_testable", reason = "fewer than three cells"))
  D <- outer(cell, 2:m, "==") * 1; colnames(D) <- paste0("cell", 2:m)
  f0 <- tryCatch(.reb_engine(y, cbind(D, C), NULL, id, time, fe, vcov, cl), error = function(e) conditionMessage(e))
  if (is.character(f0)) {
    .reb_abort("reb_not_identified", "the cell dummies of x are collinear with the effects (", f0, ")")
  }
  d <- c(0, unname(f0$coef[colnames(D)])); Vd <- matrix(0, m, m); Vd[-1, -1] <- f0$V[colnames(D), colnames(D)]
  jmax <- which.max(sg * d)
  sed <- sqrt(pmax(Vd[jmax, jmax] + diag(Vd) - 2 * Vd[jmax, ], 0))
  inflat <- sg * (d[jmax] - d) <= sed
  lo <- jmax; while (lo > 1 && inflat[lo - 1]) lo <- lo - 1
  hi <- jmax; while (hi < m && inflat[hi + 1]) hi <- hi + 1
  xflat <- x[cell >= lo & cell <= hi]
  xc0 <- stats::quantile(xflat, 0.5, type = 1, names = FALSE)          # lower median: an observed value
  base <- list(profile = d, cell_max = jmax, flat_cells = c(lo, hi), n_flat = length(xflat), xc_first = xc0)
  r0 <- .reb_tl_test(y, x, C, id, time, fe, vcov, cl, xc0, shape)
  if (r0$status != "ok") return(c(list(status = "not_testable", reason = paste("first break:", r0$reason)), base))
  z1 <- abs(r0$t1); z2 <- abs(r0$t2)
  if (!is.finite(z1 + z2) || z1 + z2 == 0) return(c(list(status = "not_testable", reason = "z1 + z2 = 0"), base))
  xc <- stats::quantile(xflat, z2 / (z1 + z2), type = 1, names = FALSE)   # Robin Hood
  c(list(status = "ok", reason = NA_character_), base,
    list(z1_first = z1, z2_first = z2, robin_hood_prob = z2 / (z1 + z2), xc = xc))
}

## The split-sample procedure (section 9.1, steps S and 1 to 8). Step 0 is run by the caller.
.reb_twolines_core <- function(y, x, C = NULL, id = NULL, time = NULL, fe = "none", vcov = "cluster", cl = id,
                               shape = "inverted", alpha = 0.05, max_cells = 20L) {
  key <- if (vcov == "cluster") cl else id
  if (!is.null(key)) {
    u <- sort(unique(key), method = "radix"); pos <- match(key, u)
    unit <- if (vcov == "cluster") "cluster" else "id"
  } else {
    pos <- integer(length(x)); pos[order(x, method = "radix")] <- seq_along(x); unit <- "row"
  }
  S <- pos %% 2L == 1L; Tt <- !S
  sub <- function(v, h) if (is.null(v)) NULL else if (is.matrix(v)) v[h, , drop = FALSE] else v[h]
  nunits <- function(h) if (is.null(key)) sum(h) else length(unique(key[h]))
  sp <- list(unit = unit, n_select = nunits(S), n_test = nunits(Tt), rows_select = sum(S), rows_test = sum(Tt))
  sel <- .reb_tl_select(y[S], x[S], sub(C, S), sub(id, S), sub(time, S), fe, vcov, sub(cl, S), shape, max_cells)
  if (sel$status != "ok") {
    return(list(status = "not_testable", stage = "selection", reason = sel$reason, shape = shape, alpha = alpha,
                split = sp, selection = sel, reject = FALSE))
  }
  tst <- .reb_tl_test(y[Tt], x[Tt], sub(C, Tt), sub(id, Tt), sub(time, Tt), fe, vcov, sub(cl, Tt), sel$xc,
                      shape, alpha)
  if (tst$status != "ok") {
    return(list(status = "not_testable", stage = "test", reason = tst$reason, shape = shape, alpha = alpha,
                split = sp, selection = sel, reject = FALSE))
  }
  c(list(status = "ok", stage = NA_character_, reason = NA_character_, shape = shape, alpha = alpha,
         split = sp, selection = sel),
    tst[c("xc", "b1", "se1", "t1", "p1", "b2", "se2", "t2", "p2", "df", "p_value", "reject")])
}

## ===========================================================================
## Object helpers
## ===========================================================================

.reb_table <- function(est, se, df, level) {
  crit <- stats::qt(1 - (1 - level) / 2, df)
  data.frame(parameter = names(est), estimate = unname(est), se = unname(se),
             lower = unname(est - crit * se), upper = unname(est + crit * se),
             stringsAsFactors = FALSE)
}

.reb_new_fit <- function(call, eng, theta, theta_vcov, table, price_index, estimand, identified, method,
                         idv, tv, iv, notes) {
  nu <- if (is.null(idv)) NA_integer_ else length(unique(idv))
  np <- if (is.null(tv)) NA_integer_ else length(unique(tv))
  structure(list(call = call, coefficients = eng$coef, vcov = eng$V, vcov_type = eng$vcov, df = eng$df,
                 theta = theta, theta_vcov = theta_vcov, table = table, price_index = price_index,
                 estimand = estimand, identified = identified, method = method, fe = eng$fe, nobs = eng$n,
                 n_units = nu, n_periods = np, n_clusters = eng$G,
                 balanced = if (is.null(idv) || is.null(tv)) NA else eng$n == nu * np,
                 residuals = eng$resid, r2_within = eng$r2_within, iv = iv, notes = unique(notes)),
            class = c("reb_fit", "ie_fit"))
}

.reb_few_clusters <- function(G, fun, what = "clusters") {
  if (is.finite(G) && G < 30) {
    .reb_warn("reb_few_clusters", fun, "(): only ", G, " ", what,
              " (fewer than 30); the cluster-robust variance and its t reference are unreliable.")
    return("reb_few_clusters")
  }
  character(0)
}

## ===========================================================================
## Exported functions
## ===========================================================================

#' Own-price, scope and efficiency elasticities of token demand
#'
#' Estimates the log-token equation of the token-rebound model,
#' `ln T = mu_i + mu_tau + beta_P ln P + beta_E ln E + x'beta_x + e`,
#' by least squares or two-stage least squares after a within transform, and maps
#' the coefficients to the own-price elasticity `epsilon`, the scope elasticity `xi` and the
#' efficiency elasticity `eta_E = epsilon + xi - 1`, with exact delta-method variances.
#'
#' **The price variable.** `price_index` declares which token price index the `price` column
#' holds; the declaration is the user's and cannot be checked from a numeric column (the `idx_`
#' labels MM, S, H, F and UV are `"matched"`, `"task"`, `"hedonic"`, `"frontier"` and
#' `"unit_value"`). As in the `idx_` layer, a hedonic (H) or frontier (F) price is refused
#' (`reb_error_index`), with or without `efficiency`; a per-task price P^S = P/E (USD per
#' successful task, E in successful tasks per 10^6 tokens on the same task set) is combined with
#' E only through the per-task mapping `ln T = ln B - epsilon ln P^S + (xi - 1) ln E`; a
#' matched-model price is combined with E through the matched-model mapping
#' (`epsilon = -beta_P`, `eta_E = beta_E`); a unit value (spend divided by
#' tokens over several models) is not a price index: it gives the warning `reb_unit_value`, its
#' slope is returned as `coefficients["ln_P"]` and `theta` is `NA`.
#'
#' **Data rules.** One row per unit and period (or per period, `id = NULL`); the pair (`id`,
#' `time`) is unique; rows with a missing value in a column used are left out of the estimation
#' sample; results do not depend on the row order. `tokens`, `price`, `efficiency` and `spend`
#' must be finite and strictly positive (a zero token count points to [dem_twopart()]). Tokens
#' must be counted with one tokenizer (or divided by the drift factor of [tok_drift()]). An
#' average subscription price (fee divided by tokens) is not a marginal price and must not be
#' supplied as `price`; the code cannot check this.
#'
#' **What the estimate is an elasticity with respect to.** A posted price under latency
#' rationing gives an attenuated elasticity: the test of `epsilon > 1` is then
#' conservative and the test of `epsilon < 1` rejects too often. With user-level rows that all
#' have positive tokens, the slope is the participants' (intensive-margin) slope (use
#' [dem_elasticity()] for the two margins). A constant-elasticity fit is a sample average of a
#' local elasticity.
#'
#' **Without E.** `xi` and `eta_E` are `NA` (message `reb_no_efficiency`), and the estimate of
#' `-beta_P` converges to `epsilon - eta_E * delta_aux`, with `delta_aux` the coefficient on
#' `ln P` in the regression of `ln E` on the other regressors with the same effects. A power
#' proxy const * E^pow leaves the sign test of `eta_E` unchanged but changes `xi` and `eta_E`;
#' magnitudes need E in its natural unit up to a constant factor.
#'
#' **Variance.** `vcov = NULL` gives the cluster-robust variance when `id` (or `cluster`) is
#' given, Newey-West for one time series (`time` only), and HC1 otherwise. HC1, HC3 and NW need
#' `fe = "none"`. The reference distribution is t with `n_clu - 1` degrees of freedom for the
#' cluster variance and `n_obs - k_reg - k_abs` otherwise. The cluster factor does not count the
#' absorbed effects (as `plm`; the `idx_` layer counts its explicit period dummies).
#'
#' @param data A data frame in long format.
#' @param tokens,price Column names: billable tokens and the price in USD per 10^6 tokens.
#' @param efficiency Optional column name: E, successful tasks per 10^6 tokens, or a proxy.
#' @param shifters Optional column names: proxies for the demand shifter ln B, used as given.
#' @param spend Optional column name: spend of the unit in the period; used only for the check
#'   that raises the message `reb_unit_value_suspect`.
#' @param id,time Column names of the panel keys; `id = NULL` for one time series.
#' @param fe Effects: `"none"`, `"unit"`, `"time"` or `"twoway"`.
#' @param price_index What the `price` column is (see Details).
#' @param method `"ols"` or `"iv"`.
#' @param instruments Column names of the excluded instruments (with `method = "iv"`).
#' @param endog Which regressors are instrumented: `"price"`, `"efficiency"` or both.
#' @param vcov `NULL`, `"cluster"`, `"HC1"`, `"HC3"`, `"NW"` or `"classical"`.
#' @param cluster Optional column naming the clusters (default: the units).
#' @param nw_lag Newey-West lag; default `floor(4 * (n/100)^(2/9))`.
#' @param level Confidence level of the intervals in `table`.
#' @return An object of class `c("reb_fit", "ie_fit")`: a list with `call`, `coefficients`,
#'   `vcov`, `vcov_type`, `df`, `theta` (`epsilon`, `xi`, `eta_E`), `theta_vcov`, `table`
#'   (`parameter`, `estimate`, `se`, `lower`, `upper`), `price_index`, `estimand`, `identified`,
#'   `method`, `fe`, `nobs`, `n_units`, `n_periods`, `n_clusters`, `balanced`, `residuals`
#'   (after the within transform), `r2_within`, `iv` (see [reb_iv()]) and `notes` (the
#'   condition classes raised).
#' @examples
#' ## Simulated panel (simulation inputs, not estimates): 60 units x 10 periods.
#' s <- reb_sim("tokens_not_dollars", n_units = 60, n_periods = 10, seed = 1)
#' s$ln_Plist <- log(s$price_list)
#' f <- reb_elasticities(s, tokens = "tokens", price = "price", efficiency = "efficiency",
#'   shifters = "shifter", id = "id", time = "time", fe = "twoway",
#'   method = "iv", instruments = "ln_Plist")
#' f
#' reb_backfire(f, type = "tokens_not_dollars")
#' @family reb
#' @export
reb_elasticities <- function(data, tokens, price, efficiency = NULL, shifters = NULL, spend = NULL,
                             id = NULL, time = NULL, fe = c("none", "unit", "time", "twoway"),
                             price_index = c("matched", "task", "hedonic", "frontier", "unit_value"),
                             method = c("ols", "iv"), instruments = NULL, endog = "price",
                             vcov = NULL, cluster = NULL, nw_lag = NULL, level = 0.95) {
  fun <- "reb_elasticities"
  call <- match.call()
  fe <- .reb_match(fe, c("none", "unit", "time", "twoway"), "fe")
  price_index <- .reb_match(price_index, c("matched", "task", "hedonic", "frontier", "unit_value"), "price_index")
  method <- .reb_match(method, c("ols", "iv"), "method")
  if (price_index %in% c("hedonic", "frontier")) {
    .reb_abort("reb_error_index", fun, "(): price_index = \"", price_index, "\" is refused. ",
               "With E, quality would be counted twice; without E, no proposition says what the slope ",
               "identifies. Use a matched-model price, or a per-task price with price_index = \"task\".")
  }
  .reb_chr(tokens, "tokens", FALSE); .reb_chr(price, "price", FALSE); .reb_chr(efficiency, "efficiency")
  .reb_chr(spend, "spend")
  if (!is.null(shifters)) .reb_chr(shifters, "shifters", len1 = FALSE)
  uv <- price_index == "unit_value"
  if (uv) efficiency <- NULL                                          # ignored with a unit value (4.2)
  if (method == "iv") {
    if (is.null(instruments)) .reb_abort("reb_error_input", fun, "(): method = \"iv\" needs 'instruments'.")
    .reb_chr(instruments, "instruments", len1 = FALSE)
    if (!is.character(endog) || !length(endog) || !all(endog %in% c("price", "efficiency"))) {
      .reb_abort("reb_error_input", fun, "(): 'endog' must be \"price\", \"efficiency\" or both.")
    }
    if ("efficiency" %in% endog && is.null(efficiency)) {
      .reb_abort("reb_error_input", fun, "(): endog = \"efficiency\" needs an 'efficiency' column.")
    }
  }
  if (!is.numeric(level) || length(level) != 1L || !(level > 0 && level < 1)) {
    .reb_abort("reb_error_input", fun, "(): 'level' must be a number in (0, 1).")
  }
  vcov <- .reb_resolve_vcov(vcov, id, time, cluster, fe, fun)
  num <- unique(c(tokens, price, efficiency, shifters, spend, if (method == "iv") instruments))
  pp <- .reb_prep(data, num, id, time, if (vcov == "cluster") cluster, fun)
  d <- pp$d
  .reb_positive(d, tokens, "tokens", fun); .reb_positive(d, price, "price", fun)
  .reb_positive(d, efficiency, "efficiency", fun); .reb_positive(d, spend, "spend", fun)
  if (vcov == "NW") .reb_nw_check(d, id, time, fun)
  notes <- character(0)
  if (uv) {
    notes <- c(notes, "reb_unit_value")
    .reb_warn("reb_unit_value", fun, "(): price_index = \"unit_value\": a unit value is not a price index. ",
              "The slope is returned as coefficients[\"ln_P\"]; it is not an elasticity and ",
              "'theta' is NA.")
  } else if (is.null(efficiency)) {
    notes <- c(notes, "reb_no_efficiency")
    .reb_inform("reb_no_efficiency", fun, "(): efficiency = NULL: xi and eta_E are not identified and ",
                "the token-backfire test cannot be run.")
  }
  if (!is.null(spend) && price_index == "matched" &&
      all(abs(d[[price]] * d[[tokens]] / d[[spend]] - 1) <= 1e-8)) {
    notes <- c(notes, "reb_unit_value_suspect")
    .reb_inform("reb_unit_value_suspect", fun, "(): 'price' equals spend / tokens in every row. If a unit ",
                "aggregates several models this price is a unit value; declare price_index = \"unit_value\".")
  }
  y <- log(d[[tokens]])
  X <- cbind(ln_P = log(d[[price]]))
  if (!is.null(efficiency)) X <- cbind(X, ln_E = log(d[[efficiency]]))
  if (!is.null(shifters)) X <- cbind(X, as.matrix(d[shifters]))
  idv <- if (!is.null(id)) d[[id]]; tv <- if (!is.null(time)) d[[time]]
  clv <- if (vcov == "cluster") d[[.reb_or(cluster, id)]] else NULL
  if (method == "ols") {
    eng <- .reb_engine(y, X, NULL, idv, tv, fe, vcov, clv, nw_lag); iv <- NULL
  } else {
    en <- c(price = "ln_P", efficiency = "ln_E")[endog]
    res <- .reb_iv_fit(y, X, unname(en), as.matrix(d[instruments]), idv, tv, fe, vcov, clv, nw_lag, level, fun)
    eng <- res$eng; iv <- res$iv; notes <- c(notes, res$notes)
  }
  if (vcov == "cluster") notes <- c(notes, .reb_few_clusters(eng$G, fun))
  nm3 <- c("epsilon", "xi", "eta_E")
  hasE <- !is.null(efficiency)
  if (uv) {
    theta <- stats::setNames(rep(NA_real_, 3), nm3)
    Vt <- matrix(NA_real_, 3, 3, dimnames = list(nm3, nm3))
    identified <- stats::setNames(rep(FALSE, 3), nm3)
    estimand <- "unit-value slope; not an elasticity"
  } else {
    if (hasE) {
      mp <- .reb_map(eng$coef, eng$V, price_index); theta <- mp$theta; Vt <- mp$V
    } else {
      theta <- c(epsilon = -unname(eng$coef["ln_P"]), xi = NA_real_, eta_E = NA_real_)
      Vt <- matrix(NA_real_, 3, 3, dimnames = list(nm3, nm3)); Vt[1, 1] <- eng$V["ln_P", "ln_P"]
    }
    identified <- c(epsilon = TRUE, xi = hasE, eta_E = hasE)
    estimand <- paste0(
      "Elasticities of token demand with respect to the ",
      if (price_index == "matched") "matched-model transaction price" else "price per successful task",
      " in column '", price, "'", if (!hasE) " (E not observed: -beta_P converges to epsilon - eta_E * delta_aux)" else "",
      ". A posted price under latency rationing gives an attenuated elasticity; with user rows ",
      "that all have T > 0 it is the participants' slope of the two-part model (dem_twopart()); a constant-elasticity fit averages a local elasticity.")
  }
  table <- .reb_table(theta, sqrt(diag(Vt)), eng$df, level)
  .reb_new_fit(call, eng, theta, Vt, table, price_index, estimand, identified, method, idv, tv, iv, notes)
}

#' Two-stage least squares with weak-instrument and rank diagnostics
#'
#' 2SLS of `y` on `endog` and `exog`, with `instruments` excluded, after the within transform
#' chosen by `fe`. Residuals use the actual regressors; the variance is
#' computed on the projected regressors. One or two endogenous regressors are accepted; with
#' three or more the function stops (`reb_error_input`), because the rank statistic is
#' specified for at most two.
#'
#' **Diagnostics** (field `iv`): first-stage coefficients on the excluded instruments and their
#' standard errors (`first_stage`, `first_stage_se`, one column per endogenous regressor); the
#' robust F statistic `F_robust = fs' V_fs^-1 fs / n_excl`; the effective F statistic
#' `F_eff = fs' Qzz fs / trace(V_fs Qzz)`; the partial R-squared; the number of clusters and of
#' distinct values of each instrument; with one endogenous regressor and one instrument, the
#' Anderson-Rubin confidence set `AR` (a Fieller set for the ratio of the reduced-form to the
#' first-stage coefficient: `"bounded"`, `"two_rays"` or `"whole_line"`); and the
#' minimum-distance rank statistic of the first stage `rank` (`rank_W`, `rank_F = rank_W/n_excl`,
#' `rank_df = n_excl - k_end + 1`, `rank_p`, `direction`). With one endogenous regressor
#' `rank_F` equals `F_robust`. The joint first-stage variance uses the variance type of the main
#' equation.
#'
#' **Warnings and messages.** `reb_weak_instrument` when `F_eff < 10` (one endogenous
#' regressor) or `rank_F < 10` (two): 10 is the usual rule of thumb. With two endogenous
#' regressors, large per-regressor F statistics do not show that the first stage has full rank;
#' with `rank_F < 10` no interval of this layer is reliable. `reb_instrument_level` when an
#' instrument takes fewer distinct values than there are clusters: unit clustering is then
#' valid only if demand shocks are independent within a cell of the instrument, and a very large
#' first-stage F obtained with unit clusters is not evidence of a strong design. Report a second
#' fit with `cluster` naming the instrument cells.
#'
#' **Instrument requirements.** Relevance after the within transform (and, with
#' two endogenous regressors, a first stage of full rank) and variation at the right level are
#' checked by the rank rules and the diagnostics. Exclusion (the instrument shifts supply or
#' posted prices, not demand), independence from own tokens (an instrument is never built from
#' the unit's own tokens; a unit value or an average subscription price is never an instrument)
#' and the price concept (the instrumented
#' price is a matched-model or per-task price; an instrument does not repair a unit value) are
#' assumptions stated by the user.
#'
#' @inheritParams reb_elasticities
#' @param y Column name of the response (used as given).
#' @param endog Column names of the one or two endogenous regressors.
#' @param exog Optional column names of the exogenous regressors.
#' @param instruments Column names of the excluded instruments.
#' @return An object of class `c("reb_fit", "ie_fit")` as in [reb_elasticities()], with
#'   `theta = NULL`, `table` holding the coefficients and `iv` the diagnostics above.
#' @examples
#' ## Simulated panel (simulation inputs, not estimates).
#' s <- reb_sim("tokens_not_dollars", n_units = 60, n_periods = 10, seed = 2)
#' s$ln_T <- log(s$tokens); s$ln_P <- log(s$price); s$ln_E <- log(s$efficiency)
#' s$ln_Plist <- log(s$price_list)
#' f <- reb_iv(s, y = "ln_T", endog = "ln_P", exog = c("ln_E", "shifter"),
#'   instruments = "ln_Plist", id = "id", time = "time", fe = "twoway")
#' f$iv$F_eff
#' f$iv$AR
#' @family reb
#' @export
reb_iv <- function(data, y, endog, exog = NULL, instruments, id = NULL, time = NULL,
                   fe = c("none", "unit", "time", "twoway"), vcov = NULL, cluster = NULL, nw_lag = NULL,
                   level = 0.95) {
  fun <- "reb_iv"
  call <- match.call()
  if (missing(instruments) || is.null(instruments)) .reb_abort("reb_error_input", fun, "(): 'instruments' is required.")
  .reb_chr(y, "y", FALSE); .reb_chr(endog, "endog", FALSE, len1 = FALSE)
  .reb_chr(instruments, "instruments", FALSE, len1 = FALSE)
  if (!is.null(exog)) .reb_chr(exog, "exog", len1 = FALSE)
  if (length(endog) > 2L) {
    .reb_abort("reb_error_input", fun, "(): at most two endogenous regressors; got ", length(endog), ".")
  }
  if (!is.numeric(level) || length(level) != 1L || !(level > 0 && level < 1)) {
    .reb_abort("reb_error_input", fun, "(): 'level' must be a number in (0, 1).")
  }
  fe <- .reb_match(fe, c("none", "unit", "time", "twoway"), "fe")
  vcov <- .reb_resolve_vcov(vcov, id, time, cluster, fe, fun)
  pp <- .reb_prep(data, unique(c(y, endog, exog, instruments)), id, time, if (vcov == "cluster") cluster, fun)
  d <- pp$d
  if (vcov == "NW") .reb_nw_check(d, id, time, fun)
  X <- as.matrix(d[c(endog, exog)])
  idv <- if (!is.null(id)) d[[id]]; tv <- if (!is.null(time)) d[[time]]
  clv <- if (vcov == "cluster") d[[.reb_or(cluster, id)]] else NULL
  res <- .reb_iv_fit(d[[y]], X, endog, as.matrix(d[instruments]), idv, tv, fe, vcov, clv, nw_lag, level, fun)
  eng <- res$eng; notes <- res$notes
  if (vcov == "cluster") notes <- c(notes, .reb_few_clusters(eng$G, fun))
  table <- .reb_table(eng$coef, eng$se, eng$df, level)
  .reb_new_fit(call, eng, NULL, NULL, table, NA_character_,
               paste0("2SLS coefficients of '", y, "' on ", paste(c(endog, exog), collapse = ", "),
                      "; instruments ", paste(instruments, collapse = ", "), "."),
               stats::setNames(rep(TRUE, length(eng$coef)), names(eng$coef)), "iv", idv, tv, res$iv, notes)
}

#' One-sided tests of the backfire conditions of token demand
#'
#' One-sided t tests on the structural parameters of a [reb_elasticities()] fit.
#' In the token-rebound model a price cut raises spend if and only if
#' `epsilon > 1`; an efficiency gain at a given price raises tokens, and spend, if and only if
#' `epsilon + xi > 1`, that is `eta_E > 0`.
#'
#' Tests (`type`): `"token"`, H0 `eta_E <= threshold` against `eta_E > threshold`;
#' `"spend_efficiency"`, the same test (at a given price spend moves with tokens);
#' `"spend_price"`, H0 `epsilon <= 1` against `epsilon > 1`, with the reverse row H0
#' `epsilon >= 1` against `epsilon < 1`; `"tokens_not_dollars"`, H0 `eta_E <= 0` or
#' `epsilon >= 1` against `eta_E > 0` and `epsilon < 1`, an intersection-union test that rejects
#' when both one-sided tests reject at `alpha`; its level is at most `alpha` with no
#' multiplicity correction. This is the "tokens, not dollars" hypothesis; it needs
#' scope, `xi > 1 - epsilon > 0`. Token backfire together with a fall of spend after a price cut
#' occurs exactly on `epsilon < 1 < epsilon + xi`; at `epsilon = 1` a price cut leaves spend
#' unchanged, and the strict alternative `epsilon < 1` excludes that boundary. `"all"` returns
#' every row.
#'
#' `threshold = 0` is the backfire condition; any other value is reported as
#' `eta_E > threshold`, never as backfire. Not rejecting is not evidence of the null: the print
#' method says "not rejected". A fit with a unit value is refused (`reb_error_index`); a fit
#' without efficiency allows `"spend_price"` only.
#'
#' @param object A `reb_fit` from [reb_elasticities()].
#' @param type Which test(s).
#' @param alpha Level of each one-sided test.
#' @param threshold Value of `eta_E` under the null of the token test.
#' @param df Degrees of freedom of the t reference; default the fit's (`Inf` gives the normal).
#' @return A data frame of class `c("reb_backfire", "data.frame")` with columns `test`,
#'   `null`, `estimate`, `se`, `statistic`, `df`, `p_value`, `reject`; attributes `alpha` and
#'   `threshold`.
#' @examples
#' ## Simulated panel (simulation inputs, not estimates).
#' s <- reb_sim("knife_edge", n_units = 60, n_periods = 10, seed = 3)
#' f <- reb_elasticities(s, tokens = "tokens", price = "price", efficiency = "efficiency",
#'   shifters = "shifter", id = "id", time = "time", fe = "twoway")
#' reb_backfire(f)
#' @family reb
#' @export
reb_backfire <- function(object, type = c("all", "token", "spend_price", "spend_efficiency", "tokens_not_dollars"),
                         alpha = 0.05, threshold = 0, df = NULL) {
  fun <- "reb_backfire"
  type <- .reb_match(type, c("all", "token", "spend_price", "spend_efficiency", "tokens_not_dollars"), "type")
  if (!inherits(object, "reb_fit") || is.null(object$theta)) {
    .reb_abort("reb_error_input", fun, "(): 'object' must be a reb_fit from reb_elasticities() (with theta).")
  }
  if (identical(object$price_index, "unit_value")) {
    .reb_abort("reb_error_index", fun, "(): the fit uses a unit value; its slope is not an elasticity and no ",
               "backfire condition can be tested.")
  }
  hasE <- !is.na(object$theta["eta_E"])
  if (!hasE && type %in% c("token", "spend_efficiency", "tokens_not_dollars")) {
    .reb_abort("reb_error_index", fun, "(): the fit has no efficiency series; the test \"", type,
               "\" needs eta_E. Only \"spend_price\" can be run.")
  }
  if (!is.numeric(alpha) || length(alpha) != 1L || !(alpha > 0 && alpha < 1)) {
    .reb_abort("reb_error_input", fun, "(): 'alpha' must be a number in (0, 1).")
  }
  df <- .reb_or(df, object$df)
  out <- .reb_backfire_core(object$theta, object$theta_vcov, df, alpha, threshold, need_E = hasE)
  keep <- switch(type, all = out$test,
                 token = "token", spend_efficiency = "spend_efficiency",
                 spend_price = c("spend_price", "spend_price_reverse"), tokens_not_dollars = "tokens_not_dollars")
  out <- out[out$test %in% keep, , drop = FALSE]
  rownames(out) <- NULL
  structure(out, class = c("reb_backfire", "data.frame"), alpha = alpha, threshold = threshold)
}

#' Decomposition of token growth into demand, price, scope and efficiency terms
#'
#' Splits log token growth between two dates into the four terms of the token-rebound model:
#' `dlnT = demand shift + epsilon * dln(E/P) + xi * dlnE - dlnE` (demand shift, cheaper
#' tasks, scope, mechanical saving), with `dln(P T) = dlnT + dlnP`. The
#' demand shift is the residual. With `price_index = "task"` the cheaper-tasks term is
#' `-epsilon * dlnP^S`.
#'
#' **What is identified** (given that `epsilon` and `xi` are consistent for the same units and
#' period; a calibrated `epsilon` makes every row a calibration). With a matched-model or
#' per-task price and an observed E: all four terms. With a matched-model price and no E: the
#' price response `-epsilon * dlnP` and a composite `dlnB + eta_E * dlnE`. With a per-task price
#' and no E: the cheaper-tasks term and a composite `dlnB + (xi - 1) * dlnE`. With a unit value:
#' none of the four terms (both rows `identified = FALSE`; composite
#' `dlnB + eta_E * dlnE + epsilon * dln mix`), plus the arc value `dlnT / (-dlnP^UV)`, which
#' equals `1 + dlnSpend / (-dlnP^UV)` identically. With a unit value and `dlnP_matched`: the
#' price response at the matched-model change and a separate `mix` row
#' `dlnP^UV - dlnP^MM`, whose column `index` records `matched_index` (the mix term depends on
#' the matched-model index used). The two-term decomposition is the recommended default unless
#' an efficiency series E is observed.
#'
#' **The arc elasticity is not epsilon.** It confounds the price response with the mix shift,
#' the demand shift and the net effect of efficiency, and has tokens on both sides: it exceeds
#' one exactly when spend rose while the unit value fell.
#'
#' Standard errors treat the log changes as fixed: `se(cheaper tasks) = |dln(E/P)| se(epsilon)`,
#' `se(scope) = |dlnE| se(xi)`, `se(mechanical saving) = 0`, and the delta method for the
#' demand shift; without E, `se = |dlnP| se(epsilon)` for both rows.
#'
#' @param object Optional `reb_fit` from [reb_elasticities()]: `epsilon`, `xi`, their variance
#'   and the price index are taken from it (`basis = "estimate"`).
#' @param dlnT,dlnP Numeric vectors of log changes of tokens and of the price, one element per
#'   period (or unit).
#' @param dlnE Optional log changes of E.
#' @param epsilon,xi Calibrated elasticities when `object` is `NULL` (`basis = "calibration"`).
#' @param vcov Optional variance of (`epsilon`, `xi`): a 2 x 2 matrix, or the variance of
#'   `epsilon` alone.
#' @param price_index `"matched"` (default), `"task"` or `"unit_value"`.
#' @param dlnP_matched Optional log change of a matched-model index (with a unit value).
#' @param matched_index Short name of the matched-model index used (for example
#'   `"laspeyres_q0"`, `"jevons"` or `"tornqvist"`); required with `dlnP_matched`.
#' @param labels Optional labels of the periods.
#' @param level Unused at present; kept for interface stability.
#' @return A data frame of class `c("reb_decomposition", "data.frame")`, one row per label and
#'   term, with `label`, `term`, `value`, `se`, `share` (value divided by `dlnT`), `identified`,
#'   `basis` and `index`; a block `total` (from the summed changes) is added when there is more
#'   than one label. Attributes: `price_index`, `composite` (what the composite term contains)
#'   and `changes` (`dlnT`, `dlnP`, `dlnSpend = dlnT + dlnP` by label).
#' @examples
#' ## OpenRouter 2026 figures (data, grade P): paid tokens x 44, spend x 7.6. The price is a
#' ## unit value; epsilon = 1 is a calibration, not an estimate.
#' reb_decompose(dlnT = log(44), dlnP = log(7.6) - log(44), epsilon = 1,
#'   price_index = "unit_value")
#' ## Hand example (arithmetic test values).
#' reb_decompose(dlnT = 1.2, dlnP = -0.5, dlnE = 0.4, epsilon = 0.9, xi = 0.35)
#' @family reb
#' @export
reb_decompose <- function(object = NULL, dlnT, dlnP, dlnE = NULL, epsilon = NULL, xi = NULL, vcov = NULL,
                          price_index = NULL, dlnP_matched = NULL, matched_index = NULL, labels = NULL,
                          level = 0.95) {
  fun <- "reb_decompose"
  if (!is.null(object)) {
    if (!inherits(object, "reb_fit") || is.null(object$theta)) {
      .reb_abort("reb_error_input", fun, "(): 'object' must be a reb_fit from reb_elasticities().")
    }
    price_index <- object$price_index
    if (price_index == "unit_value") {
      if (is.null(epsilon)) {
        .reb_abort("reb_error_input", fun, "(): a unit-value fit has no elasticity; supply 'epsilon' as a calibration.")
      }
      basis <- "calibration"
    } else {
      epsilon <- unname(object$theta["epsilon"])
      xi <- if (is.na(object$theta["xi"])) NULL else unname(object$theta["xi"])
      vcov <- if (is.null(xi)) object$theta_vcov[1, 1, drop = FALSE] else object$theta_vcov[1:2, 1:2]
      basis <- "estimate"
    }
  } else {
    basis <- "calibration"
  }
  price_index <- .reb_or(price_index, "matched")
  if (price_index %in% c("hedonic", "frontier")) {
    .reb_abort("reb_error_index", fun, "(): price_index = \"", price_index, "\" is refused.")
  }
  price_index <- .reb_match(price_index, c("matched", "task", "unit_value"), "price_index")
  if (!is.null(dlnP_matched) && is.null(matched_index)) {
    .reb_abort("reb_error_input", fun, "(): 'dlnP_matched' needs 'matched_index', the name of the matched-model ",
               "index used (the mix term depends on it).")
  }
  if (!is.null(matched_index) && (!is.character(matched_index) || length(matched_index) != 1L)) {
    .reb_abort("reb_error_input", fun, "(): 'matched_index' must be one short name.")
  }
  if (!is.null(dlnP_matched) && price_index != "unit_value") {
    .reb_abort("reb_error_input", fun, "(): 'dlnP_matched' is used with price_index = \"unit_value\" only.")
  }
  if (is.null(epsilon) || !is.numeric(epsilon) || length(epsilon) != 1L || !is.finite(epsilon)) {
    .reb_abort("reb_error_input", fun, "(): 'epsilon' (one finite number) or a fitted 'object' is required.")
  }
  if (!is.null(xi) && (!is.numeric(xi) || length(xi) != 1L)) .reb_abort("reb_error_input", fun, "(): 'xi' must be one number.")
  n <- length(dlnT)
  chk <- function(v, nm) {
    if (is.null(v)) return(invisible(NULL))
    if (!is.numeric(v) || length(v) != n || any(!is.finite(v))) {
      .reb_abort("reb_error_input", fun, "(): '", nm, "' must be a finite numeric vector of the length of 'dlnT'.")
    }
  }
  if (!n) .reb_abort("reb_error_input", fun, "(): 'dlnT' is empty.")
  chk(dlnT, "dlnT"); chk(dlnP, "dlnP"); chk(dlnE, "dlnE"); chk(dlnP_matched, "dlnP_matched")
  if (!is.null(vcov)) {
    vcov <- as.matrix(vcov)
    if (!is.numeric(vcov) || nrow(vcov) != ncol(vcov) || !nrow(vcov) %in% 1:2) {
      .reb_abort("reb_error_input", fun, "(): 'vcov' must be the variance of epsilon or a 2 x 2 matrix for (epsilon, xi).")
    }
  }
  labels <- if (is.null(labels)) as.character(seq_len(n)) else as.character(labels)
  if (length(labels) != n) .reb_abort("reb_error_input", fun, "(): 'labels' must have the length of 'dlnT'.")
  idx <- c(seq_len(n), if (n > 1L) 0L)
  rows <- lapply(idx, function(i) {
    pick <- function(v) if (is.null(v)) NULL else if (i == 0L) sum(v) else v[i]
    r <- .reb_dec_one(pick(dlnT), pick(dlnP), pick(dlnE), epsilon, xi, vcov, price_index, pick(dlnP_matched),
                      .reb_or(matched_index, NA_character_))
    cbind(label = if (i == 0L) "total" else labels[i], r, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  out$basis <- basis
  out <- out[c("label", "term", "value", "se", "share", "identified", "basis", "index")]
  rownames(out) <- NULL
  comp <- switch(price_index, matched = "dlnB + eta_E * dlnE", task = "dlnB + (xi - 1) * dlnE",
                 unit_value = if (is.null(dlnP_matched)) "dlnB + eta_E * dlnE + epsilon * dln mix" else "dlnB + eta_E * dlnE")
  four <- price_index != "unit_value" && !is.null(dlnE) && !is.null(xi) && is.finite(xi)
  lab_all <- c(labels, if (n > 1L) "total")
  sT <- c(dlnT, if (n > 1L) sum(dlnT)); sP <- c(dlnP, if (n > 1L) sum(dlnP))
  structure(out, class = c("reb_decomposition", "data.frame"), price_index = price_index,
            composite = if (four) NA_character_ else comp,
            changes = data.frame(label = lab_all, dlnT = sT, dlnP = sP, dlnSpend = sT + sP, stringsAsFactors = FALSE))
}

#' Lind-Mehlum test of an inverted U (or U) with a Fieller interval for the extremum
#'
#' The Sasabuchi likelihood-ratio test as proposed by Lind and Mehlum (2010) for the quadratic
#' regression `y = mu_i + mu_tau + beta_1 x + beta_2 x^2 + controls'beta + e`.
#' With `shape = "inverted"`, H0: the slope at `x_l` is at most 0 or the slope at
#' `x_h` is at least 0; H1: positive at `x_l` and negative at `x_h`. The statistic is
#' `t_slm = min(t_lo, -t_hi)` and `p_value = max(p_lo, p_hi)` with a t reference; the test
#' rejects when `p_value < alpha`. Fieller sets for the extremum `-beta_1/(2 beta_2)` are given
#' at confidence `1 - 2 alpha` (`fieller_test`; the test rejects if and only if this set is
#' bounded and lies inside the range) and `1 - alpha` (`fieller`).
#'
#' **What the test does not show.** It assumes the quadratic: a monotone concave profile can
#' have a quadratic approximation with an interior peak, and the test then rejects with
#' probability tending to one. The extremum is that of the quadratic approximation. A
#' significant `beta_2` alone, or this test alone, is not evidence of an inverted U: an
#' inverted U (the tokens Kuznets-curve hypothesis) is supported only if both this test and
#' [reb_twolines()] reject with the same effects, controls and level. Unit and period effects
#' together do not identify the slope in time since adoption: with `x = tau - tau_i^0` and
#' `fe = "twoway"` the function stops at step 0 (`reb_not_identified`, naming x). Use
#' `fe = "unit"` with calendar controls (restriction: no residual calendar trend) or
#' `fe = "time"` with cohort controls (restriction: no cohort effect); a control linear in
#' calendar time or in the cohort is itself collinear with x. A control that is a function of x
#' removes the mechanism being tested.
#'
#' @inheritParams reb_elasticities
#' @param y,x Column names of the response and of the test variable (used as given; x^2 is
#'   formed by the function).
#' @param controls Optional column names of the controls.
#' @param shape `"inverted"` or `"u"`.
#' @param range Optional `c(x_l, x_h)`; default the range of x in the estimation sample.
#' @param alpha Level of each one-sided test.
#' @param endog,instruments Optional endogenous regressors (added to the equation) and their
#'   excluded instruments (2SLS, see [reb_iv()]).
#' @param df Degrees of freedom of the t reference; default the fit's (`Inf` gives the normal).
#' @return A list of class `reb_utest` with `shape`, `range`, `slope_lo`, `se_lo`, `t_lo`,
#'   `p_lo`, `slope_hi`, `se_hi`, `t_hi`, `p_hi`, `t_slm`, `p_value`, `reject`, `alpha`, `df`,
#'   `extremum`, `fieller_test`, `fieller` (each a list `type`, `lo`, `hi`, `conf`) and `fit`.
#' @examples
#' ## Simulated TKC panel (simulation inputs, not estimates).
#' k <- reb_sim("tkc_inverted_u", n_units = 80, seed = 1)
#' k$ln_T <- log(k$tokens); k$ln_P <- log(k$price)
#' reb_utest(k, y = "ln_T", x = "age", controls = "ln_P", id = "id", time = "time", fe = "unit")
#' @family reb
#' @export
reb_utest <- function(data, y, x, controls = NULL, id = NULL, time = NULL,
                      fe = c("none", "unit", "time", "twoway"), shape = c("inverted", "u"), range = NULL,
                      alpha = 0.05, endog = NULL, instruments = NULL, vcov = NULL, cluster = NULL, df = NULL) {
  fun <- "reb_utest"
  .reb_chr(y, "y", FALSE); .reb_chr(x, "x", FALSE)
  if (!is.null(controls)) .reb_chr(controls, "controls", len1 = FALSE)
  if (!is.null(endog)) .reb_chr(endog, "endog", len1 = FALSE)
  if (!is.null(instruments)) .reb_chr(instruments, "instruments", len1 = FALSE)
  if (xor(is.null(endog), is.null(instruments))) {
    .reb_abort("reb_error_input", fun, "(): 'endog' and 'instruments' go together.")
  }
  if (length(endog) > 2L) .reb_abort("reb_error_input", fun, "(): at most two endogenous regressors.")
  fe <- .reb_match(fe, c("none", "unit", "time", "twoway"), "fe")
  shape <- .reb_match(shape, c("inverted", "u"), "shape")
  if (!is.numeric(alpha) || length(alpha) != 1L || !(alpha > 0 && alpha < 0.5)) {
    .reb_abort("reb_error_input", fun, "(): 'alpha' must be a number in (0, 0.5).")
  }
  vcov <- .reb_resolve_vcov(vcov, id, time, cluster, fe, fun)
  pp <- .reb_prep(data, unique(c(y, x, controls, endog, instruments)), id, time, if (vcov == "cluster") cluster, fun)
  d <- pp$d
  if (vcov == "NW") .reb_nw_check(d, id, time, fun)
  idv <- if (!is.null(id)) d[[id]]; tv <- if (!is.null(time)) d[[time]]
  clv <- if (vcov == "cluster") d[[.reb_or(cluster, id)]] else NULL
  xv <- d[[x]]
  cn <- unique(c(setdiff(endog, x), setdiff(controls, c(x, endog))))
  C <- if (length(cn)) as.matrix(d[cn]) else NULL
  .reb_tl_check(xv, C, idv, tv, fe, x)                                  # step 0 (R-01)
  x2 <- paste0(x, "^2")
  X <- cbind(xv, xv^2, C); colnames(X) <- c(x, x2, cn)
  notes <- character(0)
  if (is.null(endog)) {
    eng <- .reb_engine(d[[y]], X, NULL, idv, tv, fe, vcov, clv, NULL); iv <- NULL
  } else {
    res <- .reb_iv_fit(d[[y]], X, endog, as.matrix(d[instruments]), idv, tv, fe, vcov, clv, NULL, 0.95, fun)
    eng <- res$eng; iv <- res$iv; notes <- c(notes, res$notes)
  }
  if (vcov == "cluster") notes <- c(notes, .reb_few_clusters(eng$G, fun))
  rg <- if (is.null(range)) c(min(xv), max(xv)) else range
  if (!is.numeric(rg) || length(rg) != 2L || !all(is.finite(rg)) || rg[1] >= rg[2]) {
    .reb_abort("reb_error_input", fun, "(): 'range' must be two increasing finite numbers.")
  }
  dfu <- .reb_or(df, eng$df)
  V <- eng$V
  o <- .reb_utest_core(eng$coef[x], eng$coef[x2], V[x, x], V[x, x2], V[x2, x2], rg[1], rg[2], shape, alpha, dfu)
  fit <- list(coefficients = eng$coef, vcov = V, df = eng$df, vcov_type = vcov, fe = fe, nobs = eng$n,
              n_clusters = eng$G, iv = iv, notes = unique(notes))
  structure(c(list(shape = shape, range = rg), o[c("slope_lo", "se_lo", "t_lo", "p_lo", "slope_hi", "se_hi",
                                                   "t_hi", "p_hi", "t_slm", "p_value", "reject")],
              list(alpha = alpha, df = dfu, extremum = o$extremum, fieller_test = o$fieller_test,
                   fieller = o$fieller, x = x, fit = fit)),
            class = "reb_utest")
}

#' Two-lines test of an inverted U (or U) with a split-sample break point
#'
#' The two-lines test of Simonsohn (2018), with the Robin Hood break point, cell means instead
#' of a spline, and a split sample. The break point is
#' chosen on one half of the split units and the two slopes are tested on the other half, so
#' that the break is independent of the outcomes it is tested on.
#'
#' **Algorithm.** Step 0: x and each control are transformed with the chosen effects on the
#' whole estimation sample; a column absorbed by the effects, or a rank-deficient set
#' (x, controls), stops with `reb_not_identified` naming x first. Step S: the split units are
#' the clusters with `vcov = "cluster"`, otherwise the values of `id`, otherwise the rows; keys
#' are ordered by `sort(unique(key), method = "radix")` and rows by
#' `order(x, method = "radix")` (rows with tied x keep their input order: on a cross-section
#' without `id` the result can depend on the input order of tied rows; supplying `id` removes
#' this); odd positions form the selection half, even positions the test half. Steps 1 to 7
#' (selection half): cells of x (at most `max_cells`, by quantiles), the profile of cell
#' coefficients, the maximum (minimum for `shape = "u"`), the contiguous flat region of cells
#' within one standard error of the difference from the maximum, the first break at the lower
#' median of the flat region, and the Robin Hood break at the quantile `z2/(z1 + z2)` of the
#' flat region. Step 8 (test half): the interrupted regressions at the chosen break, with
#' one-sided tests of the two slopes; `p_value = max(p1, p2)` and the test rejects when
#' `p_value < alpha`.
#'
#' A regression at a break is `"not_testable"` when a line has fewer than two distinct x
#' values, a regression fails the rank rules, a leverage is at least `1 - 1e-8` under HC3, or a
#' standard error is not finite and positive. A `"not_testable"` result does not reject.
#' `vcov = "NW"` is refused: rows of one time series are not independent split units.
#'
#' **Status of the claim.** In the reference simulation (4,000 replications per design, 14 null
#' designs) the split-sample test rejects at most 0.0475 at a nominal 0.05, within Monte Carlo
#' error of `alpha` in the profiles that rise and then stay flat and below `alpha` in the
#' others; these are simulation outputs, limited to those designs. With controls or effects in a
#' panel that is not balanced in x the level is an assumption. The split halves the sample: a
#' late, weak downturn will usually go undetected. An inverted U (the tokens Kuznets-curve
#' hypothesis) is supported only if both this test and [reb_utest()] reject with the same
#' effects, controls and level.
#'
#' @inheritParams reb_utest
#' @param max_cells Largest number of cells of x.
#' @param vcov `NULL`, `"cluster"`, `"HC1"`, `"HC3"` or `"classical"` (`"NW"` is refused).
#' @return A list of class `reb_twolines` with `status` (`"ok"` or `"not_testable"`), `stage`,
#'   `reason`, `shape`, `alpha`, `split` (`unit`, `n_select`, `n_test`, `rows_select`,
#'   `rows_test`), `selection` (`status`, `profile`, `cell_max`, `flat_cells`, `n_flat`,
#'   `xc_first`, `z1_first`, `z2_first`, `robin_hood_prob`, `xc`) and, from the test half, `xc`,
#'   `b1`, `se1`, `t1`, `p1`, `b2`, `se2`, `t2`, `p2`, `df`, `p_value`, `reject`.
#' @examples
#' ## Simulated TKC panel (simulation inputs, not estimates).
#' k <- reb_sim("tkc_inverted_u", n_units = 80, seed = 1)
#' k$ln_T <- log(k$tokens); k$ln_P <- log(k$price)
#' reb_twolines(k, y = "ln_T", x = "age", controls = "ln_P", id = "id", time = "time",
#'   fe = "unit")
#' @family reb
#' @export
reb_twolines <- function(data, y, x, controls = NULL, id = NULL, time = NULL,
                         fe = c("none", "unit", "time", "twoway"), shape = c("inverted", "u"), alpha = 0.05,
                         max_cells = 20L, vcov = NULL, cluster = NULL) {
  fun <- "reb_twolines"
  .reb_chr(y, "y", FALSE); .reb_chr(x, "x", FALSE)
  if (!is.null(controls)) .reb_chr(controls, "controls", len1 = FALSE)
  fe <- .reb_match(fe, c("none", "unit", "time", "twoway"), "fe")
  shape <- .reb_match(shape, c("inverted", "u"), "shape")
  if (!is.numeric(alpha) || length(alpha) != 1L || !(alpha > 0 && alpha < 0.5)) {
    .reb_abort("reb_error_input", fun, "(): 'alpha' must be a number in (0, 0.5).")
  }
  if (!is.numeric(max_cells) || length(max_cells) != 1L || max_cells < 3) {
    .reb_abort("reb_error_input", fun, "(): 'max_cells' must be a number of at least 3.")
  }
  vcov <- .reb_resolve_vcov(vcov, id, time, cluster, fe, fun)
  if (vcov == "NW") {
    .reb_abort("reb_error_input", fun, "(): the split-sample two-lines test needs independent split units; ",
               "vcov = \"NW\" is not available.")
  }
  pp <- .reb_prep(data, unique(c(y, x, controls)), id, time, if (vcov == "cluster") cluster, fun)
  d <- pp$d
  idv <- if (!is.null(id)) d[[id]]; tv <- if (!is.null(time)) d[[time]]
  clv <- if (vcov == "cluster") d[[.reb_or(cluster, id)]] else NULL
  cn <- setdiff(controls, x)
  C <- if (length(cn)) as.matrix(d[cn]) else NULL
  xv <- d[[x]]
  .reb_tl_check(xv, C, idv, tv, fe, x)                                  # step 0 (R-01)
  o <- .reb_twolines_core(d[[y]], xv, C, idv, tv, fe, vcov, clv, shape, alpha, as.integer(max_cells))
  notes <- character(0)
  if (vcov == "cluster") notes <- .reb_few_clusters(o$split$n_test, fun, "clusters in the test half")
  o$x <- x; o$fe <- fe; o$vcov_type <- vcov; o$notes <- notes
  structure(o, class = "reb_twolines")
}

## ---- simulator (section 10) -------------------------------------------------------------------

.reb_cells <- list(
  tokens_not_dollars = list(kind = "panel", tech = "match", a = 0.5, eta = 0.8, sigma_HT = 0.8, xi = 0.5),
  double_backfire    = list(kind = "panel", tech = "cd",    a = 0.5, eta = 3,   sigma_HT = 1,   xi = 0),
  no_backfire        = list(kind = "panel", tech = "cd",    a = 0.5, eta = 0.5, sigma_HT = 1,   xi = 0.1),
  knife_edge         = list(kind = "panel", tech = "cd",    a = 0.4, eta = 1,   sigma_HT = 1,   xi = 0),
  legacy_ie          = list(kind = "panel", tech = "cd",    a = 0.6, eta = 17 / 22, sigma_HT = 1, xi = 1.25),
  tkc_inverted_u     = list(kind = "tkc", epsilon = 0.6, xi = 0.1, g_age = 0.25, g_cal = 0,    x_0 = 3),
  tkc_monotone       = list(kind = "tkc", epsilon = 0.8, xi = 0.3, g_age = 0.25, g_cal = 0,    x_0 = 3),
  tkc_calendar       = list(kind = "tkc", epsilon = 0.6, xi = 0.1, g_age = 0,    g_cal = 0.25, x_0 = 3),
  tkc_plateau        = list(kind = "tkc", epsilon = 0.8, xi = 0.2, g_age = 0.25, g_cal = 0,    x_0 = 0.5))

.reb_sim_defaults <- list(n_prov = 4L, g_P = -0.05, sd_supply = 0.10, sd_price = 0.05, load = 0.05, g_E = 0.04,
                          sd_gE = 0.02, sd_E = 0.03, sd_mu = 0.5, g_B = 0.03, beta_x = 0.5, sd_u = 0.3,
                          sd_common = 0, A = 1, H = 1, x_max = 11L, n_cohorts = 8L, b_max = 1.2, x_0 = NULL,
                          sd_P = 0.05, sd_Ecal = 0.02)

.reb_eps <- function(tech, a, eta, sigma_HT) {                         # Proposition C3(i), hours fixed
  if (tech == "cd") return(1 / ((1 - a) + a / eta))
  if (!isTRUE(all.equal(eta, sigma_HT))) {
    .reb_abort("reb_error_input", "reb_sim(): tech \"match\" needs eta = sigma_HT.")
  }
  sigma_HT
}

#' Simulate panels with known rebound and token-Kuznets truth
#'
#' Simulates the rebound cells (a balanced panel of units and periods, tokens from the
#' first-order condition of the CES technology of hours and tokens of [tpf_ces()]) and the TKC
#' (tokens Kuznets-curve) cells (staggered adoption, balanced in time since adoption). Every
#' value produced is a simulation output; every parameter is a simulation input, not an
#' estimate. The order of the random draws is fixed. `seed = NULL` leaves the generator alone;
#' otherwise the seed is set and the caller's generator state is restored on exit.
#'
#' **Rebound cells** (`tokens_not_dollars`, `double_backfire`, `no_backfire`, `knife_edge`,
#' `legacy_ie`). A unit runs a measure E^xi of task lines with that CES technology and a
#' product demand `Y = B_Y P_Y^-eta`; `epsilon` follows from the technology and the product
#' demand and is not chosen freely:
#' `1/((1 - a) + a/eta)` for `tech = "cd"` and `sigma_HT` for `tech = "match"`. Then
#' `ln T = ln B - epsilon ln P + (epsilon + xi - 1) ln E`, with a transaction price that loads on
#' the demand shock (so least squares is biased towards zero) and the posted price `price_list`
#' as the instrument. Periods are numbered 1 to `n_periods`; `g_P` is a growth rate. Columns:
#' `id`, `time`, `provider`, `tokens`, `price`, `spend`, `efficiency`, `price_list`,
#' `price_task` (price/efficiency), `shifter`.
#'
#' **TKC cells** (`tkc_inverted_u`, `tkc_monotone`, `tkc_calendar`, `tkc_plateau`). Unit i adopts
#' in a cohort period and is observed at ages 0 to `x_max`; use deepens with age and saturates
#' (`b_max`, `x_0`), users learn (`g_age`) or models improve with calendar time (`g_cal`). The
#' age profile has an interior maximum if and only if `eta_E * g_age < 0` and
#' `b_max/x_0 > -eta_E * g_age`; with learning this needs `eta_E < 0` (no token backfire).
#' Columns: `id`, `time`, `age`, `cohort`, `tokens`, `price`, `spend`, `efficiency`,
#' `efficiency_cal`. `n_periods` is not used by these cells.
#'
#' @param cell The simulated cell.
#' @param n_units Number of units.
#' @param n_periods Number of periods (rebound cells).
#' @param seed Optional seed.
#' @param ... Scales and rates of the simulation (defaults in brackets): `n_prov` (4), `g_P`
#'   (-0.05), `sd_supply` (0.10), `sd_price` (0.05), `load` (0.05), `g_E` (0.04), `sd_gE`
#'   (0.02), `sd_E` (0.03), `sd_mu` (0.5), `g_B` (0.03), `beta_x` (0.5), `sd_u` (0.3),
#'   `sd_common` (0), `A` (1), `H` (1); for the TKC cells `x_max` (11), `n_cohorts` (8),
#'   `b_max` (1.2), `x_0` (`NULL`: the cell's value), `sd_P` (0.05), `sd_Ecal` (0.02).
#' @param par Optional named list overriding fields of the cell (for example
#'   `list(xi = 0.2, x_0 = 1)`).
#' @return `reb_sim()`: a data frame of class `c("reb_sim", "data.frame")` with the attribute
#'   `truth`. `reb_truth()`: that attribute, a list of class `reb_truth`. For rebound cells:
#'   `cell`, `kind`, `tech`, `a`, `eta`, `sigma_HT`, `epsilon`, `xi`, `eta_E`, `load_B`,
#'   `const_B`, `beta` (true coefficients on `ln_P`, `ln_E`, `shifter`), `token_backfire`,
#'   `spend_backfire_price`, `spend_backfire_efficiency` (strict inequalities), `ln_B`, `ln_BY`.
#'   For TKC cells: `epsilon`, `xi`, `eta_E`, `g_age`, `g_cal`, `x_0`, `b_max`, `profile`,
#'   `slope_lo`, `slope_hi`, `extremum`, `inverted_u_in_age`, `path_extremum`, `ln_B`.
#' @examples
#' s <- reb_sim("tokens_not_dollars", n_units = 20, n_periods = 5, seed = 1)
#' head(s)
#' reb_truth(s)
#' k <- reb_sim("tkc_plateau", n_units = 10, seed = 1)
#' reb_truth(k)$profile
#' @family reb
#' @export
reb_sim <- function(cell = c("tokens_not_dollars", "double_backfire", "no_backfire", "knife_edge", "legacy_ie",
                             "tkc_inverted_u", "tkc_monotone", "tkc_calendar", "tkc_plateau"),
                    n_units = 300L, n_periods = 20L, seed = NULL, ..., par = NULL) {
  cell <- .reb_match(cell, names(.reb_cells), "cell")
  dots <- list(...)
  if (length(dots) && (is.null(names(dots)) || any(!nzchar(names(dots))))) {
    .reb_abort("reb_error_input", "reb_sim(): arguments in '...' must be named.")
  }
  bad <- setdiff(names(dots), names(.reb_sim_defaults))
  if (length(bad)) .reb_abort("reb_error_input", "reb_sim(): unknown argument(s): ", paste(bad, collapse = ", "), ".")
  a <- .reb_sim_defaults
  for (nm in names(dots)) a[nm] <- list(dots[[nm]])
  if (!is.null(par) && (!is.list(par) || is.null(names(par)))) {
    .reb_abort("reb_error_input", "reb_sim(): 'par' must be a named list.")
  }
  for (v in c("n_units", "n_periods")) {
    val <- get(v)
    if (!is.numeric(val) || length(val) != 1L || val < 1 || val != round(val)) {
      .reb_abort("reb_error_input", "reb_sim(): '", v, "' must be a positive whole number.")
    }
  }
  cp <- .reb_cells[[cell]]
  if (!is.null(par)) cp <- utils::modifyList(cp, par)
  n_units <- as.integer(n_units); n_periods <- as.integer(n_periods)
  .reb_with_seed(seed, .reb_sim_draw(cell, cp, n_units, n_periods, a))
}

.reb_sim_draw <- function(cell, cp, n_units, n_periods, a) {
  if (cp$kind == "panel") {
    n_prov <- as.integer(a$n_prov)
    eps <- .reb_eps(cp$tech, cp$a, cp$eta, cp$sigma_HT); N <- n_units * n_periods
    id <- rep(seq_len(n_units), each = n_periods); tt <- rep(seq_len(n_periods), times = n_units)
    prov   <- sample.int(n_prov, n_units, replace = TRUE)                                   # draw 1
    mu     <- a$sd_mu * stats::rnorm(n_units)                                             # draw 2
    gEi    <- a$g_E + a$sd_gE * stats::rnorm(n_units)                                     # draw 3
    shock  <- matrix(a$sd_supply * stats::rnorm(n_prov * n_periods), n_prov, n_periods)   # draw 4
    common <- matrix(a$sd_common * stats::rnorm(n_prov * n_periods), n_prov, n_periods)   # draw 5
    x      <- stats::rnorm(N)                                                             # draw 6
    u      <- a$sd_u * stats::rnorm(N)                                                    # draw 7
    omega  <- a$sd_price * stats::rnorm(N)                                                # draw 8
    eE     <- a$sd_E * stats::rnorm(N)                                                    # draw 9
    k <- prov[id]; ut <- u + common[cbind(k, tt)]
    ln_Plist <- log(2) - 0.15 * (k - 1) + a$g_P * tt + shock[cbind(k, tt)]
    ln_P <- ln_Plist + a$load * ut + omega
    ln_E <- gEi[id] * tt + eE
    ln_BY <- mu[id] + a$g_B * tt + a$beta_x * x + ut
    if (cp$tech == "match") {
      kB <- 1; cB <- eps * log(cp$a) + (eps - 1) * log(a$A)
    } else {
      kB <- eps / cp$eta; cB <- eps * (log(cp$a) + (1 - 1 / cp$eta) * (log(a$A) + (1 - cp$a) * log(a$H)))
    }
    ln_B <- cB + kB * ln_BY
    ln_T <- ln_B - eps * ln_P + (eps + cp$xi - 1) * ln_E
    d <- data.frame(id = id, time = tt, provider = k, tokens = exp(ln_T), price = exp(ln_P),
                    spend = exp(ln_P + ln_T), efficiency = exp(ln_E), price_list = exp(ln_Plist),
                    price_task = exp(ln_P - ln_E), shifter = x)
    truth <- list(cell = cell, kind = "panel", tech = cp$tech, a = cp$a, eta = cp$eta, sigma_HT = cp$sigma_HT,
                  epsilon = eps, xi = cp$xi, eta_E = eps + cp$xi - 1, load_B = kB, const_B = cB,
                  beta = c(ln_P = -eps, ln_E = eps + cp$xi - 1, shifter = kB * a$beta_x),
                  token_backfire = eps + cp$xi > 1, spend_backfire_price = eps > 1,
                  spend_backfire_efficiency = eps + cp$xi > 1, ln_B = ln_B, ln_BY = ln_BY)
  } else {
    x_max <- as.integer(a$x_max); n_cohorts <- as.integer(a$n_cohorts); b_max <- a$b_max
    x0 <- if (is.null(a$x_0)) cp$x_0 else a$x_0
    eps <- cp$epsilon; etaE <- eps + cp$xi - 1; nx <- x_max + 1L; N <- n_units * nx
    adopt  <- sample.int(n_cohorts, n_units, replace = TRUE)                               # draw 1
    mu     <- a$sd_mu * stats::rnorm(n_units)                                            # draw 2
    shP    <- a$sd_P * stats::rnorm(n_cohorts + x_max)                                   # draw 3
    shE    <- a$sd_Ecal * stats::rnorm(n_cohorts + x_max)                                # draw 4
    u      <- a$sd_u * stats::rnorm(N)                                                   # draw 5
    id <- rep(seq_len(n_units), each = nx); age <- rep(0:x_max, times = n_units); tt <- adopt[id] + age
    ln_P <- log(2) + shP[tt]
    ln_Ecal <- cp$g_cal * tt + (cp$g_cal != 0) * shE[tt]
    ln_E <- ln_Ecal + cp$g_age * age
    ln_B <- mu[id] + b_max * (1 - exp(-age / x0)) + u
    ln_T <- ln_B - eps * ln_P + etaE * ln_E
    d <- data.frame(id = id, time = tt, age = age, cohort = adopt[id], tokens = exp(ln_T), price = exp(ln_P),
                    spend = exp(ln_P + ln_T), efficiency = exp(ln_E), efficiency_cal = exp(ln_Ecal))
    f <- function(x) b_max * (1 - exp(-x / x0)) + etaE * cp$g_age * x
    sl <- function(x) (b_max / x0) * exp(-x / x0) + etaE * cp$g_age
    peak <- function(g) if (etaE * g < 0 && b_max / x0 > -etaE * g) x0 * log(b_max / (x0 * -etaE * g)) else NA_real_
    xs <- peak(cp$g_age)
    truth <- list(cell = cell, kind = "tkc", epsilon = eps, xi = cp$xi, eta_E = etaE, g_age = cp$g_age,
                  g_cal = cp$g_cal, x_0 = x0, b_max = b_max, profile = f(0:x_max), slope_lo = sl(0),
                  slope_hi = sl(x_max), extremum = xs, inverted_u_in_age = !is.na(xs) && xs < x_max,
                  path_extremum = peak(cp$g_age + cp$g_cal), ln_B = ln_B)
  }
  attr(d, "truth") <- structure(truth, class = "reb_truth")
  class(d) <- c("reb_sim", "data.frame")
  d
}

#' @rdname reb_sim
#' @param sim A `reb_sim` data frame.
#' @export
reb_truth <- function(sim) {
  tr <- attr(sim, "truth")
  if (is.null(tr)) .reb_abort("reb_error_input", "reb_truth(): 'sim' carries no truth; use the output of reb_sim().")
  tr
}

## ===========================================================================
## S3 methods
## ===========================================================================

.reb_fmt <- function(x, digits = 4) trimws(formatC(x, digits = digits, format = "g"))

#' Methods for reb_ objects
#'
#' Print, summary and accessor methods for the objects of the `reb_` layer. The print
#' methods say "not rejected", never that a condition is absent.
#'
#' @param x,object An object of the class named in the method.
#' @param ... Unused.
#' @return `print` methods return `x` invisibly; `summary.reb_fit()` an object of class
#'   `summary.reb_fit`; `coef()`, `vcov()` and `nobs()` the coefficients, their variance and
#'   the number of observations.
#' @examples
#' s <- reb_sim("tokens_not_dollars", n_units = 40, n_periods = 6, seed = 4)
#' f <- reb_elasticities(s, tokens = "tokens", price = "price", efficiency = "efficiency",
#'   id = "id", time = "time", fe = "unit")
#' summary(f)
#' coef(f)
#' nobs(f)
#' @name reb_methods
#' @family reb
NULL

#' @rdname reb_methods
#' @export
print.reb_fit <- function(x, ...) .ie_wrap_print(x, function() {
  src <- if (is.null(x$theta)) "reb_iv" else "reb_elasticities"
  cat("<reb_fit> ", src, ": ", toupper(x$method), ", fe = ", x$fe, ", vcov = ", x$vcov_type,
      if (is.finite(x$n_clusters)) paste0(" (", x$n_clusters, " clusters)") else "", ", df = ", x$df,
      ", n = ", x$nobs, "\n", sep = "")
  if (!is.null(x$theta)) cat("Price index: ", x$price_index, "\n", sep = "")
  cat("Estimand: ", x$estimand, "\n", sep = "")
  tb <- x$table
  num <- vapply(tb, is.numeric, NA)
  tb[num] <- lapply(tb[num], function(v) signif(v, 6))
  print(tb, row.names = FALSE)
  if (!is.null(x$iv)) {
    iv <- x$iv
    cat("First stage: F_robust = ", paste(.reb_fmt(iv$F_robust, 6), collapse = ", "),
        "; F_eff = ", paste(.reb_fmt(iv$F_eff, 6), collapse = ", "), sep = "")
    if (length(iv$endog) == 2L) cat("; rank_F = ", .reb_fmt(iv$rank$rank_F, 6), " (p = ", .reb_fmt(iv$rank$rank_p, 3), ")", sep = "")
    cat("\n")
    if (!is.null(iv$AR)) {
      cat("Anderson-Rubin ", 100 * iv$AR$conf, "% set (", iv$AR$type, "): [", .reb_fmt(iv$AR$lo, 6), ", ",
          .reb_fmt(iv$AR$hi, 6), "]", if (iv$AR$type == "two_rays") " as (-Inf, lo] U [hi, Inf)" else "", "\n", sep = "")
    }
    cat("Instruments: relevance and the level of variation are checked; exclusion, not being built from the ",
        "unit's own tokens, and a matched-model or per-task price are assumptions of the user.\n", sep = "")
  }
  if (length(x$notes)) cat("Notes: ", paste(x$notes, collapse = ", "), "\n", sep = "")
  invisible(x)
})

#' @rdname reb_methods
#' @export
summary.reb_fit <- function(object, ...) {
  b <- object$coefficients; se <- sqrt(diag(object$vcov)); tt <- b / se
  co <- data.frame(estimate = b, se = se, t = tt, p_value = 2 * stats::pt(abs(tt), object$df, lower.tail = FALSE))
  structure(list(fit = object, coefficients = co), class = "summary.reb_fit")
}

#' @rdname reb_methods
#' @export
print.summary.reb_fit <- function(x, ...) .ie_wrap_print(x, function() {
  print(x$fit)
  cat("\nRegression coefficients (after the within transform; t reference with df = ", x$fit$df, "):\n", sep = "")
  print(signif(as.matrix(x$coefficients), 6))
  invisible(x)
})

#' @rdname reb_methods
#' @export
coef.reb_fit <- function(object, ...) object$coefficients

#' @rdname reb_methods
#' @export
vcov.reb_fit <- function(object, ...) object$vcov

#' @rdname reb_methods
#' @export
nobs.reb_fit <- function(object, ...) object$nobs

#' @rdname reb_methods
#' @export
print.reb_backfire <- function(x, ...) .ie_wrap_print(x, function() {
  al <- attr(x, "alpha")
  cat("<reb_backfire> one-sided t tests at level ", al, "; threshold for eta_E = ", attr(x, "threshold"), "\n", sep = "")
  y <- as.data.frame(unclass(x), stringsAsFactors = FALSE)
  y$decision <- ifelse(y$reject, "rejected", "not rejected")
  y$reject <- NULL
  num <- vapply(y, is.numeric, NA)
  y[num] <- lapply(y[num], function(v) signif(v, 5))
  print(y, row.names = FALSE)
  if (attr(x, "threshold") != 0) cat("A threshold other than 0 tests eta_E > threshold; it is not a backfire condition.\n")
  cat("A null that is not rejected is not shown to hold.\n")
  invisible(x)
})

#' @rdname reb_methods
#' @export
print.reb_decomposition <- function(x, ...) .ie_wrap_print(x, function() {
  pidx <- attr(x, "price_index")
  cat("<reb_decomposition> price index: ", pidx, "; basis: ", paste(unique(x$basis), collapse = ", "), "\n", sep = "")
  y <- as.data.frame(unclass(x), stringsAsFactors = FALSE)
  y$value <- signif(y$value, 7); y$se <- signif(y$se, 5); y$share <- signif(y$share, 4)
  print(y, row.names = FALSE)
  if (!is.na(attr(x, "composite"))) cat("The composite term contains ", attr(x, "composite"), ".\n", sep = "")
  if (any(x$term == "mix")) {
    cat("The mix row uses the matched-model index \"", paste(unique(x$index[x$term == "mix"]), collapse = ", "),
        "\"; its value depends on that index.\n", sep = "")
  }
  if (pidx == "unit_value") {
    cat("An arc value above one is not evidence of epsilon > 1: the arc elasticity confounds the price response ",
        "with the mix shift, the demand shift and the net effect of efficiency, and exceeds one exactly when spend ",
        "rose while the unit value fell.\n", sep = "")
  }
  invisible(x)
})

#' @rdname reb_methods
#' @export
print.reb_utest <- function(x, ...) .ie_wrap_print(x, function() {
  cat("<reb_utest> Lind-Mehlum test of ", if (x$shape == "inverted") "an inverted U" else "a U", " in '", x$x,
      "' on [", .reb_fmt(x$range[1], 6), ", ", .reb_fmt(x$range[2], 6), "], fe = ", x$fit$fe, ", df = ", x$df, "\n", sep = "")
  cat("Slope at x_l: ", .reb_fmt(x$slope_lo, 6), " (t = ", .reb_fmt(x$t_lo, 6), "); slope at x_h: ",
      .reb_fmt(x$slope_hi, 6), " (t = ", .reb_fmt(x$t_hi, 6), ")\n", sep = "")
  cat("t_slm = ", .reb_fmt(x$t_slm, 6), ", p = ", .reb_fmt(x$p_value, 4), ": ",
      if (x$reject) "rejected" else "not rejected", " at ", x$alpha, "\n", sep = "")
  fl <- function(f) paste0(f$type, " [", .reb_fmt(f$lo, 6), ", ", .reb_fmt(f$hi, 6), "]")
  cat("Extremum of the quadratic: ", .reb_fmt(x$extremum, 6), "; Fieller ", 100 * x$fieller_test$conf, "%: ",
      fl(x$fieller_test), "; ", 100 * x$fieller$conf, "%: ", fl(x$fieller), "\n", sep = "")
  cat("This test alone is not evidence of an inverted U; report it with reb_twolines(): an inverted U is supported only if both tests reject.\n")
  invisible(x)
})

#' @rdname reb_methods
#' @export
print.reb_twolines <- function(x, ...) .ie_wrap_print(x, function() {
  cat("<reb_twolines> split-sample two-lines test of ", if (x$shape == "inverted") "an inverted U" else "a U",
      " in '", x$x, "', fe = ", x$fe, ", vcov = ", x$vcov_type, "\n", sep = "")
  sp <- x$split
  cat("Split by ", sp$unit, ": ", sp$n_select, " + ", sp$n_test, " units (", sp$rows_select, " + ", sp$rows_test,
      " rows)\n", sep = "")
  sel <- x$selection
  if (!is.null(sel$flat_cells)) {
    cat("Selection half: flat cells ", sel$flat_cells[1], "-", sel$flat_cells[2], " (maximum at cell ", sel$cell_max,
        "); first break ", .reb_fmt(sel$xc_first, 6), if (!is.null(sel$xc)) paste0("; break ", .reb_fmt(sel$xc, 6)) else "",
        "\n", sep = "")
  }
  if (x$status == "ok") {
    cat("Test half: b1 = ", .reb_fmt(x$b1, 6), " (t = ", .reb_fmt(x$t1, 5), "), b2 = ", .reb_fmt(x$b2, 6), " (t = ",
        .reb_fmt(x$t2, 5), "), df = ", x$df, "\n", sep = "")
    cat("p = ", .reb_fmt(x$p_value, 4), ": ", if (x$reject) "rejected" else "not rejected", " at ", x$alpha, "\n", sep = "")
  } else {
    cat("Not testable at the ", x$stage, " stage (", x$reason, "); not rejected.\n", sep = "")
  }
  cat("An inverted U is supported only if this test and reb_utest() both reject with the same effects, controls and level.\n")
  invisible(x)
})

#' @rdname reb_methods
#' @export
print.reb_sim <- function(x, ...) .ie_wrap_print(x, function() {
  tr <- attr(x, "truth")
  cat("<reb_sim> cell ", if (is.null(tr)) "?" else tr$cell, ": ", nrow(x), " rows (simulation)\n", sep = "")
  y <- x; class(y) <- "data.frame"; attr(y, "truth") <- NULL
  print(utils::head(y, 6L))
  if (nrow(x) > 6L) cat("... ", nrow(x) - 6L, " more rows\n", sep = "")
  invisible(x)
})

#' @rdname reb_methods
#' @export
print.reb_truth <- function(x, ...) .ie_wrap_print(x, function() {
  cat("<reb_truth> cell ", x$cell, " (", x$kind, "; simulation inputs)\n", sep = "")
  sc <- x[vapply(x, function(v) is.atomic(v) && length(v) == 1L, NA)]
  sc$cell <- NULL; sc$kind <- NULL
  for (nm in names(sc)) cat("  ", nm, ": ", format(sc[[nm]], digits = 7), "\n", sep = "")
  if (!is.null(x$beta)) cat("  beta: ", paste(names(x$beta), format(x$beta, digits = 7), sep = " = ", collapse = ", "), "\n", sep = "")
  if (!is.null(x$profile)) cat("  profile (ages 0..", length(x$profile) - 1L, "): ",
                               paste(format(x$profile, digits = 4), collapse = " "), "\n", sep = "")
  invisible(x)
})

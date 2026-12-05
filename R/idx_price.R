# Layer idx_: quality-adjusted price indices (construct C2).
# Implements the frozen specification IDX v1.0 (02_Monograph/specs/IDX_v1.0.md, 3 Dec 2026).
# Base R, stats and utils only. Internal helpers are prefixed `.idx_`.

## ===========================================================================
## Internal helpers
## ===========================================================================

.idx_concepts <- c("MM", "H", "F", "S", "UV")
.idx_reb_labels <- c(MM = "matched", S = "task", H = "hedonic", F = "frontier", UV = "unit_value")
.idx_concept_names <- c(MM = "matched-model", H = "hedonic", F = "frontier",
                        S = "per successful task", UV = "unit value (not a price index)")

.idx_stop <- function(...) stop(..., call. = FALSE)
.idx_warn <- function(...) warning(..., call. = FALSE)
.idx_or <- function(a, b) if (is.null(a)) b else a

## Seed convention: with `seed`, run `expr` from set.seed(seed) and restore the caller's
## random-number state on exit; with `seed = NULL`, use and advance the caller's stream.
.idx_with_seed <- function(seed, expr) {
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

## Concept labels (R1) and rule R6 (section 1.1, statement 4)
.idx_concept_arg <- function(concept, what = "concept") {
  if (!is.character(concept) || length(concept) != 1L || is.na(concept) || !nzchar(concept)) {
    .idx_stop("A concept label is required: '", what, "' must be one of ",
              paste(.idx_concepts, collapse = ", "), ".")
  }
  if (concept %in% .idx_reb_labels) concept <- names(.idx_reb_labels)[match(concept, .idx_reb_labels)]
  if (!concept %in% .idx_concepts) {
    .idx_stop("Unknown concept '", concept, "': use one of ", paste(.idx_concepts, collapse = ", "),
              " (or the REB labels ", paste(.idx_reb_labels, collapse = ", "), ").")
  }
  concept
}

.idx_check_concept <- function(x, nm = "x") {
  cc <- x$concept
  if (is.null(cc) || !is.character(cc) || length(cc) != 1L || is.na(cc) || !nzchar(cc) ||
      !cc %in% .idx_concepts) {
    .idx_stop("Input '", nm, "' has no valid concept label; every index and rate ",
              "carries one of ", paste(.idx_concepts, collapse = ", "), ".")
  }
  invisible(cc)
}

## Rule R6: a function that takes a price series together with an efficiency (E) or capability
## (q) series. `map = "K"` is the per-task map of REB; `map = "M"` the matched-model map.
.idx_r6_check <- function(concept, with = c("none", "E", "q"), map = c("none", "K", "M"),
                          fun = "this function") {
  with <- match.arg(with)
  map <- match.arg(map)
  concept <- .idx_concept_arg(concept)
  if (concept == "UV") {
    .idx_warn(fun, "(): a unit value (concept UV) is not a price index; ",
              "it is used with a warning only.")
    return(invisible("warning"))
  }
  if (with == "none") return(invisible("allowed"))
  if (concept %in% c("H", "F")) {
    .idx_stop(fun, "(): a price of concept ", concept, " together with ", with,
              " counts quality twice. Use a matched-model price, or a ",
              "per-task price through the per-task map.")
  }
  if (concept == "S") {
    if (with == "q") {
      .idx_stop(fun, "(): a per-task price (concept S) together with q counts quality twice.")
    }
    if (map != "K") {
      .idx_stop(fun, "(): a per-task price (concept S) may be combined with E only through the ",
                "per-task map ln T = ln B - epsilon ln P^S + (xi - 1) ln E; ",
                "this function has no such map.")
    }
  }
  invisible("allowed")
}

## Applies R6 when the panel's price column carries a concept label (a column or attribute `concept`).
.idx_panel_r6 <- function(panel, with, fun) {
  if (inherits(panel, "idx_sim") || !is.data.frame(panel)) return(invisible(NULL))
  cc <- attr(panel, "concept")
  if ("concept" %in% names(panel)) cc <- c(cc, as.character(panel$concept))
  cc <- unique(cc[!is.na(cc)])
  if (!length(cc)) return(invisible(NULL))
  if (length(cc) > 1L) {
    .idx_stop(fun, "(): the price column mixes the concepts ", paste(cc, collapse = ", "),
              " (no function averages, splices or chains indices of different concepts).")
  }
  .idx_r6_check(cc, with, "none", fun)
}

## Periods
.idx_match_period <- function(x, periods) {
  if (inherits(periods, "Date")) x <- as.Date(x)
  match(as.numeric(x), as.numeric(periods))
}

.idx_pkey <- function(p) if (inherits(p, "Date")) as.character(p) else as.character(as.numeric(p))

.idx_window_mask <- function(window, periods) {
  if (is.null(window)) return(rep(TRUE, length(periods)))
  if (length(window) != 2L || anyNA(window)) {
    .idx_stop("'window' must give the first and last period of the window, e.g. c(6, 12).")
  }
  if (inherits(periods, "Date")) window <- as.Date(window)
  w <- as.numeric(window)
  p <- as.numeric(periods)
  p >= min(w) & p <= max(w)
}

## Panel preparation: rules D1 (duplicates), D2 (NA prices), D3 (yr), D5 (idx_meta).
.idx_prep <- function(panel, need, fun, drop_P = TRUE) {
  if (inherits(panel, "idx_sim")) panel <- panel$data
  if (!is.data.frame(panel)) .idx_stop(fun, "(): 'panel' must be a data frame or an idx_sim object.")
  miss <- setdiff(c("model", "period", need), names(panel))
  if (length(miss)) {
    .idx_stop(fun, "(): the panel lacks the column(s) ", paste(miss, collapse = ", "), ".")
  }
  meta <- attr(panel, "idx_meta")
  notes <- character(0)
  if (is.null(meta)) notes <- c(notes, "The panel has no 'idx_meta' attribute: its settings are unknown.")
  period <- panel$period
  if (!(inherits(period, "Date") || is.numeric(period))) {
    .idx_stop(fun, "(): 'period' must be a Date, integer or numeric vector.")
  }
  if (anyNA(period)) .idx_stop(fun, "(): 'period' has missing values.")
  model <- as.character(panel$model)
  if (anyNA(model)) .idx_stop(fun, "(): 'model' has missing values.")
  dup <- duplicated(paste(model, as.numeric(period), sep = "\r"))
  if (any(dup)) {
    .idx_stop(fun, "(): more than one row for one (model, period), e.g. model '",
              model[dup][1], "' in period ", format(period[dup][1]), ".")
  }
  periods <- sort(unique(period))
  S <- length(periods)
  pid <- match(as.numeric(period), as.numeric(periods))
  if ("yr" %in% names(panel)) {
    yv <- as.numeric(panel$yr)
    yr <- vapply(seq_len(S), function(s) {
      v <- yv[pid == s]
      v <- v[!is.na(v)]
      if (!length(v)) return(NA_real_)
      if (max(v) - min(v) > 1e-8 * max(1, abs(v))) {
        .idx_stop(fun, "(): 'yr' is not constant within period ", format(periods[s]), ".")
      }
      v[1]
    }, numeric(1))
  } else if (inherits(period, "Date")) {
    yr <- as.numeric(periods) / 365.25
  } else {
    yr <- rep(NA_real_, S)
    notes <- c(notes, paste0("'yr' is not available (no 'yr' column and 'period' is not a Date): ",
                             "the index is computed with yr = NA; rates need 'yr'."))
  }
  keep <- rep(TRUE, nrow(panel))
  n_drop <- 0L
  if (drop_P && "P" %in% names(panel)) {
    P <- as.numeric(panel$P)
    if (any(!is.na(P) & (!is.finite(P) | P <= 0))) {
      .idx_stop(fun, "(): 'P' must be finite and > 0 where it is present.")
    }
    keep <- !is.na(P)
    n_drop <- sum(!keep)
    if (n_drop) notes <- c(notes, sprintf("%d row(s) with NA in P dropped.", n_drop))
  }
  list(raw = panel[keep, , drop = FALSE], model = model[keep], pid = pid[keep], periods = periods,
       yr = yr, S = S, meta = meta, notes = notes, n_drop_P = n_drop)
}

.idx_settings <- function(meta, extra = list()) {
  s <- list(mix = "unknown", tier = "unknown", region = "unknown", cache_ttl = "unknown",
            grades = "unknown", text_units = "unknown", basis = "unknown")
  for (nm in names(meta)) s[nm] <- list(meta[[nm]])
  for (nm in names(extra)) s[nm] <- list(extra[[nm]])
  s
}

.idx_fmt <- function(v) {
  if (is.null(v) || !length(v)) return(NA_character_)
  if (is.numeric(v) && !is.null(names(v))) return(paste(paste0(names(v), "=", format(v)), collapse = ", "))
  paste(format(v), collapse = ", ")
}

.idx_base_pos <- function(base, periods, lev, fun) {
  if (is.null(base)) return(which(!is.na(lev))[1])
  b <- .idx_match_period(base, periods)
  if (length(b) != 1L || is.na(b)) .idx_stop(fun, "(): 'base' is not a period of the panel.")
  if (is.na(lev[b])) .idx_stop(fun, "(): the index is NA in the base period ", format(periods[b]), ".")
  b
}

.idx_cluster_warn <- function(M, n_dum, fun) {
  if (is.na(M) || M < 2) {
    .idx_warn(fun, "(): fewer than two clusters (models): no standard errors.")
    return(invisible(NULL))
  }
  if (M - 1 < n_dum) {
    .idx_warn(fun, "(): the number of models minus one (", M - 1, ") is smaller than the number of ",
              "time dummies (", n_dum, "): the covariance matrix is singular, though rates remain computable.")
  }
  if (M < 30) {
    .idx_warn(fun, "(): only ", M, " clusters (models); cluster-robust intervals are unreliable ",
              "with few clusters.")
  }
  invisible(NULL)
}

## Builds an idx_index object; rebases the log index and the influence values to `base`.
.idx_make <- function(pr, lev, concept, variant, settings, base, fun, call, infl = NULL,
                      M = NA_integer_, cols = list(), links = NULL, coef = NULL, data = NULL,
                      infl_link = NULL, clus = NULL, notes = character(0), extra = list()) {
  S <- pr$S
  b <- .idx_base_pos(base, pr$periods, lev, fun)
  if (!is.na(b)) {
    lev <- lev - lev[b]
    if (!is.null(infl)) infl <- infl - infl[, b]
  }
  se <- lo <- hi <- rep(NA_real_, S)
  if (!is.null(infl)) {
    colnames(infl) <- .idx_pkey(pr$periods)
    se <- sqrt(colSums(infl^2))
    if (!is.na(M) && M >= 2) {
      tq <- stats::qt(0.975, M - 1)
      lo <- lev - tq * se
      hi <- lev + tq * se
    }
  }
  idx <- data.frame(period = pr$periods, yr = pr$yr, log_index = lev, index = exp(lev),
                    se = unname(se), lo = unname(lo), hi = unname(hi), stringsAsFactors = FALSE)
  for (nm in names(cols)) idx[[nm]] <- cols[[nm]]
  out <- list(index = idx, concept = concept, variant = variant, settings = settings, infl = infl,
              n_clusters = M, links = links, coef = coef, data = data,
              base = if (is.na(b)) NULL else pr$periods[b], call = call, infl_link = infl_link,
              clus = clus, notes = c(pr$notes, notes))
  for (nm in names(extra)) out[nm] <- list(extra[[nm]])
  structure(out, class = "idx_index")
}

## Matched-model chain (section 3.2)
.idx_mm_core <- function(pr, variant, weight_type, fun = "idx_matched") {
  S <- pr$S
  models <- sort(unique(pr$model))
  J <- length(models)
  mi <- match(pr$model, models)
  P <- as.numeric(pr$raw$P)
  L <- matrix(NA_real_, J, S, dimnames = list(models, NULL))
  L[cbind(mi, pr$pid)] <- log(P)
  if (variant == "tornqvist") {
    sp <- as.numeric(pr$raw$spend)
    Ex <- matrix(NA_real_, J, S)
    Ex[cbind(mi, pr$pid)] <- if (weight_type == "quantity") P * sp else sp
  }
  link <- rep(NA_real_, S - 1)
  n <- integer(S - 1)
  IFl <- matrix(0, J, S - 1, dimnames = list(models, NULL))
  clus <- matrix(FALSE, J, S, dimnames = list(models, NULL))
  for (s in 2:S) {
    m <- !is.na(L[, s - 1]) & !is.na(L[, s])
    n[s - 1] <- k <- sum(m)
    if (k == 0) {
      .idx_warn(fun, "(): no matched model between periods ", format(pr$periods[s - 1]), " and ",
                format(pr$periods[s]), ": the link is NA and every later level is NA.")
      IFl[, s - 1] <- NA_real_
      next
    }
    d <- L[m, s] - L[m, s - 1]
    if (variant == "jevons") {
      a <- rep(1 / k, k)
    } else {
      e0 <- Ex[m, s - 1]
      e1 <- Ex[m, s]
      if (any(!is.finite(c(e0, e1)) | c(e0, e1) <= 0)) {
        .idx_stop(fun, "(): Tornqvist needs a positive 'spend' for every matched model; link ",
                  format(pr$periods[s - 1]), " to ", format(pr$periods[s]), " has a missing or ",
                  "non-positive value.")
      }
      a <- 0.5 * (e0 / sum(e0) + e1 / sum(e1))
    }
    link[s - 1] <- sum(a * d)
    if (k > 1) {
      IFl[m, s - 1] <- sqrt(k / (k - 1)) * a * (d - link[s - 1])
    } else {
      IFl[, s - 1] <- NA_real_
    }
    clus[m, s] <- TRUE
  }
  IF <- matrix(0, J, S, dimnames = list(models, NULL))
  for (s in 2:S) IF[, s] <- IF[, s - 1] + IFl[, s - 1]
  list(link = link, n = n, lev = c(0, cumsum(link)), IF = IF, IFl = IFl, clus = clus,
       M = sum(rowSums(clus) > 0))
}

## Hedonic helpers (section 3.3)
.idx_gmat <- function(G, raw, fun) {
  if (!inherits(G, "formula") || length(G) != 2L) {
    .idx_stop(fun, "(): 'G' must be a one-sided formula in the panel columns, e.g. ~ q.")
  }
  miss <- setdiff(all.vars(G), names(raw))
  if (length(miss)) .idx_stop(fun, "(): the panel lacks the column(s) ", paste(miss, collapse = ", "), " used in G.")
  mf <- stats::model.frame(G, data = raw, na.action = stats::na.pass)
  X <- stats::model.matrix(G, mf)
  X <- X[, colnames(X) != "(Intercept)", drop = FALSE]
  if (!ncol(X)) .idx_stop(fun, "(): 'G' has no term besides the intercept.")
  X
}

.idx_check_const <- function(X, model, fun) {
  for (k in seq_len(ncol(X))) {
    v <- X[, k]
    r <- tapply(v, model, function(z) max(z) - min(z))
    sc <- tapply(abs(v), model, max)
    bad <- r > 1e-8 * pmax(1, sc)
    if (any(bad)) {
      .idx_stop(fun, "(): the term '", colnames(X)[k], "' varies within model '", names(r)[bad][1],
                "'; capability must be constant within a model.")
    }
  }
  invisible(TRUE)
}

.idx_ols <- function(X, y, what, fun = "idx_hedonic") {
  qx <- qr(X)
  p <- ncol(X)
  if (qx$rank < p) {
    bad <- colnames(X)[qx$pivot[(qx$rank + 1):p]]
    .idx_stop(fun, "(): rank-deficient design", what, ": the column(s) ", paste(bad, collapse = ", "),
              " are collinear with the others (a period or pair with a single distinct q, a polynomial ",
              "degree too high for the number of distinct q, or a term of G collinear with the period ",
              "indicators). Nothing is dropped.")
  }
  b <- qr.coef(qx, y)
  XtXi <- matrix(0, p, p)
  XtXi[qx$pivot, qx$pivot] <- chol2inv(qr.R(qx))
  list(b = b, XtXi = XtXi, e = drop(y - X %*% b))
}

## CR1 influence values by model (section 3.3); rows sorted by model.
.idx_cr1_infl <- function(X, e, model, cols, XtXi) {
  sc <- rowsum(X * e, model)
  M <- nrow(sc)
  n <- nrow(X)
  p <- ncol(X)
  if (M < 2) {
    return(matrix(NA_real_, M, length(cols), dimnames = list(rownames(sc), NULL)))
  }
  cf <- M / (M - 1) * (n - 1) / (n - p)
  out <- sqrt(cf) * sc %*% XtXi[, cols, drop = FALSE]
  dimnames(out) <- list(rownames(sc), NULL)
  out
}

## One link of the decomposition of Lemma lem:c2 (section 3.3).
.idx_decomp_link <- function(ma, ya, ra, mb, yb, rb, dH) {
  C <- intersect(ma, mb)
  N <- setdiff(mb, ma)
  X <- setdiff(ma, mb)
  sh_N <- length(N) / length(mb)
  sh_X <- length(X) / length(ma)
  if (!length(C)) {
    return(c(dH = dH, MM = NA, entry = NA, exit = NA, sh_N = sh_N, gap_N = NA, sh_X = sh_X, gap_X = NA))
  }
  mm <- mean(yb[match(C, mb)] - ya[match(C, ma)])
  gap_N <- if (length(N)) mean(rb[mb %in% N]) - mean(rb[mb %in% C]) else NA_real_
  gap_X <- if (length(X)) mean(ra[ma %in% X]) - mean(ra[ma %in% C]) else NA_real_
  entry <- if (length(N)) sh_N * gap_N else 0
  exit <- if (length(X)) -sh_X * gap_X else 0
  c(dH = dH, MM = mm, entry = entry, exit = exit, sh_N = sh_N, gap_N = gap_N, sh_X = sh_X, gap_X = gap_X)
}

## Minimum over models per period, with ties and gaps (sections 3.4 and 3.5).
.idx_min_core <- function(model, pid, val, S, fill) {
  nq <- tabulate(pid, S)
  value <- rep(NA_real_, S)
  am <- rep(NA_character_, S)
  filled <- rep(FALSE, S)
  if (length(val)) {
    value <- as.numeric(tapply(val, factor(pid, levels = seq_len(S)), min))
    for (s in which(!is.na(value))) {
      w <- which(pid == s & (val - value[s]) <= 1e-12 * abs(value[s]))
      am[s] <- paste(sort(unique(model[w])), collapse = "|")
    }
  }
  if (fill == "locf" && S > 1) {
    for (s in 2:S) {
      if (is.na(value[s]) && !is.na(value[s - 1])) {
        value[s] <- value[s - 1]
        am[s] <- am[s - 1]
        filled[s] <- TRUE
      }
    }
  }
  list(value = value, n_qualifying = nq, argmin = am, filled = filled)
}

.idx_frontier_core <- function(d, qbar, tol, fill, S) {
  qual <- d$q >= qbar - tol * max(1, abs(qbar))
  .idx_min_core(d$model[qual], d$pid[qual], d$P[qual], S, fill)
}

## Rates (section 3.6)
.idx_cw <- function(yr, method) {
  n <- length(yr)
  if (method == "trend") {
    dv <- yr - mean(yr)
    ss <- sum(dv^2)
    if (!(ss > 0)) .idx_stop("The periods used have the same 'yr': no rate can be computed.")
    return(dv / ss)
  }
  dy <- yr[n] - yr[1]
  if (!(dy != 0)) .idx_stop("The first and last periods used have the same 'yr': no rate can be computed.")
  c(-1, rep(0, n - 2), 1) / dy
}

.idx_nw <- function(y, x, level) {
  X <- cbind(1, x)
  n <- length(y)
  k <- 2
  XtXi <- solve(crossprod(X))
  b <- XtXi %*% crossprod(X, y)
  u <- drop(y - X %*% b)
  L <- floor(4 * (n / 100)^(2 / 9))
  S <- crossprod(X * u)
  for (l in seq_len(L)) {
    Gm <- crossprod(X[(l + 1):n, , drop = FALSE] * u[(l + 1):n], X[1:(n - l), , drop = FALSE] * u[1:(n - l)])
    S <- S + (1 - l / (L + 1)) * (Gm + t(Gm))
  }
  V <- n / (n - k) * XtXi %*% S %*% XtXi
  se <- sqrt(V[2, 2])
  tq <- stats::qt(1 - (1 - level) / 2, n - k)
  rate <- -b[2]
  list(rate = rate, se = se, lo = rate - tq * se, hi = rate + tq * se, lag = L, df = n - k)
}

.idx_recompute_without <- function(x, m) {
  S <- nrow(x$index)
  d <- x$data
  d <- d[d$model != m, , drop = FALSE]
  fill <- .idx_or(x$settings$fill, "none")
  if (x$concept == "F") {
    .idx_frontier_core(d, x$settings$qbar, x$settings$tol, fill, S)
  } else {
    .idx_min_core(d$model, d$pid, d$PS, S, fill)
  }
}

.idx_new_rate <- function(...) structure(list(...), class = "idx_rate")

.idx_rate_index <- function(x, use_mask, method, level, ci, loo, use_filled, fun = "idx_decline_rate") {
  ix <- x$index
  S <- nrow(ix)
  lev <- ix$log_index
  filled <- if (!is.null(ix$filled)) ix$filled else rep(FALSE, S)
  use <- use_mask & !is.na(lev)
  n_filled <- sum(use & filled)
  if (!use_filled) use <- use & !filled
  if (sum(use) < 2) .idx_stop(fun, "(): at least two periods with values are needed in the window.")
  yr <- ix$yr[use]
  if (anyNA(yr)) {
    .idx_stop(fun, "(): 'yr' is missing for the periods used; a rate needs the calendar time 'yr' ",
              "of each period. Add a 'yr' column to the panel or use Date periods.")
  }
  cw <- .idx_cw(yr, method)
  rate <- -sum(cw * lev[use])
  if (is.null(ci)) ci <- if (x$concept %in% c("MM", "H")) "cluster" else "none"
  ci <- match.arg(ci, c("cluster", "nw", "none"))
  se <- lo <- hi <- NA_real_
  df <- NA_real_
  M <- NA_integer_
  lag <- NA_integer_
  if (ci == "cluster") {
    if (is.null(x$infl)) {
      .idx_stop(fun, "(): ci = 'cluster' needs influence values; the ", x$concept, " index has none ",
                "(the frontier and per-task indices have no sampling interval). Use ci = 'none' or 'nw'.")
    }
    pos <- which(use)
    M <- if (is.null(x$clus)) x$n_clusters else sum(rowSums(x$clus[, pos[-1], drop = FALSE]) > 0)
    se <- sqrt(sum(drop(x$infl[, use, drop = FALSE] %*% cw)^2))
    df <- M - 1
    if (!is.na(se) && M >= 2) {
      tq <- stats::qt(1 - (1 - level) / 2, df)
      lo <- rate - tq * se
      hi <- rate + tq * se
    }
  } else if (ci == "nw") {
    if (method != "trend") .idx_stop(fun, "(): ci = 'nw' needs method = 'trend'.")
    if (sum(use) < 5) .idx_stop(fun, "(): ci = 'nw' needs at least five periods.")
    nw <- .idx_nw(lev[use], yr, level)
    se <- nw$se
    lo <- nw$lo
    hi <- nw$hi
    df <- nw$df
    lag <- nw$lag
  }
  loo_res <- NULL
  if (isTRUE(loo)) {
    if (!x$concept %in% c("F", "S") || is.null(x$data)) {
      .idx_stop(fun, "(): loo = TRUE is for the frontier (F) and per-task (S) indices.")
    }
    am <- ix$argmin[use]
    mods <- sort(unique(unlist(strsplit(am[!is.na(am)], "|", fixed = TRUE))))
    rates <- vapply(mods, function(m) {
      v <- .idx_recompute_without(x, m)
      lv <- log(v$value)
      u2 <- use_mask & !is.na(lv)
      if (!use_filled) u2 <- u2 & !v$filled
      if (sum(u2) < 2) return(NA_real_)
      -sum(.idx_cw(ix$yr[u2], method) * lv[u2])
    }, numeric(1))
    ok <- !is.na(rates)
    loo_res <- list(range = if (any(ok)) range(rates[ok]) else c(NA_real_, NA_real_),
                    min_without = if (any(ok)) names(rates)[ok][which.min(rates[ok])] else NA_character_,
                    max_without = if (any(ok)) names(rates)[ok][which.max(rates[ok])] else NA_character_,
                    full = rate, rates = rates, models = mods)
  }
  pu <- ix$period[use]
  .idx_new_rate(rate = rate, se = se, lo = lo, hi = hi, fold = exp(rate), fold_lo = exp(lo),
                fold_hi = exp(hi), pct = 100 * (1 - exp(-rate)), method = method,
                window = pu[c(1, length(pu))], n_periods = sum(use), ci_method = ci, df = df,
                n_clusters = M, n_filled = n_filled, use_filled = use_filled, loo = loo_res,
                concept = x$concept, variant = x$variant, settings = x$settings, source = "computed",
                grade = NA_character_, level = level, nw_lag = lag, per = NA_real_, input = NULL,
                periods_used = pu)
}

.idx_rate_published <- function(rate, fold, pct, per, concept, interval, source, grade, level) {
  given <- c(rate = !is.null(rate), fold = !is.null(fold), pct = !is.null(pct))
  if (sum(given) != 1L) .idx_stop("idx_decline_rate(): give exactly one of 'rate', 'fold' and 'pct'.")
  if (is.null(concept)) {
    .idx_stop("idx_decline_rate(): 'concept' is required for a published number: one of ",
              paste(.idx_concepts, collapse = ", "), ".")
  }
  concept <- .idx_concept_arg(concept)
  if (!is.numeric(per) || length(per) != 1L || !is.finite(per) || per <= 0) {
    .idx_stop("idx_decline_rate(): 'per' must be a positive number of years.")
  }
  type <- names(given)[given]
  value <- switch(type, rate = rate, fold = fold, pct = pct)
  if (!is.numeric(value) || length(value) != 1L || !is.finite(value)) {
    .idx_stop("idx_decline_rate(): '", type, "' must be one finite number.")
  }
  conv <- function(v) {
    if (type == "rate") return(v / per)
    if (type == "fold") {
      if (any(v <= 0)) .idx_stop("idx_decline_rate(): 'fold' must be > 0.")
      return(log(v) / per)
    }
    if (any(v >= 100)) .idx_stop("idx_decline_rate(): 'pct' must be below 100.")
    -log(1 - v / 100) / per
  }
  r <- conv(value)
  lo <- hi <- NA_real_
  if (!is.null(interval)) {
    if (!is.numeric(interval) || length(interval) != 2L || anyNA(interval)) {
      .idx_stop("idx_decline_rate(): 'interval' must be two numbers in the unit of the input.")
    }
    iv <- sort(conv(interval))
    lo <- iv[1]
    hi <- iv[2]
  }
  .idx_new_rate(rate = r, se = NA_real_, lo = lo, hi = hi, fold = exp(r), fold_lo = exp(lo),
                fold_hi = exp(hi), pct = 100 * (1 - exp(-r)), method = "published", window = NULL,
                n_periods = NA_integer_, ci_method = if (is.null(interval)) "none" else "published",
                df = NA_real_, n_clusters = NA_integer_, n_filled = NA_integer_, use_filled = NA,
                loo = NULL, concept = concept, variant = "published", settings = list(),
                source = .idx_or(source, NA_character_), grade = .idx_or(grade, NA_character_),
                level = level, nw_lag = NA_integer_, per = per,
                input = list(type = type, value = value, interval = interval), periods_used = NULL)
}

.idx_sim_defaults <- function() {
  list(npy = 12, life = 24, n_pos = 13, n_periods = 13, step = 0.1, q0 = 1, G0 = 0, G1 = 3.5,
       GE0 = 0, GE1 = 4, g_inc = -0.07, g_vin = -2, sd_e = 0, sd_v = 0, spend_decay = 0.1,
       rigid = FALSE, p_change = 0.1)
}

.idx_sim_par <- function(par) {
  if (!is.list(par)) .idx_stop("idx_sim(): 'par' must be a list of overrides.")
  def <- .idx_sim_defaults()
  bad <- setdiff(names(par), names(def))
  if (length(par) && (is.null(names(par)) || any(!nzchar(names(par))))) {
    .idx_stop("idx_sim(): every element of 'par' must be named.")
  }
  if (length(bad)) .idx_stop("idx_sim(): unknown parameter(s) in 'par': ", paste(bad, collapse = ", "), ".")
  p <- utils::modifyList(def, par)
  for (nm in c("npy", "life", "n_pos", "n_periods")) {
    v <- p[[nm]]
    if (!is.numeric(v) || length(v) != 1L || !is.finite(v) || v < 1 || v != round(v)) {
      .idx_stop("idx_sim(): '", nm, "' must be a positive whole number.")
    }
  }
  for (nm in c("step", "q0", "G0", "G1", "GE0", "GE1", "g_inc", "g_vin", "sd_e", "sd_v", "spend_decay")) {
    v <- p[[nm]]
    if (!is.numeric(v) || length(v) != 1L || !is.finite(v)) .idx_stop("idx_sim(): '", nm, "' must be one finite number.")
  }
  if (p$sd_e < 0 || p$sd_v < 0) .idx_stop("idx_sim(): 'sd_e' and 'sd_v' must be >= 0.")
  if (!is.logical(p$rigid) || length(p$rigid) != 1L || is.na(p$rigid)) .idx_stop("idx_sim(): 'rigid' must be TRUE or FALSE.")
  if (!is.numeric(p$p_change) || length(p$p_change) != 1L || !(p$p_change > 0 && p$p_change <= 1)) {
    .idx_stop("idx_sim(): 'p_change' must be in (0, 1].")
  }
  p
}

## Vintage ladder (section 4). Draw order: (1) e in model order; (2) runif (rigid) or v in row order.
.idx_sim_draw <- function(p, noise = TRUE) {
  g <- expand.grid(pos = seq_len(p$n_pos), cohort = seq(-(p$life - 1), p$n_periods - 1))
  g$model <- sprintf("c%+04d_k%02d", as.integer(g$cohort), as.integer(g$pos))
  g$q <- p$q0 + p$step * (g$cohort + g$pos)
  g$e <- if (noise) stats::rnorm(nrow(g), 0, p$sd_e) else rep(0, nrow(g))
  lo <- pmax(g$cohort, 0)
  hi <- pmin(g$cohort + p$life - 1, p$n_periods - 1)
  cnt <- pmax(hi - lo + 1, 0)
  gi <- rep(seq_len(nrow(g)), cnt)
  period <- unlist(lapply(seq_len(nrow(g)), function(i) if (cnt[i] > 0) seq(lo[i], hi[i]) else numeric(0)))
  cohort <- g$cohort[gi]
  age <- period - cohort
  if (noise && p$rigid) {
    ch <- (stats::runif(length(gi)) < p$p_change) * (period > pmax(cohort, 0))
    own <- (pmax(-cohort, 0) + stats::ave(ch, gi, FUN = cumsum) / p$p_change) * p$g_inc / p$npy
  } else if (!noise && p$rigid) {
    own <- p$g_inc * age / p$npy
  } else {
    v <- if (noise) stats::rnorm(length(gi), 0, p$sd_v) else rep(0, length(gi))
    own <- p$g_inc * age / p$npy + v
  }
  q <- g$q[gi]
  P <- exp(p$G0 + p$G1 * q + p$g_vin * cohort / p$npy + own + g$e[gi])
  d <- data.frame(model = g$model[gi], cohort = as.integer(cohort), pos = as.integer(g$pos[gi]),
                  period = as.integer(period), yr = period / p$npy, q = q, P = P,
                  E = exp(p$GE0 + p$GE1 * q), spend = exp(-p$spend_decay * age),
                  stringsAsFactors = FALSE)
  attr(d, "idx_meta") <- list(mix = "simulation", tier = "simulation", region = "simulation",
                              cache_ttl = "simulation", grades = "simulation", text_units = FALSE,
                              basis = "simulation [sim]")
  d
}

## In-force rule of TOK v1.0, section 2 (closure check N-T1).
.idx_in_force <- function(s, day) {
  end <- s$valid_to
  end[is.na(end) | end > s$snapshot_date] <- s$snapshot_date[is.na(end) | end > s$snapshot_date]
  start <- s$valid_from
  i <- is.na(start)
  start[i] <- pmin(s$access_date[i], end[i])
  !is.na(start) & !is.na(end) & start <= day & day <= end
}

## ===========================================================================
## Exported functions
## ===========================================================================

#' Build a model-by-period price panel from a price schedule
#'
#' Turns a price schedule in the schema of [token_prices]
#' into the panel that the index functions of the `idx_` layer take: one row
#' per model and period, with the token-only effective price `P` (`P_tok` of
#' the `tok_` layer, fees excluded) at a stated reference mix. The price of a
#' model in a period is the price in force on the reference date of the
#' period (in-force rule of [tok_price()]): a row is never used after its
#' `snapshot_date`, so
#' the panel has no prices for dates that nobody observed.
#'
#' For each date and each `model_id` the function takes the row with
#' `prompt_min = 0`, the chosen `tier` and `region`, a grade in `grades` and
#' the chosen cache lifetime (the shortest if `cache_ttl` is `NULL`). No row in
#' force: the model is not sold in that period. More than one: an error.
#' `P` is computed by `tok_effective_price()` applied to the selected rows; a
#' model whose `P` is `NA` because the mix needs a price that is not posted is
#' dropped and counted.
#'
#' @param prices A data frame in the `token_prices` schema. The columns used
#'   are `provider`, `model_id`, `tier`, `region`, `prompt_min`,
#'   `cache_ttl_min`, `p_in`, `p_out`, `p_cw`, `p_cr`, `valid_from`,
#'   `valid_to`, `access_date`, `snapshot_date`, `grade`, and with
#'   `text_units = TRUE` also `tok_factor` and `tok_ref`.
#' @param dates Increasing vector of reference dates (Date or coercible), one
#'   per period. `NULL` (default) uses the sorted distinct `snapshot_date`
#'   values of the selected rows.
#' @param mix Named numeric vector over `in`, `out`, `cw`, `cr`: the reference
#'   usage mix. No default (a blend exists only for a stated mix).
#' @param capability `NULL` or a data frame with columns `model_id` and `q`
#'   (capability on one scale over time); joined by `model_id`. Models without
#'   a match get `q = NA`.
#' @param tier,region Service tier and data region of the rows to use.
#' @param cache_ttl `NULL` (not chosen: the shortest lifetime) or a cache
#'   lifetime in minutes.
#' @param grades Evidence grades of the rows to use.
#' @param text_units If `TRUE`, `P` is multiplied by `tok_factor`, giving the
#'   price per 10^6 reference tokens; rows with `NA` in `tok_factor` are
#'   dropped. The selected rows must hold one `tok_ref` only.
#' @return A data frame of class `c("idx_panel", "data.frame")` (subsetting
#'   with `[` keeps its settings) with columns `model`,
#'   `provider`, `period` (the
#'   reference date), `yr` (years since the first date), `P` (USD per 10^6
#'   tokens at the mix, fees excluded) and `q`, and the attribute `idx_meta`
#'   (`mix`, `tier`, `region`, `cache_ttl`, `grades`, `text_units`,
#'   `basis = "list prices"`). The attribute `idx_dropped` counts the rows
#'   dropped.
#' @examples
#' ## Two illustrative schedule rows (calibration): one model, price doubled
#' ## on 1 Dec.
#' sch <- data.frame(provider = "Prov", model = "M", model_id = "prov/m",
#'   tier = "standard", region = "global", prompt_min = 0, prompt_max = Inf,
#'   band_rule = NA_character_, cache_ttl_min = NA_real_, p_in = c(2, 4),
#'   p_out = c(10, 20), p_cw = NA_real_, p_cr = NA_real_, currency = "USD",
#'   basis = "posted", rule_note = NA_character_, tok_factor = NA_real_,
#'   tok_ref = NA_character_,
#'   valid_from = as.Date(c("2026-10-01", "2026-12-01")),
#'   valid_to = as.Date(c("2026-11-30", NA)), source_url = "https://example.org",
#'   access_date = as.Date(c("2026-11-30", "2026-12-02")),
#'   snapshot_date = as.Date(c("2026-11-30", "2026-12-02")), grade = "P",
#'   date_grade = "P", note = NA_character_, stringsAsFactors = FALSE)
#' idx_panel(sch, mix = c(`in` = 0.75, out = 0.25, cw = 0, cr = 0))
#' @family idx
#' @export
idx_panel <- function(prices, dates = NULL, mix, capability = NULL, tier = "standard",
                      region = "global", cache_ttl = NULL, grades = c("A", "P"),
                      text_units = FALSE) {
  if (missing(mix)) .idx_stop("idx_panel(): 'mix' has no default; state the reference usage mix.")
  if (!is.data.frame(prices)) .idx_stop("idx_panel(): 'prices' must be a data frame in the token_prices schema.")
  need <- c("provider", "model_id", "tier", "region", "prompt_min", "cache_ttl_min", "p_in", "p_out",
            "p_cw", "p_cr", "valid_from", "valid_to", "access_date", "snapshot_date", "grade")
  if (isTRUE(text_units)) need <- c(need, "tok_factor", "tok_ref")
  miss <- setdiff(need, names(prices))
  if (length(miss)) .idx_stop("idx_panel(): 'prices' lacks the column(s) ", paste(miss, collapse = ", "), ".")
  for (nm in c("valid_from", "valid_to", "access_date", "snapshot_date")) {
    if (!inherits(prices[[nm]], "Date")) prices[[nm]] <- as.Date(prices[[nm]])
  }
  sel <- which(prices$prompt_min == 0 & prices$tier == tier & prices$region == region &
                 prices$grade %in% grades)
  s <- prices[sel, , drop = FALSE]
  if (isTRUE(text_units)) {
    refs <- sort(unique(s$tok_ref[!is.na(s$tok_ref)]))
    if (length(refs) > 1L) {
      .idx_stop("idx_panel(): text_units = TRUE needs one reference tokenizer; the panel has ",
                paste(refs, collapse = ", "), ". Prices per token of different reference tokenizers ",
                "are not comparable per unit of text.")
    }
  }
  dates <- if (is.null(dates)) sort(unique(s$snapshot_date)) else as.Date(dates)
  if (anyNA(dates)) .idx_stop("idx_panel(): 'dates' has missing values.")
  if (length(dates) > 1L && any(diff(as.numeric(dates)) <= 0)) .idx_stop("idx_panel(): 'dates' must be increasing.")
  empty <- data.frame(model = character(0), provider = character(0), period = as.Date(character(0)),
                      yr = numeric(0), P = numeric(0), q = numeric(0), stringsAsFactors = FALSE)
  meta <- list(mix = mix, tier = tier, region = region, cache_ttl = cache_ttl, grades = grades,
               text_units = isTRUE(text_units), basis = "list prices")
  rows <- list()
  for (k in seq_along(dates)) {
    day <- dates[k]
    f <- s[.idx_in_force(s, day), , drop = FALSE]
    for (m in sort(unique(f$model_id))) {
      r <- f[f$model_id == m, , drop = FALSE]
      if (!is.null(cache_ttl)) {
        r <- r[is.na(r$cache_ttl_min) | r$cache_ttl_min == cache_ttl, , drop = FALSE]
      } else if (any(!is.na(r$cache_ttl_min))) {
        mn <- min(r$cache_ttl_min, na.rm = TRUE)
        r <- r[is.na(r$cache_ttl_min) | r$cache_ttl_min == mn, , drop = FALSE]
      }
      if (nrow(r) > 1L) .idx_stop("idx_panel(): more than one row in force for ", m, " on ", format(day), ".")
      if (nrow(r) == 1L) {
        r$.period <- day
        r$.k <- k
        rows[[length(rows) + 1L]] <- r
      }
    }
  }
  dropped <- c(P_na = 0L, tok_factor_na = 0L)
  if (!length(rows)) {
    attr(empty, "idx_meta") <- meta
    attr(empty, "idx_dropped") <- dropped
    class(empty) <- c("idx_panel", "data.frame")
    return(empty)
  }
  a <- do.call(rbind, rows)
  P <- as.numeric(tok_effective_price(a[, setdiff(names(a), c(".period", ".k")), drop = FALSE], mix))
  if (isTRUE(text_units)) {
    tf <- as.numeric(a$tok_factor)
    dropped["tok_factor_na"] <- sum(!is.na(P) & is.na(tf))
    P <- P * tf
  }
  dropped["P_na"] <- sum(is.na(P)) - dropped[["tok_factor_na"]]
  if (sum(dropped)) {
    message("idx_panel(): ", dropped[["P_na"]], " model-period(s) dropped because the mix needs a price ",
            "that is not posted; ", dropped[["tok_factor_na"]], " dropped for a missing tok_factor.")
  }
  q <- rep(NA_real_, nrow(a))
  if (!is.null(capability)) {
    if (!is.data.frame(capability) || !all(c("model_id", "q") %in% names(capability))) {
      .idx_stop("idx_panel(): 'capability' must be a data frame with columns model_id and q.")
    }
    if (anyDuplicated(capability$model_id)) .idx_stop("idx_panel(): 'capability' has duplicated model_id values.")
    q <- as.numeric(capability$q)[match(a$model_id, capability$model_id)]
  }
  out <- data.frame(model = as.character(a$model_id), provider = as.character(a$provider),
                    period = a$.period, yr = as.numeric(a$.period - dates[1]) / 365.25, P = P, q = q,
                    stringsAsFactors = FALSE)
  out <- out[!is.na(out$P), , drop = FALSE]
  out <- out[order(out$period, out$model), , drop = FALSE]
  rownames(out) <- NULL
  attr(out, "idx_meta") <- meta
  attr(out, "idx_dropped") <- dropped
  class(out) <- c("idx_panel", "data.frame")
  out
}

#' Subsetting an idx_panel keeps its settings
#'
#' An [idx_panel()] result is a data frame of class `c("idx_panel",
#' "data.frame")` that carries its settings (usage mix, tier, region, cache
#' lifetime, grades, units) in the attribute `idx_meta`, which the index
#' functions read and print. Base `[` on a data frame drops such attributes;
#' this method keeps `idx_meta` and the class, so that a subset (for example
#' `pan[pan$provider == "Google", ]` or `subset(pan, ...)`) is still
#' recognised. The attribute `idx_dropped` (the row counts dropped when the
#' panel was built) describes the whole panel and is not carried over. A
#' selection that is not a data frame (for example one column) is returned
#' as base R returns it.
#'
#' @param x An `idx_panel` object.
#' @param ... Arguments of the data-frame method of `[`.
#' @return The subset, with the attribute `idx_meta` of `x`.
#' @examples
#' sch <- data.frame(provider = c("A", "B"), model = c("M", "N"),
#'   model_id = c("a/m", "b/n"), tier = "standard", region = "global",
#'   prompt_min = 0, prompt_max = Inf, band_rule = NA_character_,
#'   cache_ttl_min = NA_real_, p_in = c(2, 4), p_out = c(10, 20),
#'   p_cw = NA_real_, p_cr = NA_real_, currency = "USD", basis = "posted",
#'   rule_note = NA_character_, tok_factor = NA_real_, tok_ref = NA_character_,
#'   valid_from = as.Date(NA), valid_to = as.Date(NA),
#'   source_url = "https://example.org", access_date = as.Date("2026-12-02"),
#'   snapshot_date = as.Date("2026-12-02"), grade = "P", date_grade = NA_character_,
#'   note = NA_character_, stringsAsFactors = FALSE)
#' pan <- idx_panel(sch, mix = c(`in` = 0.75, out = 0.25, cw = 0, cr = 0))
#' attr(pan[pan$provider == "A", ], "idx_meta")$mix
#' @export
`[.idx_panel` <- function(x, ...) {
  out <- NextMethod()
  if (is.data.frame(out)) {
    attr(out, "idx_dropped") <- NULL
    attr(out, "idx_meta") <- attr(x, "idx_meta")
    if (!inherits(out, "idx_panel")) class(out) <- c("idx_panel", class(out))
  }
  out
}

#' Map from posted model ids to the ids of the capability table
#'
#' Eight models in [token_prices] are posted under an id that differs from the
#' id of the same model in [model_capability]: a dated checkpoint
#' (`openai/gpt-4o` is scored as `openai/gpt-4o-aug-2024`), a preview or beta
#' name, or several posted variants of one model that Epoch scores once
#' (the three Grok 4.20 variants). `idx_capability_map()` returns this
#' explicit map; `idx_capability_table()` returns the capability table with
#' the mapped posted ids added, ready for the `capability` argument of
#' [idx_panel()].
#'
#' The map is a matching decision made by name and release, not data: each
#' pair was checked by hand, and `reason` says why the ids differ. Without it,
#' these eight posted models get `q = NA` in [idx_panel()]. Three posted ids
#' have no record in the capability table at all and stay unmatched.
#'
#' @return `idx_capability_map()`: a data frame with columns `model_id` (as
#'   in [token_prices]), `capability_id` (as in [model_capability]) and
#'   `reason`. `idx_capability_table()`: a data frame with columns `model_id`
#'   and `q`: every row of [model_capability] and one row per mapped posted
#'   id, with the `q` of its capability record (Epoch Capabilities Index,
#'   grade P).
#' @family idx
#' @examples
#' idx_capability_map()
#' cap <- idx_capability_table()
#' pan <- idx_panel(token_prices, mix = c(`in` = 0.75, out = 0.25, cw = 0, cr = 0),
#'                  capability = cap)
#' sum(is.finite(pan$q))
#' @export
idx_capability_map <- function() {
  data.frame(
    model_id = c("openai/gpt-4o", "google/gemini-2.5-flash-lite", "google/gemini-3-flash-preview",
                 "google/gemini-3.1-pro-preview", "xai/grok-4.20-0309-reasoning",
                 "xai/grok-4.20-0309-non-reasoning", "xai/grok-4.20-multi-agent-0309", "xai/grok-4.3"),
    capability_id = c("openai/gpt-4o-aug-2024", "google/gemini-2.5-flash-lite-jun-2025",
                      "google/gemini-3-flash", "google/gemini-3.1-pro", "xai/grok-4.20", "xai/grok-4.20",
                      "xai/grok-4.20", "xai/grok-4.3-beta"),
    reason = c("dated checkpoint", "dated checkpoint", "preview name", "preview name",
               "variant of one scored model", "variant of one scored model",
               "variant of one scored model", "beta name"),
    stringsAsFactors = FALSE)
}

#' @rdname idx_capability_map
#' @export
idx_capability_table <- function() {
  cap <- AInferEcon::model_capability[, c("model_id", "q")]
  m <- idx_capability_map()
  m <- m[m$capability_id %in% cap$model_id & !m$model_id %in% cap$model_id, , drop = FALSE]
  out <- rbind(cap, data.frame(model_id = m$model_id, q = cap$q[match(m$capability_id, cap$model_id)],
                               stringsAsFactors = FALSE))
  rownames(out) <- NULL
  out
}

#' Matched-model price index (Jevons or Tornqvist chain)
#'
#' Chains links between consecutive periods over the models sold in both
#' (the matched-model index). The Jevons link is the mean log price
#' change of the matched models; the Tornqvist link weights each change by the
#' mean of the model's expenditure shares within the matched set in the two
#' periods. Only adjacent periods are matched: a model that leaves and returns
#' is an exit and then an entry. A link with no matched model is `NA` (with a
#' warning) and so is every later level; nothing is imputed. The index never
#' uses `q`.
#'
#' Standard errors cluster by model: the link influence value of a matched
#' model is `sqrt(n/(n-1)) * a * (d - link)` (weights treated as fixed), the
#' influence value of the level is their sum over links, and the interval of a
#' log index uses t with (number of clusters - 1) degrees of freedom.
#' Warnings are given when there are fewer than 30 clusters.
#'
#' @param panel Data frame with one row per model and period: `model`,
#'   `period` (Date, integer or numeric), `P` (> 0, USD per 10^6 tokens at the
#'   reference mix, fees excluded), optionally `yr`, and `spend` for the
#'   Tornqvist variant. An `idx_sim` object is accepted.
#' @param variant `"jevons"` (default) or `"tornqvist"`.
#' @param weight_type For Tornqvist: `"expenditure"` (`spend` is expenditure)
#'   or `"quantity"` (`spend` is a quantity and `P * spend` is used).
#' @param base Base period (a value of `period`); `NULL` uses the first.
#' @return An object of class `idx_index`: a list with `index` (data frame
#'   with `period`, `yr`, `log_index`, `index`, `se`, `lo`, `hi` (bounds of the
#'   95 percent interval of `log_index`; `exp()` gives those of `index`),
#'   `n_models`, `n_matched`), `concept = "MM"`, `variant`, `settings`, `infl`
#'   (influence values, models by periods), `n_clusters`, `links` (`from`,
#'   `to`, `link`, `n_matched`), `base`, `call`, `infl_link` (link influence
#'   values), `clus` and `notes`.
#' @examples
#' ## Toy panel of four models (illustrative values, calibration)
#' toy <- data.frame(model = c("A", "A", "A", "B", "B", "B", "C", "C", "D", "D"),
#'   period = c(0, 1, 2, 0, 1, 2, 0, 1, 1, 2), yr = c(0, 1, 2, 0, 1, 2, 0, 1, 1, 2),
#'   P = c(10, 10, 8, 4, 3, 3, 2, 1.5, 1, 0.9),
#'   spend = c(50, 40, 30, 30, 30, 30, 20, 10, 20, 40))
#' suppressWarnings(idx_matched(toy))
#' suppressWarnings(idx_matched(toy, variant = "tornqvist"))$links
#' @family idx
#' @export
idx_matched <- function(panel, variant = c("jevons", "tornqvist"),
                        weight_type = c("expenditure", "quantity"), base = NULL) {
  call <- match.call()
  variant <- match.arg(variant)
  weight_type <- match.arg(weight_type)
  .idx_panel_r6(panel, "none", "idx_matched")
  pr <- .idx_prep(panel, c("P", if (variant == "tornqvist") "spend"), "idx_matched")
  if (pr$S < 2) .idx_stop("idx_matched(): at least two periods are needed.")
  core <- .idx_mm_core(pr, variant, weight_type)
  .idx_cluster_warn(core$M, 0, "idx_matched")
  links <- data.frame(from = pr$periods[-pr$S], to = pr$periods[-1], link = core$link,
                      n_matched = core$n, stringsAsFactors = FALSE)
  set <- .idx_settings(pr$meta, list(weight_type = if (variant == "tornqvist") weight_type else NULL))
  .idx_make(pr, core$lev, "MM", if (variant == "jevons") "Jevons chain" else "Tornqvist chain", set,
            base, "idx_matched", call, infl = core$IF, M = core$M,
            cols = list(n_models = tabulate(pr$pid, pr$S), n_matched = c(NA_integer_, core$n)),
            links = links, infl_link = core$IFl, clus = core$clus)
}

#' Hedonic (time-dummy) price index
#'
#' Estimates `ln P_jt = ln P^H_t + G(q_j) + e_jt` by unweighted least squares
#' (time-dummy hedonic model). `window = "pooled"` runs one regression on
#' all rows with an indicator for every period but the first;
#' `window = "adjacent"` runs one regression per pair of consecutive periods
#' and chains the links, re-estimating `G` in every pair. `time = "trend"`
#' (pooled only) replaces the indicators by `yr`; the stored log index is
#' `slope * (yr - yr_base)`, so that `idx_decline_rate()` returns `-slope`
#' and its cluster-robust standard error for either rate method.
#'
#' With `decompose = TRUE` (dummy variants) the change of the index in every
#' link is split into the matched-model term, the entry term and the exit term
#' (`dH = MM + entry + exit`, an exact identity), computed on the estimation
#' sample with the estimated `G`. A rank-deficient design is an error that
#' names the columns; `q` (every term of `G`) must be constant within a model.
#'
#' Standard errors are cluster-robust by model (CR1): the influence values of
#' the least-squares coefficients, with the factor `M/(M-1) * (n-1)/(n-ncol(X))`,
#' reproduce `sandwich::vcovCL(type = "HC1")`; intervals use t with (number of
#' models - 1) degrees of freedom.
#'
#' **Cohort effects.** When `G` contains a cohort (vintage) term, for example
#' `~ q + cohort`, the cohort effects absorb the launch-price differences
#' between cohorts. The index then follows price changes within cohorts, close
#' to the matched-model concept, and not the quality-adjusted hedonic concept;
#' the print methods label it "hedonic regression with cohort effects"
#' (detected from a variable of `G` whose name contains "cohort" or
#' "vintage"). The object's `concept` stays `"H"`.
#'
#' @param panel Data frame with `model`, `period`, `P`, the columns used in
#'   `G` (constant within a model), and optionally `yr`. An `idx_sim` object
#'   is accepted.
#' @param G One-sided formula of the hedonic function, e.g. `~ q` (default) or
#'   `~ q + I(q^2)`.
#' @param window `"pooled"` (default) or `"adjacent"`.
#' @param time `"dummy"` (default) or `"trend"` (pooled only).
#' @param decompose Logical; compute the entry and exit decomposition (dummy
#'   variants only).
#' @param base Base period; `NULL` uses the first.
#' @return An object of class `idx_index` with `concept = "H"`. Besides the
#'   elements described in [idx_matched()], `coef` holds the estimated
#'   coefficients of `G` (pooled: a named vector; adjacent: a matrix, one row
#'   per link; trend: the vector, and `slope`, `infl_slope` are added), and
#'   `links` the decomposition (`from`, `to`, `dH`, `MM`, `entry`, `exit`,
#'   `sh_N`, `gap_N`, `sh_X`, `gap_X`).
#' @examples
#' sim <- idx_sim(list(life = 8, n_pos = 4, n_periods = 12, sd_e = 0.3, sd_v = 0.05),
#'                seed = 1)
#' h <- idx_hedonic(sim)
#' h$coef
#' head(h$links)
#' idx_decline_rate(h)
#' @family idx
#' @export
idx_hedonic <- function(panel, G = ~ q, window = c("pooled", "adjacent"), time = c("dummy", "trend"),
                        decompose = TRUE, base = NULL) {
  call <- match.call()
  fun <- "idx_hedonic"
  window <- match.arg(window)
  time <- match.arg(time)
  .idx_panel_r6(panel, "q", fun)
  pr <- .idx_prep(panel, "P", fun)
  S <- pr$S
  if (S < 2) .idx_stop(fun, "(): fewer than two periods.")
  if (time == "trend" && window != "pooled") .idx_stop(fun, "(): time = 'trend' is available for window = 'pooled' only.")
  gm <- .idx_gmat(G, pr$raw, fun)
  ok <- stats::complete.cases(gm)
  notes <- character(0)
  if (any(!ok)) notes <- sprintf("%d row(s) with NA in the terms of G dropped.", sum(!ok))
  gm <- gm[ok, , drop = FALSE]
  model <- pr$model[ok]
  pid <- pr$pid[ok]
  y <- log(as.numeric(pr$raw$P[ok]))
  .idx_check_const(gm, model, fun)
  empty <- setdiff(seq_len(S), unique(pid))
  if (length(empty)) {
    .idx_stop(fun, "(): no row with all terms of G in period(s) ", paste(format(pr$periods[empty]), collapse = ", "),
              ": the design is rank deficient.")
  }
  models <- sort(unique(model))
  M <- length(models)
  Gs <- paste(deparse(G), collapse = "")
  n_models <- tabulate(pid, S)
  links <- NULL
  infl_link <- NULL
  clus <- NULL
  extra <- list()
  if (time == "trend") {
    if (anyNA(pr$yr)) {
      .idx_stop(fun, "(time = 'trend'): 'yr' is missing; the trend variant needs the calendar time ",
                "'yr' of each period.")
    }
    X <- cbind(`(Intercept)` = 1, yr = pr$yr[pid], gm)
    f <- .idx_ols(X, y, "", fun)
    slope <- unname(f$b[2])
    infl_slope <- .idx_cr1_infl(X, f$e, model, 2, f$XtXi)[, 1]
    dy <- pr$yr - pr$yr[1]
    lev <- slope * dy
    infl <- outer(infl_slope, dy)
    rownames(infl) <- names(infl_slope)
    coef <- f$b[-(1:2)]
    names(coef) <- colnames(gm)
    variant <- "pooled, linear trend in yr"
    extra <- list(slope = slope, infl_slope = infl_slope)
    .idx_cluster_warn(M, 0, fun)
    if (isTRUE(decompose)) notes <- c(notes, "The decomposition is not available for time = 'trend'.")
  } else if (window == "pooled") {
    Dm <- outer(pid, 2:S, "==") * 1
    colnames(Dm) <- paste0("dum_", .idx_pkey(pr$periods[-1]))
    X <- cbind(`(Intercept)` = 1, Dm, gm)
    f <- .idx_ols(X, y, "", fun)
    it <- 2:S
    lev <- c(0, unname(f$b[it]))
    infl <- cbind(0, .idx_cr1_infl(X, f$e, model, it, f$XtXi))
    coef <- f$b[-(1:S)]
    names(coef) <- colnames(gm)
    variant <- "pooled time dummy"
    .idx_cluster_warn(M, S - 1, fun)
    if (isTRUE(decompose)) {
      r <- y - drop(gm %*% coef)
      dl <- t(vapply(2:S, function(s) {
        a <- pid == s - 1
        b <- pid == s
        .idx_decomp_link(model[a], y[a], r[a], model[b], y[b], r[b], lev[s] - lev[s - 1])
      }, numeric(8)))
      links <- data.frame(from = pr$periods[-S], to = pr$periods[-1], dl, stringsAsFactors = FALSE)
    }
  } else {
    link <- rep(NA_real_, S - 1)
    IFl <- matrix(0, M, S - 1, dimnames = list(models, NULL))
    clus <- matrix(FALSE, M, S, dimnames = list(models, NULL))
    coef <- matrix(NA_real_, S - 1, ncol(gm), dimnames = list(.idx_pkey(pr$periods[-1]), colnames(gm)))
    dl <- matrix(NA_real_, S - 1, 8)
    for (s in 2:S) {
      ii <- which(pid == s - 1 | pid == s)
      X <- cbind(`(Intercept)` = 1, late = (pid[ii] == s) * 1, gm[ii, , drop = FALSE])
      f <- .idx_ols(X, y[ii], paste0(" in the link ", format(pr$periods[s - 1]), " to ", format(pr$periods[s])), fun)
      link[s - 1] <- f$b[2]
      il <- .idx_cr1_infl(X, f$e, model[ii], 2, f$XtXi)
      IFl[rownames(il), s - 1] <- il[, 1]
      clus[rownames(il), s] <- TRUE
      coef[s - 1, ] <- f$b[-(1:2)]
      if (isTRUE(decompose)) {
        r <- y[ii] - drop(gm[ii, , drop = FALSE] %*% coef[s - 1, ])
        a <- pid[ii] == s - 1
        b <- pid[ii] == s
        dl[s - 1, ] <- .idx_decomp_link(model[ii][a], y[ii][a], r[a], model[ii][b], y[ii][b], r[b], link[s - 1])
      }
    }
    lev <- c(0, cumsum(link))
    infl <- matrix(0, M, S, dimnames = list(models, NULL))
    for (s in 2:S) infl[, s] <- infl[, s - 1] + IFl[, s - 1]
    infl_link <- IFl
    variant <- "adjacent-period time dummy"
    Mmin <- min(colSums(clus[, -1, drop = FALSE]))
    .idx_cluster_warn(Mmin, 1, fun)
    if (isTRUE(decompose)) {
      colnames(dl) <- c("dH", "MM", "entry", "exit", "sh_N", "gap_N", "sh_X", "gap_X")
      links <- data.frame(from = pr$periods[-S], to = pr$periods[-1], dl, stringsAsFactors = FALSE)
    }
  }
  set <- .idx_settings(pr$meta, list(G = Gs, window = window, time = time))
  .idx_make(pr, lev, "H", paste0(variant, ", G: ", Gs), set, base, fun, call, infl = infl, M = M,
            cols = list(n_models = n_models), links = links, coef = coef, infl_link = infl_link,
            clus = clus, notes = notes, extra = extra)
}

#' Frontier price index at a capability bar
#'
#' The frontier index is the lowest price among the models sold in a period
#' whose capability reaches the bar: `P^F_t(qbar) = min { P_jt : q_j >= qbar }`
#' (the frontier index). A model at the bar qualifies (`tol` guards
#' the comparison against floating-point error). Ties in price (relative
#' difference below 1e-12) leave the index unchanged and are listed in
#' `argmin`, sorted and separated by "|". A period without a qualifying model
#' is `NA`; `fill = "locf"` carries the last value forward (and flags it),
#' which assumes that the last frontier model could still be bought. The index
#' can rise; no running minimum is taken. For a given period the frontier is
#' non-decreasing in `qbar`. There is no sampling interval: a minimum over
#' models has no standard sampling distribution.
#'
#' @param panel Data frame with `model`, `period`, `P`, `q` (constant within a
#'   model) and optionally `yr`. An `idx_sim` object is accepted.
#' @param qbar Capability bar, a scalar on the scale of `q`.
#' @param fill `"none"` (default) or `"locf"`.
#' @param tol Relative tolerance of the comparison `q >= qbar`.
#' @param base Base period; `NULL` uses the first period with a value.
#' @return An object of class `idx_index` with `concept = "F"`; `index` also
#'   holds `value` (the frontier price, USD per 10^6 tokens), `n_models`,
#'   `n_qualifying`, `argmin` and `filled`; `infl` is `NULL`; `data` holds the
#'   rows needed to recompute the index (used by the leave-one-model-out range
#'   of [idx_decline_rate()]).
#' @examples
#' ## Frontier toy panel (illustrative values, calibration)
#' ft <- data.frame(model = c("a", "b", "c", "d", "e", "a", "b", "c", "d", "a", "b"),
#'   period = c(0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2),
#'   q = c(50, 60, 60, 70, 80, 50, 60, 60, 70, 50, 60),
#'   P = c(1, 3, 3, 6, 12, 1, 2.5, 3, 6, 0.8, 2))
#' idx_frontier(ft, qbar = 60)$index
#' idx_frontier(ft, qbar = 65, fill = "locf")$index
#' @family idx
#' @export
idx_frontier <- function(panel, qbar, fill = c("none", "locf"), tol = 1e-9, base = NULL) {
  call <- match.call()
  fun <- "idx_frontier"
  fill <- match.arg(fill)
  if (missing(qbar) || !is.numeric(qbar) || length(qbar) != 1L || !is.finite(qbar)) {
    .idx_stop(fun, "(): 'qbar' must be one finite number; for several bars call the function once per bar.")
  }
  if (!is.numeric(tol) || length(tol) != 1L || !is.finite(tol) || tol < 0) .idx_stop(fun, "(): 'tol' must be >= 0.")
  .idx_panel_r6(panel, "q", fun)
  pr <- .idx_prep(panel, c("P", "q"), fun)
  q <- as.numeric(pr$raw$q)
  okq <- !is.na(q)
  notes <- character(0)
  if (any(!okq)) notes <- sprintf("%d row(s) with NA in q dropped.", sum(!okq))
  d <- data.frame(model = pr$model[okq], period = pr$raw$period[okq], pid = pr$pid[okq],
                  P = as.numeric(pr$raw$P[okq]), q = q[okq], stringsAsFactors = FALSE)
  .idx_check_const(matrix(d$q, dimnames = list(NULL, "q")), d$model, fun)
  core <- .idx_frontier_core(d, qbar, tol, fill, pr$S)
  if (all(is.na(core$value))) notes <- c(notes, "No model qualifies in any period: the index is NA.")
  set <- .idx_settings(pr$meta, list(qbar = qbar, tol = tol, fill = fill))
  .idx_make(pr, log(core$value), "F", paste0("bar qbar = ", format(qbar)), set, base, fun, call,
            cols = list(value = core$value, n_models = tabulate(pr$pid, pr$S),
                        n_qualifying = core$n_qualifying, argmin = core$argmin, filled = core$filled),
            data = d, notes = notes)
}

#' Price per successful task
#'
#' The per-task index is the lowest price per successful task among the models
#' sold in a period: `P^S_jt = cost_attempt / success` (USD per successful
#' task), or `P / E` with `P` the effective price at the model's own token mix
#' on the task set and `E` the successful tasks per 10^6 tokens on the same
#' task set. `P^S` is never computed at a reference mix such as a 3:1
#' blend: at another mix the equality `P / E = cost_attempt / success`
#' fails. If both pairs of columns
#' are present, `cost_attempt` and `success` are used. A success rate of zero
#' gives an infinite cost per success; such models, and missing values, are
#' excluded and counted. Ties and gaps are handled as in [idx_frontier()].
#' There is no sampling interval. No measured `P^S` series exists: success
#' rates with token counts per task must come from the user.
#'
#' When the per-task minimum is later used as a price with `E`, the efficiency
#' must be that of the `argmin` model of each period, which is kept in `data`.
#'
#' @param panel Data frame with `model`, `period`, and either `cost_attempt`
#'   (USD per attempt) and `success` (in \[0, 1\]), or `P` and `E`. An
#'   `idx_sim` object is accepted (it uses `P / E`).
#' @param fill `"none"` (default) or `"locf"`.
#' @param base Base period; `NULL` uses the first period with a value.
#' @return An object of class `idx_index` with `concept = "S"`; `index` also
#'   holds `value` (USD per successful task), `n_models`, `n_qualifying` (models
#'   with a finite price per success), `argmin` and `filled`; `infl` is
#'   `NULL`; `data` holds `model`, `period`, `PS` and, when present, `E`.
#' @examples
#' ## Per-task toy of three models (illustrative values, calibration)
#' tk <- data.frame(model = c("big", "mid", "small"), period = 0,
#'   cost_attempt = c(0.90, 0.20, 0.02), success = c(0.90, 0.60, 0.05))
#' idx_task(tk)$index
#' @family idx
#' @export
idx_task <- function(panel, fill = c("none", "locf"), base = NULL) {
  call <- match.call()
  fun <- "idx_task"
  fill <- match.arg(fill)
  nm <- names(if (inherits(panel, "idx_sim")) panel$data else panel)
  use_ca <- all(c("cost_attempt", "success") %in% nm)
  if (!use_ca && !all(c("P", "E") %in% nm)) {
    .idx_stop(fun, "(): the panel needs 'cost_attempt' and 'success', or 'P' and 'E' measured on the same task set.")
  }
  if (!use_ca) .idx_panel_r6(panel, "E", fun)
  pr <- .idx_prep(panel, if (use_ca) c("cost_attempt", "success") else c("P", "E"), fun, drop_P = FALSE)
  raw <- pr$raw
  Ecol <- if ("E" %in% names(raw)) as.numeric(raw$E) else rep(NA_real_, nrow(raw))
  if (use_ca) {
    ca <- as.numeric(raw$cost_attempt)
    su <- as.numeric(raw$success)
    if (any(!is.na(su) & (su < 0 | su > 1))) .idx_stop(fun, "(): 'success' must lie in [0, 1].")
    if (any(!is.na(ca) & ca < 0)) .idx_stop(fun, "(): 'cost_attempt' must be >= 0.")
    PS <- ca / su
    form <- "min cost_attempt / success"
  } else {
    P <- as.numeric(raw$P)
    if (any(!is.na(P) & P <= 0)) .idx_stop(fun, "(): 'P' must be > 0.")
    if (any(!is.na(Ecol) & Ecol < 0)) .idx_stop(fun, "(): 'E' must be >= 0.")
    PS <- P / Ecol
    form <- "min P / E"
  }
  miss <- is.na(PS)
  inf <- !miss & !is.finite(PS)
  notes <- character(0)
  if (any(miss)) notes <- c(notes, sprintf("%d model-period(s) with missing values excluded.", sum(miss)))
  if (any(inf)) notes <- c(notes, sprintf("%d model-period(s) with zero success (infinite cost per success) excluded.", sum(inf)))
  ok <- !miss & !inf
  d <- data.frame(model = pr$model[ok], period = raw$period[ok], pid = pr$pid[ok], PS = PS[ok],
                  E = Ecol[ok], stringsAsFactors = FALSE)
  core <- .idx_min_core(d$model, d$pid, d$PS, pr$S, fill)
  set <- .idx_settings(pr$meta, list(fill = fill, form = form))
  .idx_make(pr, log(core$value), "S", form, set, base, fun, call,
            cols = list(value = core$value, n_models = tabulate(pr$pid, pr$S),
                        n_qualifying = core$n_qualifying, argmin = core$argmin, filled = core$filled),
            data = d, notes = notes)
}

#' Decline rate of a price index, or of a published number
#'
#' From an index (`x` an `idx_index`): the rate is minus the slope of the log
#' index on `yr` over the periods of `window` with values, by least squares
#' (`method = "trend"`) or between the first and last period
#' (`"endpoint"`). It is reported in log points per year, positive when the
#' index falls; `fold = exp(rate)` and `pct = 100 * (1 - exp(-rate))`. The
#' rate does not depend on the base period or on the unit of `P`. Values
#' filled by `locf` are excluded unless `use_filled = TRUE`.
#'
#' Intervals (`ci`): `"cluster"` (default for MM and H) is cluster-robust by
#' model, with t(M - 1), where M counts the clusters of the estimation that
#' produced the window's values; `"nw"` (trend method, at least five periods)
#' is a Newey-West trend-fit interval (Bartlett weights, lag
#' `floor(4 (n/100)^(2/9))`, t with n - 2 degrees of freedom) that describes
#' how well a constant rate fits the series and is not a sampling interval;
#' `"none"` (default for F and S). `loo = TRUE` (F and S) gives
#' the leave-one-model-out range over the models that are the `argmin` in some
#' period of the window, a sensitivity range and not an interval, printed
#' beside the full-sample rate.
#'
#' From a published number (`x = NULL`): exactly one of `rate`, `fold` and
#' `pct`, with `per` the length in years of the period it refers to:
#' `rate / per`, `log(fold) / per` or `-log(1 - pct/100) / per`. `concept` is
#' required (a number without a concept label is refused), `interval` is
#' converted in the same way, `source` and `grade` are stored.
#'
#' A list of indices is an error: use [idx_compare()].
#'
#' @param x An `idx_index` object, or `NULL` for a published number.
#' @param method `"trend"` (default) or `"endpoint"`.
#' @param window `NULL` (all periods) or the first and last period of the
#'   window, e.g. `c(6, 12)`.
#' @param level Confidence level of the interval.
#' @param ci `NULL` (default by concept), `"cluster"`, `"nw"` or `"none"`.
#' @param loo Logical; leave-one-model-out range (F and S only).
#' @param use_filled Logical; use values filled by `locf`.
#' @param rate,fold,pct A published decline: a rate in log points, a fold
#'   decline, or a percent decline, over `per` years. Exactly one.
#' @param per Length in years of the period the published number refers to;
#'   without it a published number is taken to be per year.
#' @param concept Concept of a published number: `"MM"`, `"H"`, `"F"`, `"S"`
#'   or `"UV"` (unit value; REB labels are accepted).
#' @param interval Two numbers in the unit of the published input.
#' @param source,grade Source and evidence grade of a published number.
#' @return An object of class `idx_rate`: a list with `rate`, `se`, `lo`, `hi`,
#'   `fold`, `fold_lo`, `fold_hi`, `pct`, `method`, `window` (first and last
#'   period used), `n_periods`, `ci_method`, `df`, `n_clusters`, `n_filled`,
#'   `use_filled`, `loo` (`range`, `min_without`, `max_without`, `full`,
#'   `rates`, `models`; or `NULL`), `concept`, `variant`, `settings`,
#'   `source`, `grade`, `level`, `nw_lag`, `per`, `input` and `periods_used`.
#' @examples
#' ## Published values (data, grade P): Zhu (2026) matched-model 0.07 per year
#' idx_decline_rate(rate = 0.07, concept = "MM", source = "Zhu (2026)", grade = "P")
#' ## "47 percent per quarter" (Epoch, grade P) as a rate per year
#' idx_decline_rate(pct = 47, per = 0.25, concept = "F", source = "Epoch", grade = "P")
#' ## From a simulated index (simulation)
#' sim <- idx_sim(list(life = 8, n_pos = 4, n_periods = 12, sd_e = 0.3, sd_v = 0.05),
#'                seed = 2)
#' idx_decline_rate(idx_matched(sim), method = "endpoint")
#' @family idx
#' @export
idx_decline_rate <- function(x = NULL, method = c("trend", "endpoint"), window = NULL, level = 0.95,
                             ci = NULL, loo = FALSE, use_filled = FALSE,
                             rate = NULL, fold = NULL, pct = NULL, per = 1, concept = NULL,
                             interval = NULL, source = NULL, grade = NULL) {
  method <- match.arg(method)
  if (!is.numeric(level) || length(level) != 1L || !(level > 0 && level < 1)) {
    .idx_stop("idx_decline_rate(): 'level' must be in (0, 1).")
  }
  if (is.null(x)) {
    return(.idx_rate_published(rate, fold, pct, per, concept, interval, source, grade, level))
  }
  if (!is.null(rate) || !is.null(fold) || !is.null(pct)) {
    .idx_stop("idx_decline_rate(): give either an index 'x' or a published rate, fold or pct, not both.")
  }
  if (inherits(x, "idx_rate")) .idx_stop("idx_decline_rate(): 'x' is already an idx_rate object.")
  if (!inherits(x, "idx_index")) {
    if (is.list(x)) {
      .idx_stop("idx_decline_rate() takes one idx_index, not a list of indices; ",
                "use idx_compare() to put indices side by side.")
    }
    .idx_stop("idx_decline_rate(): 'x' must be an idx_index object or NULL.")
  }
  .idx_check_concept(x)
  mask <- .idx_window_mask(window, x$index$period)
  out <- .idx_rate_index(x, mask, method, level, ci, loo, use_filled)
  out$source <- .idx_or(source, "computed")
  out$grade <- .idx_or(grade, NA_character_)
  out
}

#' Compare price indices side by side, without mixing concepts
#'
#' Takes two or more `idx_index` or `idx_rate` objects and returns one row per
#' input. The rate of an `idx_index` input is computed by
#' [idx_decline_rate()] on a common window: `window`, or by default the
#' periods in which every index input has a value (fewer than two common
#' periods is an error). `idx_rate` inputs keep their own window and are
#' flagged `window_differs`. Wedges are differences of rates between rows,
#' labelled by the two concepts (for example "H - MM"); for H and MM from the
#' same panel the wedge is the entry and exit terms of the decomposition of
#' [idx_hedonic()] per year.
#'
#' The function refuses to mix concepts: an input without a concept label is
#' an error; arithmetic on, and `c()` of, index or rate objects are errors;
#' no number pools concepts. The same concept with different settings gives
#' separate rows, with a message.
#'
#' @param ... Two or more named `idx_index` or `idx_rate` objects.
#' @param window `NULL` or the first and last period of a common window.
#' @param method `"trend"` (default) or `"endpoint"`.
#' @param level Confidence level.
#' @param wedge Logical; compute the wedges.
#' @return An object of class `idx_compare`: a list with `table` (one row per
#'   input: `name`, `concept`, `variant`, `mix`, `tier`, `qbar`, `G`,
#'   `window`, `n_periods`, `rate`, `se`, `lo`, `hi`, `fold`, `pct`,
#'   `ci_method`, `source`, `grade`, `window_differs`), `wedges` (`from`, `to`,
#'   `label`, `wedge`), `levels` (long data frame of rebased log indices with a
#'   `concept` column; never one series) and `window`.
#' @examples
#' sim <- idx_sim(list(life = 8, n_pos = 4, n_periods = 12))   # noise-free (simulation)
#' mm <- idx_matched(sim)
#' h <- idx_hedonic(sim)
#' zhu <- idx_decline_rate(rate = 0.51, concept = "H", source = "Zhu (2026)", grade = "P")
#' idx_compare(mm = mm, h = h, zhu = zhu)
#' @family idx
#' @export
idx_compare <- function(..., window = NULL, method = c("trend", "endpoint"), level = 0.95, wedge = TRUE) {
  method <- match.arg(method)
  xs <- list(...)
  if (length(xs) < 2L) .idx_stop("idx_compare(): give two or more idx_index or idx_rate objects.")
  dn <- vapply(as.list(substitute(list(...)))[-1], function(e) paste(deparse(e), collapse = ""), "")
  nms <- names(xs)
  if (is.null(nms)) nms <- dn else nms[!nzchar(nms)] <- dn[!nzchar(nms)]
  for (i in seq_along(xs)) {
    if (!inherits(xs[[i]], c("idx_index", "idx_rate"))) {
      .idx_stop("idx_compare(): input '", nms[i], "' is not an idx_index or idx_rate object ",
                "(every input carries a concept label).")
    }
    .idx_check_concept(xs[[i]], nms[i])
  }
  is_idx <- vapply(xs, inherits, logical(1), what = "idx_index")
  masks <- vector("list", length(xs))
  common <- NULL
  if (any(is_idx)) {
    if (is.null(window)) {
      keys <- lapply(xs[is_idx], function(x) .idx_pkey(x$index$period[!is.na(x$index$log_index)]))
      common <- Reduce(intersect, keys)
      if (length(common) < 2L) .idx_stop("idx_compare(): fewer than two common periods with values.")
      for (i in which(is_idx)) masks[[i]] <- .idx_pkey(xs[[i]]$index$period) %in% common
    } else {
      for (i in which(is_idx)) masks[[i]] <- .idx_window_mask(window, xs[[i]]$index$period)
    }
  }
  rates <- lapply(seq_along(xs), function(i) {
    if (is_idx[i]) .idx_rate_index(xs[[i]], masks[[i]], method, level, NULL, FALSE, FALSE, "idx_compare") else xs[[i]]
  })
  s1 <- function(v) if (is.null(v)) NA_character_ else .idx_fmt(v)
  table <- do.call(rbind, lapply(seq_along(xs), function(i) {
    r <- rates[[i]]
    st <- xs[[i]]$settings
    data.frame(name = nms[i], concept = r$concept, variant = r$variant, mix = s1(st$mix),
               tier = s1(st$tier), qbar = if (is.null(st$qbar)) NA_real_ else st$qbar, G = s1(st$G),
               window = if (is.null(r$window)) NA_character_ else paste(format(r$window), collapse = " to "),
               n_periods = r$n_periods, rate = r$rate, se = r$se, lo = r$lo, hi = r$hi, fold = r$fold,
               pct = r$pct, ci_method = r$ci_method, source = .idx_or(r$source, NA_character_),
               grade = .idx_or(r$grade, NA_character_), window_differs = !is_idx[i],
               stringsAsFactors = FALSE)
  }))
  if (anyDuplicated(table$concept)) {
    message("idx_compare(): the same concept appears more than once; each input is a separate row and ",
            "nothing is pooled.")
  }
  wedges <- NULL
  if (isTRUE(wedge)) {
    pr <- utils::combn(nrow(table), 2)
    wedges <- data.frame(from = table$name[pr[1, ]], to = table$name[pr[2, ]],
                         label = paste(table$concept[pr[2, ]], "-", table$concept[pr[1, ]]),
                         wedge = table$rate[pr[2, ]] - table$rate[pr[1, ]], stringsAsFactors = FALSE)
  }
  levels <- NULL
  if (any(is_idx)) {
    levels <- do.call(rbind, lapply(which(is_idx), function(i) {
      ix <- xs[[i]]$index
      u <- masks[[i]] & !is.na(ix$log_index)
      lv <- ix$log_index[u]
      data.frame(name = nms[i], concept = xs[[i]]$concept, period = ix$period[u], yr = ix$yr[u],
                 log_index = lv - lv[1], stringsAsFactors = FALSE)
    }))
  }
  structure(list(table = table, wedges = wedges, levels = levels,
                 window = if (!is.null(window)) window else common), class = "idx_compare")
}

#' Simulate a vintage-ladder price panel with known truth
#'
#' Simulates a vintage ladder: in every period
#' (including `life - 1` periods before period 0) a cohort of `n_pos` models is
#' launched, each one rung of capability higher than the last; a model is sold
#' for `life` periods. For model (cohort `c`, position `pos`):
#' `q = q0 + step (c + pos)`,
#' `ln P = G0 + G1 q + g_vin c / npy + own + e`, with
#' `own = g_inc (t - c) / npy + v` (or a rigid step path with
#' `rigid = TRUE`), `ln E = GE0 + GE1 q` (successful tasks per 10^6 tokens) and
#' `spend = exp(-spend_decay (t - c))`. Every value is a simulation input or
#' output (simulation); the defaults `g_inc = -0.07` and `g_vin = -2` are
#' calibration values, chosen so that the matched-model and hedonic rates
#' are near published values. Recovering them tests the estimators; it is not
#' evidence about the market.
#'
#' Random draws, in this order: `e = rnorm(models, 0, sd_e)` in model order
#' (cohort, then position); then `runif(rows)` if `rigid`, else
#' `v = rnorm(rows, 0, sd_v)`, in row order (cohort, position, period).
#'
#' @param par Named list of overrides of the defaults: `npy` 12, `life` 24,
#'   `n_pos` 13, `n_periods` 13, `step` 0.1, `q0` 1, `G0` 0, `G1` 3.5, `GE0` 0,
#'   `GE1` 4, `g_inc` -0.07, `g_vin` -2, `sd_e` 0, `sd_v` 0, `spend_decay` 0.1,
#'   `rigid` `FALSE`, `p_change` 0.1.
#' @param seed `NULL` (use and advance the caller's random-number stream) or a
#'   seed; with a seed the caller's random-number state is restored on exit.
#' @return An object of class `idx_sim`: a list with `data` (the panel, columns
#'   `model`, `cohort`, `pos`, `period`, `yr`, `q`, `P`, `E`, `spend`), `par`
#'   and `seed`. The index functions accept it directly.
#' @examples
#' s <- idx_sim(list(life = 8, n_pos = 4, n_periods = 12, sd_e = 0.3, sd_v = 0.05), seed = 3)
#' s
#' head(s$data)
#' @family idx
#' @export
idx_sim <- function(par = list(), seed = NULL) {
  p <- .idx_sim_par(par)
  d <- .idx_with_seed(seed, .idx_sim_draw(p, noise = TRUE))
  structure(list(data = d, par = p, seed = seed), class = "idx_sim")
}

#' Known truth of the vintage-ladder simulator
#'
#' Returns the rates that the indices recover on the vintage ladder of
#' [idx_sim()]. With `vsh = (life^2 - 1)/(life^2 + n_pos^2 - 2)`, the
#' share of the within-period variance of capability due to vintage, and
#' `g_q = step * npy`:
#' `rate_MM = -g_inc`; `rate_H = -[(1 - vsh) g_vin + vsh g_inc]`;
#' `G1_plim = G1 + (g_vin - g_inc) vsh / g_q`; entry and exit terms per link
#' `(1 - vsh)(g_vin - g_inc)/(2 npy)`; `rate_F = -g_vin` at the bar
#' `qbar = q0 + step n_pos`, only if `G1 > 0` and `g_vin <= g_inc`;
#' `rate_S = -[g_vin + (G1 - GE1) g_q]`, only if `GE1 > G1` and
#' `(GE1 - G1) g_q > g_vin - g_inc` (sufficient conditions). Outside its
#' conditions a rate is `NA` and `note` names the failed condition. Without
#' noise the values hold exactly in every link; with noise they are
#' expectations or probability limits. These truths describe the simulator
#' only, not the market; they are simulation inputs, not estimates.
#'
#' @param x An `idx_sim` object, or a named list of simulator parameters
#'   (overrides of the defaults of [idx_sim()]).
#' @return A named list: `vsh`, `g_q`, `rate_MM`, `rate_H`, `rate_F`,
#'   `rate_S`, `G1_plim`, `entry_link`, `exit_link`, `qbar`, `note` (character,
#'   empty when every condition holds), `label` (says that the values are simulation inputs) and
#'   `indices`, the matched-model (Jevons), pooled hedonic, frontier (at
#'   `qbar`) and per-task indices computed on the noise-free panel.
#' @examples
#' tr <- idx_truth(list(life = 8, n_pos = 4, n_periods = 12))
#' tr[c("vsh", "rate_MM", "rate_H", "rate_F", "rate_S")]
#' @family idx
#' @export
idx_truth <- function(x) {
  p <- if (inherits(x, "idx_sim")) x$par else .idx_sim_par(x)
  vsh <- (p$life^2 - 1) / (p$life^2 + p$n_pos^2 - 2)
  gq <- p$step * p$npy
  okF <- p$G1 > 0 && p$g_vin <= p$g_inc
  okS <- p$GE1 > p$G1 && (p$GE1 - p$G1) * gq > p$g_vin - p$g_inc
  qbar <- p$q0 + p$step * p$n_pos
  p0 <- p
  p0$sd_e <- 0
  p0$sd_v <- 0
  p0$rigid <- FALSE
  d0 <- .idx_sim_draw(p0, noise = FALSE)
  link <- (1 - vsh) * (p$g_vin - p$g_inc) / (2 * p$npy)
  list(vsh = vsh, g_q = gq, rate_MM = -p$g_inc, rate_H = -((1 - vsh) * p$g_vin + vsh * p$g_inc),
       rate_F = if (okF) -p$g_vin else NA_real_,
       rate_S = if (okS) -(p$g_vin + (p$G1 - p$GE1) * gq) else NA_real_,
       G1_plim = p$G1 + (p$g_vin - p$g_inc) * vsh / gq, entry_link = link, exit_link = link,
       qbar = qbar,
       note = c(if (!okF) "rate_F not available: needs G1 > 0 and g_vin <= g_inc",
                if (!okS) "rate_S not available: needs GE1 > G1 and (GE1 - G1) * g_q > g_vin - g_inc"),
       label = "simulation input [sim]",
       indices = list(MM = idx_matched(d0), H = idx_hedonic(d0), F = idx_frontier(d0, qbar),
                      S = idx_task(d0)))
}

## ===========================================================================
## S3 methods
## ===========================================================================

#' Methods for objects of the idx_ layer
#'
#' Print, summary and `as.data.frame` methods for `idx_index`, `idx_rate`,
#' `idx_compare` and `idx_sim` objects, and the methods that refuse to mix
#' index concepts: arithmetic, comparisons and `c()` on `idx_index` or
#' `idx_rate` objects are errors; use [idx_compare()].
#'
#' `as.data.frame()` of an index writes the columns `concept` and `variant` on
#' every row, so that the label travels with the numbers.
#'
#' @param x,object An object of the layer.
#' @param e1,e2 Operands.
#' @param digits Number of significant digits printed.
#' @param row.names,optional Passed to the data frame constructor.
#' @param ... Further arguments (ignored, or objects for `c()`).
#' @return `print` methods return `x` invisibly; `as.data.frame` methods a data
#'   frame; `summary.idx_index` an object of class `summary.idx_index`. `Ops`
#'   and `c` methods signal an error.
#' @examples
#' sim <- idx_sim(list(life = 8, n_pos = 4, n_periods = 12))   # noise-free (simulation)
#' mm <- idx_matched(sim)
#' head(as.data.frame(mm))
#' summary(mm)
#' try(mm + mm)
#' @name idx_methods
#' @family idx
NULL

## Header line of the print methods. A hedonic regression whose G contains a cohort (vintage) term absorbs the
## launch-price differences between cohorts, so its index follows the price changes within cohorts (close to the
## matched-model concept), not the quality-adjusted hedonic concept; it is labelled as such.
.idx_has_cohort <- function(settings) {
  G <- settings$G
  if (!is.character(G) || length(G) != 1L) return(FALSE)
  v <- tryCatch(all.vars(str2lang(G)), error = function(e) character(0))
  any(grepl("cohort|vintage", v, ignore.case = TRUE))
}
.idx_header <- function(what, concept, variant, settings) {
  if (identical(concept, "H") && .idx_has_cohort(settings)) {
    return(paste0(what, ", hedonic regression with cohort effects (it follows price changes within cohorts, ",
                  "close to the matched-model concept, not the quality-adjusted hedonic concept): ", variant))
  }
  paste0(what, ", concept ", concept, " (", .idx_concept_names[[concept]], "): ", variant)
}

#' @rdname idx_methods
#' @export
print.idx_index <- function(x, digits = 6, ...) .ie_wrap_print(x, function() {
  cat(.idx_header("Price index", x$concept, x$variant, x$settings), "\n", sep = "")
  st <- x$settings
  if (identical(st$basis, "simulation [sim]")) {
    cat("Data: simulation. The values are simulation outputs, not estimates.\n")
  } else {
    cat("Settings: mix ", .idx_fmt(st$mix), "; tier ", .idx_fmt(st$tier), "; region ", .idx_fmt(st$region),
        "; cache_ttl ", .idx_or(.idx_fmt(st$cache_ttl), "NULL"), "; basis ", .idx_fmt(st$basis), "\n", sep = "")
  }
  if (!is.null(st$qbar)) cat("Capability bar qbar = ", format(st$qbar), "\n", sep = "")
  if (!is.null(x$base)) cat("Base period: ", format(x$base), "\n", sep = "")
  if (x$concept %in% c("MM", "H")) {
    cat("Clusters (models): ", x$n_clusters, "; se, lo, hi refer to log_index (cluster-robust, t(M - 1)).\n", sep = "")
  } else {
    cat("No sampling interval for this concept (frontier and per-task indices have none).\n")
  }
  ix <- x$index
  n <- nrow(ix)
  print(utils::head(ix, 20), digits = digits, row.names = FALSE)
  if (n > 20) cat("... ", n - 20, " more periods\n", sep = "")
  if (length(x$notes)) cat(paste0("Note: ", x$notes, "\n"), sep = "")
  invisible(x)
})

#' @rdname idx_methods
#' @export
summary.idx_index <- function(object, ...) {
  ix <- object$index
  r <- tryCatch(idx_decline_rate(object), error = function(e) NULL)
  structure(list(concept = object$concept, variant = object$variant, n_periods = nrow(ix),
                 periods = range(ix$period), n_models = range(ix$n_models), n_clusters = object$n_clusters,
                 first_last = ix$log_index[c(1, nrow(ix))], rate = r, settings = object$settings,
                 notes = object$notes), class = "summary.idx_index")
}

#' @rdname idx_methods
#' @export
print.summary.idx_index <- function(x, digits = 6, ...) .ie_wrap_print(x, function() {
  cat(.idx_header("Price index", x$concept, x$variant, x$settings), "\n", sep = "")
  cat("Periods: ", x$n_periods, " (", format(x$periods[1]), " to ", format(x$periods[2]), "); models per period: ",
      x$n_models[1], " to ", x$n_models[2], "\n", sep = "")
  if (!is.null(x$rate)) {
    cat("Trend decline rate: ", format(signif(x$rate$rate, digits)), " log points per year (",
        format(signif(x$rate$fold, digits)), "x; ", format(signif(x$rate$pct, digits)), "% per year)\n", sep = "")
  } else {
    cat("No rate: 'yr' is missing or fewer than two periods have values.\n")
  }
  if (identical(x$settings$basis, "simulation [sim]")) cat("Data: simulation.\n")
  invisible(x)
})

#' @rdname idx_methods
#' @export
as.data.frame.idx_index <- function(x, row.names = NULL, optional = FALSE, ...) {
  out <- x$index
  out$concept <- x$concept
  out$variant <- x$variant
  if (!is.null(row.names)) rownames(out) <- row.names
  out
}

#' @rdname idx_methods
#' @export
print.idx_rate <- function(x, digits = 6, ...) .ie_wrap_print(x, function() {
  f <- function(v) format(signif(v, digits))
  cat(.idx_header("Decline rate", x$concept, x$variant, x$settings), "\n", sep = "")
  cat("rate ", f(x$rate), " log points per year (positive = decline); ", f(x$fold), "-fold per year; ",
      f(x$pct), "% per year\n", sep = "")
  if (!is.na(x$lo)) {
    cat(format(100 * x$level), "% interval ", f(x$lo), " to ", f(x$hi), " (", f(x$fold_lo), "x to ",
        f(x$fold_hi), "x)", sep = "")
    if (x$ci_method == "cluster") cat("; cluster-robust by model (CR1), se ", f(x$se), ", t(", x$df, "), ",
                                      x$n_clusters, " clusters", sep = "")
    if (x$ci_method == "nw") cat("; Newey-West, se ", f(x$se), ", lag ", x$nw_lag, ", t(", x$df, ")", sep = "")
    cat("\n")
  } else if (x$ci_method == "cluster") {
    cat("No interval (se ", f(x$se), ", ", x$n_clusters, " clusters)\n", sep = "")
  } else if (x$ci_method == "none") {
    cat("No interval.\n")
  }
  if (x$ci_method == "nw") {
    cat("Warning: the Newey-West interval describes how well a constant rate fits the series; it is NOT a sampling interval.\n")
  }
  if (identical(x$method, "published")) {
    cat("Published value: ", x$input$type, " = ", format(x$input$value), " over per = ", format(x$per),
        " year(s); source: ", .idx_or(x$source, NA), "; grade: ", .idx_or(x$grade, NA), "\n", sep = "")
  } else {
    cat("Method: ", x$method, "; window ", paste(format(x$window), collapse = " to "), "; ", x$n_periods,
        " periods\n", sep = "")
    if (!is.na(x$n_filled) && x$n_filled > 0) {
      cat(x$n_filled, " value(s) filled by locf ", if (isTRUE(x$use_filled)) "used" else "excluded", "\n", sep = "")
    }
    if (!is.null(x$settings$qbar)) cat("Capability bar qbar = ", format(x$settings$qbar), "\n", sep = "")
    if (identical(x$settings$basis, "simulation [sim]")) cat("Data: simulation.\n")
  }
  if (!is.null(x$loo)) {
    cat("Leave-one-model-out range (sensitivity, not an interval): ", f(x$loo$range[1]), " (without ",
        x$loo$min_without, ") to ", f(x$loo$range[2]), " (without ", x$loo$max_without, "); full-sample rate ",
        f(x$loo$full), "; ", length(x$loo$models), " argmin models\n", sep = "")
  }
  invisible(x)
})

#' @rdname idx_methods
#' @export
as.data.frame.idx_rate <- function(x, row.names = NULL, optional = FALSE, ...) {
  data.frame(concept = x$concept, variant = x$variant, rate = x$rate, se = x$se, lo = x$lo, hi = x$hi,
             fold = x$fold, fold_lo = x$fold_lo, fold_hi = x$fold_hi, pct = x$pct, method = x$method,
             window = if (is.null(x$window)) NA_character_ else paste(format(x$window), collapse = " to "),
             n_periods = x$n_periods, ci_method = x$ci_method, df = x$df, n_clusters = x$n_clusters,
             source = .idx_or(x$source, NA_character_), grade = .idx_or(x$grade, NA_character_),
             row.names = row.names, stringsAsFactors = FALSE)
}

#' @rdname idx_methods
#' @export
print.idx_compare <- function(x, digits = 6, ...) .ie_wrap_print(x, function() {
  cat("Comparison of price indices: one row per input; concepts are never pooled.\n")
  tb <- x$table[, c("name", "concept", "variant", "window", "rate", "se", "lo", "hi", "fold", "pct",
                    "ci_method", "source", "grade", "window_differs")]
  print(tb, digits = digits, row.names = FALSE)
  if (!is.null(x$wedges) && nrow(x$wedges)) {
    cat("Wedges (differences of rates, log points per year):\n")
    print(x$wedges, digits = digits, row.names = FALSE)
  }
  invisible(x)
})

#' @rdname idx_methods
#' @export
as.data.frame.idx_compare <- function(x, row.names = NULL, optional = FALSE, ...) {
  out <- x$table
  if (!is.null(row.names)) rownames(out) <- row.names
  out
}

#' @rdname idx_methods
#' @export
print.idx_sim <- function(x, ...) .ie_wrap_print(x, function() {
  d <- x$data
  cat("Simulated vintage-ladder panel (simulation): ", nrow(d), " rows, ", length(unique(d$model)), " models, ",
      length(unique(d$period)), " periods.\n", sep = "")
  cat("All values are simulation inputs or outputs, not estimates.\n")
  p <- x$par
  cat("g_inc ", p$g_inc, ", g_vin ", p$g_vin, ", G1 ", p$G1, ", GE1 ", p$GE1, ", sd_e ", p$sd_e, ", sd_v ",
      p$sd_v, ", rigid ", p$rigid, "; seed ", if (is.null(x$seed)) "NULL (caller's stream)" else x$seed,
      "\n", sep = "")
  invisible(x)
})

#' @rdname idx_methods
#' @export
as.data.frame.idx_sim <- function(x, row.names = NULL, optional = FALSE, ...) {
  out <- x$data
  if (!is.null(row.names)) rownames(out) <- row.names
  out
}

.idx_r2_msg <- function(cls) {
  paste0("Arithmetic, comparisons and c() on ", cls, " objects are not defined: index ",
         "concepts are never mixed. Use idx_compare() to put indices or rates side by side.")
}

#' @rdname idx_methods
#' @export
Ops.idx_index <- function(e1, e2) .idx_stop(.idx_r2_msg("idx_index"))

#' @rdname idx_methods
#' @export
Ops.idx_rate <- function(e1, e2) .idx_stop(.idx_r2_msg("idx_rate"))

#' @rdname idx_methods
#' @export
c.idx_index <- function(...) .idx_stop(.idx_r2_msg("idx_index"))

#' @rdname idx_methods
#' @export
c.idx_rate <- function(...) .idx_stop(.idx_r2_msg("idx_rate"))

## Agent task economics (layer agt_), part 1: success curves, cost per
## success, the delegation frontier, the horizon and trend fits, and the
## simulators. Specification: AGT v1.0 (frozen at G1/G2, 2 Dec 2026),
## sections 1 to 5 and 8. Construct C4 of the concept paper.
## Imports: stats, utils, numDeriv only (rule U9).

## ---------------------------------------------------------------------------
## Internal helpers (prefix .agt_)
## ---------------------------------------------------------------------------

.agt_stop <- function(...) stop(paste0(...), call. = FALSE)

.agt_models <- c("hazard", "weibull", "logistic", "hazard_ceiling")

# Validate a numeric argument. 'what' is the human-readable rule.
.agt_num <- function(x, name, what, len1 = TRUE, lo = -Inf, hi = Inf,
                     lo_open = FALSE, hi_open = FALSE, allow_inf = FALSE,
                     whole = FALSE) {
  ok <- is.numeric(x) && length(x) >= 1L && !anyNA(x) &&
    (!len1 || length(x) == 1L)
  if (ok && !allow_inf) ok <- all(is.finite(x))
  if (ok) {
    ok <- all(if (lo_open) x > lo else x >= lo) &&
      all(if (hi_open) x < hi else x <= hi)
  }
  if (ok && whole) {
    f <- x[is.finite(x)]
    ok <- all(f == round(f))
  }
  if (!ok) .agt_stop("'", name, "' must be ", what, ".")
  invisible(x)
}

.agt_choice <- function(x, choices, name) {
  if (!is.character(x) || length(x) < 1L) {
    .agt_stop("'", name, "' must be one of ",
              paste0("\"", choices, "\"", collapse = ", "), ".")
  }
  x <- x[1L]
  if (!x %in% choices) {
    .agt_stop("'", name, "' must be one of ",
              paste0("\"", choices, "\"", collapse = ", "), ".")
  }
  x
}

# Shape rule of each curve (section 3, argument table).
.agt_check_shape <- function(model, shape) {
  if (model == "hazard") {
    if (!is.null(shape) && !(is.numeric(shape) && length(shape) == 1L &&
                             !is.na(shape) && shape == 1)) {
      .agt_stop("'shape' must be NULL or 1 for model \"hazard\".")
    }
    return(1)
  }
  if (is.null(shape)) {
    .agt_stop("'shape' is required for model \"", model, "\"",
              if (model == "hazard_ceiling") " (the success ceiling Sbar)" else "",
              ".")
  }
  if (model == "hazard_ceiling") {
    .agt_num(shape, "shape",
             "a single number in (1/2, 1] for model \"hazard_ceiling\" (Sbar)",
             lo = 0.5, lo_open = TRUE, hi = 1)
  } else {
    .agt_num(shape, "shape", "a single positive number", lo = 0,
             lo_open = TRUE)
  }
  shape
}

# Resolve (h, model, shape) or a fitted curve (rule U4: no default curve).
.agt_resolve <- function(h, model, shape, curve) {
  if (!is.null(curve)) {
    if (!inherits(curve, "agt_horizon") || !identical(curve$what, "horizon")) {
      .agt_stop("'curve' must be an agt_horizon object fitted with ",
                "what = \"horizon\".")
    }
    if (!is.null(h) || !is.null(model) || !is.null(shape)) {
      .agt_stop("Give either 'curve' or ('h', 'model', 'shape'), not both.")
    }
    if (is.na(curve$h)) .agt_stop("The fitted curve has no 50% horizon (h is NA).")
    sh <- if (curve$model == "hazard") 1 else curve$shape
    if (curve$model == "hazard_ceiling" && !(sh > 0.5)) {
      .agt_stop("The fitted ceiling curve has Sbar <= 1/2: no 50% horizon.")
    }
    return(list(h = curve$h, model = curve$model, shape = sh,
                time_range = curve$time_range))
  }
  if (is.null(model)) {
    .agt_stop("'model' is required and has no default: one of ",
              "\"hazard\", \"weibull\", \"logistic\", \"hazard_ceiling\"; ",
              "or give a fitted 'curve'. Frontiers differ by orders of ",
              "magnitude across curves that fit METR's tasks about equally.")
  }
  model <- .agt_choice(model, .agt_models, "model")
  if (is.null(h)) .agt_stop("'h' is required (50% horizon, hours).")
  .agt_num(h, "h", "a single positive number (hours)", lo = 0, lo_open = TRUE)
  shape <- .agt_check_shape(model, shape)
  list(h = h, model = model, shape = shape, time_range = NULL)
}

# Success curves of section 4.1, S(t) = calS(t/h).
.agt_S <- function(t, h, model, shape) {
  switch(model,
         hazard = 2^(-t / h),
         weibull = 2^(-(t / h)^shape),
         logistic = 1 / (1 + (t / h)^shape),
         hazard_ceiling = shape * (2 * shape)^(-t / h))
}

# Duration at which S = p (NA under the ceiling curve when p >= Sbar).
.agt_Sinv <- function(p, h, model, shape) {
  switch(model,
         hazard = h * log2(1 / p),
         weibull = h * log2(1 / p)^(1 / shape),
         logistic = h * ((1 - p) / p)^(1 / shape),
         hazard_ceiling = ifelse(p < shape,
                                 h * log(shape / p) / log(2 * shape),
                                 NA_real_))
}

# Frontier t* = S^{-1}(1/R) (section 4.3), for R with Smax * R > 1.
.agt_tstar <- function(R, h, model, shape) {
  switch(model,
         hazard = h * log2(R),
         weibull = h * log2(R)^(1 / shape),
         logistic = h * (R - 1)^(1 / shape),
         hazard_ceiling = (h / log2(2 * shape)) * log2(shape * R))
}

# -d ln t*/d ln R (section 4.3, braces of elasticity_P).
.agt_kappa <- function(R, model, shape) {
  switch(model,
         hazard = 1 / log(R),
         weibull = 1 / (shape * log(R)),
         logistic = R / (shape * (R - 1)),
         hazard_ceiling = 1 / log(shape * R))
}

# Root of (2^x - 1)/(x ln 2) = target, x > 0 (section 4.3).
.agt_xroot <- function(target) {
  f <- function(x) expm1(x * log(2)) / (x * log(2)) - target
  up <- 200
  while (f(up) < 0) up <- up * 2
  stats::uniroot(f, c(1e-9, up), tol = 1e-13)$root
}

.agt_verify <- function(verify, detection) {
  if (is.null(verify)) return(if (detection == "end") "every" else "success")
  .agt_choice(verify, c("every", "success"), "verify")
}

.agt_fmt <- function(x, digits = 7) format(x, digits = digits)

## ---------------------------------------------------------------------------
## agt_success
## ---------------------------------------------------------------------------

#' Success curves of an AI agent on tasks of human duration t
#'
#' Probability that one attempt by an agent succeeds on a task that takes a
#' human `t` hours, under one of four success curves of the scale form
#' `S(t) = calS(t / h)` with `S(h) = 1/2`:
#'
#' * "hazard": `S(t) = 2^(-t/h)`, a constant hazard `ln 2 / h` per
#'   task-hour.
#' * "weibull": `S(t) = 2^(-(t/h)^shape)`; `shape = 1` is the constant
#'   hazard.
#' * "logistic": `S(t) = 1 / (1 + (t/h)^shape)`, so that
#'   `logit S = shape * (ln h - ln t)`: METR's estimator.
#' * "hazard_ceiling": `S(t) = Sbar * (2 Sbar)^(-t/h)`, a constant hazard
#'   `ln(2 Sbar) / h` with success ceiling `Sbar = shape` in `(1/2, 1]`. The
#'   half-life of its hazard part is `hc = h / log2(2 Sbar)`.
#'
#' There is no default curve: curves that fit METR's tasks
#' about equally well give delegation frontiers that differ by orders of
#' magnitude beyond the longest task.
#'
#' With `level`, the function returns the task durations at which
#' `S = level`. At `level = 0.8` this is METR's 80% horizon. Under the
#' ceiling curve no positive duration reaches a level at or above `Sbar`;
#' the function then returns `NA` with a message.
#'
#' @param t Non-negative task durations in human hours. May be omitted when
#'   `level` is given.
#' @param h 50% horizon in hours (> 0).
#' @param model One of "hazard", "weibull", "logistic", "hazard_ceiling".
#'   Required unless `curve` is given.
#' @param shape The Weibull shape `nu_W` or the logistic shape `nu_L` (> 0),
#'   or the ceiling `Sbar` in `(1/2, 1]` for "hazard_ceiling". `NULL` (or 1)
#'   for "hazard".
#' @param curve Optional fitted curve, an `agt_horizon` object from
#'   [agt_horizon_fit()] with `what = "horizon"`; it supplies `h`, `model`
#'   and `shape`.
#' @param level Optional success levels strictly between 0 and 1.
#' @return An object of class `agt_success`: a list with `S` (over `t`, or
#'   `NULL`), `t_at` (over `level`, or `NULL`), `t`, `level`, `model`, `h`,
#'   `shape`.
#' @examples
#' # h = 40 hours rounds METR's Opus 5.5 horizon (data, grade P);
#' # the shapes are calibration values.
#' agt_success(c(0, 4, 20, 40, 80), h = 40, model = "hazard")
#' agt_success(c(4, 40), h = 40, model = "logistic", shape = 0.61888)
#' agt_success(h = 40, model = "hazard_ceiling", shape = 0.96,
#'             level = c(0.8, 0.5))
#' @family agt
#' @export
agt_success <- function(t, h = NULL, model = NULL, shape = NULL,
                        curve = NULL, level = NULL) {
  cv <- .agt_resolve(h, model, shape, curve)
  if (missing(t)) t <- NULL
  if (is.null(t) && is.null(level)) .agt_stop("Give 't', 'level' or both.")
  S <- NULL
  if (!is.null(t)) {
    .agt_num(t, "t", "a vector of non-negative numbers (hours)", len1 = FALSE,
             lo = 0)
    S <- .agt_S(t, cv$h, cv$model, cv$shape)
  }
  t_at <- NULL
  if (!is.null(level)) {
    .agt_num(level, "level", "a vector of numbers strictly between 0 and 1",
             len1 = FALSE, lo = 0, hi = 1, lo_open = TRUE, hi_open = TRUE)
    t_at <- .agt_Sinv(level, cv$h, cv$model, cv$shape)
    if (cv$model == "hazard_ceiling" && any(level >= cv$shape)) {
      message("agt_success: under the ceiling curve no duration reaches a ",
              "success level >= Sbar (", format(cv$shape), "); NA returned.")
    }
  }
  structure(list(S = S, t_at = t_at, t = t, level = level, model = cv$model,
                 h = cv$h, shape = cv$shape),
            class = "agt_success")
}

## ---------------------------------------------------------------------------
## agt_cost
## ---------------------------------------------------------------------------

#' Expected cost per success of delegating a task to an AI agent
#'
#' Expected tokens and cost per successful completion of a task of human
#' duration `t` when failed attempts are repeated until success.
#' Assumptions: attempts are independent with success probability `S(t)`;
#' failures are detected at the end of an attempt (`detection = "end"`)
#' or, under the constant hazard only, when they occur ("immediate");
#' attempts are repeated until success; an attempt burns `omega_a` 10^6
#' tokens per task-hour worked at price `P`; a human does the task for sure
#' at `w * t`.
#'
#' Verification: with `verify = "every"` every attempt is verified,
#' at `mu_v * t` hours per attempt under "end" and at `mu_v` hours per
#' task-hour the attempt ran under "immediate"; with `verify = "success"`
#' only the successful attempt is verified, at `mu_v * t` hours.
#' `verify = NULL` gives "every" under "end" and "success" under
#' "immediate".
#'
#' Formulas: `attempts = 1/S(t)`; `hours_per_attempt = t` ("end") or
#' `h (1 - S(t)) / ln 2` ("immediate"); `tokens = omega_a *
#' hours_per_attempt * attempts`; `cost = P * tokens + verification + fee *
#' attempts`; `human = w * t`; `ratio = cost / human`.
#'
#' `omega_a` is in 10^6 tokens per human-equivalent task-hour, so that
#' `P * omega_a` is USD per task-hour. Wall-clock agent hours never enter.
#'
#' @inheritParams agt_success
#' @param t Task durations in human hours (>= 0).
#' @param P Effective token price at the agent's usage mix, USD per 10^6
#'   tokens (for example from `tok_effective_price()`).
#' @param omega_a Token burn, 10^6 tokens per human-equivalent task-hour.
#' @param w Wage, USD per human hour. Needed when `mu_v > 0`; without it
#'   `human` and `ratio` are `NA`.
#' @param mu_v Human verification time per attempt as a share of `t`, in
#'   `[0, 1)`.
#' @param fee USD per attempt (>= 0), for example a session fee computed by
#'   the user.
#' @param detection "end" (failure detected at the end of an attempt) or
#'   "immediate" (detected when it occurs; model "hazard" only).
#' @param verify `NULL`, "every" or "success" (see Details).
#' @return An object of class `agt_cost`: a list with `S`, `attempts`,
#'   `hours_per_attempt`, `tokens` (10^6 tokens per success), `cost` (USD per
#'   success), `human` (USD), `ratio`, `t`, `detection`, `verify`, `model`,
#'   `h`, `shape`.
#' @examples
#' # Check inputs (calibration): h = 40, P = 20, omega_a = 0.5, w = 100.
#' agt_cost(60, P = 20, omega_a = 0.5, w = 100, h = 40, model = "hazard")
#' agt_cost(60, P = 20, omega_a = 0.5, w = 100, h = 40, model = "hazard",
#'          detection = "immediate")
#' @family agt
#' @export
agt_cost <- function(t, P, omega_a, w = NULL, mu_v = 0, fee = 0,
                     detection = c("end", "immediate"), verify = NULL,
                     h = NULL, model = NULL, shape = NULL, curve = NULL) {
  cv <- .agt_resolve(h, model, shape, curve)
  detection <- .agt_choice(detection, c("end", "immediate"), "detection")
  verify <- .agt_verify(verify, detection)
  if (detection == "immediate" && cv$model != "hazard") {
    .agt_stop("detection = \"immediate\" is defined for model \"hazard\" only ",
              "(a failure is then detected when it occurs).")
  }
  .agt_num(t, "t", "a vector of non-negative numbers (hours)", len1 = FALSE,
           lo = 0)
  .agt_num(P, "P", "a single positive number (USD per 10^6 tokens)", lo = 0,
           lo_open = TRUE)
  .agt_num(omega_a, "omega_a", "a single positive number (10^6 tokens per task-hour)",
           lo = 0, lo_open = TRUE)
  .agt_num(mu_v, "mu_v", "a single number in [0, 1)", lo = 0, hi = 1,
           hi_open = TRUE)
  .agt_num(fee, "fee", "a single number >= 0 (USD per attempt)", lo = 0)
  if (!is.null(w)) {
    .agt_num(w, "w", "a single positive number (USD per hour)", lo = 0,
             lo_open = TRUE)
  } else if (mu_v > 0) {
    .agt_stop("'w' is needed when mu_v > 0 (verification is paid at w).")
  }
  ww <- if (is.null(w)) NA_real_ else w
  S <- .agt_S(t, cv$h, cv$model, cv$shape)
  att <- 1 / S
  hrs <- if (detection == "end") t else cv$h * (1 - S) / log(2)
  tok <- omega_a * hrs * att
  ver <- if (mu_v == 0) {
    rep(0, length(t))
  } else if (verify == "success") {
    mu_v * ww * t
  } else if (detection == "end") {
    mu_v * ww * t * att
  } else {
    mu_v * ww * hrs * att
  }
  cost <- P * tok + ver + fee * att
  human <- ww * t
  structure(list(S = S, attempts = att, hours_per_attempt = hrs, tokens = tok,
                 cost = cost, human = human, ratio = cost / human, t = t,
                 detection = detection, verify = verify, model = cv$model,
                 h = cv$h, shape = cv$shape, P = P, omega_a = omega_a, w = ww,
                 mu_v = mu_v, fee = fee),
            class = "agt_cost")
}

## ---------------------------------------------------------------------------
## agt_frontier
## ---------------------------------------------------------------------------

#' Delegation frontier: the longest task an agent does more cheaply than a human
#'
#' The task duration `t_star` up to which the expected cost per success of
#' an agent (see [agt_cost()]) is at most the human cost `w * t`.
#'
#' Detection "end", `verify = "every"` (the baseline setting): with the cost
#' ratio `R = w / (P omega_a + mu_v w)` the agent is weakly cheaper iff
#' `S(t) >= 1/R`, so `t_star = S^{-1}(1/R)`:
#' `h log2 R` (hazard), `h (log2 R)^(1/nu_W)` (Weibull),
#' `h (R - 1)^(1/nu_L)` (logistic), `hc log2(Sbar R)` with
#' `hc = h / log2(2 Sbar)` (ceiling). If `S(0) R <= 1` the case is "never"
#' and `t_star = 0`. As `P -> 0`, `t_star` tends to `bound =
#' S^{-1}(mu_v)` (for example `h log2(1/mu_v)` under the hazard): the bound
#' needs every attempt to be verified. The price elasticity is
#' `-[P omega_a / (P omega_a + mu_v w)] * kappa(R)` with `kappa` equal to
#' `1/ln R`, `1/(nu_W ln R)`, `R/(nu_L (R - 1))` or `1/ln(Sbar R)`.
#'
#' Detection "end", `verify = "success"`: `R_s = (1 - mu_v) w / (P omega_a)`
#' replaces `R`, the leading factor of the elasticity is 1 and `bound =
#' Inf`.
#'
#' Detection "immediate" (hazard only): `t_star = h * xh` where `xh` solves
#' `(2^xh - 1)/(xh ln 2) = R'`, with `R' = (1 - mu_v) w / (P omega_a)`
#' ("success") or `R' = w / (P omega_a + mu_v w)` ("every", verification
#' pro rata to hours run; then `bound = h * xb` with
#' `(2^xb - 1)/(xb ln 2) = 1/mu_v`). The elasticity is `NA`.
#'
#' **Reading.** `t_star` from a fitted curve is a calibration: the curve
#' beyond the longest task in the data (200 hours in METR's files) is not
#' identified by the tasks, and curves that fit equally well give frontiers
#' that differ by orders of magnitude. With a `curve`, `extrapolated = TRUE`
#' flags a `t_star` beyond the longest task. The frontier with a fee per
#' attempt is not computed; [agt_cost()] accepts the fee.
#'
#' @inheritParams agt_cost
#' @param w Wage, USD per human hour (> 0).
#' @return An object of class `agt_frontier`: a list with `t_star` (hours),
#'   `case` ("interval" or "never"), `ratio` (the cost ratio for the chosen
#'   rules), `bound` (limit of `t_star` as `P -> 0`), `elasticity_P`
#'   (`d ln t_star / d ln P`; "end" only), `extrapolated` (`TRUE` if a
#'   `curve` was given and `t_star` exceeds its longest task; `FALSE`
#'   otherwise), `model`, `h`, `shape`, `detection`, `verify`, `longest`
#'   (longest task of the curve's data, or `NA`).
#' @examples
#' # Check inputs (calibration).
#' agt_frontier(w = 100, P = 20, omega_a = 0.5, h = 40, model = "hazard")
#' agt_frontier(w = 100, P = 20, omega_a = 0.5, mu_v = 0.05, h = 40,
#'              model = "logistic", shape = 0.61888)
#' agt_frontier(w = 100, P = 20, omega_a = 0.5, h = 40, model = "hazard",
#'              detection = "immediate")
#' @family agt
#' @export
agt_frontier <- function(w, P, omega_a, mu_v = 0,
                         detection = c("end", "immediate"), verify = NULL,
                         h = NULL, model = NULL, shape = NULL, curve = NULL) {
  cv <- .agt_resolve(h, model, shape, curve)
  detection <- .agt_choice(detection, c("end", "immediate"), "detection")
  verify <- .agt_verify(verify, detection)
  if (detection == "immediate" && cv$model != "hazard") {
    .agt_stop("detection = \"immediate\" is defined for model \"hazard\" only ",
              "(a failure is then detected when it occurs).")
  }
  .agt_num(w, "w", "a single positive number (USD per hour)", lo = 0,
           lo_open = TRUE)
  .agt_num(P, "P", "a single positive number (USD per 10^6 tokens)", lo = 0,
           lo_open = TRUE)
  .agt_num(omega_a, "omega_a", "a single positive number (10^6 tokens per task-hour)",
           lo = 0, lo_open = TRUE)
  .agt_num(mu_v, "mu_v", "a single number in [0, 1)", lo = 0, hi = 1,
           hi_open = TRUE)
  m <- cv$model; hh <- cv$h; sh <- cv$shape
  Smax <- if (m == "hazard_ceiling") sh else 1
  el <- NA_real_
  if (detection == "end") {
    if (verify == "every") {
      R <- w / (P * omega_a + mu_v * w)
      a <- P * omega_a / (P * omega_a + mu_v * w)
      bound <- if (mu_v <= 0) Inf else if (mu_v >= Smax) 0 else
        .agt_Sinv(mu_v, hh, m, sh)
    } else {
      R <- (1 - mu_v) * w / (P * omega_a)
      a <- 1
      bound <- Inf
    }
    if (Smax * R <= 1) {
      ts <- 0; case <- "never"
    } else {
      ts <- .agt_tstar(R, hh, m, sh); case <- "interval"
      el <- -a * .agt_kappa(R, m, sh)
    }
  } else {
    if (verify == "success") {
      R <- (1 - mu_v) * w / (P * omega_a)
      bound <- Inf
    } else {
      R <- w / (P * omega_a + mu_v * w)
      bound <- if (mu_v <= 0) Inf else hh * .agt_xroot(1 / mu_v)
    }
    if (R <= 1) {
      ts <- 0; case <- "never"
    } else {
      ts <- hh * .agt_xroot(R); case <- "interval"
    }
  }
  longest <- if (is.null(cv$time_range)) NA_real_ else cv$time_range[2]
  extrap <- !is.na(longest) && ts > longest
  structure(list(t_star = ts, case = case, ratio = R, bound = bound,
                 elasticity_P = el, extrapolated = extrap, model = m, h = hh,
                 shape = sh, detection = detection, verify = verify,
                 longest = longest, w = w, P = P, omega_a = omega_a,
                 mu_v = mu_v),
            class = "agt_frontier")
}

## ---------------------------------------------------------------------------
## agt_horizon_fit: internal fitters
## ---------------------------------------------------------------------------

# Sandwich of rule U7. bread = inverse Hessian of -wll; sc = n x k scores.
.agt_sandwich <- function(bread, sc, cl, type) {
  n <- nrow(sc); k <- ncol(sc)
  if (type == "model") return(list(V = bread, df = Inf))
  if (type == "HC1") {
    meat <- crossprod(sc); cc <- n / (n - k); df <- as.numeric(n - k)
  } else {
    S <- rowsum(sc, cl); G <- nrow(S); meat <- crossprod(S)
    cc <- G / (G - 1) * (n - 1) / (n - k); df <- as.numeric(G - 1)
  }
  list(V = cc * bread %*% meat %*% bread, df = df)
}

.agt_crit <- function(level, df) {
  p <- 1 - (1 - level) / 2
  if (is.infinite(df)) stats::qnorm(p) else stats::qt(p, df)
}

# Inverse of an information matrix, with a readable error when it is singular.
.agt_inv <- function(H) {
  tryCatch(solve(H), error = function(e) {
    .agt_stop("agt_horizon_fit: the information matrix is singular at the ",
              "estimate (degenerate data, for example all successes or ",
              "perfect separation).")
  })
}

.agt_wll_bern <- function(y, w, lS, l1S) {
  sum(w * (ifelse(y > 0, y * lS, 0) + ifelse(y < 1, (1 - y) * l1S, 0)))
}

.agt_fit_logistic <- function(t, y, w) {
  X <- cbind(1, log(t))
  m <- withCallingHandlers(
    stats::glm.fit(X, y, weights = w, family = stats::binomial(),
                   control = stats::glm.control(epsilon = 1e-14, maxit = 100)),
    warning = function(wn) {
      if (grepl("non-integer", conditionMessage(wn))) {
        invokeRestart("muffleWarning")
      }
    })
  b <- unname(m$coefficients)
  p <- drop(stats::plogis(X %*% b))
  bread <- .agt_inv(crossprod(X * (w * p * (1 - p)), X))
  sc <- X * (w * (y - p))
  list(b = b, p = p, bread = bread, sc = sc,
       wll = .agt_wll_bern(y, w, log(p), log1p(-p)))
}

# Weibull (nu_fixed = NULL, th = (ln h, ln nu)) or hazard (nu_fixed = 1).
.agt_wb_ll <- function(th, t, y, w, nu_fixed) {
  h <- exp(th[1]); nu <- if (is.null(nu_fixed)) exp(th[2]) else nu_fixed
  u <- (t / h)^nu
  w * (ifelse(y > 0, y * (-log(2) * u), 0) +
         ifelse(y < 1, (1 - y) * log(-expm1(-log(2) * u)), 0))
}

.agt_wb_sc <- function(th, t, y, w, nu_fixed) {
  h <- exp(th[1]); nu <- if (is.null(nu_fixed)) exp(th[2]) else nu_fixed
  u <- (t / h)^nu
  core <- w * log(2) * ((1 - y) / expm1(log(2) * u) - y)
  if (is.null(nu_fixed)) {
    cbind(core * (-nu * u), core * (nu * u * log(t / h)))
  } else {
    cbind(core * (-nu * u))
  }
}

# Newton steps on the analytic score (gr = gradient of -wll), accepted only
# while -wll does not rise; stops when the largest step is below 1e-12.
.agt_newton <- function(th, nll, gr, maxit = 20L) {
  for (i in seq_len(maxit)) {
    J <- numDeriv::jacobian(gr, th)
    st <- tryCatch(solve(J, gr(th)), error = function(e) NULL)
    if (is.null(st) || anyNA(st)) break
    th_new <- th - st
    f0 <- nll(th); f1 <- nll(th_new)
    if (!is.finite(f1) || f1 > f0 + 1e-12 * max(1, abs(f0))) break
    th <- th_new
    if (max(abs(st)) < 1e-12) break
  }
  th
}

.agt_fit_weibull <- function(t, y, w, nu_fixed = NULL, starts = NULL) {
  nll <- function(th) -sum(.agt_wb_ll(th, t, y, w, nu_fixed))
  gr <- function(th) -colSums(.agt_wb_sc(th, t, y, w, nu_fixed))
  if (is.null(nu_fixed)) {
    fits <- lapply(starts, function(s0) {
      stats::optim(s0, nll, gr, method = "BFGS",
                   control = list(reltol = 1e-15, maxit = 2000))
    })
    wl <- vapply(fits, function(o) -o$value, numeric(1))
    th <- fits[[which.max(wl)]]$par
  } else {
    o <- stats::optimize(nll, c(log(min(t)) - 5, log(max(t)) + 10),
                         tol = 1e-12)
    th <- o$minimum
    wl <- -o$objective
  }
  th <- .agt_newton(th, nll, gr)
  H <- numDeriv::hessian(nll, th)
  sc <- .agt_wb_sc(th, t, y, w, nu_fixed)
  list(th = th, bread = .agt_inv(H), sc = sc,
       wll = sum(.agt_wb_ll(th, t, y, w, nu_fixed)), wll_starts = wl)
}

# hazard_ceiling: th = (ln hc, logit Sbar); ln S = ln Sbar - ln 2 t / hc.
.agt_ce_lS <- function(th, t) log(stats::plogis(th[2])) - log(2) * t / exp(th[1])

.agt_ce_ll <- function(th, t, y, w) {
  lS <- .agt_ce_lS(th, t)
  w * (ifelse(y > 0, y * lS, 0) + ifelse(y < 1, (1 - y) * log(-expm1(lS)), 0))
}

.agt_ce_sc <- function(th, t, y, w) {
  lS <- .agt_ce_lS(th, t); S <- exp(lS)
  gs <- w * (y - (1 - y) * S / (1 - S))
  cbind(gs * log(2) * t / exp(th[1]), gs * (1 - stats::plogis(th[2])))
}

.agt_fit_ceiling <- function(t, y, w, lh0) {
  nll <- function(th) -sum(.agt_ce_ll(th, t, y, w))
  gr <- function(th) -colSums(.agt_ce_sc(th, t, y, w))
  fits <- lapply(c(2, 3, 5), function(q) {
    stats::optim(c(lh0, q), nll, gr, method = "BFGS",
                 control = list(reltol = 1e-15, maxit = 5000))
  })
  wl <- vapply(fits, function(o) -o$value, numeric(1))
  th <- fits[[which.max(wl)]]$par
  for (i in 1:50) {
    Hn <- numDeriv::jacobian(gr, th)
    st <- tryCatch(solve(Hn, gr(th)), error = function(e) NULL)
    if (is.null(st) || anyNA(st)) break
    th <- th - st
    if (max(abs(st)) < 1e-12) break
  }
  H <- numDeriv::hessian(nll, th)
  list(th = th, bread = .agt_inv(H), sc = .agt_ce_sc(th, t, y, w),
       wll = sum(.agt_ce_ll(th, t, y, w)), wll_starts = wl)
}

.agt_fieller <- function(b, V, crit) {
  Af <- b[2]^2 - crit^2 * V[2, 2]
  Bf <- 2 * (b[1] * b[2] - crit^2 * V[1, 2])
  Cf <- b[1]^2 - crit^2 * V[1, 1]
  if (Af <= 0) {
    warning("agt_horizon_fit: the Fieller set for h is unbounded ",
            "(Af <= 0); ci_h = (0, Inf).", call. = FALSE)
    return(c(0, Inf))
  }
  exp(sort((-Bf + c(-1, 1) * sqrt(max(0, Bf^2 - 4 * Af * Cf))) / (2 * Af)))
}

.agt_col <- function(data, nm, arg) {
  if (!is.character(nm) || length(nm) != 1L) {
    .agt_stop("'", arg, "' must be a single column name.")
  }
  if (!nm %in% names(data)) .agt_stop("Column '", nm, "' (argument '", arg,
                                      "') is not in 'data'.")
  data[[nm]]
}

.agt_fit_horizon <- function(data, model, time, success, weight, weight_type,
                             id, cluster, time_unit, vcov, ci, level) {
  t <- .agt_col(data, time, "time")
  y <- .agt_col(data, success, "success")
  if (!is.numeric(t) || anyNA(t) || any(!is.finite(t)) || any(t <= 0)) {
    .agt_stop("Column '", time, "' must hold positive finite numbers.")
  }
  if (!is.numeric(y) || anyNA(y) || any(y < 0 | y > 1)) {
    .agt_stop("Column '", success, "' must hold numbers in [0, 1].")
  }
  w <- if (is.null(weight)) rep(1, length(t)) else .agt_col(data, weight, "weight")
  if (!is.numeric(w) || anyNA(w) || any(!is.finite(w)) || any(w < 0)) {
    .agt_stop("Column '", weight, "' must hold finite numbers >= 0.")
  }
  n <- length(t)
  if (n < 3L) .agt_stop("At least 3 rows are needed.")
  if (time_unit == "minutes") t <- t / 60
  cl <- NULL
  if (!is.null(cluster)) {
    cl <- .agt_col(data, cluster, "cluster")
    if (anyNA(cl)) .agt_stop("Column '", cluster, "' must not hold NA.")
    cl <- as.character(cl)
  }
  ids <- if (is.null(id)) t else .agt_col(data, id, "id")
  if (is.null(cluster) && anyDuplicated(ids)) {
    warning("rows repeat within a task; give `cluster` (for METR's data, ",
            "the task family).", call. = FALSE)
  }
  if (is.null(vcov)) vcov <- if (is.null(cluster)) "HC1" else "cluster"
  vcov <- .agt_choice(vcov, c("HC1", "cluster", "model"), "vcov")
  if (vcov == "model" && weight_type != "frequency") {
    .agt_stop("vcov = \"model\" needs weight_type = \"frequency\" (run ",
              "counts); with importance weights use \"HC1\" or \"cluster\".")
  }
  if (vcov == "cluster" && is.null(cluster)) {
    .agt_stop("vcov = \"cluster\" needs 'cluster'.")
  }
  if (vcov == "cluster" && length(unique(cl)) < 2L) {
    .agt_stop("vcov = \"cluster\" needs at least 2 clusters.")
  }
  na <- NA_real_
  out <- list(what = "horizon", model = model, coef = NULL, vcov = NULL,
              vcov_type = vcov, weight_type = weight_type, df = na,
              level = level, ci = ci, h = na, h_minutes = na, se_ln_h = na,
              ci_h = c(na, na), ci_method = ci, shape = na, se_shape = na,
              se_ln_shape = na, se_logit_Sbar = na, hc = na, h80 = na,
              ci_h80 = c(na, na), wll = na, wll_starts = NULL, n = n,
              n_clusters = if (is.null(cl)) NA_integer_ else length(unique(cl)),
              time_range = range(t), extrapolated = NA, converged = NA,
              max_score = na, wald_shape1 = na, time_unit = time_unit)
  delta_ci <- function(lx, se, crit) exp(lx + c(-1, 1) * crit * se)
  if (model == "logistic") {
    f <- .agt_fit_logistic(t, y, w)
    sv <- .agt_sandwich(f$bread, f$sc, cl, vcov)
    V <- sv$V; b <- f$b; crit <- .agt_crit(level, sv$df)
    dimnames(V) <- list(c("icpt", "lslope"), c("icpt", "lslope"))
    out$coef <- c(icpt = b[1], lslope = b[2]); out$vcov <- V; out$df <- sv$df
    out$shape <- -b[2]; out$se_shape <- sqrt(V[2, 2])
    out$wll <- f$wll; out$max_score <- max(abs(colSums(f$sc)))
    if (b[2] >= 0) {
      warning("agt_horizon_fit: the fitted slope on ln t is not negative; ",
              "h is undefined (NA).", call. = FALSE)
    } else {
      lnh <- -b[1] / b[2]
      g <- c(-1 / b[2], b[1] / b[2]^2)
      se <- sqrt(drop(t(g) %*% V %*% g))
      out$h <- exp(lnh); out$se_ln_h <- se
      out$ci_h <- if (ci == "fieller") .agt_fieller(b, V, crit) else
        delta_ci(lnh, se, crit)
      l8 <- stats::qlogis(0.8)
      ln80 <- (l8 - b[1]) / b[2]
      g8 <- c(-1 / b[2], -(l8 - b[1]) / b[2]^2)
      out$h80 <- exp(ln80)
      out$ci_h80 <- delta_ci(ln80, sqrt(drop(t(g8) %*% V %*% g8)), crit)
    }
  } else {
    hz <- .agt_fit_weibull(t, y, w, nu_fixed = 1)
    if (model == "hazard") {
      f <- hz
      sv <- .agt_sandwich(f$bread, f$sc, cl, vcov)
      V <- sv$V; crit <- .agt_crit(level, sv$df)
      dimnames(V) <- list("ln_h", "ln_h")
      out$coef <- c(ln_h = f$th[1]); out$shape <- 1
      out$h <- exp(f$th[1]); out$se_ln_h <- sqrt(V[1, 1])
      out$ci_h <- delta_ci(f$th[1], out$se_ln_h, crit)
      out$h80 <- out$h * log2(1.25)
      out$ci_h80 <- delta_ci(log(out$h80), out$se_ln_h, crit)
    } else if (model == "weibull") {
      st <- list()
      lg <- tryCatch(suppressWarnings(.agt_fit_logistic(t, y, w)),
                     error = function(e) NULL)
      if (!is.null(lg) && lg$b[2] < 0) {
        st[[length(st) + 1L]] <- c(-lg$b[1] / lg$b[2], log(-lg$b[2]))
      }
      st[[length(st) + 1L]] <- c(hz$th[1], 0)
      f <- .agt_fit_weibull(t, y, w, starts = st)
      sv <- .agt_sandwich(f$bread, f$sc, cl, vcov)
      V <- sv$V; crit <- .agt_crit(level, sv$df)
      dimnames(V) <- list(c("ln_h", "ln_shape"), c("ln_h", "ln_shape"))
      out$coef <- c(ln_h = f$th[1], ln_shape = f$th[2])
      out$h <- exp(f$th[1]); out$shape <- exp(f$th[2])
      out$se_ln_h <- sqrt(V[1, 1]); out$se_ln_shape <- sqrt(V[2, 2])
      out$ci_h <- delta_ci(f$th[1], out$se_ln_h, crit)
      cc <- log(log2(1.25))
      ln80 <- f$th[1] + exp(-f$th[2]) * cc
      g8 <- c(1, -exp(-f$th[2]) * cc)
      out$h80 <- exp(ln80)
      out$ci_h80 <- delta_ci(ln80, sqrt(drop(t(g8) %*% V %*% g8)), crit)
      out$wald_shape1 <- f$th[2] / out$se_ln_shape
      out$wll_starts <- f$wll_starts
    } else {
      f <- .agt_fit_ceiling(t, y, w, hz$th[1])
      sv <- .agt_sandwich(f$bread, f$sc, cl, vcov)
      V <- sv$V; crit <- .agt_crit(level, sv$df)
      dimnames(V) <- list(c("ln_hc", "logit_Sbar"), c("ln_hc", "logit_Sbar"))
      out$coef <- c(ln_hc = f$th[1], logit_Sbar = f$th[2])
      sb <- stats::plogis(f$th[2]); hc <- exp(f$th[1])
      out$shape <- sb; out$hc <- hc
      out$se_logit_Sbar <- sqrt(V[2, 2])
      out$wll_starts <- f$wll_starts
      if (sb > 0.5) {
        out$h <- hc * log2(2 * sb)
        gh <- c(1, (1 - sb) / log(2 * sb))
        out$se_ln_h <- sqrt(drop(t(gh) %*% V %*% gh))
        out$ci_h <- delta_ci(log(out$h), out$se_ln_h, crit)
      } else {
        warning("agt_horizon_fit: the fitted ceiling Sbar is <= 1/2; ",
                "there is no 50% horizon (h = NA).", call. = FALSE)
      }
      if (sb > 0.8) {
        ln80 <- f$th[1] + log(log(sb / 0.8)) - log(log(2))
        g8 <- c(1, (1 - sb) / log(sb / 0.8))
        out$h80 <- exp(ln80)
        out$ci_h80 <- delta_ci(ln80, sqrt(drop(t(g8) %*% V %*% g8)), crit)
      }
    }
    out$vcov <- V; out$df <- sv$df
    out$wll <- f$wll; out$max_score <- max(abs(colSums(f$sc)))
  }
  out$h_minutes <- out$h * 60
  out$extrapolated <- if (is.na(out$h)) NA else
    out$h < out$time_range[1] || out$h > out$time_range[2]
  out$converged <- out$max_score <= 1e-6
  if (!out$converged) {
    warning("agt_horizon_fit: the largest absolute score at the estimate is ",
            format(out$max_score, digits = 3), " > 1e-6; converged = FALSE.",
            call. = FALSE)
  }
  out
}

.agt_fit_trend <- function(data, h, date, vcov, level, subset, h_max, from) {
  hv <- .agt_col(data, h, "h")
  dv <- .agt_col(data, date, "date")
  if (!inherits(dv, "Date")) .agt_stop("Column '", date, "' must be of class Date.")
  if (!is.numeric(hv) || anyNA(hv) || any(!is.finite(hv)) || any(hv <= 0)) {
    .agt_stop("Column '", h, "' must hold positive finite numbers.")
  }
  if (anyNA(dv)) .agt_stop("Column '", date, "' must not hold NA.")
  N <- length(hv)
  keep <- rep(TRUE, N)
  dropped <- c(subset = 0L, h_max = 0L, from = 0L)
  if (!is.null(subset)) {
    sel <- if (is.character(subset) && length(subset) == 1L) {
      .agt_col(data, subset, "subset")
    } else subset
    if (!is.logical(sel) || length(sel) != N || anyNA(sel)) {
      .agt_stop("'subset' must be a logical vector with one value per row ",
                "(no NA), or the name of such a column.")
    }
    dropped[["subset"]] <- sum(keep & !sel); keep <- keep & sel
  }
  .agt_num(h_max, "h_max", "a single positive number or Inf", lo = 0,
           lo_open = TRUE, allow_inf = TRUE)
  k2 <- hv <= h_max
  dropped[["h_max"]] <- sum(keep & !k2); keep <- keep & k2
  if (!is.null(from)) {
    from <- tryCatch(as.Date(from), error = function(e) NULL)
    if (is.null(from) || length(from) != 1L || is.na(from)) {
      .agt_stop("'from' must be a single date.")
    }
    k3 <- dv >= from
    dropped[["from"]] <- sum(keep & !k3); keep <- keep & k3
  }
  n <- sum(keep)
  if (n < 3L) .agt_stop("At least 3 rows are needed after the row filters.")
  if (is.null(vcov)) vcov <- "classical"
  vcov <- .agt_choice(vcov, c("classical", "HC1"), "vcov")
  x <- as.numeric(dv[keep]); yv <- log(hv[keep])
  X <- cbind(1, x)
  XtX <- crossprod(X)
  b <- drop(solve(XtX, crossprod(X, yv)))
  e <- drop(yv - X %*% b)
  XtXi <- solve(XtX)
  V <- if (vcov == "classical") sum(e^2) / (n - 2) * XtXi else
    n / (n - 2) * XtXi %*% crossprod(X * e) %*% XtXi
  dimnames(V) <- list(c("intercept", "g_day"), c("intercept", "g_day"))
  g <- unname(b[2]); se <- sqrt(V[2, 2]); crit <- stats::qt(1 - (1 - level) / 2, n - 2)
  ci_g <- g + c(-1, 1) * crit * se
  dpm <- 365.25 / 12
  na2 <- c(NA_real_, NA_real_)
  if (g <= 0) {
    warning("agt_horizon_fit(what = \"trend\"): estimated growth rate is not ",
            "positive; no doubling time.", call. = FALSE)
    dt <- NA_real_; se_dt <- NA_real_; ci_dt <- na2
  } else {
    dt <- log(2) / g; se_dt <- log(2) * se / g^2
    ci_dt <- c(log(2) / ci_g[2], if (ci_g[1] > 0) log(2) / ci_g[1] else Inf)
  }
  rng <- range(x)
  list(what = "trend", coef = c(intercept = unname(b[1]), g_day = g), vcov = V,
       vcov_type = vcov, level = level, g_day = g, g_year = 365.25 * g,
       se_g = se, ci_g = ci_g, dt_days = dt, dt_months = dt / dpm,
       se_dt = se_dt, se_dt_months = se_dt / dpm, ci_dt_days = ci_dt,
       ci_dt_months = ci_dt / dpm,
       r2 = 1 - sum(e^2) / sum((yv - mean(yv))^2), n = n, df = as.numeric(n - 2),
       dates = as.Date(rng, origin = "1970-01-01"),
       fitted_ends = exp(b[1] + b[2] * rng), rows_used = which(keep),
       dropped = dropped)
}

## ---------------------------------------------------------------------------
## agt_horizon_fit
## ---------------------------------------------------------------------------

#' Fit success curves on log human time (time horizon) or the horizon trend
#'
#' Two fits: success curves at the task level and the trend of the horizon
#' across models.
#'
#' **`what = "horizon"`** (task level). Rows are tasks, (task, score
#' threshold) points or runs, with human time `t` (> 0), a success share in
#' `[0, 1]` and an optional weight. The fit maximises the weighted
#' Bernoulli quasi-log-likelihood
#' `wll = sum_i wgt_i [succ_i ln S(t_i) + (1 - succ_i) ln(1 - S(t_i))]`
#' under one of the curves of [agt_success()]:
#' * "logistic" (default here: METR's estimator): `logit S = icpt +
#'   lslope * ln t` by IRLS (`stats::glm.fit`, `epsilon = 1e-14`),
#'   `h = exp(-icpt / lslope)`, `nu_L = -lslope`. With METR's weights it
#'   reproduces METR's published coefficients and 50% horizons.
#' * "weibull": `(ln h, ln nu_W)` by BFGS with the analytic score from two
#'   starts (the logistic estimates and the hazard estimate with
#'   `nu_W = 1`); the larger `wll` is kept. `wald_shape1 = ln nu_W /
#'   se(ln nu_W)` is the Wald z for one common constant hazard.
#' * "hazard": `ln h` by `optimize`.
#' * "hazard_ceiling": `(ln hc, logit Sbar)` by BFGS from three starts, then
#'   Newton steps on the score; `h = hc log2(2 Sbar)`.
#'
#' Standard errors: sandwich "HC1" (`n/(n - k)`, t with `n - k`
#' df), "cluster" (`G/(G - 1) (n - 1)/(n - k)`, t with `G - 1` df) or
#' "model" (inverse information, normal reference; only with
#' `weight_type = "frequency"`, that is run counts). `vcov = NULL` gives
#' "cluster" if `cluster` is given, else "HC1". METR's threshold data hold
#' several rows per task, so `cluster` must be the task family; the
#' function warns when `id` (or, without `id`, `time`) repeats and
#' `cluster` is `NULL`.
#'
#' Interval for h: `ci = "fieller"` (logistic only; the set of `ln t` where
#' the Wald test of `icpt + lslope ln t = 0` does not reject; `(0, Inf)`
#' with a warning when it is unbounded) or "delta" (`exp(ln h +- crit
#' se(ln h))`). The other curves use the delta interval.
#'
#' **Reading.** The logistic estimates identify METR's h whatever the true
#' curve, but the curve beyond the longest task is not identified by the
#' tasks. `wald_shape1` tests one common constant hazard for the pooled
#' curve against the Weibull alternative only: a success ceiling or
#' task-level constant hazards with heterogeneous difficulty also give
#' `nu_W < 1`, so a rejection is not evidence that the per-task hazard
#' falls with time. `wll` values are descriptive fit, never a test (the
#' weights are not frequencies). The intervals are this package's, not
#' METR's hierarchical bootstrap.
#'
#' **`what = "trend"`** (model level). Ordinary least squares of `ln h` on
#' the release date in days; doubling time `ln 2 / g_h` in days and months
#' (`365.25/12` days). Rows are dropped by `subset`, then `h > h_max`, then
#' `date < from`. METR's samples are record-setting models only, a
#' selection on the outcome; the interval is conditional on that
#' selection and ignores the uncertainty of each model's horizon. If the
#' estimated growth rate is not positive the doubling-time elements are
#' `NA`, with a warning.
#'
#' @param data A data frame.
#' @param what "horizon" (task level) or "trend" (model level).
#' @param model Success curve for "horizon": "logistic" (default),
#'   "weibull", "hazard" or "hazard_ceiling".
#' @param time,success,weight Column names: human time (> 0), success share
#'   in `[0, 1]`, optional weight (>= 0).
#' @param weight_type "importance" (default: weights such as METR's) or
#'   "frequency" (run counts; allows `vcov = "model"`).
#' @param id Optional column name of a task identifier.
#' @param cluster Optional column name of the cluster (task family).
#' @param time_unit "hours" or "minutes" (converted to hours).
#' @param vcov `NULL` or, for "horizon", "HC1", "cluster" or "model"; for
#'   "trend", "classical" (the default) or "HC1".
#' @param ci "fieller" (default) or "delta" (logistic; other curves always
#'   use the delta interval).
#' @param level Confidence level.
#' @param h,date Column names for "trend": horizon (> 0, any unit) and
#'   release date (class Date).
#' @param subset For "trend": `NULL`, a logical vector with one value per
#'   row, or the name of a logical column (for example "is_sota").
#' @param h_max For "trend": drop rows with `h > h_max` (unit of `h`).
#' @param from For "trend": drop rows released before this date.
#' @return An object of class `agt_horizon`. For "horizon": `what`,
#'   `model`, `coef` (logistic `icpt`, `lslope` for ln hours; Weibull
#'   `ln_h`, `ln_shape`; hazard `ln_h`; ceiling `ln_hc`, `logit_Sbar`),
#'   `vcov`, `vcov_type`, `weight_type`, `df`, `h` (hours, the 50% horizon),
#'   `h_minutes`, `se_ln_h`, `ci_h`, `shape` (`nu_L`, `nu_W`, 1 or `Sbar`),
#'   `se_shape` (logistic), `se_ln_shape` (Weibull), `se_logit_Sbar`
#'   (ceiling), `hc` (ceiling), `h80` and `ci_h80` (delta; `NA` for the
#'   ceiling curve when `Sbar <= 0.8`), `wll`, `wll_starts`, `n`,
#'   `n_clusters`, `time_range` (hours), `extrapolated`, `converged`,
#'   `max_score`, `wald_shape1` (Weibull). For "trend": `g_day`, `g_year`,
#'   `se_g`, `ci_g`, `dt_days`, `dt_months`, `se_dt` (days),
#'   `se_dt_months`, `ci_dt_days`, `ci_dt_months`, `r2`, `n`, `vcov_type`,
#'   `dates`, `fitted_ends`, `rows_used`, `dropped`.
#' @examples
#' # Simulated task data (simulation, not data).
#' s <- agt_sim(200, "horizon", seed = 1)
#' f <- agt_horizon_fit(s$data, weight = "n_runs", weight_type = "frequency")
#' f
#' # METR's TH1.1 task data for one agent (data, grade P): reproduces the
#' # published coefficients.
#' d <- metr_tasks[metr_tasks$agent == "GPT-5.2", ]
#' d$succ <- d$n_success / d$n_runs
#' agt_horizon_fit(d, time = "human_minutes", success = "succ",
#'                 weight = "task_weight", cluster = "family",
#'                 time_unit = "minutes")
#' # Doubling time of METR's TH1.1 record-setting models (D16 rule).
#' agt_horizon_fit(metr_horizon, what = "trend", h = "p50_minutes",
#'                 date = "release_date", subset = "is_sota", h_max = 960,
#'                 from = "2023-01-01")
#' @family agt
#' @export
agt_horizon_fit <- function(data, what = c("horizon", "trend"),
                            model = c("logistic", "weibull", "hazard",
                                      "hazard_ceiling"),
                            time = "time", success = "success", weight = NULL,
                            weight_type = c("importance", "frequency"),
                            id = NULL, cluster = NULL,
                            time_unit = c("hours", "minutes"), vcov = NULL,
                            ci = c("fieller", "delta"), level = 0.95,
                            h = "h", date = "date", subset = NULL,
                            h_max = Inf, from = NULL) {
  if (!is.data.frame(data)) .agt_stop("'data' must be a data frame.")
  what <- .agt_choice(what, c("horizon", "trend"), "what")
  .agt_num(level, "level", "a single number strictly between 0 and 1", lo = 0,
           hi = 1, lo_open = TRUE, hi_open = TRUE)
  out <- if (what == "horizon") {
    .agt_fit_horizon(data,
                     model = .agt_choice(model, c("logistic", "weibull", "hazard",
                                                  "hazard_ceiling"), "model"),
                     time = time, success = success, weight = weight,
                     weight_type = .agt_choice(weight_type,
                                               c("importance", "frequency"),
                                               "weight_type"),
                     id = id, cluster = cluster,
                     time_unit = .agt_choice(time_unit, c("hours", "minutes"),
                                             "time_unit"),
                     vcov = vcov, ci = .agt_choice(ci, c("fieller", "delta"), "ci"),
                     level = level)
  } else {
    .agt_fit_trend(data, h = h, date = date, vcov = vcov, level = level,
                   subset = subset, h_max = h_max, from = from)
  }
  structure(out, class = "agt_horizon")
}

## ---------------------------------------------------------------------------
## agt_sim and agt_truth
## ---------------------------------------------------------------------------

.agt_sim_defaults <- list(
  horizon = list(model = "logistic", h = 2, shape = 0.8, n_runs = 8,
                 t_min = 1 / 60, t_max = 32),
  trend = list(dt_months = 4, h0 = 1, sd = 0.3, years = 3),
  sessions = list(t = 20, h = 40, omega = 0.5, P = 20, w = 100, mu_v = 0.05,
                  detection = "end"),
  branching = list(b = 0.6, depth = Inf, meanlog_T0 = log(5000),
                   sdlog_T0 = 0.5),
  batch = list(D = 10, o = 0.8, t1 = 4, h = 40, T0 = 1e4, retry = "all"))

.agt_sim_par <- function(design, par) {
  if (!is.list(par)) .agt_stop("'par' must be a list.")
  def <- .agt_sim_defaults[[design]]
  bad <- setdiff(names(par), names(def))
  if (length(bad)) {
    .agt_stop("Unknown simulation input(s) for design \"", design, "\": ",
              paste(bad, collapse = ", "), ".")
  }
  p <- utils::modifyList(def, par)
  pos <- function(nm) .agt_num(p[[nm]], paste0("par$", nm),
                               "a single positive number", lo = 0,
                               lo_open = TRUE)
  switch(design,
    horizon = {
      p$model <- .agt_choice(p$model, .agt_models, "par$model")
      pos("h"); pos("t_min"); pos("t_max")
      if (p$t_min >= p$t_max) .agt_stop("'par$t_min' must be below 'par$t_max'.")
      .agt_num(p$n_runs, "par$n_runs", "a single positive whole number", lo = 1,
               whole = TRUE)
      if (p$model == "hazard") p$shape <- 1 else
        p$shape <- .agt_check_shape(p$model, p$shape)
    },
    trend = {
      pos("dt_months"); pos("h0"); pos("years")
      .agt_num(p$sd, "par$sd", "a single number >= 0", lo = 0)
    },
    sessions = {
      pos("t"); pos("h"); pos("omega"); pos("P"); pos("w")
      .agt_num(p$mu_v, "par$mu_v", "a single number in [0, 1)", lo = 0, hi = 1,
               hi_open = TRUE)
      p$detection <- .agt_choice(p$detection, c("end", "immediate"),
                                 "par$detection")
    },
    branching = {
      .agt_num(p$b, "par$b", "a single number >= 0", lo = 0)
      .agt_num(p$depth, "par$depth", "a non-negative whole number or Inf",
               lo = 0, allow_inf = TRUE, whole = TRUE)
      if (is.infinite(p$depth) && p$b >= 1) {
        .agt_stop("par$b >= 1 with depth = Inf: infinite expected calls; ",
                  "set a depth cap.")
      }
      .agt_num(p$meanlog_T0, "par$meanlog_T0", "a single finite number")
      .agt_num(p$sdlog_T0, "par$sdlog_T0", "a single number >= 0", lo = 0)
    },
    batch = {
      .agt_num(p$D, "par$D", "a single positive whole number", lo = 1,
               whole = TRUE)
      .agt_num(p$o, "par$o", "a single number in [0, 1]", lo = 0, hi = 1)
      pos("t1"); pos("h"); pos("T0")
      p$retry <- .agt_choice(p$retry, c("all", "failed"), "par$retry")
    })
  p
}

# Seed convention (rule U6): with a seed, the caller's random-number state is
# restored on exit; with seed = NULL the caller's stream is used and advanced.
.agt_with_seed <- function(seed, expr) {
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

# Expected number of rounds E[R_D] under retry of failed subtasks (4.7).
.agt_ER <- function(D, s) {
  q <- 1 - s; r <- 0; tot <- 0
  repeat {
    term <- 1 - (1 - q^r)^D
    tot <- tot + term
    r <- r + 1
    if (term < 1e-16 && r > 5) break
  }
  tot
}

#' Simulate agent-task data with known truth
#'
#' Generates data whose true values [agt_truth()] returns in closed form
#' All parameter values are simulation inputs, not estimates. The order of
#' the draws is fixed, so that a seed reproduces the data:
#'
#' * "horizon": (1) `lt = runif(n, log(t_min), log(t_max))`, `t = exp(lt)`;
#'   (2) `k = rbinom(n, n_runs, S(t))`. Columns `task`, `time` (hours),
#'   `n_runs`, `n_success`, `success = k / n_runs`. Defaults `model =
#'   "logistic"`, `h = 2`, `shape = 0.8`, `n_runs = 8`, `t_min = 1/60`,
#'   `t_max = 32`; any curve of [agt_success()] is allowed.
#' * "trend": (1) `yr = sort(runif(n, 0, years))`; (2) `rnorm(n, 0, sd)`;
#'   `ln h = ln h0 + g yr + noise` with `g = ln 2 / (dt_months / 12)`;
#'   `date = 2024-01-01 + 365.25 yr`. Columns `model`, `date`, `h`.
#'   Defaults `dt_months = 4`, `h0 = 1`, `sd = 0.3`, `years = 3`.
#' * "sessions": per task, one `rexp(1, ln 2 / h)` failure time per attempt
#'   until one exceeds `t`; hours per attempt are `t` ("end") or the failure
#'   time ("immediate"); tokens `omega * hours`; cost adds `mu_v w t` per
#'   attempt ("end") or once ("immediate"). Columns `task`, `attempts`,
#'   `hours`, `tokens` (10^6), `cost`. Defaults `t = 20`, `h = 40`,
#'   `omega = 0.5`, `P = 20`, `w = 100`, `mu_v = 0.05`, `detection = "end"`.
#' * "branching": per root, generation sizes `z <- rpois(1, b z)` while
#'   `z > 0` and the depth cap is not reached; then `rlnorm(N, meanlog_T0,
#'   sdlog_T0)` tokens for its `N` calls. Columns `root`, `calls`,
#'   `tokens`. Defaults `b = 0.6`, `depth = Inf`, `meanlog_T0 = log(5000)`,
#'   `sdlog_T0 = 0.5`.
#' * "batch": per batch, per round, `rbinom(1, D_r, S_1)` successes with
#'   `S_1 = 2^(-t1/h)`; a round costs `T0 (o + (1 - o) D_r)` tokens; "all"
#'   stops when all `D` succeed, "failed" re-batches the failures. Columns
#'   `batch`, `rounds`, `tokens`, `tokens_per_subtask`. Defaults `D = 10`,
#'   `o = 0.8`, `t1 = 4`, `h = 40`, `T0 = 1e4`, `retry = "all"`.
#'
#' @param n Number of tasks, models, roots or batches.
#' @param design One of "horizon", "trend", "sessions", "branching", "batch".
#' @param par Named list of overrides of the default simulation inputs.
#' @param seed `NULL` (use and advance the caller's random-number stream) or
#'   a seed; with a seed the caller's random-number state is restored on
#'   exit.
#' @return An object of class `agt_sim`: a list with `data`, `design`, `par`
#'   (all inputs) and `seed`.
#' @examples
#' agt_sim(100, "horizon", seed = 1)
#' agt_sim(500, "batch", par = list(retry = "failed"), seed = 2)
#' @family agt
#' @export
agt_sim <- function(n, design = c("horizon", "trend", "sessions", "branching",
                                  "batch"),
                    par = list(), seed = NULL) {
  design <- .agt_choice(design, c("horizon", "trend", "sessions", "branching",
                                  "batch"), "design")
  .agt_num(n, "n", "a single positive whole number", lo = 1, whole = TRUE)
  n <- as.integer(n)
  if (!is.null(seed)) .agt_num(seed, "seed", "NULL or a single number")
  p <- .agt_sim_par(design, par)
  dat <- .agt_with_seed(seed, switch(
    design,
    horizon = {
      lt <- stats::runif(n, log(p$t_min), log(p$t_max))
      tt <- exp(lt)
      k <- stats::rbinom(n, p$n_runs, .agt_S(tt, p$h, p$model, p$shape))
      data.frame(task = seq_len(n), time = tt, n_runs = p$n_runs,
                 n_success = k, success = k / p$n_runs)
    },
    trend = {
      yr <- sort(stats::runif(n, 0, p$years))
      g <- log(2) / (p$dt_months / 12)
      dd <- as.Date("2024-01-01") + yr * 365.25
      hh <- p$h0 * exp(g * yr + stats::rnorm(n, 0, p$sd))
      data.frame(model = seq_len(n), date = dd, h = hh)
    },
    sessions = {
      out <- matrix(NA_real_, n, 3L)
      for (i in seq_len(n)) {
        att <- 0; hrs <- 0
        repeat {
          att <- att + 1
          f <- stats::rexp(1, log(2) / p$h)
          if (f > p$t) { hrs <- hrs + p$t; break }
          hrs <- hrs + if (p$detection == "end") p$t else f
        }
        out[i, ] <- c(att, hrs, p$omega * hrs)
      }
      ver <- if (p$detection == "end") p$mu_v * p$w * p$t * out[, 1] else
        p$mu_v * p$w * p$t
      data.frame(task = seq_len(n), attempts = out[, 1], hours = out[, 2],
                 tokens = out[, 3], cost = p$P * out[, 3] + ver)
    },
    branching = {
      calls <- integer(n); tok <- numeric(n)
      for (i in seq_len(n)) {
        z <- 1; N <- 1; d <- 0
        while (z > 0 && d < p$depth) {
          z <- stats::rpois(1, p$b * z); N <- N + z; d <- d + 1
        }
        calls[i] <- N
        tok[i] <- sum(stats::rlnorm(N, p$meanlog_T0, p$sdlog_T0))
      }
      data.frame(root = seq_len(n), calls = calls, tokens = tok)
    },
    batch = {
      s <- 2^(-p$t1 / p$h)
      rounds <- integer(n); tok <- numeric(n)
      for (i in seq_len(n)) {
        Dr <- p$D; r <- 0; tk <- 0
        repeat {
          r <- r + 1
          tk <- tk + p$T0 * (p$o + (1 - p$o) * Dr)
          k <- stats::rbinom(1, Dr, s)
          if (p$retry == "all") {
            if (k == Dr) break
          } else {
            Dr <- Dr - k
            if (Dr == 0) break
          }
        }
        rounds[i] <- r; tok[i] <- tk
      }
      data.frame(batch = seq_len(n), rounds = rounds, tokens = tok,
                 tokens_per_subtask = tok / p$D)
    }))
  structure(list(data = dat, design = design, par = p, seed = seed),
            class = "agt_sim")
}

#' True values of an agt_sim design
#'
#' Returns in closed form the values that [agt_sim()] data recover. All
#' values are simulation truths.
#'
#' * "horizon": `design`, `h`, `shape`, `model`, `h80` (the duration at
#'   `S = 0.8`).
#' * "trend": `design`, `dt_months`, `g_year = ln 2 / (dt_months / 12)`.
#' * "sessions": `design`, `attempts`, `hours` (per success), `tokens`,
#'   `cost`, from [agt_cost()] with the constant hazard and the default
#'   `verify`.
#' * "branching": `design`, `b`, `M`, `var` (Poisson offspring, from
#'   [agt_multiplier()]), `tokens = M exp(meanlog_T0 + sdlog_T0^2 / 2)`.
#' * "batch": `design`, `tokens_per_subtask`, `separate_per_subtask =
#'   T0 / S_1`, `ratio`, `rounds`; "all": `T0 (1 + (D - 1)(1 - o)) /
#'   S_1^D / D` and `1 / S_1^D` rounds; "failed": `T0 ((1 - o)/S_1 + o
#'   E[R_D] / D)` and `E[R_D]` rounds.
#'
#' @param x An `agt_sim` object, a design name, or `NULL` (then `design`).
#' @param design Design name when `x` is `NULL`.
#' @param par Named list of overrides (ignored when `x` is an `agt_sim`
#'   object, whose own inputs are used).
#' @return A named list; names as above.
#' @examples
#' agt_truth("horizon")
#' agt_truth(design = "batch", par = list(retry = "failed", D = 52, t1 = 0.25))
#' @family agt
#' @export
agt_truth <- function(x = NULL, design = NULL, par = list()) {
  if (inherits(x, "agt_sim")) {
    design <- x$design; p <- x$par
  } else {
    if (is.character(x)) design <- x
    if (is.null(design)) .agt_stop("Give an agt_sim object or a design name.")
    design <- .agt_choice(design, names(.agt_sim_defaults), "design")
    p <- .agt_sim_par(design, par)
  }
  switch(design,
    horizon = list(design = design, h = p$h, shape = p$shape, model = p$model,
                   h80 = .agt_Sinv(0.8, p$h, p$model, p$shape)),
    trend = list(design = design, dt_months = p$dt_months,
                 g_year = log(2) / (p$dt_months / 12)),
    sessions = {
      cc <- agt_cost(p$t, P = p$P, omega_a = p$omega, w = p$w, mu_v = p$mu_v,
                     detection = p$detection, h = p$h, model = "hazard")
      list(design = design, attempts = cc$attempts,
           hours = cc$hours_per_attempt * cc$attempts, tokens = cc$tokens,
           cost = cc$cost)
    },
    branching = {
      mm <- agt_multiplier(p$b, var_off = p$b, depth = p$depth)
      list(design = design, b = p$b, M = mm$M, var = mm$var,
           tokens = mm$M * exp(p$meanlog_T0 + p$sdlog_T0^2 / 2))
    },
    batch = {
      s <- 2^(-p$t1 / p$h); sep <- p$T0 / s
      if (p$retry == "all") {
        per <- p$T0 * (1 + (p$D - 1) * (1 - p$o)) / s^p$D / p$D
        rnd <- 1 / s^p$D
      } else {
        er <- .agt_ER(p$D, s)
        per <- p$T0 * ((1 - p$o) / s + p$o * er / p$D)
        rnd <- er
      }
      list(design = design, tokens_per_subtask = per,
           separate_per_subtask = sep, ratio = per / sep, rounds = rnd)
    })
}

## ---------------------------------------------------------------------------
## Methods
## ---------------------------------------------------------------------------

#' Methods for agt_ objects
#'
#' Print methods for the classes of the `agt_` layer, and `summary`, `coef`
#' and `vcov` methods for `agt_horizon`. The print methods state the
#' assumptions that a number rests on; a frontier beyond the longest task in
#' the data is flagged as a calibration.
#'
#' @param x,object An object of the class named in the method.
#' @param ... Ignored.
#' @return Print methods return `x` invisibly. `coef` and `vcov` return the
#'   coefficient vector and its variance matrix. `summary.agt_horizon`
#'   returns an object of class `summary.agt_horizon` (a list with a
#'   coefficient table `table` and the fitted object `fit`).
#' @examples
#' f <- agt_frontier(w = 100, P = 20, omega_a = 0.5, h = 40, model = "hazard")
#' print(f)
#' s <- agt_sim(200, "horizon", seed = 1)
#' fit <- agt_horizon_fit(s$data, weight = "n_runs", weight_type = "frequency")
#' coef(fit)
#' summary(fit)
#' @family agt
#' @name agt-methods
NULL

#' @rdname agt-methods
#' @export
#' @method print agt_success
print.agt_success <- function(x, ...) .ie_wrap_print(x, function() {
  cat("<agt_success> model \"", x$model, "\", h = ", .agt_fmt(x$h),
      " hours", if (x$model != "hazard") paste0(", shape = ", .agt_fmt(x$shape)),
      "\n", sep = "")
  if (!is.null(x$S)) print(data.frame(t = x$t, S = x$S), row.names = FALSE)
  if (!is.null(x$t_at)) {
    print(data.frame(level = x$level, t_at = x$t_at), row.names = FALSE)
  }
  invisible(x)
})

#' @rdname agt-methods
#' @export
#' @method print agt_cost
print.agt_cost <- function(x, ...) .ie_wrap_print(x, function() {
  cat("<agt_cost> model \"", x$model, "\", h = ", .agt_fmt(x$h),
      " hours; detection \"", x$detection, "\", verify \"", x$verify, "\"\n",
      sep = "")
  cat("  P =", .agt_fmt(x$P), "USD per 10^6 tokens; omega_a =",
      .agt_fmt(x$omega_a), "(10^6 tokens per task-hour); fee =",
      .agt_fmt(x$fee), "USD per attempt\n")
  print(data.frame(t = x$t, S = x$S, attempts = x$attempts,
                   hours_per_attempt = x$hours_per_attempt,
                   tokens = x$tokens, cost = x$cost, human = x$human,
                   ratio = x$ratio), row.names = FALSE)
  cat(.agt_assumption_text(x), "\n", sep = "")
  invisible(x)
})

## plain statement of the assumptions of agt_cost() and agt_frontier() (see ?agt_cost)
.agt_assumption_text <- function(x) {
  paste0("  Assumes independent attempts with the same success probability, repeated until ",
         "success; failures detected ",
         if (identical(x$detection, "immediate")) "when they occur" else "at the end of an attempt",
         "; tokens in proportion to the hours worked; a human who always succeeds; ",
         if (identical(x$verify, "every")) "every attempt verified." else
           "only the successful attempt verified.")
}

#' @rdname agt-methods
#' @export
#' @method print agt_frontier
print.agt_frontier <- function(x, ...) .ie_wrap_print(x, function() {
  cat("<agt_frontier> model \"", x$model, "\", h = ", .agt_fmt(x$h),
      " hours", if (x$model != "hazard") paste0(", shape = ", .agt_fmt(x$shape)),
      "; detection \"", x$detection, "\", verify \"", x$verify, "\"\n", sep = "")
  cat("  t* = ", .agt_fmt(x$t_star), " hours (case \"", x$case,
      "\"); cost ratio ", .agt_fmt(x$ratio), "; bound as P -> 0: ",
      .agt_fmt(x$bound), "; price elasticity: ", .agt_fmt(x$elasticity_P),
      "\n", sep = "")
  cat(.agt_assumption_text(x), "\n", sep = "")
  if (isTRUE(x$extrapolated)) {
    cat("  Note: t* lies outside the data (longest task", .agt_fmt(x$longest),
        "hours). It is a calibration whose size depends on the curve's tail,",
        "which the tasks do not identify.\n")
  }
  invisible(x)
})

#' @rdname agt-methods
#' @export
#' @method print agt_horizon
print.agt_horizon <- function(x, ...) .ie_wrap_print(x, function() {
  if (x$what == "trend") {
    cat("<agt_horizon> trend of ln h on release date (OLS, vcov \"",
        x$vcov_type, "\"), n = ", x$n, "\n", sep = "")
    cat("  growth", .agt_fmt(x$g_year), "per year; doubling time",
        .agt_fmt(x$dt_months), "months (", .agt_fmt(x$dt_days), "days ), ",
        100 * x$level, "pct CI", .agt_fmt(x$ci_dt_months[1]), "to",
        .agt_fmt(x$ci_dt_months[2]), "months; R2", .agt_fmt(x$r2), "\n")
    cat("  The interval treats the horizons as data and is conditional on the",
        "selection of models; it is not METR's bootstrap interval.\n")
    return(invisible(x))
  }
  cat("<agt_horizon> model \"", x$model, "\", n = ", x$n,
      if (!is.na(x$n_clusters)) paste0(", ", x$n_clusters, " clusters"),
      "; vcov \"", x$vcov_type, "\", weights \"", x$weight_type, "\"\n",
      sep = "")
  cat("  h =", .agt_fmt(x$h), "hours (", .agt_fmt(x$h_minutes), "min ), ",
      100 * x$level, "pct CI", .agt_fmt(x$ci_h[1]), "to", .agt_fmt(x$ci_h[2]),
      if (x$model == "logistic") paste0("(", x$ci_method, ")") else "(delta)",
      "\n")
  cat("  shape", .agt_fmt(x$shape), "; h80", .agt_fmt(x$h80),
      "hours; wll", .agt_fmt(x$wll, 10), "(descriptive fit, not a test)\n")
  if (x$model == "weibull") {
    cat("  Wald z for nu_W = 1:", .agt_fmt(x$wald_shape1), "(one common",
        "constant hazard against the Weibull only)\n")
  }
  if (x$model == "hazard_ceiling") cat("  hc =", .agt_fmt(x$hc), "hours\n")
  cat("  time range", .agt_fmt(x$time_range[1]), "to",
      .agt_fmt(x$time_range[2]), "hours; converged", x$converged, "\n")
  invisible(x)
})

#' @rdname agt-methods
#' @export
#' @method summary agt_horizon
summary.agt_horizon <- function(object, ...) {
  est <- object$coef
  se <- sqrt(diag(object$vcov))
  crit <- if (object$what == "trend") {
    stats::qt(1 - (1 - object$level) / 2, object$df)
  } else .agt_crit(object$level, object$df)
  tab <- data.frame(estimate = unname(est), std_error = unname(se),
                    lower = unname(est - crit * se),
                    upper = unname(est + crit * se),
                    row.names = names(est))
  structure(list(table = tab, fit = object), class = "summary.agt_horizon")
}

#' @rdname agt-methods
#' @export
#' @method print summary.agt_horizon
print.summary.agt_horizon <- function(x, ...) .ie_wrap_print(x, function() {
  print(x$fit)
  cat("Coefficients (vcov \"", x$fit$vcov_type, "\"):\n", sep = "")
  print(x$table)
  invisible(x)
})

#' @rdname agt-methods
#' @export
#' @method coef agt_horizon
coef.agt_horizon <- function(object, ...) object$coef

#' @rdname agt-methods
#' @export
#' @method vcov agt_horizon
vcov.agt_horizon <- function(object, ...) object$vcov

#' @rdname agt-methods
#' @export
#' @method print agt_sim
print.agt_sim <- function(x, ...) .ie_wrap_print(x, function() {
  cat("<agt_sim> design \"", x$design, "\", n = ", nrow(x$data),
      ", seed = ", if (is.null(x$seed)) "NULL" else x$seed,
      " (simulation inputs, not estimates)\n", sep = "")
  print(utils::head(x$data))
  invisible(x)
})

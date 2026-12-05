## Agent task economics (layer agt_), part 2: the branching multiplier,
## batching efficiency and widths, context limits, and the counts-only log
## summary. Specification: AGT v1.0 (frozen at G1/G2, 2 Dec 2026), sections
## 4.4 and 4.6 to 4.9. Construct C4, Claim 2.
## Imports: stats, utils, numDeriv only (rule U9).

## ---------------------------------------------------------------------------
## Internal helpers
## ---------------------------------------------------------------------------

.agt_K4 <- c("in", "out", "cw", "cr")

# Price vector c(`in` =, out =, cw =, cr =) or a tok_price object (its p).
.agt_price <- function(price) {
  long <- NULL
  if (inherits(price, "tok_price")) {
    long <- price$long
    price <- price$p
  }
  if (!is.numeric(price) || is.null(names(price)) ||
      !all(.agt_K4 %in% names(price))) {
    .agt_stop("'price' must be a named vector c(`in` = , out = , cw = , cr = ) ",
              "in USD per 10^6 tokens, or a tok_price object.")
  }
  p <- price[.agt_K4]
  if (anyNA(p) || any(!is.finite(p)) || any(p < 0)) {
    .agt_stop("'price' must hold four finite prices >= 0 (in, out, cw, cr).")
  }
  list(p = p, long = long)
}

.agt_f_all <- function(D, o, lam) log1p((D - 1) * (1 - o)) + (D - 1) * lam - log(D)

.agt_Pi <- function(D, o) D / (1 + (D - 1) * (1 - o))

## ---------------------------------------------------------------------------
## agt_multiplier
## ---------------------------------------------------------------------------

#' Agentic multiplier of a branching call tree
#'
#' Expected number of model calls per user request (root) when each call
#' spawns follow-on calls with mean `b` and variance `var_off`, as a
#' Galton-Watson tree.
#'
#' * `depth = Inf` (needs `b < 1`): `M = 1/(1 - b)`, `var = var_off /
#'   (1 - b)^3`, elasticity `d ln M / d ln b = b/(1 - b)`.
#' * `depth = d` (any `b >= 0`): with `m_0 = 1`, `var_0 = 0` and, for
#'   `k = 1..d`, `var_k = b var_(k-1) + var_off m_(k-1)^2`,
#'   `m_k = 1 + b m_(k-1)`: `M = m_d`, `var = var_d`, elasticity
#'   `sum k b^k / sum b^k` (`k = 0..d`).
#' * `tokens = M * T0`, expected tokens per root (Wald's identity; calls
#'   have independent token counts with common mean).
#'
#' `b >= 1` with `depth = Inf` is an error (infinite expected calls).
#'
#' @param b Branching ratio: mean follow-on calls per call (>= 0).
#' @param var_off Variance of follow-on calls per call; `NULL` means Poisson
#'   offspring (`var_off = b`).
#' @param depth Depth cap of the tree: a non-negative whole number or `Inf`.
#' @param T0 Optional mean tokens of one call.
#' @return An object of class `agt_multiplier`: a list with `M`, `var`,
#'   `elasticity`, `tokens` (`M * T0` or `NULL`), `b`, `var_off`, `depth`.
#' @examples
#' agt_multiplier(0.6, T0 = 5000)      # b and T0 are calibration values
#' agt_multiplier(1.2, depth = 5)
#' @family agt
#' @export
agt_multiplier <- function(b, var_off = NULL, depth = Inf, T0 = NULL) {
  .agt_num(b, "b", "a single number >= 0", lo = 0)
  if (is.null(var_off)) var_off <- b
  .agt_num(var_off, "var_off", "NULL or a single number >= 0", lo = 0)
  .agt_num(depth, "depth", "a non-negative whole number or Inf", lo = 0,
           allow_inf = TRUE, whole = TRUE)
  if (!is.null(T0)) {
    .agt_num(T0, "T0", "NULL or a single positive number (tokens)", lo = 0,
             lo_open = TRUE)
  }
  if (is.infinite(depth)) {
    if (b >= 1) {
      .agt_stop("b >= 1 with depth = Inf: infinite expected calls; set a ",
                "depth cap.")
    }
    M <- 1 / (1 - b); v <- var_off / (1 - b)^3; el <- b / (1 - b)
  } else {
    m_k <- 1; var_k <- 0
    for (k in seq_len(depth)) {
      var_k <- b * var_k + var_off * m_k^2
      m_k <- 1 + b * m_k
    }
    kk <- 0:depth
    M <- m_k; v <- var_k; el <- sum(kk * b^kk) / sum(b^kk)
  }
  structure(list(M = M, var = v, elasticity = el,
                 tokens = if (is.null(T0)) NULL else M * T0, b = b,
                 var_off = var_off, depth = depth),
            class = "agt_multiplier")
}

## ---------------------------------------------------------------------------
## agt_batch_eff
## ---------------------------------------------------------------------------

#' Batching efficiency: one call for D subtasks against D separate calls
#'
#' Token and cost accounting of a batch. A stand-alone call
#' has `T0 = T_com + T_sub` tokens, of which the share `o = T_com / T0` is
#' context common to all subtasks. Output tokens are specific to their
#' subtask, so `o <= 1 - T_sub_out / T0`.
#'
#' Tokens: `T_raw = D T0`; `T_eff = T0 (1 + (D - 1)(1 - o))`;
#' `Pi = D / (1 + (D - 1)(1 - o))` with bound `1/(1 - o)`; the local
#' exponent `vartheta = d ln Pi / d ln D = o / (1 + (D - 1)(1 - o))` falls
#' from `o` to 0, so a constant exponent is only a local approximation;
#' `vartheta_secant = ln Pi / ln D`.
#'
#' Money (with `T_com`, `T_sub_in`, `T_sub_out` and `price`): with
#' `c_s = (p_in T_sub_in + p_out T_sub_out) / 10^6` and
#' `c_c = p_in T_com / 10^6`: `cost_separate = D (c_c + c_s)` (no caching);
#' `cost_cached = (p_cw T_com + (D - 1) p_cr T_com) / 10^6 + D c_s` (one
#' cache write, `D - 1` reads, all within the cache lifetime);
#' `cost_batched = c_c + D c_s`; `Pi_cost = cost_separate / cost_batched`;
#' `Pi_cache = cost_cached / cost_batched`, which tends to
#' `Pi_cache_limit = 1 + p_cr T_com / (10^6 c_s)`. Against cached separate
#' calls the batch saves the cache-write premium plus the `D - 1` cache
#' reads of the prefix (`saving_cached = saving_write + saving_reads`).
#' `Pi_cache` is monotone in `D`: it rises towards its limit iff
#' `p_cr p_in T_com > (p_cw - p_in - p_cr)(p_in T_sub_in + p_out
#' T_sub_out)`, and falls towards it otherwise. The limit is therefore not a
#' bound in general, and the batch's advantage over cached calls is a
#' calibration of the token split.
#'
#' Prompt-size price steps (the `long` element of a `tok_price`) are not
#' applied: the function stops when `T_eff` or `T0` exceeds the long-prompt
#' threshold; price such calls with `tok_bill()`.
#'
#' @param D Batch widths (>= 1).
#' @param o Common share of a stand-alone call's tokens, in `[0, 1]`. May be
#'   omitted when the token split is given.
#' @param T0 Optional tokens of a stand-alone call.
#' @param T_com,T_sub_in,T_sub_out Optional token split of a stand-alone
#'   call: common prompt, subtask-specific prompt and subtask output.
#' @param price Optional price vector with elements `in`, `out`, `cw`, `cr` in
#'   USD per 10^6 tokens, or a `tok_price` object. Needs the token split.
#' @return An object of class `agt_batch` (a data frame over `D`): `D`, `Pi`,
#'   `bound`, `vartheta`, `vartheta_secant`, `T_raw`, `T_eff`; with prices
#'   also `cost_separate`, `cost_cached`, `cost_batched`, `Pi_cost`, `o_c`,
#'   `Pi_cache`, `Pi_cache_limit`, `saving_cached`, `saving_write`,
#'   `saving_reads`. Attributes `o`, `T0` and, with prices,
#'   `cache_direction` ("increasing" or "decreasing") and
#'   `cache_condition` (the two sides of the condition above).
#' @examples
#' # o and the token split are calibration values; Opus 5.5 list prices
#' # (data, grade P).
#' agt_batch_eff(c(1, 2, 10, 52), o = 0.8, T0 = 1e4)
#' agt_batch_eff(c(2, 10, 52), T_com = 8000, T_sub_in = 500, T_sub_out = 1500,
#'               price = c(`in` = 4, out = 20, cw = 5, cr = 0.2))
#' @family agt
#' @export
agt_batch_eff <- function(D, o, T0 = NULL, T_com = NULL, T_sub_in = NULL,
                          T_sub_out = NULL, price = NULL) {
  if (missing(o)) o <- NULL
  .agt_num(D, "D", "a vector of numbers >= 1", len1 = FALSE, lo = 1)
  split <- c(!is.null(T_com), !is.null(T_sub_in), !is.null(T_sub_out))
  if (any(split[1:2]) && !all(split)) {
    .agt_stop("Give the token split as T_com, T_sub_in and T_sub_out together.")
  }
  full <- all(split)
  if (full) {
    .agt_num(T_com, "T_com", "a single number >= 0 (tokens)", lo = 0)
    .agt_num(T_sub_in, "T_sub_in", "a single number >= 0 (tokens)", lo = 0)
    .agt_num(T_sub_out, "T_sub_out", "a single number >= 0 (tokens)", lo = 0)
    T0s <- T_com + T_sub_in + T_sub_out
    if (T0s <= 0) .agt_stop("The token split must sum to a positive T0.")
    if (!is.null(T0) && abs(T0 - T0s) > 1e-9 * T0s) {
      .agt_stop("'T0' differs from T_com + T_sub_in + T_sub_out.")
    }
    T0 <- T0s
    o_s <- T_com / T0
    if (!is.null(o) && abs(o - o_s) > 1e-12) {
      .agt_stop("'o' differs from T_com / (T_com + T_sub_in + T_sub_out).")
    }
    o <- o_s
  }
  if (is.null(o)) .agt_stop("Give 'o' or the token split (T_com, T_sub_in, T_sub_out).")
  .agt_num(o, "o", "a single number in [0, 1]", lo = 0, hi = 1)
  if (!is.null(T0)) {
    .agt_num(T0, "T0", "a single positive number (tokens)", lo = 0,
             lo_open = TRUE)
  }
  if (!is.null(T_sub_out)) {
    if (is.null(T0)) .agt_stop("'T_sub_out' needs 'T0' or the full token split.")
    .agt_num(T_sub_out, "T_sub_out", "a single number >= 0 (tokens)", lo = 0)
    if (o > 1 - T_sub_out / T0 + 1e-12) {
      .agt_stop("o exceeds 1 - T_sub_out / T0: output tokens cannot be ",
                "shared.")
    }
  }
  den <- 1 + (D - 1) * (1 - o)
  Pi <- D / den
  out <- data.frame(D = D, Pi = Pi, bound = if (o >= 1) Inf else 1 / (1 - o),
                    vartheta = o / den,
                    vartheta_secant = ifelse(D > 1, log(Pi) / log(D), NA_real_),
                    T_raw = if (is.null(T0)) NA_real_ else D * T0,
                    T_eff = if (is.null(T0)) NA_real_ else T0 * den)
  attr_dir <- NULL; attr_cond <- NULL
  if (!is.null(price)) {
    if (!full) .agt_stop("'price' needs the token split (T_com, T_sub_in, T_sub_out).")
    pr <- .agt_price(price)
    p <- pr$p
    if (p[["in"]] <= 0) .agt_stop("'price' must have a positive input price.")
    if (!is.null(pr$long) &&
        max(c(out$T_eff, T0)) > pr$long$threshold) {
      .agt_stop("prompt-size pricing (`long`) is not applied by ",
                "agt_batch_eff; price each call with tok_bill.")
    }
    cs <- (p[["in"]] * T_sub_in + p[["out"]] * T_sub_out) / 1e6
    cc <- p[["in"]] * T_com / 1e6
    sep <- D * (cc + cs)
    cac <- (p[["cw"]] * T_com + (D - 1) * p[["cr"]] * T_com) / 1e6 + D * cs
    bat <- cc + D * cs
    out$cost_separate <- sep
    out$cost_cached <- cac
    out$cost_batched <- bat
    out$Pi_cost <- sep / bat
    out$o_c <- cc / (cc + cs)
    out$Pi_cache <- cac / bat
    out$Pi_cache_limit <- if (cs > 0) 1 + p[["cr"]] * T_com / (1e6 * cs) else Inf
    out$saving_write <- (p[["cw"]] - p[["in"]]) * T_com / 1e6
    out$saving_reads <- (D - 1) * p[["cr"]] * T_com / 1e6
    out$saving_cached <- out$saving_write + out$saving_reads
    lhs <- p[["cr"]] * p[["in"]] * T_com
    rhs <- (p[["cw"]] - p[["in"]] - p[["cr"]]) *
      (p[["in"]] * T_sub_in + p[["out"]] * T_sub_out)
    attr_cond <- c(lhs = lhs, rhs = rhs)
    attr_dir <- if (lhs > rhs) "increasing" else if (lhs < rhs) "decreasing" else
      "constant"
  }
  attr(out, "o") <- o
  attr(out, "T0") <- T0
  attr(out, "cache_direction") <- attr_dir
  attr(out, "cache_condition") <- attr_cond
  class(out) <- c("agt_batch", "data.frame")
  out
}

## ---------------------------------------------------------------------------
## agt_batch_threshold
## ---------------------------------------------------------------------------

#' Batch widths: target efficiency, cost-minimising width and break-even
#'
#' Three batch widths: a target width, the cost-minimising width under a
#' constant hazard, and the break-even width.
#'
#' **Target width** (`target` = `Pbar >= 1`, or `share` in `(0, 1)`
#' meaning `Pbar = share / (1 - o)`): the smallest integer `D` with
#' `Pi(D) >= Pbar`, from `x0 = Pbar o / (1 - Pbar (1 - o))` (or
#' `share o / ((1 - o)(1 - share))`); `Inf` if `Pbar` is at or above the
#' bound `1/(1 - o)`.
#'
#' **Hazard width** (`t1`, `h`; constant hazard). With
#' `lam = t1 ln 2 / h`:
#' * `retry = "all"`: the batch is one task of duration `D t1`, redone
#'   until all subtasks succeed. The log cost ratio to separate calls is
#'   `f(D) = ln(1 + (D - 1)(1 - o)) + (D - 1) lam - ln D`, convex with
#'   `f(1) = 0` and `f'(1) = lam - o`. Batching pays at some real `D > 1`
#'   iff `o > lam` (`pays_cont`) and at some integer `D >= 2` iff
#'   `f(2) < 0` (`pays`). If it pays: `D_opt_cont` solves
#'   `lam (1 - o) D^2 + lam o D - o = 0`; `D_opt` is the better of its floor
#'   and ceiling; `D_be_cont` is the root of `f` above `D_opt_cont` and
#'   `D_be` the largest paying integer. Otherwise `D_opt = D_be = 1`.
#' * `retry = "failed"`: subtasks succeed independently with
#'   `S_1 = 2^(-t1/h)` and failed ones are re-batched; the ratio to separate
#'   calls is below 1 at every `D >= 2` when `o > 0`, so `D_opt = D_be =
#'   Inf`; the binding limit is [agt_context_limit()]. The ratio at a given
#'   width is in [agt_truth()] (design "batch").
#'
#' The threshold is in tokens; a cost comparison with caching uses
#' [agt_batch_eff()]. Beyond the constant hazard it is not defined.
#'
#' @param o Common share of a stand-alone call's tokens, in `[0, 1]`.
#' @param target Optional target efficiency `Pbar >= 1`.
#' @param share Optional share of the bound, in `(0, 1)`.
#' @param t1 Optional human duration of one subtask (hours).
#' @param h Optional 50% horizon (hours) of the constant hazard.
#' @param retry "all" or "failed".
#' @return An object of class `agt_threshold`: a list with `D_target` (or
#'   `NULL`) and, with `t1` and `h`, `retry`, `lam`, `pays`, `pays_cont`,
#'   `f2` (`f(2)`, "all"), `D_opt_cont`, `D_opt`, `ratio_at_opt`,
#'   `D_be_cont`, `D_be`.
#' @examples
#' # o, t1 are calibration values; h = 40 rounds METR's horizon (data).
#' agt_batch_threshold(0.8, share = 0.9)
#' agt_batch_threshold(0.8, t1 = 0.25, h = 40)
#' agt_batch_threshold(0.8, t1 = 0.25, h = 40, retry = "failed")
#' @family agt
#' @export
agt_batch_threshold <- function(o, target = NULL, share = NULL, t1 = NULL,
                                h = NULL, retry = c("all", "failed")) {
  .agt_num(o, "o", "a single number in [0, 1]", lo = 0, hi = 1)
  retry <- .agt_choice(retry, c("all", "failed"), "retry")
  if (!is.null(target) && !is.null(share)) {
    .agt_stop("Give 'target' or 'share', not both.")
  }
  if (xor(is.null(t1), is.null(h))) .agt_stop("Give 't1' and 'h' together.")
  if (is.null(target) && is.null(share) && is.null(t1)) {
    .agt_stop("Give 'target', 'share', or 't1' and 'h'.")
  }
  out <- list(D_target = NULL)
  if (!is.null(target) || !is.null(share)) {
    if (!is.null(target)) {
      .agt_num(target, "target", "a single number >= 1", lo = 1)
      Pbar <- target
      x0 <- if (Pbar * (1 - o) >= 1 - 1e-12) Inf else
        Pbar * o / (1 - Pbar * (1 - o))
    } else {
      .agt_num(share, "share", "a single number strictly between 0 and 1",
               lo = 0, hi = 1, lo_open = TRUE, hi_open = TRUE)
      if (o >= 1) .agt_stop("'share' needs o < 1 (the bound is infinite at o = 1).")
      Pbar <- share / (1 - o)
      x0 <- share * o / ((1 - o) * (1 - share))
    }
    if (is.infinite(x0)) {
      Dt <- Inf
    } else {
      Dt <- max(1, ceiling(x0 - 1e-9))
      if (.agt_Pi(Dt, o) < Pbar * (1 - 1e-12)) Dt <- Dt + 1
    }
    out$D_target <- Dt
  }
  if (!is.null(t1)) {
    .agt_num(t1, "t1", "a single positive number (hours)", lo = 0,
             lo_open = TRUE)
    .agt_num(h, "h", "a single positive number (hours)", lo = 0, lo_open = TRUE)
    lam <- t1 * log(2) / h
    Dc <- if (o < 1) {
      (-lam * o + sqrt(lam^2 * o^2 + 4 * lam * o * (1 - o))) /
        (2 * lam * (1 - o))
    } else 1 / lam
    out$retry <- retry
    out$lam <- lam
    if (retry == "all") {
      f2 <- .agt_f_all(2, o, lam)
      pays <- f2 < 0
      out$pays <- pays
      out$pays_cont <- o > lam
      out$f2 <- f2
      out$D_opt_cont <- Dc
      if (pays) {
        Di <- unique(c(max(1, floor(Dc)), ceiling(Dc)))
        Do <- Di[which.min(.agt_f_all(Di, o, lam))]
        up <- Dc * 2
        while (.agt_f_all(up, o, lam) < 0) up <- up * 2
        Db <- stats::uniroot(function(D) .agt_f_all(D, o, lam), c(Dc, up),
                             tol = 1e-12)$root
        out$D_opt <- Do
        out$ratio_at_opt <- exp(.agt_f_all(Do, o, lam))
        out$D_be_cont <- Db
        out$D_be <- ceiling(Db) - 1
      } else {
        out$D_opt <- 1
        out$ratio_at_opt <- 1
        out$D_be_cont <- NA_real_
        out$D_be <- 1
      }
    } else {
      pays <- o > 0
      out$pays <- pays
      out$pays_cont <- pays
      out$f2 <- NA_real_
      out$D_opt_cont <- if (pays) Inf else 1
      out$D_opt <- if (pays) Inf else 1
      out$ratio_at_opt <- NA_real_
      out$D_be_cont <- if (pays) Inf else NA_real_
      out$D_be <- if (pays) Inf else 1
    }
  }
  out$o <- o
  structure(out, class = "agt_threshold")
}

## ---------------------------------------------------------------------------
## agt_context_limit
## ---------------------------------------------------------------------------

#' Context limits: widest batch and longest chain on one context
#'
#' The widest batch, or the longest chain of calls, that fits one context
#' window.
#'
#' **Batch** (`mode = "batch"`): `D_ctx = floor(1 + (T_win / T0 - 1) /
#' (1 - o))` (`Inf` at `o = 1`) is the widest batch whose `T_eff` fits the
#' context window; `D_out = floor(T_win_out / T_out0)` the widest whose
#' output fits the output limit (`Inf` if not given); `D_max =
#' min(D_ctx, D_out)`.
#'
#' **Chain** (`mode = "chain"`): call `k` processes the shared context
#' `C_k = k T0` (`carry = 0`) or `C_k = T0 ((1 + carry)^k - 1) / carry`
#' (carry-forward rate `carry > 0`). `n_max` is the largest `n` with
#' `C_n <= T_win`; `processed = sum C_k`; `reread = sum C_(k-1)` (the
#' re-read prefix, cacheable at the cache-read price); `fresh = C_n`;
#' `reread_share = reread / processed`, which is `(n - 1)/(n + 1)` with
#' `carry = 0`. The tokens by kind can be priced with `tok_bill()` (cache
#' write `fresh`, cache read `reread`).
#'
#' @param T_win Context window, tokens.
#' @param T0 Tokens of one stand-alone call (batch) or of the context one
#'   call adds (chain).
#' @param mode "batch" or "chain".
#' @param o Common share (batch), in `[0, 1]`.
#' @param T_out0 Optional output tokens per subtask (batch).
#' @param T_win_out Optional output limit of one call, tokens (batch).
#' @param carry Carry-forward rate of the chain's context (>= 0).
#' @return An object of class `agt_context`: batch `D_ctx`, `D_out`,
#'   `D_max`; chain `n_max`, `C_n`, `processed`, `fresh`, `reread`,
#'   `reread_share`.
#' @examples
#' # A 10^6-token window (data, grade P); other inputs are calibration.
#' agt_context_limit(1e6, 1e4, o = 0.8, T_out0 = 1500, T_win_out = 128000)
#' agt_context_limit(1e6, 1e4, mode = "chain", carry = 0.05)
#' @family agt
#' @export
agt_context_limit <- function(T_win, T0, mode = c("batch", "chain"), o = NULL,
                              T_out0 = NULL, T_win_out = NULL, carry = 0) {
  mode <- .agt_choice(mode, c("batch", "chain"), "mode")
  .agt_num(T_win, "T_win", "a single positive number (tokens)", lo = 0,
           lo_open = TRUE)
  .agt_num(T0, "T0", "a single positive number (tokens)", lo = 0, lo_open = TRUE)
  if (mode == "batch") {
    if (is.null(o)) .agt_stop("mode = \"batch\" needs 'o'.")
    .agt_num(o, "o", "a single number in [0, 1]", lo = 0, hi = 1)
    if (xor(is.null(T_out0), is.null(T_win_out))) {
      .agt_stop("Give 'T_out0' and 'T_win_out' together.")
    }
    D_ctx <- if (o >= 1) Inf else
      max(0, floor(1 + (T_win / T0 - 1) / (1 - o) + 1e-9))
    D_out <- Inf
    if (!is.null(T_out0)) {
      .agt_num(T_out0, "T_out0", "a single positive number (tokens)", lo = 0,
               lo_open = TRUE)
      .agt_num(T_win_out, "T_win_out", "a single positive number (tokens)",
               lo = 0, lo_open = TRUE)
      D_out <- floor(T_win_out / T_out0 + 1e-9)
    }
    out <- list(mode = mode, D_ctx = D_ctx, D_out = D_out,
                D_max = min(D_ctx, D_out))
  } else {
    .agt_num(carry, "carry", "a single number >= 0", lo = 0)
    n <- if (carry == 0) floor(T_win / T0 + 1e-9) else
      floor(log(1 + carry * T_win / T0) / log(1 + carry) + 1e-9)
    if (n < 1) {
      out <- list(mode = mode, n_max = 0, C_n = 0, processed = 0, fresh = 0,
                  reread = 0, reread_share = NA_real_)
    } else {
      Ck <- if (carry == 0) (1:n) * T0 else T0 * ((1 + carry)^(1:n) - 1) / carry
      rr <- sum(c(0, Ck[-n]))
      out <- list(mode = mode, n_max = n, C_n = Ck[n], processed = sum(Ck),
                  fresh = Ck[n], reread = rr, reread_share = rr / sum(Ck))
    }
    out$carry <- carry
  }
  structure(out, class = "agt_context")
}

## ---------------------------------------------------------------------------
## agt_log_summary (counts supplied by the caller; no file is read)
## ---------------------------------------------------------------------------

.agt_log_cols <- c("session", "model", "date", "in", "out", "cw", "cr",
                   "n_calls", "n_roots", "minutes", "task_hours")
.agt_pat_session <- paste0("^([0-9a-f]{8,64}|[0-9a-f]{8}-[0-9a-f]{4}-",
                           "[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12})$")
.agt_pat_model <- "^[A-Za-z0-9][A-Za-z0-9._:/-]{0,63}$"

# Validation of the counts table. Messages name the column, never a value.
.agt_log_check <- function(x) {
  if (!is.data.frame(x)) .agt_stop("agt_log_summary: 'x' must be a data frame of session totals.")
  bad <- setdiff(names(x), .agt_log_cols)
  if (length(bad)) {
    .agt_stop("agt_log_summary takes token counts only (no text, file names or paths); ",
              "not allowed: ", paste(bad, collapse = ", "))
  }
  if (any(vapply(x, is.list, logical(1)))) {
    .agt_stop("agt_log_summary: list columns are not allowed.")
  }
  if (nrow(x) < 1L) .agt_stop("agt_log_summary: 'x' has no rows.")
  if (!any(.agt_K4 %in% names(x))) {
    .agt_stop("agt_log_summary: at least one token column (in, out, cw, cr) ",
              "is needed.")
  }
  if (!is.null(x$session)) {
    s <- x$session
    if (is.factor(s)) s <- as.character(s)
    ok <- if (is.character(s)) {
      !anyNA(s) && all(grepl(.agt_pat_session, s))
    } else if (is.numeric(s)) {
      !anyNA(s) && all(is.finite(s)) && all(s == round(s))
    } else FALSE
    if (!ok) {
      .agt_stop("agt_log_summary: column 'session' must hold opaque ",
                "identifiers (integer, lower-case hexadecimal hash of 8 to 64 ",
                "characters, or UUID).")
    }
  }
  if (!is.null(x$model)) {
    m <- x$model
    if (is.factor(m)) m <- as.character(m)
    if (!is.character(m) || anyNA(m) || !all(grepl(.agt_pat_model, m))) {
      .agt_stop("agt_log_summary: column 'model' must hold model ids (letters, ",
                "digits and . _ : / -, no spaces, at most 64 characters).")
    }
  }
  if (!is.null(x$date)) {
    if (!inherits(x$date, "Date") || inherits(x$date, "POSIXt") || anyNA(x$date)) {
      .agt_stop("agt_log_summary: column 'date' must be of class Date ",
                "(a date, never a time of day).")
    }
  }
  num_ok <- function(v, lo, lo_open = FALSE, whole = FALSE) {
    is.numeric(v) && !anyNA(v) && all(is.finite(v)) &&
      all(if (lo_open) v > lo else v >= lo) && (!whole || all(v == round(v)))
  }
  for (k in intersect(.agt_K4, names(x))) {
    if (!num_ok(x[[k]], 0)) {
      .agt_stop("agt_log_summary: column '", k, "' must hold token counts >= 0.")
    }
  }
  if (!is.null(x$n_calls) && !num_ok(x$n_calls, 1, whole = TRUE)) {
    .agt_stop("agt_log_summary: column 'n_calls' must hold whole numbers >= 1.")
  }
  if (!is.null(x$n_roots)) {
    if (!num_ok(x$n_roots, 1, whole = TRUE)) {
      .agt_stop("agt_log_summary: column 'n_roots' must hold whole numbers >= 1.")
    }
    if (is.null(x$n_calls) || any(x$n_roots > x$n_calls)) {
      .agt_stop("agt_log_summary: column 'n_roots' needs 'n_calls' and must ",
                "not exceed it.")
    }
  }
  if (!is.null(x$minutes) && !num_ok(x$minutes, 0)) {
    .agt_stop("agt_log_summary: column 'minutes' must hold numbers >= 0.")
  }
  if (!is.null(x$task_hours) && !num_ok(x$task_hours, 0, lo_open = TRUE)) {
    .agt_stop("agt_log_summary: column 'task_hours' must hold numbers > 0.")
  }
  invisible(TRUE)
}

.agt_log_core <- function(x, p, warn) {
  for (k in .agt_K4) if (is.null(x[[k]])) x[[k]] <- 0
  tot <- vapply(.agt_K4, function(k) sum(x[[k]]), numeric(1))
  names(tot) <- .agt_K4
  Ttot <- sum(tot)
  G <- nrow(x)
  den_rs <- sum(tot[c("in", "cw", "cr")])
  out <- list(n_sessions = G, totals = tot, T = Ttot, mix = tot / Ttot,
              read_share = if (den_rs > 0) tot[["cr"]] / den_rs else NA_real_,
              tokens_per_session = Ttot / G)
  if (!is.null(p)) out$P <- sum(p * tot) / Ttot
  if (!is.null(x$n_calls)) {
    roots <- if (is.null(x$n_roots)) rep(1, G) else x$n_roots
    Nbar <- sum(x$n_calls) / sum(roots)
    out$tokens_per_call <- Ttot / sum(x$n_calls)
    out$calls_per_root <- Nbar
    if (G >= 2L) {
      if (warn && G < 10L) {
        warning("agt_log_summary: fewer than 10 sessions; the interval for ",
                "calls per root is unreliable.", call. = FALSE)
      }
      vN <- G / (G - 1) * sum((x$n_calls - Nbar * roots)^2) / sum(roots)^2
      q <- stats::qt(0.975, G - 1)
      ciN <- Nbar + c(-1, 1) * q * sqrt(vN)
      out$se_calls_per_root <- sqrt(vN)
      out$ci_calls_per_root <- ciN
      out$df <- G - 1
      out$b_hat <- 1 - 1 / Nbar
      out$se_b_hat <- sqrt(vN) / Nbar^2
      out$ci_b_hat <- 1 - 1 / ciN
    } else {
      if (warn) {
        warning("agt_log_summary: one session; no interval for calls per ",
                "root.", call. = FALSE)
      }
      out$se_calls_per_root <- NA_real_
      out$ci_calls_per_root <- c(NA_real_, NA_real_)
      out$df <- NA_real_
      out$b_hat <- 1 - 1 / Nbar
      out$se_b_hat <- NA_real_
      out$ci_b_hat <- c(NA_real_, NA_real_)
    }
  }
  if (!is.null(x$task_hours)) out$omega_hat <- Ttot / 1e6 / sum(x$task_hours)
  out
}

#' Summarise agent-session token counts (counts only)
#'
#' Summarises a table of **session totals** of token counts. The function
#' takes aggregated counts that the caller supplies. It does not read files,
#' directories, logs or transcripts, has no path argument, and never sees
#' message content.
#'
#' **Allowed columns** (any subset with at least one token type; one row per
#' session; no per-request rows, no timestamps):
#' * `session`: an integer, a lower-case hexadecimal hash of 8 to 64
#'   characters, or a UUID (opaque identifiers only);
#' * `model`: a model id matching `^[A-Za-z0-9][A-Za-z0-9._:/-]{0,63}$`
#'   (no spaces, no free text; for example "model-a-1");
#' * `date`: class Date (never a time of day);
#' * `in`, `out`, `cw`, `cr`: token counts of the session by type;
#' * `n_calls`: API requests in the session; `n_roots`: user requests
#'   (default 1, at most `n_calls`);
#' * `minutes`: wall-clock duration (reported, never used as task-hours);
#' * `task_hours`: human-equivalent task-hours supplied by the user (not in
#'   any log).
#'
#' Any other column, a list column, or an identifier that breaks its
#' pattern is an error. Error messages name the column and never echo a
#' value.
#'
#' **Output.** Totals by type, `T`, the mix `T_k / T`, `read_share =
#' T_cr / (T_in + T_cw + T_cr)`, tokens per session; with `price`, the
#' effective price `P = sum_k p_k T_k / T` (USD per 10^6 tokens; the
#' long-prompt step of a `tok_price` is not applied to session totals);
#' with `n_calls`, tokens per call and the ratio estimator of calls per
#' root `Nbar = sum n_calls / sum n_roots` with a cluster variance over
#' sessions, its 95 percent interval with t on `G - 1` df, and the moment
#' estimator of the branching ratio `b_hat = 1 - 1/Nbar` (needs
#' independent trees with `b < 1`). Below 10 sessions the function warns
#' that the interval is unreliable. With `task_hours`, `omega_hat =
#' T / 10^6 / sum(task_hours)` (10^6 tokens per task-hour).
#'
#' **Source of the counts.** No function of this package reads log files,
#' transcripts or directories. The counts are supplied by the caller.
#'
#' @param x A data frame of session totals with the columns above.
#' @param price Optional price vector with elements `in`, `out`, `cw`, `cr` in
#'   USD per 10^6 tokens, or a `tok_price` object.
#' @param by Optional grouping column: "model", "date" or "session".
#' @return An object of class `agt_log`: a list with `n_sessions`, `totals`,
#'   `T`, `mix`, `read_share`, `tokens_per_session`; with `price`, `P`; with
#'   `n_calls`, `tokens_per_call`, `calls_per_root`, `se_calls_per_root`,
#'   `ci_calls_per_root`, `df`, `b_hat`, `se_b_hat`, `ci_b_hat`; with
#'   `task_hours`, `omega_hat`; with `by`, `table` (one row per group).
#' @examples
#' # Synthetic session totals (calibration, not data).
#' x <- data.frame(session = c("3f9a1c2e", "a07c44e1", "5be2d90f"),
#'                 model = "model-a-1",
#'                 `in` = c(12000, 30000, 8000), out = c(25000, 60000, 15000),
#'                 cw = c(8e4, 1.5e5, 5e4), cr = c(1.2e6, 3.5e6, 6e5),
#'                 n_calls = c(30, 70, 15), n_roots = c(3, 5, 2),
#'                 check.names = FALSE)
#' suppressWarnings(agt_log_summary(x, price = c(`in` = 4, out = 20, cw = 5,
#'                                               cr = 0.2)))
#' @family agt
#' @export
agt_log_summary <- function(x, price = NULL, by = NULL) {
  .agt_log_check(x)
  p <- if (is.null(price)) NULL else .agt_price(price)$p
  out <- .agt_log_core(x, p, warn = TRUE)
  if (!is.null(by)) {
    by <- .agt_choice(by, c("model", "date", "session"), "by")
    if (is.null(x[[by]])) .agt_stop("agt_log_summary: column '", by, "' is not in 'x'.")
    g <- as.character(x[[by]])
    rows <- lapply(split(seq_len(nrow(x)), factor(g, levels = unique(g))),
                   function(i) {
      s <- .agt_log_core(x[i, , drop = FALSE], p, warn = FALSE)
      r <- data.frame(group = g[i[1]], n_sessions = s$n_sessions, T = s$T,
                      `in` = s$totals[["in"]], out = s$totals[["out"]],
                      cw = s$totals[["cw"]], cr = s$totals[["cr"]],
                      read_share = s$read_share,
                      tokens_per_session = s$tokens_per_session,
                      check.names = FALSE, stringsAsFactors = FALSE)
      if (!is.null(s$P)) r$P <- s$P
      if (!is.null(s$calls_per_root)) {
        r$tokens_per_call <- s$tokens_per_call
        r$calls_per_root <- s$calls_per_root
        r$b_hat <- s$b_hat
      }
      if (!is.null(s$omega_hat)) r$omega_hat <- s$omega_hat
      r
    })
    tab <- do.call(rbind, rows)
    names(tab)[1] <- by
    rownames(tab) <- NULL
    out$table <- tab
  }
  structure(out, class = "agt_log")
}

## ---------------------------------------------------------------------------
## Print methods
## ---------------------------------------------------------------------------

#' @rdname agt-methods
#' @export
#' @method print agt_multiplier
print.agt_multiplier <- function(x, ...) .ie_wrap_print(x, function() {
  cat("<agt_multiplier> b =", .agt_fmt(x$b), "; offspring variance",
      .agt_fmt(x$var_off), "; depth", x$depth, "\n")
  cat("  M =", .agt_fmt(x$M), "calls per root; variance", .agt_fmt(x$var),
      "; elasticity d ln M / d ln b =", .agt_fmt(x$elasticity), "\n")
  if (!is.null(x$tokens)) cat("  tokens per root:", .agt_fmt(x$tokens), "\n")
  invisible(x)
})

#' @rdname agt-methods
#' @export
#' @method print agt_batch
print.agt_batch <- function(x, ...) .ie_wrap_print(x, function() {
  cat("<agt_batch> o =", .agt_fmt(attr(x, "o")),
      if (!is.null(attr(x, "T0"))) paste("; T0 =", .agt_fmt(attr(x, "T0"))),
      "tokens\n")
  print(as.data.frame(unclass(x), stringsAsFactors = FALSE), row.names = FALSE)
  if (!is.null(attr(x, "cache_direction"))) {
    cat("  Pi_cache is", attr(x, "cache_direction"), "in D towards its limit;",
        "the batch's advantage over cached separate calls is a calibration",
        "of the token split.\n")
  }
  invisible(x)
})

#' @rdname agt-methods
#' @export
#' @method print agt_threshold
print.agt_threshold <- function(x, ...) .ie_wrap_print(x, function() {
  cat("<agt_threshold> o =", .agt_fmt(x$o), "\n")
  if (!is.null(x$D_target)) cat("  smallest width reaching the target:",
                                x$D_target, "\n")
  if (!is.null(x$lam)) {
    cat("  constant hazard, retry \"", x$retry, "\": lam = ", .agt_fmt(x$lam),
        "; pays (integer D >= 2) ", x$pays, "; pays (real D) ", x$pays_cont,
        "\n", sep = "")
    cat("  D_opt =", x$D_opt, "(continuous", .agt_fmt(x$D_opt_cont),
        "); D_be =", x$D_be, "\n")
  }
  invisible(x)
})

#' @rdname agt-methods
#' @export
#' @method print agt_context
print.agt_context <- function(x, ...) .ie_wrap_print(x, function() {
  if (x$mode == "batch") {
    cat("<agt_context> batch: D_ctx =", x$D_ctx, "; D_out =", x$D_out,
        "; D_max =", x$D_max, "\n")
  } else {
    cat("<agt_context> chain (carry ", .agt_fmt(x$carry), "): n_max = ",
        x$n_max, "; processed ", .agt_fmt(x$processed), " tokens, of which ",
        .agt_fmt(x$reread), " re-read (share ", .agt_fmt(x$reread_share), ")\n",
        sep = "")
  }
  invisible(x)
})

#' @rdname agt-methods
#' @export
#' @method print agt_log
print.agt_log <- function(x, ...) .ie_wrap_print(x, function() {
  cat("<agt_log> ", x$n_sessions, " session(s), T = ",
      format(x$T, big.mark = ",", scientific = FALSE), " tokens (counts only)\n",
      sep = "")
  print(rbind(tokens = x$totals, share = x$mix))
  cat("  read share", .agt_fmt(x$read_share), "; tokens per session",
      .agt_fmt(x$tokens_per_session), "\n")
  if (!is.null(x$P)) cat("  effective price P =", .agt_fmt(x$P),
                         "USD per 10^6 tokens\n")
  if (!is.null(x$calls_per_root)) {
    cat("  calls per root", .agt_fmt(x$calls_per_root), "(95 pct CI",
        .agt_fmt(x$ci_calls_per_root[1]), "to",
        .agt_fmt(x$ci_calls_per_root[2]), "); b_hat", .agt_fmt(x$b_hat), "\n")
  }
  if (!is.null(x$omega_hat)) cat("  omega_hat", .agt_fmt(x$omega_hat),
                                 "(10^6 tokens per user-supplied task-hour)\n")
  if (!is.null(x$table)) print(x$table, row.names = FALSE)
  invisible(x)
})

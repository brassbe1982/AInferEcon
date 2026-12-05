# tok_ layer: token tariffs (construct C1 of the concept paper).
# Specification: 02_Monograph/specs/TOK_v1.0.md (frozen 3 Dec 2026).
# Base R and stats only. No provider price or multiplier is built in (rule U7):
# real values enter through `token_prices` or through arguments.
# Evidence labels in comments: [P] data of grade P, [cal] calibration,
# [sim] simulation input, [ass] assumption on a billing rule.

## ---- internal constants and helpers --------------------------------------

.tok_K4 <- c("in", "out", "cw", "cr")
.tok_MTOK <- 1e6
.tok_tiers <- c("standard", "batch", "flex", "priority", "fast")

# Column types of the 26-column `token_prices` schema (TOK v1.0, section 2).
.tok_schema <- c(
  provider = "character", model = "character", model_id = "character",
  tier = "character", region = "character", prompt_min = "numeric",
  prompt_max = "numeric", band_rule = "character", cache_ttl_min = "numeric",
  p_in = "numeric", p_out = "numeric", p_cw = "numeric", p_cr = "numeric",
  currency = "character", basis = "character", rule_note = "character",
  tok_factor = "numeric", tok_ref = "character", valid_from = "Date",
  valid_to = "Date", source_url = "character", access_date = "Date",
  snapshot_date = "Date", grade = "character", date_grade = "character",
  note = "character")

.tok_stop <- function(...) stop(paste0(...), call. = FALSE)

# Numeric check. `len = NULL` allows any length >= 1.
.tok_chk <- function(x, name, what, len = 1L, lo = -Inf, hi = Inf,
                     lo_open = FALSE, hi_open = FALSE, inf_ok = FALSE,
                     na_ok = FALSE) {
  ok <- is.numeric(x) && !is.object(x) && length(x) > 0L &&
    (is.null(len) || length(x) == len)
  if (ok) {
    v <- x[!is.na(x)]
    ok <- !any(is.nan(x)) && (na_ok || !anyNA(x)) &&
      (inf_ok || all(is.finite(v))) &&
      all(if (lo_open) v > lo else v >= lo) &&
      all(if (hi_open) v < hi else v <= hi)
  }
  if (!isTRUE(ok)) .tok_stop("'", name, "' must be ", what, ".")
  invisible(x)
}

.tok_chr1 <- function(x, name) {
  if (!is.character(x) || length(x) != 1L || is.na(x)) {
    .tok_stop("'", name, "' must be a single character string.")
  }
  invisible(x)
}

.tok_flag <- function(x, name) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    .tok_stop("'", name, "' must be TRUE or FALSE.")
  }
  invisible(x)
}

.tok_match <- function(x, choices, name) {
  if (identical(x, choices)) return(choices[1L])
  if (!is.character(x) || length(x) != 1L || is.na(x) || !x %in% choices) {
    .tok_stop("'", name, "' must be one of ",
              paste0("\"", choices, "\"", collapse = ", "), ".")
  }
  x
}

.tok_date1 <- function(x, name) {
  d <- tryCatch(as.Date(x), error = function(e) as.Date(NA))
  if (length(d) != 1L || is.na(d)) {
    .tok_stop("'", name, "' must be a single date (Date or \"YYYY-MM-DD\").")
  }
  d
}

# Validated price vector of length 4 (order in, out, cw, cr).
.tok_check_p <- function(p, name = "p") {
  msg <- paste0("'", name, "' must be a named numeric vector with names among ",
                "in, out, cw, cr that include in and out; a scalar or an ",
                "unnamed price is not a price vector")
  if (!is.numeric(p) || is.object(p) || is.null(names(p)) ||
      any(is.na(names(p))) || any(!names(p) %in% .tok_K4) ||
      anyDuplicated(names(p)) || !all(c("in", "out") %in% names(p))) {
    .tok_stop(msg, ".")
  }
  out <- stats::setNames(rep(NA_real_, 4L), .tok_K4)
  out[names(p)] <- as.numeric(p)
  if (!all(is.finite(out[c("in", "out")])) || any(out[c("in", "out")] <= 0)) {
    .tok_stop("The prices of 'in' and 'out' must be finite and > 0.")
  }
  cc <- out[c("cw", "cr")]
  if (any(is.nan(cc)) || any(!is.na(cc) & (!is.finite(cc) | cc < 0))) {
    .tok_stop("The prices of 'cw' and 'cr' must be NA or finite and >= 0.")
  }
  out
}

.tok_as_price <- function(price, name = "price") {
  if (inherits(price, "tok_price")) return(price)
  if (is.numeric(price) && !is.object(price)) return(tok_price(p = price))
  .tok_stop("'", name, "' must be a tok_price object or a named numeric ",
            "price vector (in, out, cw, cr).")
}

# Requests: a matrix with one row per request and columns in, out, cw, cr.
.tok_as_req <- function(T, name = "T") {
  bad <- function() .tok_stop("'", name, "' must be a named numeric vector ",
                              "(one request) or a matrix or data frame with ",
                              "columns among in, out, cw, cr.")
  if (is.data.frame(T)) {
    keep <- intersect(names(T), .tok_K4)
    if (!length(keep)) bad()
    if (!all(vapply(T[keep], is.numeric, logical(1)))) bad()
    M <- matrix(0, nrow(T), 4L, dimnames = list(NULL, .tok_K4))
    for (k in keep) M[, k] <- as.numeric(T[[k]])
  } else if (is.matrix(T)) {
    keep <- intersect(colnames(T), .tok_K4)
    if (!is.numeric(T) || !length(keep)) bad()
    M <- matrix(0, nrow(T), 4L, dimnames = list(NULL, .tok_K4))
    for (k in keep) M[, k] <- as.numeric(T[, k])
  } else if (is.numeric(T) && is.null(dim(T)) && !is.object(T)) {
    nm <- names(T)
    if (is.null(nm)) bad()
    keep <- intersect(nm, .tok_K4)
    if (!length(keep) || anyDuplicated(nm[nm %in% .tok_K4])) bad()
    M <- matrix(0, 1L, 4L, dimnames = list(NULL, .tok_K4))
    M[1L, keep] <- as.numeric(T[keep])
  } else {
    bad()
  }
  if (anyNA(M) || any(!is.finite(M)) || any(M < 0)) {
    .tok_stop("'", name, "' must hold finite, non-negative token counts.")
  }
  M
}

# Usage mix normalised to shares T_k / T.
.tok_mix <- function(mix) {
  if (!is.numeric(mix) || is.object(mix) || is.null(names(mix)) ||
      any(is.na(names(mix))) || any(!names(mix) %in% .tok_K4) ||
      anyDuplicated(names(mix))) {
    .tok_stop("'mix' must be a named numeric vector over in, out, cw, cr.")
  }
  if (anyNA(mix) || any(!is.finite(mix)) || any(mix < 0) || sum(mix) <= 0) {
    .tok_stop("'mix' must be finite and >= 0 with a positive sum.")
  }
  sh <- stats::setNames(rep(0, 4L), .tok_K4)
  sh[names(mix)] <- as.numeric(mix)
  sh / sum(sh)
}

# Bill multiplier m = batch * region * fast * drift, with the guards of 4.2.
.tok_mult <- function(batch, region, fast, drift, tier = "standard",
                      reg_label = "global") {
  .tok_chk(batch, "batch", "a single number in (0, 1]", lo = 0, lo_open = TRUE,
           hi = 1)
  .tok_chk(region, "region", "a single positive number", lo = 0, lo_open = TRUE)
  .tok_chk(fast, "fast", "a single number >= 1", lo = 1)
  .tok_chk(drift, "drift", "a single positive number", lo = 0, lo_open = TRUE)
  if (batch < 1 && fast > 1) {
    .tok_stop("'batch' < 1 together with 'fast' > 1: the batch and fast ",
              "tiers are mutually exclusive.")
  }
  if (any(tier != "standard") && (batch != 1 || fast != 1)) {
    .tok_stop("The price is already of a non-standard tier; applying 'batch' ",
              "or 'fast' on top would count the tier twice.")
  }
  if (any(reg_label != "global") && region != 1) {
    .tok_stop("The price is already of a regional row; applying 'region' on ",
              "top would count the region twice.")
  }
  c(batch = batch, region = region, fast = fast, drift = drift,
    total = batch * region * fast * drift)
}

# In-force interval of the rows of a schedule (TOK v1.0, section 2):
# end = min(valid_to, snapshot_date), or snapshot_date if valid_to is NA;
# start = valid_from, or min(access_date, end) if valid_from is NA.
# Shared with idx_panel().
.tok_interval <- function(s) {
  end <- s$valid_to
  cut <- is.na(end)
  cut[!cut] <- end[!cut] > s$snapshot_date[!cut]
  cut[is.na(cut)] <- FALSE
  end[cut] <- s$snapshot_date[cut]
  start <- s$valid_from
  j <- is.na(start)
  start[j] <- pmin(s$access_date[j], end[j])
  data.frame(start = start, end = end)
}

.tok_in_force <- function(s, d) {
  iv <- .tok_interval(s)
  ok <- iv$start <= d & d <= iv$end
  ok[is.na(ok)] <- FALSE
  ok
}

# Validation rules V1 to V14 of the `token_prices` schema. Returns a named
# logical vector; V12_warning and V14_warning are TRUE when the warning
# condition is met. Checks that cannot run (missing columns) are NA.
.tok_validate_schedule <- function(s) {
  nm <- c(paste0("V", 1:11), "V12_warning", "V13", "V14_warning")
  v <- stats::setNames(rep(NA, length(nm)), nm)
  if (!is.data.frame(s)) .tok_stop("'schedule' must be a data frame.")
  cols <- names(.tok_schema)
  ok_type <- function(x, t) {
    switch(t, Date = inherits(x, "Date"),
           numeric = is.numeric(x) && !is.object(x),
           character = is.character(x))
  }
  have <- cols %in% names(s)
  v[["V1"]] <- all(have) &&
    all(mapply(ok_type, s[cols[have]], .tok_schema[have])) &&
    !any(vapply(s, is.factor, logical(1)))
  if (!all(have)) return(v)
  key <- function(cn) {
    do.call(paste, c(lapply(s[cn], function(x) {
      y <- as.character(x)
      y[is.na(x)] <- "NA"
      y
    }), sep = "\r"))
  }
  allv <- function(x) isTRUE(all(x))
  v[["V2"]] <- allv(s$p_in > 0 & s$p_out > 0) &&
    allv(is.na(s$p_cw) | s$p_cw >= 0) && allv(is.na(s$p_cr) | s$p_cr >= 0) &&
    allv(s$currency == "USD")
  v[["V3"]] <- allv(s$tier %in% .tok_tiers) &&
    allv(is.na(s$band_rule) | s$band_rule %in% c("request", "marginal")) &&
    allv(s$basis %in% c("posted", "rule")) &&
    allv(s$grade %in% c("A", "P", "S")) &&
    allv(is.na(s$date_grade) | s$date_grade %in% c("A", "P", "S"))
  g4 <- split(seq_len(nrow(s)), key(c("model_id", "tier", "region",
                                      "cache_ttl_min", "valid_from",
                                      "valid_to", "snapshot_date")))
  v[["V4"]] <- allv(0 <= s$prompt_min & s$prompt_min <= s$prompt_max) &&
    allv(vapply(g4, function(i) {
      b <- s[i[order(s$prompt_min[i])], , drop = FALSE]
      k <- nrow(b)
      isTRUE(b$prompt_min[1L] == 0 && is.infinite(b$prompt_max[k]) &&
               all(b$prompt_min[-1L] == b$prompt_max[-k] + 1))
    }, logical(1)))
  v[["V5"]] <- allv(is.na(s$valid_from) | is.na(s$valid_to) |
                      s$valid_from <= s$valid_to) &&
    allv(is.na(s$valid_from) | !is.na(s$valid_to) |
           s$valid_from <= s$snapshot_date)
  iv <- .tok_interval(s)
  g6 <- split(seq_len(nrow(s)), key(c("model_id", "tier", "region",
                                      "prompt_min", "cache_ttl_min")))
  v[["V6"]] <- allv(vapply(g6, function(i) {
    if (length(i) < 2L) return(TRUE)
    i <- i[order(iv$start[i])]
    k <- length(i)
    isTRUE(all(iv$end[i[-k]] < iv$start[i[-1L]]))
  }, logical(1)))
  v[["V7"]] <- allv((s$basis == "rule") == !is.na(s$rule_note))
  g8 <- split(seq_len(nrow(s)), key(c("model_id", "tier", "region",
                                      "prompt_min", "valid_from", "valid_to",
                                      "snapshot_date")))
  same <- function(x) length(unique(x)) <= 1L
  v[["V8"]] <- allv(vapply(g8, function(i) {
    same(s$p_in[i]) && same(s$p_out[i]) && same(s$p_cr[i])
  }, logical(1)))
  v[["V9"]] <- allv(is.na(s$tok_factor) == is.na(s$tok_ref))
  pm <- unique(s[c("provider", "model", "model_id")])
  v[["V10"]] <- !anyDuplicated(pm[c("provider", "model")]) &&
    !anyDuplicated(pm["model_id"])
  k11 <- c("model_id", "tier", "region", "cache_ttl_min", "snapshot_date")
  kk <- key(k11)
  up <- which(s$prompt_min > 0)
  v[["V11"]] <- allv(kk[up] %in% kk[which(s$prompt_min == 0)])
  v[["V12_warning"]] <- any(s$p_cr > s$p_in | s$p_cw < s$p_in |
                              s$p_out < s$p_in, na.rm = TRUE)
  v[["V13"]] <- allv(s$access_date <= s$snapshot_date)
  # 14 days: calibration [cal] of the length of a compilation round (V14).
  v[["V14_warning"]] <- any(as.numeric(s$snapshot_date - s$access_date) > 14,
                            na.rm = TRUE)
  v
}

.tok_long <- function(long, p) {
  if (!is.list(long) || !all(c("threshold", "factor") %in% names(long))) {
    .tok_stop("'long' must be NULL or list(threshold = , factor = ).")
  }
  .tok_chk(long$threshold, "long$threshold",
           "a single non-negative number of tokens", lo = 0)
  f <- long$factor
  if (is.numeric(f) && length(f) == 1L) {
    fv <- rep(as.numeric(f), 4L)
  } else if (is.numeric(f) && !is.null(names(f)) && length(f) == 4L &&
             setequal(names(f), .tok_K4)) {
    fv <- as.numeric(f[.tok_K4])
  } else {
    .tok_stop("'long$factor' must be a positive number or a named vector ",
              "over in, out, cw, cr.")
  }
  if (anyNA(fv) || any(!is.finite(fv)) || any(fv <= 0)) {
    .tok_stop("'long$factor' must be finite and > 0.")
  }
  list(threshold = long$threshold, p = stats::setNames(fv * p, .tok_K4))
}

.tok_new_price <- function(p, long = NULL, tier = "standard",
                           region = "global", cache_ttl = NA_real_,
                           provider = NA_character_, model = NA_character_,
                           model_id = NA_character_, date = as.Date(NA),
                           grade = NA_character_, basis = NA_character_,
                           source_url = NA_character_,
                           access_date = as.Date(NA),
                           snapshot_date = as.Date(NA), tok_factor = NA_real_,
                           label = NA_character_) {
  structure(list(p = p, long = long, tier = tier, region = region,
                 cache_ttl = cache_ttl, provider = provider, model = model,
                 model_id = model_id, date = date, grade = grade,
                 basis = basis, source_url = source_url,
                 access_date = access_date, snapshot_date = snapshot_date,
                 tok_factor = tok_factor, label = label),
            class = "tok_price")
}

.tok_lookup <- function(schedule, provider, model, tier, region, cache_ttl,
                        date, label) {
  if (!is.data.frame(schedule)) .tok_stop("'schedule' must be a data frame.")
  need <- c("provider", "model", "model_id", "tier", "region", "prompt_min",
            "prompt_max", "band_rule", "cache_ttl_min", "p_in", "p_out",
            "p_cw", "p_cr", "currency", "valid_from", "valid_to",
            "access_date", "snapshot_date")
  miss <- setdiff(need, names(schedule))
  if (length(miss)) {
    .tok_stop("'schedule' lacks column(s) ", paste(miss, collapse = ", "),
              " of the token_prices schema.")
  }
  for (cn in c("valid_from", "valid_to", "access_date", "snapshot_date")) {
    if (!inherits(schedule[[cn]], "Date")) {
      .tok_stop("Column '", cn, "' of 'schedule' must be of class Date.")
    }
  }
  if (is.null(model)) {
    .tok_stop("'model' is required with 'schedule' (a model name or a ",
              "model_id).")
  }
  .tok_chr1(model, "model")
  if (!is.null(provider)) .tok_chr1(provider, "provider")
  date <- if (is.null(date)) {
    max(schedule$snapshot_date, na.rm = TRUE)
  } else {
    .tok_date1(date, "date")
  }
  s <- schedule
  sel <- s$model == model | s$model_id == model
  if (!is.null(provider)) sel <- sel & s$provider == provider
  cand <- s[which(sel), , drop = FALSE]
  r <- cand[which(cand$tier == tier & cand$region == region &
                    .tok_in_force(cand, date)), , drop = FALSE]
  if (!is.null(cache_ttl)) {
    r <- r[which(is.na(r$cache_ttl_min) | r$cache_ttl_min == cache_ttl), ,
           drop = FALSE]
  } else if (nrow(r) && any(!is.na(r$cache_ttl_min))) {
    ttls <- sort(unique(r$cache_ttl_min[!is.na(r$cache_ttl_min)]))
    if (length(ttls) > 1L) {
      message("'cache_ttl' not chosen: the schedule holds cache lifetimes of ",
              paste(ttls, collapse = ", "), " minutes for this key; the ",
              "shortest (", ttls[1L], ") is used.")
    }
    r <- r[which(is.na(r$cache_ttl_min) | r$cache_ttl_min == ttls[1L]), ,
           drop = FALSE]
  }
  base <- r[which(r$prompt_min == 0), , drop = FALSE]
  if (nrow(base) != 1L) {
    show <- if (nrow(base) > 1L) base else cand
    iv <- .tok_interval(show)
    lst <- if (nrow(show)) {
      paste(sprintf(
        "%s | tier %s | region %s | ttl %s | band %s-%s | in force %s to %s",
        show$model_id, show$tier, show$region, show$cache_ttl_min,
        show$prompt_min, show$prompt_max, format(iv$start), format(iv$end)
      )[seq_len(min(10L, nrow(show)))], collapse = "; ")
    } else {
      "no row matches this model"
    }
    .tok_stop(nrow(base), " base rows in force on ", format(date),
              " for model '", model, "', tier '", tier, "', region '", region,
              "'. ", if (nrow(base) > 1L) "Candidates: " else
                "Rows of this model: ", lst, ".")
  }
  if (!identical(base$currency, "USD")) {
    .tok_stop("Only USD prices are supported (currency of the row: ",
              base$currency, ").")
  }
  p <- .tok_check_p(c(`in` = base$p_in, out = base$p_out, cw = base$p_cw,
                      cr = base$p_cr), "schedule row")
  up <- r[which(r$prompt_min > 0), , drop = FALSE]
  long <- NULL
  if (nrow(up) > 1L) {
    .tok_stop("More than two prompt-size bands are in force for this key; ",
              "this version supports two.")
  }
  if (nrow(up) == 1L) {
    if (!is.na(up$band_rule) && up$band_rule == "marginal") {
      .tok_stop("band_rule \"marginal\" is not implemented in this version.")
    }
    if (!is.finite(base$prompt_max)) {
      .tok_stop("The base band ends at Inf but an upper band exists ",
                "above it.")
    }
    if (is.na(up$band_rule)) {
      warning("band_rule of the upper band is NA: the \"request\" rule is ",
              "used (request rule).", call. = FALSE)
    }
    long <- list(threshold = base$prompt_max,
                 p = .tok_check_p(c(`in` = up$p_in, out = up$p_out,
                                    cw = up$p_cw, cr = up$p_cr),
                                  "upper-band row"))
  }
  getc <- function(cn, na) if (cn %in% names(base)) base[[cn]] else na
  grade <- getc("grade", NA_character_)
  if (isTRUE(grade == "S")) {
    warning("The prices of this row have grade S: S-graded numbers may not ",
            "enter abstracts.", call. = FALSE)
  }
  .tok_new_price(p = p, long = long, tier = base$tier, region = base$region,
                 cache_ttl = base$cache_ttl_min, provider = base$provider,
                 model = base$model, model_id = base$model_id, date = date,
                 grade = grade, basis = getc("basis", NA_character_),
                 source_url = getc("source_url", NA_character_),
                 access_date = base$access_date,
                 snapshot_date = base$snapshot_date,
                 tok_factor = getc("tok_factor", NA_real_),
                 label = if (is.null(label)) NA_character_ else label)
}

## ---- 4.1 tok_price -------------------------------------------------------

#' Token price vector
#'
#' Builds a validated price vector `p = (p_in, p_out, p_cw, p_cr)` in USD per
#' 10^6 tokens, in one of three ways; exactly one must be used:
#' a named vector (`p`), a list price with cache multipliers (`p_in`, `p_out`,
#' `cw_mult`, `cr_mult`), or a lookup in a schedule with the 26-column
#' `token_prices` schema (`schedule`). A model's price is a vector of four
#' numbers: a scalar or unnamed price is refused. The package contains no
#' provider price; real prices enter through `schedule` or the arguments.
#'
#' In a lookup, rows are filtered by provider and model (or by `model_id`
#' given as `model`), tier, region, cache lifetime and the in-force rule at
#' `date`: a row is in force from `valid_from` (or, if it is `NA`, from the
#' earlier of `access_date` and the end) to the earlier of `valid_to` and
#' `snapshot_date` (or `snapshot_date` if `valid_to` is `NA`). A row is never
#' extended beyond its snapshot date. Rows whose `cache_ttl_min` is `NA`
#' match any `cache_ttl`. Exactly one base-band row (`prompt_min = 0`) must
#' remain. If an upper prompt-size band exists, it becomes `long`, with
#' `threshold` equal to the `prompt_max` of the base band; a band rule `NA`
#' is read as the "request" rule with a warning (an assumption), and the
#' rule "marginal" is not implemented. A row of grade S is returned with a
#' warning.
#'
#' @param p Named numeric vector with names among `in`, `out`, `cw`, `cr`,
#'   including `in` and `out`; missing `cw`, `cr` become `NA`. `p_in` and
#'   `p_out` must be finite and > 0; `p_cw` and `p_cr` `NA` or >= 0.
#' @param p_in,p_out List prices of input and output tokens (USD per 10^6
#'   tokens), used with `cw_mult` and `cr_mult`.
#' @param cw_mult,cr_mult Cache-write and cache-read multipliers of `p_in`;
#'   `NULL` gives an `NA` price.
#' @param long `NULL` or `list(threshold = , factor = )`: `threshold` is the
#'   largest prompt size (tokens) charged at base prices; `factor` is a
#'   positive number or a named vector over the four types. Sets
#'   `long$p = factor * p`. Not used with `schedule`.
#' @param tier Service tier: one of "standard", "batch", "flex", "priority",
#'   "fast". In the first two modes it records what the prices already
#'   include; in a lookup it filters rows.
#' @param region Data region ("global" or a region code), with the same two
#'   roles as `tier`.
#' @param cache_ttl `NULL` (not chosen: in a lookup the shortest lifetime is
#'   used, with a message) or a cache lifetime in minutes.
#' @param label Optional character label.
#' @param schedule A data frame with the `token_prices` schema.
#' @param provider,model Provider and model name (or `model_id`) to look up;
#'   in the first two modes they are stored as labels.
#' @param date Date of the lookup; default the latest `snapshot_date` of
#'   `schedule`.
#' @return An object of class `tok_price`: a list with `p` (named numeric of
#'   length 4, order `in`, `out`, `cw`, `cr`), `long` (`NULL` or
#'   `list(threshold, p)`), `tier`, `region`, `cache_ttl`, `provider`,
#'   `model`, `model_id`, `date`, `grade`, `basis`, `source_url`,
#'   `access_date`, `snapshot_date`, `tok_factor` and `label`.
#' @examples
#' # Illustrative prices (calibration, not data), USD per 10^6 tokens.
#' tok_price(p = c(`in` = 3, out = 15, cw = 3.75, cr = 0.3))
#' tok_price(p_in = 3, p_out = 15, cw_mult = 1.25, cr_mult = 0.1,
#'           long = list(threshold = 2e5, factor = 2))
#' @family tok
#' @export
tok_price <- function(p = NULL, p_in = NULL, p_out = NULL, cw_mult = NULL,
                      cr_mult = NULL, long = NULL, tier = "standard",
                      region = "global", cache_ttl = NULL, label = NULL,
                      schedule = NULL, provider = NULL, model = NULL,
                      date = NULL) {
  modes <- c(!is.null(p),
             !is.null(p_in) || !is.null(p_out) || !is.null(cw_mult) ||
               !is.null(cr_mult),
             !is.null(schedule))
  if (sum(modes) != 1L) {
    .tok_stop("Use exactly one way to build a price: 'p'; or 'p_in' and ",
              "'p_out' (with 'cw_mult', 'cr_mult'); or 'schedule'.")
  }
  .tok_chr1(tier, "tier")
  if (!tier %in% .tok_tiers) {
    .tok_stop("'tier' must be one of ",
              paste0("\"", .tok_tiers, "\"", collapse = ", "), ".")
  }
  .tok_chr1(region, "region")
  if (!is.null(label)) .tok_chr1(label, "label")
  if (!is.null(cache_ttl)) {
    .tok_chk(cache_ttl, "cache_ttl",
             "NULL or a single positive number of minutes", lo = 0,
             lo_open = TRUE)
  }
  if (modes[3L]) {
    if (!is.null(long)) {
      .tok_stop("'long' is read from the schedule; do not supply it with ",
                "'schedule'.")
    }
    return(.tok_lookup(schedule, provider, model, tier, region, cache_ttl,
                       date, label))
  }
  if (modes[1L]) {
    pv <- .tok_check_p(p, "p")
  } else {
    if (is.null(p_in) || is.null(p_out)) {
      .tok_stop("'p_in' and 'p_out' are both required with multipliers.")
    }
    .tok_chk(p_in, "p_in", "a single finite number > 0", lo = 0,
             lo_open = TRUE)
    .tok_chk(p_out, "p_out", "a single finite number > 0", lo = 0,
             lo_open = TRUE)
    if (!is.null(cw_mult)) {
      .tok_chk(cw_mult, "cw_mult", "NULL or a single number >= 0", lo = 0)
    }
    if (!is.null(cr_mult)) {
      .tok_chk(cr_mult, "cr_mult", "NULL or a single number >= 0", lo = 0)
    }
    pv <- .tok_check_p(c(`in` = p_in, out = p_out,
                         cw = if (is.null(cw_mult)) NA_real_ else
                           cw_mult * p_in,
                         cr = if (is.null(cr_mult)) NA_real_ else
                           cr_mult * p_in))
  }
  lg <- if (is.null(long)) NULL else .tok_long(long, pv)
  if (!is.null(provider)) .tok_chr1(provider, "provider")
  if (!is.null(model)) .tok_chr1(model, "model")
  .tok_new_price(p = pv, long = lg, tier = tier, region = region,
                 cache_ttl = if (is.null(cache_ttl)) NA_real_ else cache_ttl,
                 provider = if (is.null(provider)) NA_character_ else provider,
                 model = if (is.null(model)) NA_character_ else model,
                 date = if (is.null(date)) as.Date(NA) else
                   .tok_date1(date, "date"),
                 label = if (is.null(label)) NA_character_ else label)
}

## ---- 4.2 tok_bill --------------------------------------------------------

#' Bill of a set of requests
#'
#' Computes the bill identity
#' `Bill = m * sum_i sum_k p(i)_k * T_ki / 10^6 + sum(fees)`, with
#' `m = batch * region * fast * drift`, and the effective prices
#' `P = 10^6 * Bill / T` (fees included) and `P_tok` (fees excluded), where
#' `T` is the total number of tokens. Each row of `T` is one request (one API
#' call); a request whose prompt size `T_in + T_cw + T_cr` exceeds
#' `price$long$threshold` is charged at the upper-band prices (request rule,
#' an assumption), so aggregated quantities must not be passed with a
#' `long` rule unless the aggregate is one request.
#'
#' A positive quantity of a type whose price is `NA` is an error; a zero
#' quantity costs zero. Applying `batch` or `fast` to a price that is
#' already of a non-standard tier, or `region` to a regional price, is an
#' error (double counting), as is `batch < 1` with `fast > 1` (the batch and
#' fast tiers are taken to be mutually exclusive). Fees are added and not
#' scaled by `m` (an assumption). Use
#' `drift != 1` only when `T` is counted with the reference tokenizer.
#'
#' @param T Named numeric vector (one request) or matrix or data frame with
#'   columns among `in`, `out`, `cw`, `cr` (one row per request); missing
#'   columns are 0 and other columns are ignored. Tokens, finite, >= 0.
#' @param price A `tok_price` object or a named numeric price vector.
#' @param batch Batch-tier multiplier in (0, 1].
#' @param region Regional multiplier, > 0.
#' @param fast Fast- or priority-tier multiplier, >= 1.
#' @param drift Tokenizer drift factor `m_tok`, > 0.
#' @param fees Numeric vector of fees in USD, >= 0; all elements are summed
#'   and the names are kept for printing.
#' @param by_request Logical: return a data frame with one row per request.
#' @return An object of class `tok_bill`: a list with `bill`, `token_cost`,
#'   `fees` (sum), `fee_items` (the fees as given), `by_type` (USD by token
#'   type, multipliers included), `tokens` (by type), `T` (total tokens),
#'   `P`, `P_tok` (`NA` when `T = 0`), `m` (named: `batch`, `region`, `fast`,
#'   `drift`, `total`), `n_requests`, `n_long`, `by_request` (data frame or
#'   `NULL`), `price` and `call`.
#' @examples
#' # Illustrative prices and quantities (calibration, not data).
#' pr <- tok_price(p = c(`in` = 3, out = 15, cw = 3.75, cr = 0.3))
#' b <- tok_bill(c(`in` = 2e5, out = 5e4, cw = 1e5, cr = 9e5), pr)
#' b
#' summary(b)
#' tok_bill(c(`in` = 2e5, out = 5e4), pr, batch = 0.5, fees = c(search = 0.1))
#' @family tok
#' @export
tok_bill <- function(T, price, batch = 1, region = 1, fast = 1, drift = 1,
                     fees = 0, by_request = FALSE) {
  cl <- match.call()
  price <- .tok_as_price(price)
  M <- .tok_as_req(T)
  m <- .tok_mult(batch, region, fast, drift, tier = price$tier,
                 reg_label = price$region)
  if (!is.numeric(fees) || is.object(fees) || anyNA(fees) ||
      any(!is.finite(fees)) || any(fees < 0)) {
    .tok_stop("'fees' must be a numeric vector of finite amounts >= 0 (USD).")
  }
  .tok_flag(by_request, "by_request")
  n <- nrow(M)
  Pm <- matrix(price$p, n, 4L, byrow = TRUE, dimnames = list(NULL, .tok_K4))
  prompt <- M[, "in"] + M[, "cw"] + M[, "cr"]
  is_long <- if (is.null(price$long)) rep(FALSE, n) else
    prompt > price$long$threshold
  if (any(is_long)) {
    Pm[is_long, ] <- matrix(price$long$p, sum(is_long), 4L, byrow = TRUE)
  }
  bad <- is.na(Pm) & M > 0
  if (any(bad)) {
    .tok_stop("Positive quantity of token type(s) ",
              paste(.tok_K4[colSums(bad) > 0], collapse = ", "),
              " whose price is NA.")
  }
  cost <- M * Pm * m[["total"]] / .tok_MTOK
  cost[M == 0] <- 0
  token_cost <- sum(cost)
  fee <- sum(fees)
  bill <- token_cost + fee
  Ttot <- sum(M)
  br <- NULL
  if (by_request) {
    br <- data.frame(request = seq_len(n), M, prompt = prompt, long = is_long,
                     token_cost = rowSums(cost), check.names = FALSE)
  }
  structure(list(bill = bill, token_cost = token_cost, fees = fee,
                 fee_items = fees,
                 by_type = stats::setNames(colSums(cost), .tok_K4),
                 tokens = stats::setNames(colSums(M), .tok_K4), T = Ttot,
                 P = if (Ttot > 0) .tok_MTOK * bill / Ttot else NA_real_,
                 P_tok = if (Ttot > 0) .tok_MTOK * token_cost / Ttot else
                   NA_real_,
                 m = m, n_requests = n, n_long = sum(is_long),
                 by_request = br, price = price, call = cl),
            class = "tok_bill")
}

## ---- 4.3 tok_effective_price ---------------------------------------------

#' Effective price at a usage mix
#'
#' Computes `P = m * sum_k p_k * (T_k / T) + fee_per_M`, in USD per 10^6
#' tokens, at the shares of `mix`. An effective price exists only for a
#' stated mix, so `mix` has no default. A share > 0 on a type with an `NA`
#' price gives `NA` with a warning. When `price` is a schedule data frame
#' (columns `p_in`, `p_out`, `p_cw`, `p_cr`), one value is returned per row
#' and the band structure is ignored. A subscription (`tok_threepart`) is
#' refused: its average price is not a marginal price. For one band,
#' `tok_effective_price(price, mix = T)` equals `tok_bill(T, price)$P_tok`.
#'
#' A "blend" here means only a reference input:output mix for the price of
#' one model; the result is never a unit value across models.
#'
#' @param price A `tok_price` object, a named numeric price vector, or a
#'   data frame with the price columns of `token_prices`.
#' @param mix Named numeric vector over `in`, `out`, `cw`, `cr`, >= 0, with a
#'   positive sum; normalised to shares.
#' @param batch,region,fast,drift Multipliers, as in [tok_bill()].
#' @param fee_per_M Fees per 10^6 tokens (USD), >= 0.
#' @param prompt_size `NULL` or the prompt size of a request (tokens); if it
#'   exceeds `price$long$threshold` the upper-band prices are used.
#' @return A numeric scalar, or a numeric vector with one value per row when
#'   `price` is a data frame.
#' @examples
#' # Illustrative prices and mixes (calibration, not data).
#' pr <- tok_price(p = c(`in` = 3, out = 15, cw = 3.75, cr = 0.3))
#' tok_effective_price(pr, mix = c(`in` = 0.75, out = 0.25))
#' tok_effective_price(pr, mix = c(`in` = 0.1, out = 0.1, cw = 0.1, cr = 0.7))
#' @family tok
#' @export
tok_effective_price <- function(price, mix, batch = 1, region = 1, fast = 1,
                                drift = 1, fee_per_M = 0, prompt_size = NULL) {
  if (inherits(price, "tok_threepart")) {
    .tok_stop("A subscription (tok_threepart) has no effective price per ",
              "token: its average price is not a marginal price. Use ",
              "tok_subscription_breakeven().")
  }
  if (missing(mix)) {
    .tok_stop("'mix' is required: an effective price exists only for a ",
              "stated usage mix.")
  }
  sh <- .tok_mix(mix)
  .tok_chk(fee_per_M, "fee_per_M", "a single number >= 0", lo = 0)
  if (!is.null(prompt_size)) {
    .tok_chk(prompt_size, "prompt_size", "NULL or a single number >= 0",
             lo = 0)
  }
  pos <- sh > 0
  if (is.data.frame(price)) {
    pc <- c("p_in", "p_out", "p_cw", "p_cr")
    if (!all(pc %in% names(price)) ||
        !all(vapply(price[pc], is.numeric, logical(1)))) {
      .tok_stop("A schedule 'price' must have numeric columns ",
                paste(pc, collapse = ", "), ".")
    }
    tiers <- if ("tier" %in% names(price)) price$tier else "standard"
    regs <- if ("region" %in% names(price)) price$region else "global"
    m <- .tok_mult(batch, region, fast, drift, tier = tiers, reg_label = regs)
    Pm <- as.matrix(price[pc])
    colnames(Pm) <- .tok_K4
    val <- m[["total"]] * as.vector(Pm[, pos, drop = FALSE] %*% sh[pos]) +
      fee_per_M
    if (anyNA(val)) {
      warning(sum(is.na(val)), " row(s): a share > 0 falls on a token type ",
              "with an NA price; P is NA there.", call. = FALSE)
    }
    return(val)
  }
  price <- .tok_as_price(price)
  m <- .tok_mult(batch, region, fast, drift, tier = price$tier,
                 reg_label = price$region)
  p <- price$p
  if (!is.null(prompt_size) && !is.null(price$long) &&
      prompt_size > price$long$threshold) {
    p <- price$long$p
  }
  if (anyNA(p[pos])) {
    warning("A share > 0 falls on a token type with an NA price (",
            paste(.tok_K4[pos & is.na(p)], collapse = ", "), "); P is NA.",
            call. = FALSE)
    return(NA_real_)
  }
  m[["total"]] * sum(p[pos] * sh[pos]) + fee_per_M
}

## ---- 4.4 tok_cache_breakeven ---------------------------------------------

#' Break-even of prompt caching
#'
#' Count form: a prefix is used `n_r` times within one cache
#' lifetime, one write and `n_r - 1` reads. Caching strictly pays if and only
#' if `n_r > n_star = (p_cw - p_cr) / (p_in - p_cr)`; `reads_star =
#' n_star - 1` is the break-even number of reads, and `n_min` the smallest
#' whole number of uses at which caching strictly pays. Cases: "standard"
#' (`p_cr < p_in`, `p_cw > p_cr`), with `hit_star = (p_cw - p_in) / (p_cw -
#' p_cr)`; "always" (`p_cw <= p_cr < p_in`), where caching pays at every
#' number of uses and hit rate (`hit_star = NA`); "never" (`p_cr >= p_in` and
#' `p_cw >= p_in`), with `n_star = Inf`. The configuration `p_cw < p_in <=
#' p_cr` and an `NA` cache price are errors.
#'
#' Hit-rate form: with a share `hit` of uses that find a live entry, the cost
#' per use is `hit * p_cr + (1 - hit) * p_cw` per prefix token, against
#' `p_in` without caching. With `ttl` and `mean_gap` instead, the gaps
#' between uses are taken to be exponential (an assumption), and
#' `hit = 1 - exp(-ttl / mean_gap)` under a sliding lifetime (a read renews
#' the lifetime; an assumption) or `hit = (ttl / mean_gap) / (1 + ttl /
#' mean_gap)` under a fixed lifetime. `gap_star` is the mean gap below which
#' caching pays: `-ttl / log(1 - hit_star)` (sliding) or
#' `ttl * (1 - hit_star) / hit_star` (fixed); it is `Inf` in case "always"
#' and when `hit_star <= 0`, and 0 in case "never". The count form assumes
#' that all `n_r` uses fall within one lifetime; this is not checked.
#'
#' @param price A `tok_price` object or a named numeric price vector
#'   (with `in` and `out`; output prices do not enter).
#' @param n `NULL` or a numeric vector of numbers of uses (>= 1).
#' @param hit `NULL` or a numeric vector of hit rates in the unit interval.
#' @param ttl `NULL` or the cache lifetime in minutes.
#' @param mean_gap `NULL` or a numeric vector of mean gaps between uses
#'   (minutes); requires `ttl`, and excludes `hit`.
#' @param prefix Prefix size in tokens (default 10^6).
#' @param m Uniform bill multiplier, > 0; it scales the money amounts and
#'   leaves `n_star` unchanged.
#' @param lifetime "sliding" (default; an assumption: a read renews the
#'   lifetime) or "fixed".
#' @return An object of class `tok_cache`: a list with `case`, `n_star`,
#'   `reads_star`, `n_min`, `hit_star`, `lifetime`, `prefix`, `m`, `p`; with
#'   `n`: `n`, `saving` (USD for a prefix of `prefix` tokens, scaled by `m`)
#'   and `pays_n` (`saving > 0`); with `hit`, or `ttl` and `mean_gap`: `hit`,
#'   `cost_cached` and `cost_uncached` (USD per use for a prefix of `prefix`
#'   tokens, scaled by `m`) and `pays_hit`; with `ttl`: `ttl`, `gap_star`
#'   (minutes) and, if given, `mean_gap`.
#' @examples
#' # Illustrative prices (calibration, not data).
#' pr <- tok_price(p_in = 3, p_out = 15, cw_mult = 1.25, cr_mult = 0.1)
#' tok_cache_breakeven(pr, n = 1:4, prefix = 1e5)
#' tok_cache_breakeven(pr, ttl = 5, mean_gap = c(2, 10, 30))
#' tok_cache_breakeven(pr, ttl = 5, mean_gap = 10, lifetime = "fixed")
#' @family tok
#' @export
tok_cache_breakeven <- function(price, n = NULL, hit = NULL, ttl = NULL,
                                mean_gap = NULL, prefix = 1e6, m = 1,
                                lifetime = c("sliding", "fixed")) {
  price <- .tok_as_price(price)
  lifetime <- .tok_match(lifetime, c("sliding", "fixed"), "lifetime")
  .tok_chk(prefix, "prefix", "a single positive number of tokens", lo = 0,
           lo_open = TRUE)
  .tok_chk(m, "m", "a single positive number", lo = 0, lo_open = TRUE)
  if (!is.null(n)) {
    .tok_chk(n, "n", "a numeric vector of numbers of uses >= 1", len = NULL,
             lo = 1)
  }
  if (!is.null(hit)) {
    .tok_chk(hit, "hit", "a numeric vector of hit rates between 0 and 1",
             len = NULL, lo = 0, hi = 1)
  }
  if (!is.null(ttl)) {
    .tok_chk(ttl, "ttl", "NULL or a single positive number of minutes",
             lo = 0, lo_open = TRUE)
  }
  if (!is.null(mean_gap)) {
    if (is.null(ttl)) .tok_stop("'mean_gap' requires 'ttl'.")
    if (!is.null(hit)) {
      .tok_stop("Give either 'hit' or 'ttl' with 'mean_gap', not both.")
    }
    .tok_chk(mean_gap, "mean_gap", "a numeric vector of positive minutes",
             len = NULL, lo = 0, lo_open = TRUE)
  }
  p <- price$p
  pin <- p[["in"]]
  pcw <- p[["cw"]]
  pcr <- p[["cr"]]
  if (is.na(pcw) || is.na(pcr)) {
    .tok_stop("The cache-write and cache-read prices must both be posted ",
              "(p_cw or p_cr is NA).")
  }
  if (pcr < pin) {
    n_star <- (pcw - pcr) / (pin - pcr)
    n_min <- max(1, floor(n_star) + 1)
    if (pcw <= pcr) {
      case <- "always"
      hit_star <- NA_real_
    } else {
      case <- "standard"
      hit_star <- (pcw - pin) / (pcw - pcr)
    }
  } else if (pcw >= pin) {
    case <- "never"
    n_star <- Inf
    n_min <- Inf
    hit_star <- NA_real_
  } else {
    .tok_stop("Unsupported price configuration: p_cw < p_in <= p_cr.")
  }
  out <- list(case = case, n_star = n_star, reads_star = n_star - 1,
              n_min = n_min, hit_star = hit_star, lifetime = lifetime,
              prefix = prefix, m = m, p = p)
  if (!is.null(n)) {
    out$n <- n
    out$saving <- m * prefix * (n * pin - pcw - (n - 1) * pcr) / .tok_MTOK
    out$pays_n <- out$saving > 0
  }
  if (!is.null(ttl)) {
    out$ttl <- ttl
    out$gap_star <- if (case == "never") {
      0
    } else if (case == "always" || hit_star <= 0) {
      Inf
    } else if (lifetime == "sliding") {
      -ttl / log(1 - hit_star)
    } else {
      ttl * (1 - hit_star) / hit_star
    }
    if (!is.null(mean_gap)) {
      out$mean_gap <- mean_gap
      hit <- if (lifetime == "sliding") {
        1 - exp(-ttl / mean_gap)
      } else {
        (ttl / mean_gap) / (1 + ttl / mean_gap)
      }
    }
  }
  if (!is.null(hit)) {
    out$hit <- hit
    out$cost_cached <- m * prefix * (hit * pcr + (1 - hit) * pcw) / .tok_MTOK
    out$cost_uncached <- m * prefix * pin / .tok_MTOK
    out$pays_hit <- out$cost_cached < out$cost_uncached
  }
  structure(out, class = "tok_cache")
}

## ---- 4.5 tok_batch_saving ------------------------------------------------

#' Saving from the batch tier
#'
#' `saving = Bill_standard - Bill_batch` for the requests marked `batchable`
#' or, for aggregated usage, for the share `share` of the token cost. With a
#' numeric `batch`, `saving = (1 - batch) * c_b`, where `c_b` is the
#' standard-tier token cost of the batchable requests (or `share` times the
#' total token cost). With a posted batch row (a `tok_price` of tier "batch"
#' or "flex"), the batch bill is computed with that row, so non-uniform
#' batch pricing needs no assumption. Fees are excluded (an assumption);
#' the value of the delay is not modelled.
#'
#' @param T Requests, as in [tok_bill()].
#' @param price A standard-tier `tok_price` object or a named price vector.
#' @param batch Required (no default): the batch multiplier in (0, 1], or a
#'   `tok_price` object of tier "batch" or "flex".
#' @param batchable `NULL` (all requests) or a logical vector, or a vector of
#'   row indices, marking the batchable requests.
#' @param share Share of the token cost that is batchable (between 0 and 1),
#'   for aggregated usage; not used together with `batchable`.
#' @return An object of class `tok_batch`: a list with `saving` (USD),
#'   `share_of_cost` (`saving / c_total`), `bill_standard` (= `c_total`),
#'   `bill_batch`, `c_b`, `c_total`, `batch` (the multiplier or "posted
#'   row"), `batchable` and `share`.
#' @examples
#' # Illustrative prices, quantities and multiplier (calibration, not data).
#' pr <- tok_price(p = c(`in` = 3, out = 15))
#' tok_batch_saving(c(`in` = 1e6, out = 2e5), pr, batch = 0.5)
#' tok_batch_saving(c(`in` = 1e6, out = 2e5), pr, batch = 0.5, share = 0.3)
#' @family tok
#' @export
tok_batch_saving <- function(T, price, batch, batchable = NULL, share = 1) {
  if (missing(batch)) {
    .tok_stop("'batch' is required (there is no default): a multiplier in ",
              "(0, 1] or a tok_price object of tier \"batch\" or \"flex\".")
  }
  price <- .tok_as_price(price)
  if (price$tier != "standard") {
    .tok_stop("'price' must be of tier \"standard\" (it is \"", price$tier,
              "\").")
  }
  M <- .tok_as_req(T)
  n <- nrow(M)
  .tok_chk(share, "share", "a single number between 0 and 1", lo = 0, hi = 1)
  sel <- rep(TRUE, n)
  if (!is.null(batchable)) {
    if (share != 1) {
      .tok_stop("Use either 'batchable' (requests) or 'share' (aggregate ",
                "usage), not both.")
    }
    if (is.logical(batchable)) {
      if (length(batchable) != n || anyNA(batchable)) {
        .tok_stop("A logical 'batchable' must have one non-NA value per ",
                  "request.")
      }
      sel <- batchable
    } else if (is.numeric(batchable) && !anyNA(batchable) &&
               all(batchable == round(batchable)) &&
               all(batchable >= 1 & batchable <= n)) {
      sel <- seq_len(n) %in% batchable
    } else {
      .tok_stop("'batchable' must be NULL, a logical vector or row indices.")
    }
  }
  std <- tok_bill(M, price, by_request = TRUE)$by_request$token_cost
  c_total <- sum(std)
  if (inherits(batch, "tok_price")) {
    if (!batch$tier %in% c("batch", "flex")) {
      .tok_stop("A tok_price 'batch' must be of tier \"batch\" or \"flex\".")
    }
    bat <- tok_bill(M, batch, by_request = TRUE)$by_request$token_cost
    if (!is.null(batchable)) {
      c_b <- sum(std[sel])
      bill_batch <- c_total - c_b + sum(bat[sel])
    } else {
      c_b <- share * c_total
      bill_batch <- c_total - share * (c_total - sum(bat))
    }
    saving <- c_total - bill_batch
    blab <- "posted row"
  } else {
    .tok_chk(batch, "batch", paste0("a number in (0, 1] or a tok_price ",
                                    "object of tier \"batch\" or \"flex\""),
             lo = 0, lo_open = TRUE, hi = 1)
    c_b <- if (!is.null(batchable)) sum(std[sel]) else share * c_total
    saving <- (1 - batch) * c_b
    bill_batch <- c_total - saving
    blab <- batch
  }
  structure(list(saving = saving,
                 share_of_cost = if (c_total > 0) saving / c_total else
                   NA_real_,
                 bill_standard = c_total, bill_batch = bill_batch, c_b = c_b,
                 c_total = c_total, batch = blab, batchable = batchable,
                 share = share),
            class = "tok_batch")
}

## ---- 4.6 tok_threepart ---------------------------------------------------

.tok_tp_bill <- function(T, fee, allowance, overage) {
  b <- rep(fee, length(T))
  if (is.na(allowance)) return(b)
  over <- T > allowance
  if (any(over)) {
    b[over] <- if (is.infinite(overage)) Inf else
      fee + overage * (T[over] - allowance) / .tok_MTOK
  }
  b
}

.tok_tp_check <- function(fee, allowance, overage, na_ok = TRUE) {
  .tok_chk(fee, "fee", "a single finite number >= 0 (USD)", lo = 0)
  .tok_chk(allowance, "allowance",
           if (na_ok) "a single number >= 0 (tokens; Inf or NA allowed)" else
             "a single number >= 0 (tokens; Inf allowed)",
           lo = 0, inf_ok = TRUE, na_ok = na_ok)
  .tok_chk(overage, "overage",
           "a single number >= 0 (USD per 10^6 tokens; Inf allowed)", lo = 0,
           inf_ok = TRUE, na_ok = na_ok && is.na(allowance))
  invisible(TRUE)
}

#' Three-part tariff
#'
#' A subscription with a fee (USD per period), a token allowance and an
#' overage price (USD per 10^6 tokens):
#' `Bill(T) = fee` for `T <= allowance` and
#' `fee + overage * (T - allowance) / 10^6` above it (`Inf` when
#' `overage = Inf`, a hard cap). The marginal price is 0 below the allowance
#' and `overage` from it on (right derivative); the average price
#' `10^6 * Bill / T` is not a marginal price. Special cases: pay-per-token at
#' price `P` is `(0, 0, P)`; a two-part tariff is `(fee, 0, overage)`; a flat
#' rate is `(fee, Inf, .)`; a hard cap is `(fee, allowance, Inf)`.
#' `allowance = NA` (unknown, as for every real plan today) gives `bill = fee`
#' and `marginal = NA`, with a note.
#'
#' @param fee Fee per period in USD, >= 0.
#' @param allowance Allowance in tokens per period, >= 0; `Inf` (flat rate)
#'   and `NA` (unknown) allowed.
#' @param overage Overage price in USD per 10^6 tokens, >= 0; `Inf` (hard
#'   cap) allowed; `NA` allowed only when `allowance` is `NA`.
#' @param T `NULL` or a numeric vector of usage levels (tokens per period).
#' @param name Optional plan name.
#' @param period Label of the period (does not enter any formula).
#' @return An object of class `tok_threepart`: a list with `fee`,
#'   `allowance`, `overage`, `name`, `period`, `note` and, if `T` is given,
#'   `bill` (a data frame with `T`, `bill`, `feasible`, `marginal`,
#'   `average`).
#' @examples
#' # Synthetic plan (calibration, not data).
#' tok_threepart(100, 2e7, 8, T = c(1e7, 2e7, 2.5e7))
#' tok_threepart(100, 2e7, Inf, T = c(2e7, 2.5e7))
#' @family tok
#' @export
tok_threepart <- function(fee, allowance = Inf, overage = Inf, T = NULL,
                          name = NULL, period = "month") {
  if (identical(allowance, NA)) allowance <- NA_real_
  if (identical(overage, NA)) overage <- NA_real_
  .tok_tp_check(fee, allowance, overage)
  if (!is.null(name)) .tok_chr1(name, "name")
  .tok_chr1(period, "period")
  note <- if (is.na(allowance)) {
    paste0("Allowance unknown: the bill is the fee and the marginal price ",
           "is NA.")
  } else {
    NA_character_
  }
  out <- list(fee = fee, allowance = allowance, overage = overage,
              name = if (is.null(name)) NA_character_ else name,
              period = period, note = note)
  if (!is.null(T)) {
    .tok_chk(T, "T", "a numeric vector of finite token counts >= 0",
             len = NULL, lo = 0)
    b <- .tok_tp_bill(T, fee, allowance, overage)
    marg <- if (is.na(allowance)) rep(NA_real_, length(T)) else
      ifelse(T < allowance, 0, overage)
    avg <- ifelse(T > 0, .tok_MTOK * b / T, if (fee > 0) Inf else NA_real_)
    out$bill <- data.frame(T = T, bill = b, feasible = is.finite(b),
                           marginal = marg, average = avg)
  }
  structure(out, class = "tok_threepart")
}

## ---- 4.7 tok_subscription_breakeven --------------------------------------

#' Break-even of a subscription against pay-per-token
#'
#' Compares a three-part tariff with pay-per-token at effective price `P`
#' (USD per 10^6 tokens, at the buyer's own mix). With `A = allowance /
#' 10^6`, the subscription is strictly cheaper on the interval
#' `(T_lo, T_hi)` (tokens). Cases: "interval" (`fee < P * A`, `A` finite,
#' `overage > P`; with `overage = Inf` the upper end is the allowance and is
#' included, `hi_inclusive = TRUE`); "above" (`fee < P * A` and `overage <=
#' P` or `A = Inf`); "above_allowance" (`fee >= P * A`, `overage < P`);
#' "never" (`fee >= P * A`, `overage >= P`); "allowance_unknown"
#' (`allowance` is `NA`: `T_lo = 10^6 * fee / P`, `T_hi = NA`).
#'
#' `within_allowance` is `T_lo < allowance` (strict): `TRUE` in the cases
#' "interval" and "above", `FALSE` in "above_allowance", `NA` in "never" and
#' "allowance_unknown". Real plans publish no token allowance: for them only
#' the fee and `T_lo` (case "allowance_unknown") may be shown, and the result
#' holds only if `T_lo` does not exceed the true allowance.
#'
#' @param plan A `tok_threepart` object.
#' @param P Effective pay-per-token price, USD per 10^6 tokens, > 0.
#' @param T `NULL` or a numeric vector of usage levels (tokens) at which to
#'   compare the two bills.
#' @return An object of class `tok_breakeven`: a list with `case`, `T_lo`,
#'   `T_hi`, `hi_inclusive`, `within_allowance`, `plan`, `P` and, if `T` is
#'   given, `T`, `cheaper` (plan bill strictly below the metered bill) and
#'   `saving` (metered bill minus plan bill, USD).
#' @examples
#' # Synthetic plans and price (calibration, not data).
#' tok_subscription_breakeven(tok_threepart(20, 1e7, 6), P = 4)
#' tok_subscription_breakeven(tok_threepart(20, allowance = NA), P = 4)
#' @family tok
#' @export
tok_subscription_breakeven <- function(plan, P, T = NULL) {
  if (!inherits(plan, "tok_threepart")) {
    .tok_stop("'plan' must be a tok_threepart object (see tok_threepart()).")
  }
  .tok_chk(P, "P", "a single positive number (USD per 10^6 tokens)", lo = 0,
           lo_open = TRUE)
  fee <- plan$fee
  allowance <- plan$allowance
  overage <- plan$overage
  MT <- .tok_MTOK
  if (is.na(allowance)) {
    case <- "allowance_unknown"
    lo <- MT * fee / P
    hi <- NA_real_
    incl <- NA
    within <- NA
  } else {
    A <- allowance / MT
    lo <- hi <- NA_real_
    incl <- FALSE
    if (fee < P * A) {
      lo <- MT * fee / P
      if (overage > P && is.finite(A)) {
        case <- "interval"
        if (is.finite(overage)) {
          hi <- MT * (overage * A - fee) / (overage - P)
        } else {
          hi <- allowance
          incl <- TRUE
        }
      } else {
        case <- "above"
        hi <- Inf
      }
    } else if (overage < P) {
      case <- "above_allowance"
      lo <- MT * (fee - overage * A) / (P - overage)
      hi <- Inf
    } else {
      case <- "never"
    }
    if (case == "never") {
      incl <- NA
      within <- NA
    } else {
      within <- lo < allowance
    }
  }
  out <- list(case = case, T_lo = lo, T_hi = hi, hi_inclusive = incl,
              within_allowance = within, plan = plan, P = P)
  if (!is.null(T)) {
    .tok_chk(T, "T", "a numeric vector of finite token counts >= 0",
             len = NULL, lo = 0)
    pb <- .tok_tp_bill(T, fee, allowance, overage)
    mb <- P * T / MT
    out$T <- T
    out$cheaper <- pb < mb
    out$saving <- mb - pb
  }
  structure(out, class = "tok_breakeven")
}

## ---- 4.8 tok_menu --------------------------------------------------------

.tok_menu_plans <- function(plans, P) {
  if (is.data.frame(plans)) {
    need <- c("plan", "fee", "allowance", "overage")
    if (!all(need %in% names(plans))) {
      .tok_stop("A data frame 'plans' must have columns ",
                paste(need, collapse = ", "), ".")
    }
    df <- data.frame(plan = as.character(plans$plan),
                     fee = plans$fee, allowance = plans$allowance,
                     overage = plans$overage, stringsAsFactors = FALSE)
  } else if (is.list(plans) && !is.object(plans) &&
             all(vapply(plans, inherits, logical(1), "tok_threepart"))) {
    nm <- vapply(seq_along(plans), function(i) {
      if (!is.na(plans[[i]]$name)) plans[[i]]$name else
        if (!is.null(names(plans)) && nzchar(names(plans)[i])) names(plans)[i]
      else paste0("plan", i)
    }, character(1))
    df <- data.frame(plan = nm,
                     fee = vapply(plans, function(x) x$fee, numeric(1)),
                     allowance = vapply(plans, function(x) x$allowance,
                                        numeric(1)),
                     overage = vapply(plans, function(x) x$overage,
                                      numeric(1)),
                     stringsAsFactors = FALSE)
  } else {
    .tok_stop("'plans' must be a list of tok_threepart objects or a data ",
              "frame with columns plan, fee, allowance, overage.")
  }
  for (i in seq_len(nrow(df))) {
    .tok_tp_check(df$fee[i], df$allowance[i], df$overage[i], na_ok = FALSE)
  }
  if (!is.null(P)) {
    .tok_chk(P, "P", "NULL or a single positive number (USD per 10^6 tokens)",
             lo = 0, lo_open = TRUE)
    df <- rbind(data.frame(plan = "metered", fee = 0, allowance = 0,
                           overage = P, stringsAsFactors = FALSE), df)
  }
  if (!nrow(df)) .tok_stop("The menu is empty.")
  if (anyNA(df$plan) || anyDuplicated(df$plan)) {
    .tok_stop("Plan names must be unique and not NA.")
  }
  df
}

# Index of the best plan; ties: lowest fee first, then menu order.
.tok_pick <- function(v, fee) {
  i <- which(v == max(v))
  i[order(fee[i], i)][1L]
}

.tok_V <- function(T, T_sat, p_max) {
  x <- pmin(T, T_sat)
  p_max * (x - x^2 / (2 * T_sat)) / .tok_MTOK
}

#' Menu of three-part tariffs: a calculator
#'
#' Given a menu of three-part tariffs, returns each buyer's choice, bill and
#' (with linear demand) surplus. It is a calculator, not an optimiser: no
#' optimal menu is computed and the model of Bergemann, Bonatti and Smolin is
#' not implemented. If `P` is given, the option "metered" `(0, 0, P)` is
#' added at the head of the menu.
#'
#' `demand = "fixed"`: each buyer has a given usage `T`; the cheapest
#' feasible plan is chosen (ties: lowest fee first, then menu order); if no
#' plan is feasible, `plan = NA` and `bill = Inf`.
#'
#' `demand = "linear"`: a buyer of type (`T_sat`, `p_max`) has gross value
#' `V(T) = p_max * (T - T^2 / (2 * T_sat)) / 10^6` USD for `T <= T_sat`
#' (constant beyond), an assumption made so that demand is finite at a zero
#' marginal price. Under each plan the buyer uses `T* = T_sat` if `T_sat <=
#' allowance`; else the allowance if `overage >= p_max * (1 - allowance /
#' T_sat)`; else `T_sat * (1 - overage / p_max)`. The buyer takes the plan
#' with the largest surplus `V(T*) - Bill(T*)`, or "none" (`T = 0`) if every
#' surplus is negative. With `cost` (seller's marginal cost, USD per 10^6
#' tokens), `profit = bill - cost * T / 10^6`. Nothing here is an estimate.
#'
#' @param plans A list of `tok_threepart` objects, or a data frame with
#'   columns `plan`, `fee`, `allowance`, `overage` (allowances must be known).
#' @param T Usage levels in tokens (`demand = "fixed"`).
#' @param types Data frame with columns `T_sat` (tokens, > 0), `p_max` (USD
#'   per 10^6 tokens, > 0) and optionally `n` (mass, default 1)
#'   (`demand = "linear"`).
#' @param P `NULL` or a pay-per-token price added as the plan "metered".
#' @param cost `NULL` or the seller's marginal cost, USD per 10^6 tokens.
#' @param demand "fixed" (default) or "linear".
#' @return An object of class `tok_menu`: a list with `choice` (a data frame
#'   with one row per usage level or type: `plan`, `T`, `bill`, and in linear
#'   mode `T_sat`, `p_max`, `n`, `surplus`, `profit`), `totals` (named
#'   numeric; weighted by `n` in linear mode), `plans` (the menu as a data
#'   frame) and `demand`.
#' @examples
#' # Synthetic menu (calibration, not data).
#' menu <- list(tok_threepart(20, 1e7, Inf, name = "small"),
#'              tok_threepart(100, 5e7, Inf, name = "large"))
#' tok_menu(menu, T = c(3e6, 8e6, 3e7), P = 4)
#' tok_menu(menu, types = data.frame(T_sat = c(5e6, 6e7), p_max = 10),
#'          P = 4, cost = 1, demand = "linear")
#' @family tok
#' @export
tok_menu <- function(plans, T = NULL, types = NULL, P = NULL, cost = NULL,
                     demand = c("fixed", "linear")) {
  demand <- .tok_match(demand, c("fixed", "linear"), "demand")
  menu <- .tok_menu_plans(plans, P)
  if (!is.null(cost)) {
    .tok_chk(cost, "cost", "NULL or a single number >= 0 (USD per 10^6 tokens)",
             lo = 0)
  }
  k <- nrow(menu)
  if (demand == "fixed") {
    if (is.null(T)) .tok_stop("'T' is required with demand = \"fixed\".")
    if (!is.null(types)) {
      .tok_stop("'types' is used with demand = \"linear\" only.")
    }
    .tok_chk(T, "T", "a numeric vector of finite token counts >= 0",
             len = NULL, lo = 0)
    B <- vapply(seq_len(k), function(j) {
      .tok_tp_bill(T, menu$fee[j], menu$allowance[j], menu$overage[j])
    }, numeric(length(T)))
    B <- matrix(B, nrow = length(T))
    pick <- apply(B, 1L, function(b) {
      if (all(is.infinite(b))) NA_integer_ else .tok_pick(-b, menu$fee)
    })
    choice <- data.frame(plan = menu$plan[pick], T = T,
                         bill = ifelse(is.na(pick), Inf,
                                       B[cbind(seq_along(T), pick)]),
                         stringsAsFactors = FALSE)
    totals <- c(bill = sum(choice$bill))
    if (!is.null(cost)) {
      choice$profit <- ifelse(is.na(pick), NA_real_,
                              choice$bill - cost * T / .tok_MTOK)
      totals <- c(totals, profit = sum(choice$profit))
    }
  } else {
    if (is.null(types)) {
      .tok_stop("'types' is required with demand = \"linear\".")
    }
    if (!is.null(T)) .tok_stop("'T' is used with demand = \"fixed\" only.")
    if (!is.data.frame(types) || !all(c("T_sat", "p_max") %in% names(types))) {
      .tok_stop("'types' must be a data frame with columns T_sat and p_max.")
    }
    nt <- nrow(types)
    w <- if ("n" %in% names(types)) types$n else rep(1, nt)
    .tok_chk(types$T_sat, "types$T_sat", "finite and > 0", len = NULL, lo = 0,
             lo_open = TRUE)
    .tok_chk(types$p_max, "types$p_max", "finite and > 0", len = NULL, lo = 0,
             lo_open = TRUE)
    .tok_chk(w, "types$n", "finite and >= 0", len = NULL, lo = 0)
    A <- menu$allowance
    ov <- menu$overage
    rows <- lapply(seq_len(nt), function(i) {
      Ts <- types$T_sat[i]
      pm <- types$p_max[i]
      Tst <- ifelse(Ts <= A, Ts,
                    ifelse(ov >= pm * (1 - A / Ts), A, Ts * (1 - ov / pm)))
      bill <- vapply(seq_len(k), function(j) {
        .tok_tp_bill(Tst[j], menu$fee[j], A[j], ov[j])
      }, numeric(1))
      sur <- .tok_V(Tst, Ts, pm) - bill
      j <- .tok_pick(sur, menu$fee)
      if (sur[j] < 0) {
        c(j = NA, T = 0, bill = 0, surplus = 0)
      } else {
        c(j = j, T = Tst[j], bill = bill[j], surplus = sur[j])
      }
    })
    R <- do.call(rbind, rows)
    if (is.null(R)) R <- matrix(numeric(0), 0L, 4L,
                                dimnames = list(NULL, c("j", "T", "bill",
                                                        "surplus")))
    j <- R[, "j"]
    choice <- data.frame(T_sat = types$T_sat, p_max = types$p_max, n = w,
                         plan = ifelse(is.na(j), "none", menu$plan[j]),
                         T = R[, "T"], bill = R[, "bill"],
                         surplus = R[, "surplus"], stringsAsFactors = FALSE)
    choice$profit <- if (is.null(cost)) rep(NA_real_, nt) else
      choice$bill - cost * choice$T / .tok_MTOK
    totals <- c(bill = sum(w * choice$bill), surplus = sum(w * choice$surplus),
                profit = sum(w * choice$profit))
  }
  rownames(choice) <- NULL
  structure(list(choice = choice, totals = totals, plans = menu,
                 demand = demand),
            class = "tok_menu")
}

## ---- 4.9 tok_drift -------------------------------------------------------

#' Tokenizer drift and the price of a text unit
#'
#' With `m_tok` tokens per reference token for the same text, the price of a
#' text unit changes by the factor `m_tok * p_new / p_ref`:
#' `list_change = p_new / p_ref - 1`, `text_change = m_tok * p_new / p_ref -
#' 1`, `dlog_list = log(p_new / p_ref)`, `dlog_text = dlog_list +
#' log(m_tok)`. A lower list price per token can be a higher price per text
#' unit. `m_tok` is either supplied or estimated from paired token counts on
#' the same documents by the ratio of totals,
#' `sum(tokens_new) / sum(tokens_ref)`, with the delta-method standard error
#' `sqrt(sum((tokens_new - m_tok * tokens_ref)^2) / (n_doc - 1) / n_doc) /
#' mean(tokens_ref)` under independent documents and a normal interval.
#'
#' @param m_tok `NULL` or a supplied drift factor (> 0); then `se` and the
#'   interval are `NA`.
#' @param tokens_new,tokens_ref Paired token counts (> 0) on `n_doc >= 2`
#'   documents under the new and the reference tokenizer.
#' @param p_new,p_ref `NULL` or prices per 10^6 tokens under the new and the
#'   reference tokenizer: scalars, equal-length vectors (changes returned by
#'   type), or `tok_price` objects (their `p` is used).
#' @param level Confidence level of the interval.
#' @return An object of class `tok_drift`: a list with `m_tok`, `se`, `lo`,
#'   `hi`, `n_doc`, `method` and, if prices are given, `list_change`,
#'   `text_change`, `dlog_list`, `dlog_text`, `dlog_text_lo`, `dlog_text_hi`.
#' @examples
#' # Illustrative factor and prices (calibration, not data).
#' tok_drift(m_tok = 1.2, p_new = 4, p_ref = 5)
#' tok_drift(tokens_new = c(120, 250, 61), tokens_ref = c(100, 210, 50))
#' @family tok
#' @export
tok_drift <- function(m_tok = NULL, tokens_new = NULL, tokens_ref = NULL,
                      p_new = NULL, p_ref = NULL, level = 0.95) {
  .tok_chk(level, "level", "a single number strictly between 0 and 1", lo = 0,
           hi = 1, lo_open = TRUE, hi_open = TRUE)
  have_counts <- !is.null(tokens_new) || !is.null(tokens_ref)
  if (!is.null(m_tok) && have_counts) {
    .tok_stop("Give either 'm_tok' or 'tokens_new' and 'tokens_ref', not both.")
  }
  if (!is.null(m_tok)) {
    .tok_chk(m_tok, "m_tok", "a single positive number", lo = 0,
             lo_open = TRUE)
    est <- list(m_tok = m_tok, se = NA_real_, lo = NA_real_, hi = NA_real_,
                n_doc = NA_integer_, method = "supplied")
  } else if (have_counts) {
    if (is.null(tokens_new) || is.null(tokens_ref)) {
      .tok_stop("'tokens_new' and 'tokens_ref' are both required.")
    }
    .tok_chk(tokens_new, "tokens_new", "a numeric vector of positive counts",
             len = NULL, lo = 0, lo_open = TRUE)
    .tok_chk(tokens_ref, "tokens_ref", "a numeric vector of positive counts",
             len = NULL, lo = 0, lo_open = TRUE)
    D <- length(tokens_new)
    if (length(tokens_ref) != D || D < 2L) {
      .tok_stop("'tokens_new' and 'tokens_ref' must be paired, with at least ",
                "2 documents.")
    }
    r <- sum(tokens_new) / sum(tokens_ref)
    se <- sqrt(sum((tokens_new - r * tokens_ref)^2) / (D - 1) / D) /
      mean(tokens_ref)
    z <- stats::qnorm(1 - (1 - level) / 2)
    est <- list(m_tok = r, se = se, lo = r - z * se, hi = r + z * se,
                n_doc = D, method = "ratio_of_totals")
  } else {
    .tok_stop("Give 'm_tok', or 'tokens_new' and 'tokens_ref'.")
  }
  est$level <- level
  if (!is.null(p_new) || !is.null(p_ref)) {
    if (is.null(p_new) || is.null(p_ref)) {
      .tok_stop("'p_new' and 'p_ref' must be given together.")
    }
    if (inherits(p_new, "tok_price")) p_new <- p_new$p
    if (inherits(p_ref, "tok_price")) p_ref <- p_ref$p
    .tok_chk(p_new, "p_new", "positive prices (NA allowed)", len = NULL,
             lo = 0, lo_open = TRUE, na_ok = TRUE)
    .tok_chk(p_ref, "p_ref", "positive prices (NA allowed)", len = NULL,
             lo = 0, lo_open = TRUE, na_ok = TRUE)
    if (length(p_new) != length(p_ref)) {
      .tok_stop("'p_new' and 'p_ref' must have the same length.")
    }
    ratio <- p_new / p_ref
    lg <- function(x) if (is.na(x) || x <= 0) NA_real_ else log(x)
    est$list_change <- ratio - 1
    est$text_change <- est$m_tok * ratio - 1
    est$dlog_list <- log(ratio)
    est$dlog_text <- est$dlog_list + log(est$m_tok)
    est$dlog_text_lo <- est$dlog_list + lg(est$lo)
    est$dlog_text_hi <- est$dlog_list + lg(est$hi)
  }
  structure(est, class = "tok_drift")
}

## ---- 5 tok_sim and tok_truth ---------------------------------------------

# Default simulation inputs [sim] of TOK v1.0, section 5. Not data.
.tok_sim_defaults <- function(design) {
  switch(design,
         sessions = list(meanlog_pre = log(40000), sdlog_pre = 0.8,
                         mean_reuse = 4, meanlog_in = log(1500),
                         sdlog_in = 0.7, meanlog_out = log(600),
                         sdlog_out = 0.9),
         corpus = list(m_tok = 1.3, meanlog_ref = log(800), sdlog_ref = 1,
                       sd_noise = 0.08),
         subscribers = list(meanlog_T = log(8e6), sdlog_T = 1.1))
}

.tok_sim_par <- function(design, par) {
  if (is.null(par)) par <- list()
  if (!is.list(par) || (length(par) && (is.null(names(par)) ||
                                        any(!nzchar(names(par)))))) {
    .tok_stop("'par' must be a named list of simulator overrides.")
  }
  def <- .tok_sim_defaults(design)
  bad <- setdiff(names(par), names(def))
  if (length(bad)) {
    .tok_stop("Unknown parameter(s) for design \"", design, "\": ",
              paste(bad, collapse = ", "), ". Allowed: ",
              paste(names(def), collapse = ", "), ".")
  }
  def[names(par)] <- par
  for (nm in names(def)) {
    if (grepl("^sdlog|^m_tok$", nm)) {
      .tok_chk(def[[nm]], paste0("par$", nm), "a single positive number",
               lo = 0, lo_open = TRUE)
    } else if (nm %in% c("mean_reuse", "sd_noise")) {
      .tok_chk(def[[nm]], paste0("par$", nm), "a single number >= 0", lo = 0)
    } else {
      .tok_chk(def[[nm]], paste0("par$", nm), "a single finite number")
    }
  }
  def
}

# Seed convention (rule U9): with a seed, the caller's random-number state is
# saved, set.seed(seed) is called and the state is restored on exit; with
# seed = NULL the caller's stream is used and advanced.
.tok_with_seed <- function(seed, expr) {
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

#' Simulate token usage with known truth
#'
#' Generates data whose true values [tok_truth()] returns in closed form. All
#' parameter values are simulation inputs, not estimates. The order of the
#' draws is fixed, so results are reproducible. Designs:
#'
#' * "sessions": agent sessions with a cached prefix. Draws, in order: prefix
#'   size `A = rlnorm(n, meanlog_pre, sdlog_pre)`; reads
#'   `r` drawn as `rpois(n, mean_reuse)` (uses `1 + r`); fresh input per use,
#'   `rlnorm(sum(r + 1), meanlog_in, sdlog_in)`, summed within session;
#'   output per use, `rlnorm(sum(r + 1), meanlog_out, sdlog_out)`, summed
#'   within session. Columns `session`, `uses`, `in`, `out`, `cw = A`,
#'   `cr = A * r`. All uses of a session fall within the cache lifetime.
#'   Defaults: `meanlog_pre = log(40000)`, `sdlog_pre = 0.8`,
#'   `mean_reuse = 4`, `meanlog_in = log(1500)`, `sdlog_in = 0.7`,
#'   `meanlog_out = log(600)`, `sdlog_out = 0.9`.
#' * "corpus": tokenizer drift. `tokens_ref = rlnorm(n, meanlog_ref,
#'   sdlog_ref)`, then `tokens_new = tokens_ref * m_tok * exp(sd_noise *
#'   rnorm(n) - sd_noise^2 / 2)`. Columns `doc`, `tokens_ref`, `tokens_new`.
#'   Defaults: `m_tok = 1.3`, `meanlog_ref = log(800)`, `sdlog_ref = 1`,
#'   `sd_noise = 0.08`.
#' * "subscribers": monthly usage `T = rlnorm(n, meanlog_T, sdlog_T)`.
#'   Columns `subscriber`, `T`. Defaults: `meanlog_T = log(8e6)`,
#'   `sdlog_T = 1.1`.
#'
#' @param n Number of sessions, documents or subscribers.
#' @param design One of "sessions", "corpus", "subscribers".
#' @param par Named list of overrides of the default simulation inputs.
#' @param seed `NULL` (use and advance the caller's random-number stream) or
#'   a seed; with a seed the caller's random-number state is restored on
#'   exit.
#' @return An object of class `tok_sim`: a list with `data` (a data frame),
#'   `design`, `par` (all parameters) and `seed`.
#' @examples
#' s <- tok_sim(200, "sessions", seed = 1)
#' s
#' tok_sim(100, "corpus", par = list(m_tok = 1.1), seed = 2)
#' @family tok
#' @export
tok_sim <- function(n, design = c("sessions", "corpus", "subscribers"),
                    par = list(), seed = NULL) {
  design <- .tok_match(design, c("sessions", "corpus", "subscribers"),
                       "design")
  .tok_chk(n, "n", "a single positive whole number", lo = 1)
  if (n != round(n)) .tok_stop("'n' must be a single positive whole number.")
  n <- as.integer(n)
  if (!is.null(seed)) .tok_chk(seed, "seed", "NULL or a single number")
  par <- .tok_sim_par(design, par)
  dat <- .tok_with_seed(seed, switch(
    design,
    sessions = {
      A <- stats::rlnorm(n, par$meanlog_pre, par$sdlog_pre)
      reads <- stats::rpois(n, par$mean_reuse)
      uses <- reads + 1L
      id <- rep(seq_len(n), uses)
      U <- stats::rlnorm(length(id), par$meanlog_in, par$sdlog_in)
      O <- stats::rlnorm(length(id), par$meanlog_out, par$sdlog_out)
      data.frame(session = seq_len(n), uses = uses,
                 `in` = as.vector(rowsum(U, id)),
                 out = as.vector(rowsum(O, id)), cw = A, cr = A * reads,
                 check.names = FALSE)
    },
    corpus = {
      tr <- stats::rlnorm(n, par$meanlog_ref, par$sdlog_ref)
      tn <- tr * par$m_tok * exp(par$sd_noise * stats::rnorm(n) -
                                   par$sd_noise^2 / 2)
      data.frame(doc = seq_len(n), tokens_ref = tr, tokens_new = tn)
    },
    subscribers = {
      data.frame(subscriber = seq_len(n),
                 T = stats::rlnorm(n, par$meanlog_T, par$sdlog_T))
    }))
  structure(list(data = dat, design = design, par = par, seed = seed),
            class = "tok_sim")
}

#' True values of a tok_sim design
#'
#' Returns in closed form the values that [tok_sim()] data recover. `x` is a
#' `tok_sim` object, a design name (default parameters), or a list with
#' elements `design` and `par`.
#'
#' * "sessions" (needs `price` with posted cache prices): with
#'   `EA = exp(meanlog_pre + sdlog_pre^2 / 2)`, `EU`, `EO` alike and
#'   `nu = mean_reuse`: `E[T_in] = (1 + nu) * EU`,
#'   `E[T_out] = (1 + nu) * EO`, `E[T_cw] = EA`, `E[T_cr] = EA * nu`;
#'   `Ebill = m * sum_k p_k * E[T_k] / 10^6`;
#'   `P = 10^6 * Ebill / sum_k E[T_k]` (ratio of expectations);
#'   `hit = nu / (1 + nu)`; `Esaving = m * EA * ((1 + nu) *
#'   p_in - p_cw - nu * p_cr) / 10^6`; `pays = (1 + nu) > n_star`. The
#'   long-prompt rule of `price` is not used.
#' * "corpus": the drift factor `m_tok`.
#' * "subscribers" (needs `plan` and `P`): the share of buyers for whom the
#'   plan is strictly cheaper, `plnorm(T_hi) - plnorm(T_lo)` (0 in case
#'   "never", `NA` when the allowance is unknown), with the case and bounds
#'   of [tok_subscription_breakeven()].
#'
#' @param x A `tok_sim` object, a design name, or `list(design = , par = )`.
#' @param price `tok_price` or named price vector ("sessions").
#' @param plan `tok_threepart` object ("subscribers").
#' @param P Pay-per-token price, USD per 10^6 tokens ("subscribers").
#' @param m Uniform bill multiplier ("sessions"), > 0.
#' @return A named list. "sessions": `design`, `ET` (named, length 4),
#'   `Ebill`, `P`, `hit`, `mean_uses`, `Esaving`, `n_star`, `pays`.
#'   "corpus": `design`, `m_tok`. "subscribers": `design`, `share_cheaper`,
#'   `case`, `T_lo`, `T_hi`.
#' @examples
#' # Illustrative prices and plan (calibration, not data).
#' pr <- tok_price(p_in = 3, p_out = 15, cw_mult = 1.25, cr_mult = 0.1)
#' tok_truth("sessions", price = pr)
#' tok_truth("subscribers", plan = tok_threepart(20, 1e7, 6), P = 4)
#' @family tok
#' @export
tok_truth <- function(x, price = NULL, plan = NULL, P = NULL, m = 1) {
  designs <- c("sessions", "corpus", "subscribers")
  if (inherits(x, "tok_sim")) {
    design <- x$design
    par <- .tok_sim_par(design, x$par)
  } else if (is.character(x) && length(x) == 1L) {
    design <- .tok_match(x, designs, "x")
    par <- .tok_sim_defaults(design)
  } else if (is.list(x) && !is.null(x$design)) {
    design <- .tok_match(x$design, designs, "x$design")
    par <- .tok_sim_par(design, x$par)
  } else {
    .tok_stop("'x' must be a tok_sim object, a design name or ",
              "list(design = , par = ).")
  }
  if (design == "sessions") {
    if (is.null(price)) {
      .tok_stop("'price' is required for design \"sessions\".")
    }
    price <- .tok_as_price(price)
    .tok_chk(m, "m", "a single positive number", lo = 0, lo_open = TRUE)
    p <- price$p
    ns <- tok_cache_breakeven(price)$n_star
    EA <- exp(par$meanlog_pre + par$sdlog_pre^2 / 2)
    EU <- exp(par$meanlog_in + par$sdlog_in^2 / 2)
    EO <- exp(par$meanlog_out + par$sdlog_out^2 / 2)
    nu <- par$mean_reuse
    ET <- c(`in` = (1 + nu) * EU, out = (1 + nu) * EO, cw = EA, cr = EA * nu)
    Ebill <- m * sum(p[.tok_K4] * ET) / .tok_MTOK
    return(list(design = design, ET = ET, Ebill = Ebill,
                P = .tok_MTOK * Ebill / sum(ET), hit = nu / (1 + nu),
                mean_uses = 1 + nu,
                Esaving = m * EA * ((1 + nu) * p[["in"]] - p[["cw"]] -
                                      nu * p[["cr"]]) / .tok_MTOK,
                n_star = ns, pays = (1 + nu) > ns))
  }
  if (design == "corpus") return(list(design = design, m_tok = par$m_tok))
  if (is.null(plan) || is.null(P)) {
    .tok_stop("'plan' and 'P' are required for design \"subscribers\".")
  }
  be <- tok_subscription_breakeven(plan, P)
  share <- switch(be$case,
                  never = 0,
                  allowance_unknown = NA_real_,
                  stats::plnorm(be$T_hi, par$meanlog_T, par$sdlog_T) -
                    stats::plnorm(be$T_lo, par$meanlog_T, par$sdlog_T))
  list(design = design, share_cheaper = share, case = be$case,
       T_lo = be$T_lo, T_hi = be$T_hi)
}

## ---- print and summary methods -------------------------------------------

.tok_f <- function(x, digits = 6) {
  if (is.null(x) || !length(x)) return("NULL")
  if (is.numeric(x)) {
    return(paste(format(x, digits = digits, trim = TRUE), collapse = ", "))
  }
  paste(format(x), collapse = ", ")
}

#' Print and summary methods for the tok_ layer
#'
#' Print methods for the classes `tok_price`, `tok_bill`, `tok_cache`,
#' `tok_batch`, `tok_threepart`, `tok_breakeven`, `tok_menu`, `tok_drift` and
#' `tok_sim`, and a summary method for `tok_bill` (a table by token type).
#' The printed assumptions are these: the request rule
#' of the long-prompt step, the sliding cache lifetime and the
#' exponential gaps of the hit-rate form are assumptions, not data.
#'
#' @param x An object of one of the classes above.
#' @param object A `tok_bill` object.
#' @param ... Ignored.
#' @return The print methods return `x` invisibly. `summary.tok_bill`
#'   returns an object of class `summary.tok_bill`: a data frame with one row
#'   per token type (`tokens`, `share`, `cost`, `cost_share`) and attributes
#'   `bill`, `fees`, `P` and `P_tok`.
#' @examples
#' # Illustrative prices and quantities (calibration, not data).
#' pr <- tok_price(p = c(`in` = 3, out = 15, cw = 3.75, cr = 0.3))
#' print(pr)
#' summary(tok_bill(c(`in` = 1e5, out = 2e4, cw = 5e4, cr = 4e5), pr))
#' @family tok
#' @name tok-methods
NULL

#' @rdname tok-methods
#' @export
#' @method print tok_price
print.tok_price <- function(x, ...) .ie_wrap_print(x, function() {
  cat("<tok_price> USD per 10^6 tokens\n")
  if (!is.na(x$model) || !is.na(x$provider)) {
    cat("  model:", if (is.na(x$provider)) "" else paste0(x$provider, " /"),
        if (is.na(x$model)) "" else x$model,
        if (is.na(x$model_id)) "" else paste0("(", x$model_id, ")"), "\n")
  }
  if (!is.na(x$label)) cat("  label:", x$label, "\n")
  print(x$p)
  cat("  tier:", x$tier, "| region:", x$region, "| cache lifetime:",
      if (is.na(x$cache_ttl)) "not stated" else paste(x$cache_ttl, "min"),
      "\n")
  if (!is.null(x$long)) {
    cat("  prompts above", format(x$long$threshold, scientific = FALSE),
        "tokens (request rule: the prompt size of the request sets the band):\n")
    print(x$long$p)
  }
  if (!is.na(x$date)) {
    cat("  date:", format(x$date),
        if (!is.na(x$snapshot_date)) paste("| snapshot:",
                                           format(x$snapshot_date)) else "",
        if (!is.na(x$grade)) paste("| grade:", x$grade) else "",
        if (!is.na(x$basis)) paste("| basis:", x$basis) else "", "\n")
  }
  invisible(x)
})

#' @rdname tok-methods
#' @export
#' @method print tok_bill
print.tok_bill <- function(x, ...) .ie_wrap_print(x, function() {
  cat("<tok_bill>", x$n_requests, "request(s),", format(x$T, big.mark = ","),
      "tokens\n")
  cat("  cost by type (USD):",
      paste(.tok_K4, vapply(x$by_type, .tok_f, character(1)),
            collapse = " | "), "\n")
  cat("  token cost:", .tok_f(x$token_cost), "| fees:", .tok_f(x$fees),
      "| bill:", .tok_f(x$bill), "USD\n")
  cat("  P:", .tok_f(x$P), "| P_tok:", .tok_f(x$P_tok),
      "USD per 10^6 tokens | m:", .tok_f(x$m[["total"]]), "\n")
  if (x$n_long > 0) {
    cat("  ", x$n_long, " request(s) above the long-prompt threshold ",
        "(request rule)\n", sep = "")
  }
  invisible(x)
})

#' @rdname tok-methods
#' @export
#' @method summary tok_bill
summary.tok_bill <- function(object, ...) {
  tk <- object$tokens
  out <- data.frame(type = .tok_K4, tokens = as.numeric(tk),
                    share = if (object$T > 0) as.numeric(tk) / object$T else
                      NA_real_,
                    cost = as.numeric(object$by_type),
                    cost_share = if (object$token_cost > 0)
                      as.numeric(object$by_type) / object$token_cost else
                        NA_real_)
  structure(out, class = c("summary.tok_bill", "data.frame"),
            bill = object$bill, fees = object$fees, P = object$P,
            P_tok = object$P_tok)
}

#' @rdname tok-methods
#' @export
#' @method print summary.tok_bill
print.summary.tok_bill <- function(x, ...) .ie_wrap_print(x, function() {
  cat("Bill by token type (USD; multipliers included, fees excluded)\n")
  print(as.data.frame(unclass(x)[c("type", "tokens", "share", "cost",
                                   "cost_share")]),
        row.names = FALSE, digits = 6)
  cat("fees:", .tok_f(attr(x, "fees")), "| bill:", .tok_f(attr(x, "bill")),
      "| P:", .tok_f(attr(x, "P")), "| P_tok:", .tok_f(attr(x, "P_tok")), "\n")
  invisible(x)
})

#' @rdname tok-methods
#' @export
#' @method print tok_cache
print.tok_cache <- function(x, ...) .ie_wrap_print(x, function() {
  cat("<tok_cache> case:", x$case, "\n")
  cat("  break-even uses n_star:", .tok_f(x$n_star), "| reads:",
      .tok_f(x$reads_star), "| n_min:", .tok_f(x$n_min), "| hit_star:",
      .tok_f(x$hit_star), "\n")
  # [[ ]] rather than $: `hit` would partially match `hit_star`.
  if (!is.null(x[["saving"]])) {
    cat("  saving (USD, prefix of", format(x$prefix, scientific = FALSE),
        "tokens) at n =", .tok_f(x[["n"]]), ":", .tok_f(x[["saving"]]), "\n")
  }
  if (!is.null(x[["hit"]])) {
    cat("  hit:", .tok_f(x[["hit"]], 4), "| cost per use cached:",
        .tok_f(x[["cost_cached"]]), "| uncached:",
        .tok_f(x[["cost_uncached"]]), "USD\n")
  }
  if (!is.null(x[["ttl"]])) {
    cat("  gap_star:", .tok_f(x[["gap_star"]]), "minutes (ttl", x[["ttl"]],
        "min;", x$lifetime, "lifetime and exponential gaps are assumptions)\n")
  }
  invisible(x)
})

#' @rdname tok-methods
#' @export
#' @method print tok_batch
print.tok_batch <- function(x, ...) .ie_wrap_print(x, function() {
  cat("<tok_batch> batch:", .tok_f(x$batch), "\n")
  cat("  standard bill:", .tok_f(x$bill_standard), "| batch bill:",
      .tok_f(x$bill_batch), "| saving:", .tok_f(x$saving), "USD (",
      .tok_f(x$share_of_cost, 4), "of the token cost; fees excluded)\n")
  invisible(x)
})

#' @rdname tok-methods
#' @export
#' @method print tok_threepart
print.tok_threepart <- function(x, ...) .ie_wrap_print(x, function() {
  cat("<tok_threepart>", if (is.na(x$name)) "" else x$name, "\n")
  cat("  fee:", .tok_f(x$fee), "USD per", x$period, "| allowance:",
      .tok_f(x$allowance), "tokens | overage:", .tok_f(x$overage),
      "USD per 10^6 tokens\n")
  if (!is.na(x$note)) cat("  note:", x$note, "\n")
  if (!is.null(x$bill)) print(x$bill, row.names = FALSE)
  invisible(x)
})

#' @rdname tok-methods
#' @export
#' @method print tok_breakeven
print.tok_breakeven <- function(x, ...) .ie_wrap_print(x, function() {
  cat("<tok_breakeven> case:", x$case, "| P:", .tok_f(x$P),
      "USD per 10^6 tokens\n")
  if (x$case == "never") {
    cat("  the subscription is never strictly cheaper\n")
  } else if (is.na(x$T_hi)) {
    cat("  subscription strictly cheaper for T > ", .tok_f(x$T_lo),
        " tokens (upper end unknown)\n", sep = "")
  } else {
    cat("  subscription strictly cheaper for T in (", .tok_f(x$T_lo), ", ",
        .tok_f(x$T_hi), if (isTRUE(x$hi_inclusive)) "]" else ")",
        " tokens\n", sep = "")
  }
  cat("  within_allowance:", format(x$within_allowance), "\n")
  if (x$case == "allowance_unknown") {
    cat("  The allowance is unknown: T_lo holds only if it does not exceed",
        "the true allowance; show the fee and T_lo only.\n")
  }
  if (!is.null(x$cheaper)) {
    print(data.frame(T = x$T, cheaper = x$cheaper, saving = x$saving),
          row.names = FALSE)
  }
  invisible(x)
})

#' @rdname tok-methods
#' @export
#' @method print tok_menu
print.tok_menu <- function(x, ...) .ie_wrap_print(x, function() {
  cat("<tok_menu> demand:", x$demand, "(a calculator, not an optimiser)\n")
  print(x$choice, row.names = FALSE, digits = 7)
  cat("  totals:", paste(names(x$totals),
                         vapply(x$totals, .tok_f, character(1)), sep = " ",
                         collapse = " | "), "\n")
  invisible(x)
})

#' @rdname tok-methods
#' @export
#' @method print tok_drift
print.tok_drift <- function(x, ...) .ie_wrap_print(x, function() {
  cat("<tok_drift> m_tok:", .tok_f(x$m_tok), "(", x$method, ")")
  if (!is.na(x$se)) {
    cat(" se:", .tok_f(x$se), "| interval:", .tok_f(c(x$lo, x$hi)),
        "| n_doc:", x$n_doc)
  }
  cat("\n")
  if (!is.null(x$list_change)) {
    cat("  list change:", .tok_f(x$list_change), "| text change:",
        .tok_f(x$text_change), "\n")
    cat("  dlog list:", .tok_f(x$dlog_list), "| dlog text:",
        .tok_f(x$dlog_text), "\n")
  }
  invisible(x)
})

#' @rdname tok-methods
#' @export
#' @method print tok_sim
print.tok_sim <- function(x, ...) .ie_wrap_print(x, function() {
  cat("<tok_sim> design:", x$design, "|", nrow(x$data), "rows | seed:",
      if (is.null(x$seed)) "NULL (caller's stream)" else x$seed, "\n")
  cat("  simulation inputs:",
      paste(names(x$par), vapply(x$par, .tok_f, character(1)), sep = " = ",
            collapse = ", "), "\n")
  print(x$data[seq_len(min(6L, nrow(x$data))), , drop = FALSE],
        row.names = FALSE)
  invisible(x)
})

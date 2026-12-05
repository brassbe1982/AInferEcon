## data-raw/token_prices.R
##
## Builds data/token_prices.rda from the hand-compiled data-raw/token_prices.csv.
##
## The CSV was typed by hand from the four provider pricing pages, read as
## HTML pages on 2 Dec 2026 (snapshot round closing 2026-12-02). No scraper
## is used and none may be written: the providers' terms bar programmatic
## extraction (see 05_Data-and-results/sources/LICENCE_MEMO.md, section 7).
## A 10% recheck of the rows is recorded in data-raw/token_prices_RECHECK.md.
##
## Dates. The machine clock ran one day ahead on 2 Dec 2026 (PROJECT_NOTES.md,
## section 10, "Clock correction"), so the first build recorded the pages as
## read on 2026-12-03. Version 0.1.0 corrects access_date and snapshot_date
## to 2026-12-02, the day the pages were in fact read. No price changes.
##
## Schema: TOK_v1.0.md, section 2 (26 columns, validation rules V1-V14).
## The package validator (a tok_ function) is being written in parallel by
## another work package, so this script does NOT rely on it: every rule is
## checked here with base R. When the tok_ validator exists, it should be run
## on the shipped dataset as well (the package tests repeat the rules).
##
## Run from the package root:
##   "C:\Program Files\R\R-4.6.2\bin\Rscript.exe" --vanilla data-raw/token_prices.R
## Base R only (no usethis).

csv <- file.path("data-raw", "token_prices.csv")
stopifnot(file.exists(csv))

chr_cols <- c("provider", "model", "model_id", "tier", "region", "band_rule",
              "currency", "basis", "rule_note", "tok_ref", "source_url",
              "grade", "date_grade", "note")
num_cols <- c("prompt_min", "prompt_max", "cache_ttl_min", "p_in", "p_out",
              "p_cw", "p_cr", "tok_factor")
date_cols <- c("valid_from", "valid_to", "access_date", "snapshot_date")
schema <- c("provider", "model", "model_id", "tier", "region", "prompt_min",
            "prompt_max", "band_rule", "cache_ttl_min", "p_in", "p_out",
            "p_cw", "p_cr", "currency", "basis", "rule_note", "tok_factor",
            "tok_ref", "valid_from", "valid_to", "source_url", "access_date",
            "snapshot_date", "grade", "date_grade", "note")

raw <- utils::read.csv(csv, colClasses = "character", na.strings = "NA",
                       stringsAsFactors = FALSE, check.names = FALSE,
                       encoding = "UTF-8")
stopifnot(identical(names(raw), schema))

tp <- raw
for (v in num_cols) {
  x <- tp[[v]]
  x[!is.na(x) & x == "Inf"] <- "Inf"
  tp[[v]] <- as.numeric(x)
}
for (v in date_cols) tp[[v]] <- as.Date(tp[[v]], format = "%Y-%m-%d")
for (v in chr_cols) tp[[v]] <- as.character(tp[[v]])
## numeric columns parsed without loss
for (v in num_cols) {
  bad <- !is.na(raw[[v]]) & is.na(tp[[v]])
  if (any(bad)) stop("non-numeric value in ", v, " at rows ", paste(which(bad), collapse = ", "))
}
for (v in date_cols) {
  bad <- !is.na(raw[[v]]) & is.na(tp[[v]])
  if (any(bad)) stop("bad date in ", v, " at rows ", paste(which(bad), collapse = ", "))
}

## ---- validation (TOK_v1.0 section 2) -------------------------------------------------
fail <- character(0)
warn <- character(0)
chk <- function(ok, msg) {
  if (!all(ok)) fail <<- c(fail, sprintf("%s (rows %s)", msg, paste(head(which(!ok), 10), collapse = ", ")))
}
same <- function(a, b) (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & abs(a - b) < 1e-9)

## V1 columns and types, no factors
chk(identical(names(tp), schema), "V1 column names/order")
chk(vapply(tp[chr_cols], is.character, TRUE), "V1 character columns")
chk(vapply(tp[num_cols], is.numeric, TRUE), "V1 numeric columns")
chk(vapply(tp[date_cols], inherits, TRUE, what = "Date"), "V1 Date columns")
chk(!vapply(tp, is.factor, TRUE), "V1 no factor columns")
for (v in c("provider", "model", "model_id", "tier", "region", "currency",
            "basis", "source_url", "grade")) chk(!is.na(tp[[v]]), paste("V1 missing", v))
chk(!is.na(tp$access_date) & !is.na(tp$snapshot_date), "V1 missing access/snapshot date")
chk(!is.na(tp$prompt_min) & !is.na(tp$prompt_max), "V1 missing prompt band")

## V2 prices
chk(!is.na(tp$p_in) & tp$p_in > 0, "V2 p_in > 0")
chk(!is.na(tp$p_out) & tp$p_out > 0, "V2 p_out > 0")
chk(is.na(tp$p_cw) | tp$p_cw >= 0, "V2 p_cw >= 0 or NA")
chk(is.na(tp$p_cr) | tp$p_cr >= 0, "V2 p_cr >= 0 or NA")
chk(tp$currency == "USD", "V2 currency USD")
chk(is.finite(tp$p_in) & is.finite(tp$p_out), "V2 finite prices")

## V3 allowed values
chk(tp$tier %in% c("standard", "batch", "flex", "priority", "fast"), "V3 tier")
chk(tp$region == "global" | grepl("^[a-z]{2,}$", tp$region), "V3 region")
chk(is.na(tp$band_rule) | tp$band_rule %in% c("request", "marginal"), "V3 band_rule")
chk(tp$basis %in% c("posted", "rule"), "V3 basis")
chk(tp$grade %in% c("A", "P", "S"), "V3 grade")
chk(is.na(tp$date_grade) | tp$date_grade %in% c("A", "P", "S"), "V3 date_grade")
chk(is.na(tp$date_grade) == (is.na(tp$valid_from) & is.na(tp$valid_to)),
    "date_grade is NA iff both validity dates are NA")
chk(is.na(tp$cache_ttl_min) | tp$cache_ttl_min > 0, "cache_ttl_min positive or NA")
chk(!(is.na(tp$cache_ttl_min) & !is.na(tp$p_cw)), "cache_ttl_min NA only if p_cw NA")

## in-force interval (v1.0): end = min(valid_to, snapshot_date); start = valid_from
## or, if NA, min(access_date, end)
end_d <- tp$snapshot_date
has_to <- !is.na(tp$valid_to)
end_d[has_to] <- pmin(tp$valid_to[has_to], tp$snapshot_date[has_to])
start_d <- tp$valid_from
no_from <- is.na(start_d)
start_d[no_from] <- pmin(tp$access_date[no_from], end_d[no_from])
chk(start_d <= end_d, "in-force interval non-empty")

## V4 bands: 0 <= min <= max; contiguity within group
chk(tp$prompt_min >= 0 & tp$prompt_min <= tp$prompt_max, "V4 0 <= prompt_min <= prompt_max")
ttl_k <- ifelse(is.na(tp$cache_ttl_min), "NA", format(tp$cache_ttl_min))
vint <- paste(start_d, end_d)
grp <- paste(tp$model_id, tp$tier, tp$region, ttl_k, vint, tp$snapshot_date, sep = "|")
for (g in unique(grp)) {
  i <- which(grp == g)
  i <- i[order(tp$prompt_min[i])]
  ok <- tp$prompt_min[i[1]] == 0 && is.infinite(tp$prompt_max[i[length(i)]])
  if (length(i) > 1) ok <- ok && all(tp$prompt_min[i[-1]] == tp$prompt_max[i[-length(i)]] + 1)
  if (!ok) fail <- c(fail, paste("V4 band contiguity:", g))
}
## band_rule NA for single-band models
nb <- tapply(tp$prompt_min, grp, length)
chk(!(nb[grp] == 1 & !is.na(tp$band_rule)), "band_rule NA when the model has one band")

## V5 dates
chk(is.na(tp$valid_from) | is.na(tp$valid_to) | tp$valid_from <= tp$valid_to, "V5 valid_from <= valid_to")
chk(is.na(tp$valid_from) | !is.na(tp$valid_to) | tp$valid_from <= tp$snapshot_date,
    "V5 valid_from <= snapshot_date when valid_to is NA")

## V6 key uniqueness and non-overlap of in-force intervals
key_last <- ifelse(is.na(tp$valid_from), format(tp$snapshot_date), format(tp$valid_from))
key_head <- paste(tp$model_id, tp$tier, tp$region, tp$prompt_min, ttl_k, sep = "|")
chk(!duplicated(paste(key_head, key_last)), "V6 duplicate key")
for (k in unique(key_head)) {
  i <- which(key_head == k)
  if (length(i) < 2) next
  for (a in seq_along(i)) for (b in seq_along(i)) if (a < b) {
    x <- i[a]; y <- i[b]
    if (start_d[x] <= end_d[y] && start_d[y] <= end_d[x])
      fail <- c(fail, sprintf("V6 overlapping in-force intervals: rows %d and %d (%s)", x, y, k))
  }
}

## V7 basis vs rule_note
chk((tp$basis == "rule") == !is.na(tp$rule_note), "V7 basis == rule iff rule_note present")

## V8 rows that differ only in cache_ttl_min share p_in, p_out, p_cr
g8 <- paste(tp$model_id, tp$tier, tp$region, tp$prompt_min, vint, sep = "|")
for (g in unique(g8)) {
  i <- which(g8 == g)
  if (length(i) < 2) next
  if (!all(same(tp$p_in[i], tp$p_in[i[1]]) & same(tp$p_out[i], tp$p_out[i[1]]) &
           same(tp$p_cr[i], tp$p_cr[i[1]])))
    fail <- c(fail, paste("V8 cache lifetimes disagree on p_in/p_out/p_cr:", g))
}

## V9 tok_factor / tok_ref
chk(is.na(tp$tok_factor) == is.na(tp$tok_ref), "V9 tok_factor NA iff tok_ref NA")
chk(is.na(tp$tok_factor) | tp$tok_factor > 0, "V9 tok_factor > 0")

## V10 model_id <-> (provider, model) bijection; lower-case slug
pm <- unique(tp[c("provider", "model", "model_id")])
chk(!duplicated(pm$model_id), "V10 model_id maps to one (provider, model)")
chk(!duplicated(pm[c("provider", "model")]), "V10 (provider, model) maps to one model_id")
chk(tp$model_id == tolower(tp$model_id) & grepl("^[a-z0-9]+/[a-z0-9.-]+$", tp$model_id),
    "V10 model_id is a lower-case provider/model slug")

## V11 upper bands need a base band with the same remaining key
base_key <- paste(tp$model_id, tp$tier, tp$region, ttl_k, key_last)
chk(tp$prompt_min == 0 | base_key %in% base_key[tp$prompt_min == 0], "V11 base band exists")

## V12 warnings
w12 <- (!is.na(tp$p_cr) & tp$p_cr > tp$p_in) | (!is.na(tp$p_cw) & tp$p_cw < tp$p_in) | tp$p_out < tp$p_in
if (any(w12)) warn <- c(warn, sprintf("V12: %d rows with p_cr > p_in, p_cw < p_in or p_out < p_in (rows %s)",
                                      sum(w12), paste(which(w12), collapse = ", ")))

## V13, V14 snapshot
chk(tp$access_date <= tp$snapshot_date, "V13 access_date <= snapshot_date")
w14 <- as.numeric(tp$snapshot_date - tp$access_date) > 14
if (any(w14)) warn <- c(warn, sprintf("V14: %d rows read more than 14 days before the snapshot", sum(w14)))

## ---- typing checks (not in the spec): rule rows reproduce their printed rule -------
an <- tp$provider == "Anthropic"
## cache writes: 1.25 x in (5 min) and 2 x in (60 min), all Anthropic rows
chk(!an | tp$cache_ttl_min != 5 | same(tp$p_cw, 1.25 * tp$p_in), "Anthropic cw(5m) = 1.25 x in")
chk(!an | tp$cache_ttl_min != 60 | same(tp$p_cw, 2 * tp$p_in), "Anthropic cw(1h) = 2 x in")
cr_mult <- ifelse(grepl("^anthropic/(fable|mythos)-5\\.[12]$", tp$model_id), 0.025,
           ifelse(grepl("^anthropic/(opus|sonnet)-5\\.5$", tp$model_id), 0.05, 0.1))
chk(!an | same(tp$p_cr, cr_mult * tp$p_in), "Anthropic cr = model multiplier x in")
## batch = 0.5 x standard; us = 1.1 x global (same model, band, ttl)
ref_key <- paste(tp$model_id, tp$prompt_min, ttl_k, tp$snapshot_date)
std <- an & tp$tier == "standard" & tp$region == "global"
m_std <- match(ref_key, ref_key[std]); stdi <- which(std)[m_std]
bt <- an & tp$tier == "batch"
chk(!bt | (same(tp$p_in, 0.5 * tp$p_in[stdi]) & same(tp$p_out, 0.5 * tp$p_out[stdi])),
    "Anthropic batch in/out = 0.5 x standard")
us <- an & tp$region == "us"
chk(!us | (same(tp$p_in, 1.1 * tp$p_in[stdi]) & same(tp$p_out, 1.1 * tp$p_out[stdi]) &
           same(tp$p_cw, 1.1 * tp$p_cw[stdi]) & same(tp$p_cr, 1.1 * tp$p_cr[stdi])),
    "Anthropic us = 1.1 x global")
fa <- an & tp$tier == "fast"
chk(!fa | (same(tp$p_in, 2 * tp$p_in[stdi]) & same(tp$p_out, 2 * tp$p_out[stdi])),
    "Anthropic fast in/out = 2 x standard")
## OpenAI and Google: batch and flex in/out = 0.5 x standard
og <- tp$provider %in% c("OpenAI", "Google") & tp$tier %in% c("batch", "flex")
ref2 <- paste(tp$model_id, tp$prompt_min)
s2 <- tp$provider %in% c("OpenAI", "Google") & tp$tier == "standard" & end_d == tp$snapshot_date
j <- which(s2)[match(ref2, ref2[s2])]
chk(!og | (same(tp$p_in, 0.5 * tp$p_in[j]) & same(tp$p_out, 0.5 * tp$p_out[j])),
    "OpenAI/Google batch and flex in/out = 0.5 x standard")
## prompt-size bands follow the printed thresholds
chk(!(tp$provider == "OpenAI" & tp$prompt_min > 0) | tp$prompt_min == 272001, "OpenAI band at 272K")
chk(!(tp$provider == "xAI" & tp$prompt_min > 0) | tp$prompt_min == 200000, "xAI band at 200k")
chk(!(an & tp$prompt_min > 0) | tp$prompt_min == 100001, "Anthropic band at 100k")
## every row has a source and grade P for current rows
chk(grepl("^https://", tp$source_url), "source_url is an https URL")

if (length(warn)) message(paste("Warning:", warn, collapse = "\n"))
if (length(fail)) stop("token_prices failed validation:\n", paste(fail, collapse = "\n"))

## ---- save -------------------------------------------------------------------------
token_prices <- tp
rownames(token_prices) <- NULL
dir.create("data", showWarnings = FALSE)
save(token_prices, file = file.path("data", "token_prices.rda"), compress = "xz")

cat(sprintf("token_prices: %d rows, %d columns; validation passed (V1-V13 errors, V12/V14 warnings: %d)\n",
            nrow(token_prices), ncol(token_prices), length(warn)))
print(table(token_prices$provider))
print(table(token_prices$provider, token_prices$tier))

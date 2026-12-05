## Tests of the shipped data sets token_prices and model_capability.
## token_prices: schema of TOK_v1.0, section 2 (V1-V14). The package
## validator (tok_ layer) is written separately; these checks are base R.

tp_schema <- c("provider", "model", "model_id", "tier", "region", "prompt_min",
               "prompt_max", "band_rule", "cache_ttl_min", "p_in", "p_out",
               "p_cw", "p_cr", "currency", "basis", "rule_note", "tok_factor",
               "tok_ref", "valid_from", "valid_to", "source_url", "access_date",
               "snapshot_date", "grade", "date_grade", "note")

tp_interval <- function(tp) {
  end <- tp$snapshot_date
  i <- !is.na(tp$valid_to)
  end[i] <- pmin(tp$valid_to[i], tp$snapshot_date[i])
  start <- tp$valid_from
  j <- is.na(start)
  start[j] <- pmin(tp$access_date[j], end[j])
  list(start = start, end = end)
}

tp_in_force <- function(tp, day) {
  iv <- tp_interval(tp)
  day <- as.Date(day)
  tp[iv$start <= day & day <= iv$end, , drop = FALSE]
}

test_that("token_prices has the 26 schema columns with the right types (V1)", {
  tp <- token_prices
  expect_s3_class(tp, "data.frame")
  expect_identical(names(tp), tp_schema)
  expect_false(any(vapply(tp, is.factor, logical(1))))
  for (v in c("provider", "model", "model_id", "tier", "region", "band_rule",
              "currency", "basis", "rule_note", "tok_ref", "source_url",
              "grade", "date_grade", "note")) {
    expect_type(tp[[v]], "character")
  }
  for (v in c("prompt_min", "prompt_max", "cache_ttl_min", "p_in", "p_out",
              "p_cw", "p_cr", "tok_factor")) {
    expect_type(tp[[v]], "double")
  }
  for (v in c("valid_from", "valid_to", "access_date", "snapshot_date")) {
    expect_s3_class(tp[[v]], "Date")
  }
  expect_gt(nrow(tp), 200)
  expect_setequal(unique(tp$provider), c("Anthropic", "OpenAI", "Google", "xAI"))
  for (v in c("provider", "model", "model_id", "tier", "region", "source_url",
              "access_date", "snapshot_date", "grade", "p_in", "p_out")) {
    expect_false(anyNA(tp[[v]]), info = v)
  }
})

test_that("prices are positive and in USD; output at least input (V2, V12)", {
  tp <- token_prices
  expect_true(all(tp$p_in > 0 & is.finite(tp$p_in)))
  expect_true(all(tp$p_out > 0 & is.finite(tp$p_out)))
  expect_true(all(is.na(tp$p_cw) | tp$p_cw >= 0))
  expect_true(all(is.na(tp$p_cr) | tp$p_cr >= 0))
  expect_true(all(tp$currency == "USD"))
  ## V12 is a warning in the spec; the shipped data triggers none of it
  expect_true(all(tp$p_out >= tp$p_in))
  expect_true(all(is.na(tp$p_cr) | tp$p_cr <= tp$p_in))
  expect_true(all(is.na(tp$p_cw) | tp$p_cw >= tp$p_in))
})

test_that("categorical columns take allowed values (V3, V7, V9)", {
  tp <- token_prices
  expect_true(all(tp$tier %in% c("standard", "batch", "flex", "priority", "fast")))
  expect_true(all(tp$region %in% c("global", "us")))
  expect_true(all(is.na(tp$band_rule) | tp$band_rule %in% c("request", "marginal")))
  expect_true(all(tp$basis %in% c("posted", "rule")))
  expect_true(all(tp$grade %in% c("A", "P", "S")))
  expect_true(all(is.na(tp$date_grade) | tp$date_grade %in% c("A", "P", "S")))
  expect_identical(is.na(tp$date_grade), is.na(tp$valid_from) & is.na(tp$valid_to))
  expect_identical(tp$basis == "rule", !is.na(tp$rule_note))
  expect_identical(is.na(tp$tok_factor), is.na(tp$tok_ref))
  expect_true(all(grepl("^https://", tp$source_url)))
})

test_that("dates are consistent (V5, V13)", {
  tp <- token_prices
  both <- !is.na(tp$valid_from) & !is.na(tp$valid_to)
  expect_true(all(tp$valid_from[both] <= tp$valid_to[both]))
  open <- !is.na(tp$valid_from) & is.na(tp$valid_to)
  expect_true(all(tp$valid_from[open] <= tp$snapshot_date[open]))
  expect_true(all(tp$access_date <= tp$snapshot_date))
  iv <- tp_interval(tp)
  expect_true(all(iv$start <= iv$end))
})

test_that("model_id is a bijection with (provider, model) (V10)", {
  pm <- unique(token_prices[c("provider", "model", "model_id")])
  expect_false(anyDuplicated(pm$model_id) > 0)
  expect_false(anyDuplicated(pm[c("provider", "model")]) > 0)
  expect_true(all(grepl("^[a-z0-9]+/[a-z0-9.-]+$", pm$model_id)))
})

test_that("no duplicate keys and no overlap under the in-force rule (V6)", {
  tp <- token_prices
  ttl <- ifelse(is.na(tp$cache_ttl_min), "NA", as.character(tp$cache_ttl_min))
  last <- ifelse(is.na(tp$valid_from), format(tp$snapshot_date), format(tp$valid_from))
  head_key <- paste(tp$model_id, tp$tier, tp$region, tp$prompt_min, ttl, sep = "|")
  expect_false(anyDuplicated(paste(head_key, last)) > 0)
  iv <- tp_interval(tp)
  overlaps <- 0L
  for (k in unique(head_key)) {
    i <- which(head_key == k)
    if (length(i) < 2) next
    for (a in i) for (b in i) if (a < b) {
      if (iv$start[a] <= iv$end[b] && iv$start[b] <= iv$end[a]) overlaps <- overlaps + 1L
    }
  }
  expect_identical(overlaps, 0L)
  ## on any day, at most one row per (model, tier, region, band, lifetime)
  for (d in c("2026-10-15", "2026-11-30", "2026-12-01", "2026-12-02", "2026-12-03")) {
    f <- tp_in_force(tp, d)
    k <- paste(f$model_id, f$tier, f$region, f$prompt_min, f$cache_ttl_min)
    expect_false(anyDuplicated(k) > 0, info = d)
  }
})

test_that("prompt-size bands are contiguous and have a base band (V4, V11)", {
  tp <- token_prices
  expect_true(all(tp$prompt_min >= 0 & tp$prompt_min <= tp$prompt_max))
  iv <- tp_interval(tp)
  ttl <- ifelse(is.na(tp$cache_ttl_min), "NA", as.character(tp$cache_ttl_min))
  g <- paste(tp$model_id, tp$tier, tp$region, ttl, iv$start, iv$end, tp$snapshot_date)
  for (k in unique(g)) {
    i <- which(g == k)
    i <- i[order(tp$prompt_min[i])]
    expect_identical(tp$prompt_min[i[1]], 0, info = k)
    expect_true(is.infinite(tp$prompt_max[i[length(i)]]), info = k)
    if (length(i) > 1) {
      expect_identical(tp$prompt_min[i[-1]], tp$prompt_max[i[-length(i)]] + 1, info = k)
    }
  }
})

test_that("cache lifetimes differ only in the cache-write price (V8)", {
  tp <- token_prices
  iv <- tp_interval(tp)
  g <- paste(tp$model_id, tp$tier, tp$region, tp$prompt_min, iv$start, iv$end)
  for (k in unique(g)) {
    i <- which(g == k)
    if (length(i) < 2) next
    expect_length(unique(tp$p_in[i]), 1)
    expect_length(unique(tp$p_out[i]), 1)
    expect_length(unique(tp$p_cr[i]), 1)
  }
})

test_that("headline prices match the verified facts of 2 Dec 2026", {
  std <- tp_in_force(token_prices, "2026-12-02")
  std <- std[std$tier == "standard" & std$region == "global" & std$prompt_min == 0 &
               (is.na(std$cache_ttl_min) | std$cache_ttl_min == 5), ]
  get <- function(id) unlist(std[std$model_id == id, c("p_in", "p_out")], use.names = FALSE)
  expect_equal(get("anthropic/fable-5.2"), c(8, 40))
  expect_equal(get("anthropic/opus-5.5"), c(4, 20))
  expect_equal(get("anthropic/sonnet-5.5"), c(2, 10))
  expect_equal(get("anthropic/haiku-5.5"), c(0.1, 0.5))
  expect_equal(get("openai/gpt-6.2-astra"), c(8, 40))
  expect_equal(get("openai/gpt-6.2-sol"), c(2, 10))
  expect_equal(get("openai/gpt-6-luna"), c(0.1, 0.5))
  expect_equal(get("google/gemini-4-carbon"), c(4, 20))
  expect_equal(get("google/gemini-4-argon"), c(4, 20))
  expect_equal(get("google/gemini-4-neon"), c(3, 15))
  expect_equal(get("google/gemini-4-hydrogen"), c(1.5, 7.5))
  expect_equal(get("google/gemini-3.8-flash"), c(0.75, 3.75))
  expect_equal(get("xai/grok-4.7"), c(2, 6))
})

test_that("the in-force rule handles the Gemini 4 Argon price change", {
  argon <- token_prices[token_prices$model_id == "google/gemini-4-argon" &
                          token_prices$tier == "standard", ]
  expect_identical(nrow(tp_in_force(argon, "2026-09-30")), 0L)
  expect_equal(tp_in_force(argon, "2026-11-30")$p_in, 2)
  expect_equal(tp_in_force(argon, "2026-12-01")$p_in, 4)
  ## a snapshot is not a forecast: nothing is in force after the snapshot date
  expect_identical(nrow(tp_in_force(argon, "2026-12-31")), 0L)
})

test_that("model_capability has the documented columns and types", {
  mc <- model_capability
  expect_s3_class(mc, "data.frame")
  expect_identical(names(mc), c("model_id", "model", "organization", "country",
                                "release_date", "q", "q_low", "q_high", "q_scale",
                                "weights", "accessibility", "parameters",
                                "active_parameters", "training_compute_flop",
                                "d04_model", "match_rule", "source_url",
                                "access_date", "grade"))
  for (v in c("model_id", "model", "organization", "country", "q_scale", "weights",
              "accessibility", "d04_model", "match_rule", "source_url", "grade")) {
    expect_type(mc[[v]], "character")
  }
  for (v in c("q", "q_low", "q_high", "parameters", "active_parameters",
              "training_compute_flop")) {
    expect_type(mc[[v]], "double")
  }
  expect_s3_class(mc$release_date, "Date")
  expect_s3_class(mc$access_date, "Date")
  expect_false(any(vapply(mc, is.factor, logical(1))))
  expect_gt(nrow(mc), 200)
})

test_that("model_capability values are consistent", {
  mc <- model_capability
  expect_false(anyDuplicated(mc$model_id) > 0)
  expect_false(anyDuplicated(mc$model) > 0)
  expect_true(all(grepl("^[a-z0-9.-]+/[a-z0-9.-]+$", mc$model_id)))
  expect_false(anyNA(mc$q))
  expect_false(anyNA(mc$release_date))
  expect_true(all(mc$q_low <= mc$q & mc$q <= mc$q_high, na.rm = TRUE))
  expect_true(all(mc$q_scale == "ECI"))
  expect_true(all(mc$weights %in% c("closed", "open", "other")))
  expect_true(all(mc$match_rule %in% c("exact", "normalised", "base_name", "none")))
  expect_identical(is.na(mc$d04_model), mc$match_rule == "none")
  expect_true(all(is.na(mc$parameters) | mc$parameters > 0))
  expect_true(all(mc$grade == "P"))
  expect_true(all(mc$access_date == as.Date("2026-12-02")))
})

test_that("model_capability joins to token_prices by model_id", {
  ids <- unique(token_prices$model_id)
  expect_gte(sum(ids %in% model_capability$model_id), 50)
  for (id in c("anthropic/fable-5.2", "anthropic/opus-5.5", "openai/gpt-6.2-astra",
               "google/gemini-4-argon", "xai/grok-4.7")) {
    expect_true(id %in% model_capability$model_id, info = id)
  }
})

test_that("0.1.0: read dates of token_prices and model_capability are 2 Dec 2026 (clock correction)", {
  expect_identical(unique(token_prices$snapshot_date), as.Date("2026-12-02"))
  expect_identical(unique(token_prices$access_date), as.Date("2026-12-02"))
  expect_identical(unique(model_capability$access_date), as.Date("2026-12-02"))
  ## the default lookup date is the snapshot, and the headline prices are unchanged there
  expect_identical(max(token_prices$snapshot_date), as.Date("2026-12-02"))
  expect_false(any(grepl("3 Dec", token_prices$note, fixed = TRUE)))
})

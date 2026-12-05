# Tests of the tok_ layer against TOK_v1.0 (02_Monograph/specs/TOK_v1.0.md):
# test points TP-T01 to TP-T18 (section 7) and propositions P-T1 to P-T13
# (section 6). Expected values are those of Appendix A.2 and A.4.
# Labels: list prices [P] (facts L1-L4, L12), cache multipliers [P] (P2, P3),
# long-prompt step [P] (P7), fees [P] (P5, P6, P9); quantities, mixes,
# synthetic plans and schedules [cal]; simulator inputs [sim].

# Absolute tolerance, as in the spec ("exact" = 1e-10 in USD); names are
# ignored; NA, Inf and -Inf must match exactly.
expect_near <- function(object, expected, tolerance = 1e-12) {
  a <- unname(as.numeric(object))
  e <- unname(as.numeric(expected))
  ok <- length(a) == length(e)
  d <- NA_real_
  if (ok) {
    special <- is.na(a) | is.na(e) | is.infinite(a) | is.infinite(e)
    ok <- identical(is.na(a), is.na(e)) &&
      all(a[special & !is.na(a)] == e[special & !is.na(e)])
    d <- if (any(!special)) max(abs(a[!special] - e[!special])) else 0
    ok <- ok && d <= tolerance
  }
  testthat::expect(isTRUE(ok), sprintf(
    "max |difference| %s > %g.\n  actual:   %s\n  expected: %s", format(d),
    tolerance, paste(format(a, digits = 12), collapse = ", "),
    paste(format(e, digits = 12), collapse = ", ")))
  invisible(object)
}

# Price vectors, USD per 10^6 tokens, 5-minute cache write [P].
fable_p <- c(`in` = 8, out = 40, cw = 10, cr = 0.20)
opus_p <- c(`in` = 4, out = 20, cw = 5, cr = 0.20)
sonnet_p <- c(`in` = 2, out = 10, cw = 2.5, cr = 0.10)
haiku_p <- c(`in` = 0.10, out = 0.50, cw = 0.125, cr = 0.01)
# Session of TP-T01 [cal].
Tses <- c(`in` = 200000, out = 150000, cw = 300000, cr = 6000000)
# Mixes: 3:1 blend [P for the convention] and agent mix [cal].
mix_blend <- c(`in` = 0.75, out = 0.25, cw = 0, cr = 0)
mix_agent <- c(`in` = 0.03, out = 0.02, cw = 0.05, cr = 0.90)

# Schedule rows in the 26-column schema (TOK v1.0 section 2; TP-T17, TP-T18).
tok_row <- function(model, tier, region, pmin, pmax, ttl, p_in, p_out, cw, cr,
                    m = 1, acc = "2026-12-02", snap = "2026-12-02", vf = NA,
                    vt = NA, provider = "Anthropic", band = NA_character_) {
  data.frame(provider = provider, model = model,
             model_id = paste0(tolower(provider), "/",
                               tolower(gsub(" ", "-", model))),
             tier = tier, region = region, prompt_min = pmin,
             prompt_max = pmax, band_rule = band, cache_ttl_min = ttl,
             p_in = m * p_in, p_out = m * p_out, p_cw = m * cw * p_in,
             p_cr = m * cr * p_in, currency = "USD", basis = "rule",
             rule_note = "cw, cr by multiplier", tok_factor = NA_real_,
             tok_ref = NA_character_, valid_from = as.Date(vf),
             valid_to = as.Date(vt),
             source_url = "https://example.invalid/pricing",
             access_date = as.Date(acc), snapshot_date = as.Date(snap),
             grade = "P", date_grade = NA_character_, note = NA_character_,
             stringsAsFactors = FALSE)
}
sched8 <- function(acc_opus = "2026-12-02") {
  rbind(
    tok_row("Fable 5.2", "standard", "global", 0, Inf, 5, 8, 40, 1.25, 0.025),
    tok_row("Fable 5.2", "standard", "global", 0, Inf, 60, 8, 40, 2, 0.025),
    tok_row("Fable 5.2", "standard", "us", 0, Inf, 5, 8, 40, 1.25, 0.025,
            m = 1.1),
    tok_row("Fable 5.2", "fast", "global", 0, Inf, 5, 8, 40, 1.25, 0.025,
            m = 2),
    tok_row("Opus 5.5", "standard", "global", 0, Inf, 5, 4, 20, 1.25, 0.05,
            acc = acc_opus),
    tok_row("Opus 5.5", "batch", "global", 0, Inf, 5, 4, 20, 1.25, 0.05,
            m = 0.5, acc = acc_opus),
    tok_row("Haiku 5.5", "standard", "global", 0, 100000, 5, 0.10, 0.50, 1.25,
            0.1),
    tok_row("Haiku 5.5", "standard", "global", 100001, Inf, 5, 0.50, 2.50,
            1.25, 0.1))
}
pass_rules <- c(paste0("V", 1:11), "V13")

## ---- test points -----------------------------------------------------------

test_that("TP-T01: bill with caching, Fable 5.2", {
  b <- tok_bill(Tses, fable_p)
  expect_s3_class(b, "tok_bill")
  expect_near(unname(b$by_type), c(1.60, 6.00, 3.00, 1.20), tolerance = 1e-10)
  expect_near(b$bill, 11.80, tolerance = 1e-10)
  expect_near(b$P, 1.774436, tolerance = 1e-6)
  nocache <- c(`in` = sum(Tses[c("in", "cw", "cr")]), out = Tses[["out"]])
  b0 <- tok_bill(nocache, fable_p)
  expect_near(b0$bill, 58.00, tolerance = 1e-10)
  expect_near(b0$bill - b$bill, 46.20, tolerance = 1e-10)
  expect_near(100 * (1 - b$bill / b0$bill), 79.6552, tolerance = 1e-4)
})

test_that("TP-T02: same session, Opus 5.5", {
  b <- tok_bill(Tses, opus_p)
  expect_near(unname(b$by_type), c(0.80, 3.00, 1.50, 1.20), tolerance = 1e-10)
  expect_near(b$bill, 6.50, tolerance = 1e-10)
  expect_near(b$P, 0.977444, tolerance = 1e-6)
  b0 <- tok_bill(c(`in` = 6500000, out = 150000), opus_p)
  expect_near(b0$bill, 29.00, tolerance = 1e-10)
  expect_near(tok_bill(Tses, fable_p)$bill / b$bill, 1.815385,
               tolerance = 1e-6)
})

test_that("TP-T03: multipliers and the double-discount guards", {
  expect_near(tok_bill(Tses, fable_p, batch = 0.5, region = 1.1)$bill, 6.49,
               tolerance = 1e-10)
  expect_near(tok_bill(Tses, fable_p, fast = 2)$bill, 23.60,
               tolerance = 1e-10)
  expect_near(tok_bill(Tses, fable_p, region = 1.1)$bill, 12.98,
               tolerance = 1e-10)
  expect_error(tok_bill(Tses, fable_p, batch = 0.5, fast = 2), "tiers are mutually exclusive")
  bp <- tok_price(p = 0.5 * fable_p, tier = "batch")
  expect_error(tok_bill(Tses, bp, batch = 0.5), "twice")
  rp <- tok_price(p = 1.1 * fable_p, region = "us")
  expect_error(tok_bill(Tses, rp, region = 1.1), "twice")
  b <- tok_bill(Tses, fable_p, batch = 0.5, region = 1.1)
  expect_near(b$m[["total"]], 0.55, tolerance = 1e-12)
})

test_that("TP-T04: fees are added, not scaled", {
  fees <- c(search = 12 * 10 / 1000, runtime = 1.5 * 0.08)
  b <- tok_bill(Tses, fable_p, fees = fees)
  expect_near(b$fees, 0.24, tolerance = 1e-10)
  expect_near(b$bill, 12.04, tolerance = 1e-10)
  expect_near(b$P, 1.810526, tolerance = 1e-6)
  expect_near(b$P_tok, 1.774436, tolerance = 1e-6)
  expect_named(b$fee_items, c("search", "runtime"))
})

test_that("TP-T05: long-prompt step, Haiku 5.5", {
  hk <- tok_price(p = haiku_p, long = list(threshold = 100000, factor = 5))
  A <- c(`in` = 100000, out = 1000)
  B <- c(`in` = 100001, out = 1000)
  C <- c(`in` = 20000, out = 1000, cr = 80001)
  expect_near(tok_bill(A, hk)$bill, 0.0105, tolerance = 1e-12)
  expect_near(tok_bill(B, hk)$bill, 0.0525005, tolerance = 1e-12)
  expect_near(tok_bill(B, hk)$bill / tok_bill(A, haiku_p)$bill, 5.0000476190,
               tolerance = 1e-7)
  expect_near(tok_bill(C, hk)$bill, 0.01650005, tolerance = 1e-12)
  expect_near(tok_bill(C, haiku_p)$bill, 0.00330001, tolerance = 1e-12)
  AB <- rbind(c(`in` = 100000, out = 1000, cw = 0, cr = 0),
              c(`in` = 100001, out = 1000, cw = 0, cr = 0))
  bAB <- tok_bill(AB, hk)
  expect_near(bAB$bill, 0.0630005, tolerance = 1e-12)
  expect_identical(bAB$n_long, 1L)
  sp <- rbind(c(`in` = 50000, out = 500), c(`in` = 50001, out = 500))
  expect_near(tok_bill(sp, hk)$bill, 0.0105001, tolerance = 1e-12)
})

test_that("TP-T06: effective prices at the two mixes", {
  ep <- function(p, mix) tok_effective_price(p, mix = mix)
  expect_near(ep(fable_p, mix_blend), 16, tolerance = 1e-10)
  expect_near(ep(opus_p, mix_blend), 8, tolerance = 1e-10)
  expect_near(ep(sonnet_p, mix_blend), 4, tolerance = 1e-10)
  expect_near(ep(haiku_p, mix_blend), 0.2, tolerance = 1e-10)
  astra <- c(`in` = 8, out = 40, cw = NA, cr = NA)
  carbon2 <- c(`in` = 4, out = 20, cw = NA, cr = 0.20)
  carbon30 <- c(`in` = 2, out = 10, cw = NA, cr = NA)
  grok <- c(`in` = 2, out = 6, cw = NA, cr = NA)
  expect_near(ep(astra, mix_blend), 16, tolerance = 1e-10)
  expect_near(ep(carbon2, mix_blend), 8, tolerance = 1e-10)
  expect_near(ep(carbon30, mix_blend), 4, tolerance = 1e-10)
  expect_near(ep(grok, mix_blend), 3, tolerance = 1e-10)
  expect_near(ep(fable_p, mix_agent), 1.72, tolerance = 1e-10)
  expect_near(ep(opus_p, mix_agent), 0.95, tolerance = 1e-10)
  expect_near(ep(sonnet_p, mix_agent), 0.475, tolerance = 1e-10)
  expect_near(ep(haiku_p, mix_agent), 0.02825, tolerance = 1e-10)
  for (p in list(astra, carbon2, carbon30, grok)) {
    expect_warning(v <- ep(p, mix_agent), "NA price")
    expect_true(is.na(v))
  }
  # Schedule data frame: one value per row.
  s <- sched8()
  expect_near(tok_effective_price(s[c(1, 5, 7), ], mix = mix_blend),
               c(16, 8, 0.2), tolerance = 1e-10)
  # KF-T2 and KF-T8: no default mix; a plan is refused.
  expect_error(tok_effective_price(fable_p), "mix")
  expect_error(tok_effective_price(tok_threepart(20, 1e7, 6),
                                   mix = mix_blend), "marginal")
})

test_that("TP-T07: cache break-even, count form and cases", {
  nstar <- c(1.277778, 1.263158, 1.256410, 2.111111, 2.052632, 2.025641)
  hstar <- c(0.217391, 0.208333, 0.204082, 0.526316, 0.512821, 0.506329)
  nmin <- c(2, 2, 2, 3, 3, 3)
  i <- 0
  for (w in c(1.25, 2)) for (r in c(0.1, 0.05, 0.025)) {
    i <- i + 1
    o <- tok_cache_breakeven(c(`in` = 1, out = 1, cw = w, cr = r))
    expect_identical(o$case, "standard")
    expect_near(o$n_star, nstar[i], tolerance = 1e-6)
    expect_near(o$reads_star, o$n_star - 1, tolerance = 1e-12)
    expect_near(o$reads_star, (w - 1) / (1 - r), tolerance = 1e-12)
    expect_near(o$n_min, nmin[i])
    expect_near(o$hit_star, hstar[i], tolerance = 1e-6)
  }
  o <- tok_cache_breakeven(fable_p, n = c(1, 2, 3, 10), hit = 0.8,
                           prefix = 1e5)
  expect_near(o$saving, c(-0.20, 0.58, 1.36, 6.82), tolerance = 1e-6)
  expect_identical(o$pays_n, c(FALSE, TRUE, TRUE, TRUE))
  expect_near(o$cost_cached, 0.216, tolerance = 1e-6)
  expect_near(o$cost_uncached, 0.8, tolerance = 1e-6)
  expect_true(o$pays_hit)
  expect_near(tok_cache_breakeven(fable_p, n = 3, prefix = 1e5,
                                   m = 0.5)$saving, 0.68, tolerance = 1e-6)
  expect_near(tok_cache_breakeven(0.55 * fable_p)$n_star,
               tok_cache_breakeven(fable_p)$n_star, tolerance = 1e-12)
  expect_near(tok_cache_breakeven(c(`in` = 1, out = 1, cw = 1,
                                     cr = 0.5))$n_star, 1)
  nv <- tok_cache_breakeven(c(`in` = 1, out = 1, cw = 1.25, cr = 1), ttl = 5)
  expect_identical(nv$case, "never")
  expect_near(nv$n_star, Inf)
  expect_near(nv$n_min, Inf)
  expect_near(nv$gap_star, 0)
  # v0.2 edge cases (prices [cal]).
  a1 <- tok_cache_breakeven(c(`in` = 1, out = 1, cw = 0.3, cr = 0.5),
                            ttl = 5)
  expect_identical(a1$case, "always")
  expect_near(a1$n_star, -0.4, tolerance = 1e-6)
  expect_near(a1$n_min, 1)
  expect_true(is.na(a1$hit_star))
  expect_near(a1$gap_star, Inf)
  ah <- tok_cache_breakeven(c(`in` = 1, out = 1, cw = 0.3, cr = 0.5),
                            hit = c(0, 0.5, 1))
  expect_near(ah$cost_cached, c(0.3, 0.4, 0.5), tolerance = 1e-6)
  expect_near(ah$cost_uncached, 1, tolerance = 1e-6)
  expect_true(all(ah$pays_hit))
  a2 <- tok_cache_breakeven(c(`in` = 1, out = 1, cw = 0.5, cr = 0.5))
  expect_identical(a2$case, "always")
  expect_near(a2$n_star, 0)
  expect_near(a2$n_min, 1)
  s1 <- tok_cache_breakeven(c(`in` = 1, out = 1, cw = 0.8, cr = 0.1),
                            ttl = 5)
  expect_identical(s1$case, "standard")
  expect_near(s1$n_star, 0.777778, tolerance = 1e-6)
  expect_near(s1$n_min, 1)
  expect_near(s1$hit_star, -0.285714, tolerance = 1e-6)
  expect_near(s1$gap_star, Inf)
  # Errors: NA cache price; p_cw < p_in <= p_cr.
  expect_error(tok_cache_breakeven(c(`in` = 1, out = 1)), "NA")
  expect_error(tok_cache_breakeven(c(`in` = 1, out = 1, cw = 0.5, cr = 1)),
               "Unsupported")
})

test_that("TP-T08: hit-rate form, sliding and fixed lifetimes", {
  p5 <- c(`in` = 1, out = 1, cw = 1.25, cr = 0.1)
  p60 <- c(`in` = 1, out = 1, cw = 2, cr = 0.1)
  g <- c(2, 10, 30, 90, 120)
  s5 <- tok_cache_breakeven(p5, ttl = 5, mean_gap = g)
  s60 <- tok_cache_breakeven(p60, ttl = 60, mean_gap = g)
  expect_near(s5$gap_star, 20.3980, tolerance = 1e-4)
  expect_near(s60$gap_star, 80.2982, tolerance = 1e-4)
  expect_near(s5$cost_cached, c(0.1944, 0.7975, 1.0735, 1.1879, 1.2031),
               tolerance = 1e-4)
  expect_near(s60$cost_cached, c(0.1000, 0.1047, 0.3571, 1.0755, 1.2524),
               tolerance = 1e-4)
  # Indifference of the two lifetimes at a mean gap of 109.5417 minutes.
  gi <- 109.5417
  expect_near(tok_cache_breakeven(p5, ttl = 5, mean_gap = gi)$cost_cached,
               tok_cache_breakeven(p60, ttl = 60, mean_gap = gi)$cost_cached,
               tolerance = 1e-4)
  f5 <- tok_cache_breakeven(p5, ttl = 5, mean_gap = g, lifetime = "fixed")
  f60 <- tok_cache_breakeven(p60, ttl = 60, mean_gap = g, lifetime = "fixed")
  expect_near(f5$gap_star, 18, tolerance = 1e-4)
  expect_near(f60$gap_star, 54, tolerance = 1e-4)
  expect_near(f5$hit, c(0.7143, 0.3333, 0.1429, 0.0526, 0.0400),
               tolerance = 1e-4)
  expect_near(f60$hit, c(0.9677, 0.8571, 0.6667, 0.4000, 0.3333),
               tolerance = 1e-4)
  expect_near(f5$cost_cached, c(0.4286, 0.8667, 1.0857, 1.1895, 1.2040),
               tolerance = 1e-4)
  expect_near(f60$cost_cached, c(0.1613, 0.3714, 0.7333, 1.2400, 1.3667),
               tolerance = 1e-4)
  expect_identical(f5$lifetime, "fixed")
  expect_error(tok_cache_breakeven(p5, mean_gap = 10), "ttl")
  expect_error(tok_cache_breakeven(p5, ttl = 5, lifetime = "other"),
               "lifetime")
})

test_that("TP-T08: event simulation of both lifetimes [sim]", {
  sim_cache <- function(gaps, ttl, lifetime) {
    t <- cumsum(gaps)
    expiry <- -Inf
    hit <- logical(length(t))
    for (i in seq_along(t)) {
      if (t[i] <= expiry) {
        hit[i] <- TRUE
        if (lifetime == "sliding") expiry <- t[i] + ttl
      } else {
        expiry <- t[i] + ttl
      }
    }
    mean(hit)
  }
  set.seed(12)
  gaps <- stats::rexp(4e5, 1 / 10)
  hf <- sim_cache(gaps, 5, "fixed")
  hs <- sim_cache(gaps, 5, "sliding")
  p5 <- c(`in` = 1, out = 1, cw = 1.25, cr = 0.1)
  expect_near(hf, 0.3337, tolerance = 1e-4)
  expect_near(hs, 0.3938, tolerance = 1e-4)
  expect_lt(abs(hf - tok_cache_breakeven(p5, ttl = 5, mean_gap = 10,
                                         lifetime = "fixed")$hit), 0.002)
  expect_lt(abs(hs - tok_cache_breakeven(p5, ttl = 5, mean_gap = 10)$hit),
            0.002)
})

test_that("TP-T09: batch saving and its return object", {
  carbon <- c(`in` = 4, out = 20, cw = NA, cr = NA)
  Tb <- c(`in` = 2e6, out = 5e5)
  b1 <- tok_batch_saving(Tb, carbon, batch = 0.5)
  expect_s3_class(b1, "tok_batch")
  expect_near(unlist(b1[c("saving", "share_of_cost", "bill_standard",
                           "bill_batch", "c_b", "c_total")]),
               c(saving = 9, share_of_cost = 0.5, bill_standard = 18,
                 bill_batch = 9, c_b = 18, c_total = 18), tolerance = 1e-10)
  b2 <- tok_batch_saving(Tb, carbon, batch = 0.5, share = 0.4)
  expect_near(unlist(b2[c("saving", "share_of_cost", "bill_standard",
                           "bill_batch", "c_b", "c_total")]),
               c(saving = 3.6, share_of_cost = 0.2, bill_standard = 18,
                 bill_batch = 14.4, c_b = 7.2, c_total = 18),
               tolerance = 1e-10)
  expect_error(tok_batch_saving(Tb, carbon), "required")
  # A posted batch row gives the same saving when it is uniform.
  brow <- tok_price(p = c(`in` = 2, out = 10), tier = "batch")
  expect_near(tok_batch_saving(Tb, carbon, batch = brow)$saving, 9,
               tolerance = 1e-10)
  expect_identical(tok_batch_saving(Tb, carbon, batch = brow)$batch,
                   "posted row")
  expect_error(tok_batch_saving(Tb, brow, batch = 0.5), "standard")
})

test_that("TP-T10: three-part tariff and hard cap", {
  tp <- tok_threepart(100, 2e7, 8, T = c(1e7, 2e7, 2.5e7))
  expect_near(tp$bill$bill, c(100, 100, 140), tolerance = 1e-10)
  expect_near(tp$bill$marginal, c(0, 8, 8))
  expect_near(tp$bill$average, c(10, 5, 5.6), tolerance = 1e-10)
  hc <- tok_threepart(100, 2e7, Inf, T = c(2e7, 2.5e7))
  expect_near(hc$bill$bill, c(100, Inf))
  expect_false(anyNA(hc$bill$bill))
  expect_identical(hc$bill$feasible, c(TRUE, FALSE))
  # T = 0 and unknown allowance.
  expect_near(tok_threepart(100, 2e7, 8, T = 0)$bill$average, Inf)
  expect_true(is.na(tok_threepart(0, 2e7, 8, T = 0)$bill$average))
  un <- tok_threepart(20, allowance = NA, T = c(1e6, 1e9))
  expect_near(un$bill$bill, c(20, 20))
  expect_true(all(is.na(un$bill$marginal)))
  expect_false(is.na(un$note))
})

test_that("TP-T11: subscription break-even, every case", {
  syn <- list(c(20, 1e7, 6, 4), c(20, 1e7, 3, 4), c(50, 1e7, 3, 4),
              c(50, 1e7, 6, 4), c(20, 1e7, Inf, 4), c(40, 1e7, 6, 4),
              c(20, Inf, 6, 4))
  case <- c("interval", "above", "above_allowance", "never", "interval",
            "never", "above")
  lo <- c(5e6, 5e6, 2e7, NA, 5e6, NA, 5e6)
  hi <- c(2e7, Inf, Inf, NA, 1e7, NA, Inf)
  wa <- c(TRUE, TRUE, FALSE, NA, TRUE, NA, TRUE)
  hinc <- c(FALSE, FALSE, FALSE, NA, TRUE, NA, FALSE)
  for (i in seq_along(syn)) {
    s <- syn[[i]]
    o <- tok_subscription_breakeven(tok_threepart(s[1], s[2], s[3]), P = s[4])
    expect_s3_class(o, "tok_breakeven")
    expect_identical(o$case, case[i])
    expect_near(o$T_lo / 1e6, lo[i] / 1e6, tolerance = 1e-4)
    expect_near(o$T_hi / 1e6, hi[i] / 1e6, tolerance = 1e-4)
    expect_identical(o$within_allowance, wa[i])
    expect_identical(o$hi_inclusive, hinc[i])
  }
  # Both bills at T_hi of the first case: 80 and 80.
  tp <- tok_threepart(20, 1e7, 6, T = 2e7)
  expect_near(tp$bill$bill, 80, tolerance = 1e-10)
  expect_near(4 * 2e7 / 1e6, 80)
  # Real fees [P] with unknown allowances; T_lo in 10^6 tokens per month.
  real <- list(list(20, sonnet_p), list(100, opus_p), list(200, fable_p))
  blend <- c(5.0000, 12.5000, 12.5000)
  agent <- c(42.1053, 105.2632, 116.2791)
  for (i in 1:3) {
    pl <- tok_threepart(real[[i]][[1]], allowance = NA)
    ob <- tok_subscription_breakeven(
      pl, P = tok_effective_price(real[[i]][[2]], mix = mix_blend))
    oa <- tok_subscription_breakeven(
      pl, P = tok_effective_price(real[[i]][[2]], mix = mix_agent))
    expect_near(ob$T_lo / 1e6, blend[i], tolerance = 1e-4)
    expect_near(oa$T_lo / 1e6, agent[i], tolerance = 1e-4)
    expect_identical(ob$case, "allowance_unknown")
    expect_true(is.na(ob$within_allowance))
    expect_true(is.na(ob$T_hi))
  }
  # Knife edge fee = P * A with overage < P: within_allowance FALSE (N-T2).
  ke <- tok_subscription_breakeven(tok_threepart(40, 1e7, 3), P = 4)
  expect_identical(ke$case, "above_allowance")
  expect_near(ke$T_lo, 1e7)
  expect_false(ke$within_allowance)
})

test_that("TP-T12: menu with fixed usage", {
  menu <- list(tok_threepart(20, 1e7, Inf, name = "Pro"),
               tok_threepart(100, 5e7, Inf, name = "Max"),
               tok_threepart(200, 1e8, Inf, name = "Ultra"))
  m <- tok_menu(menu, T = c(3e6, 8e6, 3e7, 8e7, 1.2e8), P = 4)
  expect_s3_class(m, "tok_menu")
  expect_identical(m$choice$plan, c("metered", "Pro", "Max", "Ultra",
                                    "metered"))
  expect_near(m$choice$bill, c(12, 20, 100, 200, 480), tolerance = 1e-10)
  # No feasible plan.
  m0 <- tok_menu(menu, T = 2e8)
  expect_true(is.na(m0$choice$plan))
  expect_near(m0$choice$bill, Inf)
  # Data-frame menu gives the same result.
  df <- data.frame(plan = c("Pro", "Max", "Ultra"), fee = c(20, 100, 200),
                   allowance = c(1e7, 5e7, 1e8), overage = Inf)
  expect_identical(tok_menu(df, T = c(3e6, 8e6, 3e7, 8e7, 1.2e8),
                            P = 4)$choice$plan, m$choice$plan)
})

test_that("TP-T13: menu with linear demand; P-T11", {
  menu <- data.frame(plan = c("Pro", "Max", "Ultra"), fee = c(20, 100, 200),
                     allowance = c(1e7, 5e7, 1e8), overage = Inf)
  types <- data.frame(T_sat = c(5e6, 2e7, 6e7, 1.5e8), p_max = 10)
  m <- tok_menu(menu, types = types, P = 4, cost = 1, demand = "linear")
  ch <- m$choice
  expect_identical(ch$plan, c("metered", "Pro", "Max", "Ultra"))
  expect_near(ch$T, c(3e6, 1e7, 5e7, 1e8), tolerance = 1e-4)
  expect_near(ch$bill, c(12, 20, 100, 200), tolerance = 1e-4)
  expect_near(ch$surplus, c(9, 55, 191.6667, 466.6667), tolerance = 1e-4)
  expect_near(ch$profit, c(9, 10, 50, 100), tolerance = 1e-4)
  # P-T11(a): the closed form against a grid search of 240,001 points.
  full <- rbind(data.frame(plan = "metered", fee = 0, allowance = 0,
                           overage = 4), menu)
  for (i in seq_len(nrow(types))) {
    ts <- types$T_sat[i]
    grid <- seq(0, 1.2 * ts, length.out = 240001)
    best <- max(vapply(seq_len(nrow(full)), function(j) {
      max(.tok_V(grid, ts, 10) -
            .tok_tp_bill(grid, full$fee[j], full$allowance[j],
                         full$overage[j]))
    }, numeric(1)))
    expect_gte(ch$surplus[i], best - 1e-9)
    expect_lt(ch$surplus[i] - best, 1e-3)
  }
  # P-T11(b): chosen T non-decreasing on 300 types with the same p_max.
  g <- data.frame(T_sat = seq(1e6, 3e8, by = 1e6), p_max = 10)
  Tch <- tok_menu(menu, types = g, P = 4, demand = "linear")$choice$T
  expect_true(all(diff(Tch) >= 0))
  # "none" when every surplus is negative.
  hi_fee <- data.frame(plan = "big", fee = 1e4, allowance = 1e7,
                       overage = Inf)
  n0 <- tok_menu(hi_fee, types = data.frame(T_sat = 1e6, p_max = 1),
                 demand = "linear")
  expect_identical(n0$choice$plan, "none")
  expect_near(n0$choice$T, 0)
})

test_that("TP-T14: tokenizer drift and the price of a text unit", {
  d1 <- tok_drift(m_tok = 1.3, p_new = 5, p_ref = 5)
  expect_near(d1$text_change, 0.30, tolerance = 1e-6)
  expect_near(d1$dlog_text, 0.262364, tolerance = 1e-6)
  d2 <- tok_drift(m_tok = 1.3, p_new = 4, p_ref = 5)
  expect_near(d2$list_change, -0.20, tolerance = 1e-6)
  expect_near(d2$text_change, 0.04, tolerance = 1e-6)
  expect_near(d2$dlog_text, 0.039221, tolerance = 1e-6)
  d3 <- tok_drift(m_tok = 1, p_new = 4, p_ref = 5)
  expect_near(c(d3$list_change, d3$text_change), c(-0.2, -0.2),
               tolerance = 1e-6)
  expect_near(c(d3$dlog_list, d3$dlog_text), c(-0.223144, -0.223144),
               tolerance = 1e-6)
  expect_true(is.na(d1$se))
  # By type, from price vectors.
  dv <- tok_drift(m_tok = 1.3, p_new = c(`in` = 4, out = 20),
                  p_ref = c(`in` = 5, out = 25))
  expect_near(dv$text_change, c(`in` = 0.04, out = 0.04), tolerance = 1e-12)
  expect_error(tok_drift(m_tok = 1.3, tokens_new = 1:3, tokens_ref = 1:3),
               "not both")
})

test_that("TP-T15: simulator, truth and the random-number state", {
  set.seed(1)
  s0 <- get(".Random.seed", envir = globalenv())
  sim <- tok_sim(20000, "sessions", seed = 20261202)
  expect_identical(get(".Random.seed", envir = globalenv()), s0)
  expect_s3_class(sim, "tok_sim")
  expect_named(sim$data, c("session", "uses", "in", "out", "cw", "cr"))
  tr <- tok_truth(sim, price = fable_p)
  expect_named(tr, c("design", "ET", "Ebill", "P", "hit", "mean_uses",
                     "Esaving", "n_star", "pays"))
  expect_near(unname(tr$ET), c(9582.160, 4497.908, 55085.111, 220340.442),
               tolerance = 1e-3)
  expect_near(tr$Ebill, 0.851493, tolerance = 1e-6)
  expect_near(tr$P, 2.941196, tolerance = 1e-6)
  expect_near(tr$hit, 0.8)
  expect_near(tr$Esaving, 1.608485, tolerance = 1e-6)
  expect_true(tr$pays)
  b <- tok_bill(sim$data, fable_p, by_request = TRUE)
  bills <- b$by_request$token_cost
  se <- stats::sd(bills) / sqrt(length(bills))
  expect_near(mean(bills), 0.842794, tolerance = 1e-6)
  expect_near(se, 0.004026, tolerance = 1e-6)
  expect_lt(abs(mean(bills) - tr$Ebill) / se, 4)
  expect_near(b$P, 2.958472, tolerance = 1e-6)
  expect_lt(abs(b$P / tr$P - 1), 0.02)
  hit_sim <- b$tokens[["cr"]] / (b$tokens[["cw"]] + b$tokens[["cr"]])
  expect_near(hit_sim, 0.7995, tolerance = 1e-4)
  expect_lt(abs(hit_sim - tr$hit), 0.01)
  # P-T5: mean_reuse = 0.2 does not pay.
  t0 <- tok_truth(list(design = "sessions", par = list(mean_reuse = 0.2)),
                  price = fable_p)
  expect_false(t0$pays)
  expect_near(t0$Esaving, -0.024237, tolerance = 1e-6)
  # Corpus design.
  co <- tok_sim(5000, "corpus", seed = 7)
  expect_named(co$data, c("doc", "tokens_ref", "tokens_new"))
  dr <- tok_drift(tokens_new = co$data$tokens_new,
                  tokens_ref = co$data$tokens_ref)
  expect_near(dr$m_tok, 1.29961, tolerance = 1e-5)
  expect_near(dr$se, 0.00242, tolerance = 1e-5)
  expect_lt(abs(dr$m_tok - tok_truth(co)$m_tok) / dr$se, 4)
  expect_named(tok_truth(co), c("design", "m_tok"))
  # Subscribers design.
  su <- tok_sim(1e5, "subscribers", seed = 8)
  expect_named(su$data, c("subscriber", "T"))
  plan <- tok_threepart(20, 1e7, 6)
  ts <- tok_truth(su, plan = plan, P = 4)
  expect_named(ts, c("design", "share_cheaper", "case", "T_lo", "T_hi"))
  expect_near(ts$share_cheaper, 0.46299, tolerance = 1e-5)
  sim_share <- mean(su$data$T > ts$T_lo & su$data$T < ts$T_hi)
  expect_near(sim_share, 0.46235, tolerance = 1e-5)
  expect_lt(abs(sim_share - ts$share_cheaper), 0.01)
  expect_identical(get(".Random.seed", envir = globalenv()), s0)
})

test_that("seed convention: seed = NULL uses and advances the stream", {
  set.seed(20261202)
  a <- tok_sim(50, "sessions")
  b <- tok_sim(50, "sessions", seed = 20261202)
  expect_identical(a$data, b$data)
  set.seed(3)
  s0 <- get(".Random.seed", envir = globalenv())
  tok_sim(5, "subscribers")
  expect_false(identical(get(".Random.seed", envir = globalenv()), s0))
  expect_error(tok_sim(5, "sessions", par = list(bogus = 1)), "Unknown")
  expect_error(tok_sim(0, "sessions"), "'n'")
})

test_that("TP-T16: invariances", {
  b <- tok_bill(Tses, fable_p)
  expect_near(tok_bill(7 * Tses, fable_p)$P, b$P, tolerance = 1e-10)
  expect_near(tok_bill(Tses, 3 * fable_p)$bill, 3 * b$bill, tolerance = 1e-10)
  hk <- tok_price(p = haiku_p, long = list(threshold = 100000, factor = 5))
  AB <- rbind(c(`in` = 100000, out = 1000, cw = 0, cr = 0),
              c(`in` = 100001, out = 1000, cw = 0, cr = 0))
  expect_near(tok_bill(AB[2:1, ], hk)$bill, tok_bill(AB, hk)$bill,
               tolerance = 1e-10)
  pa <- tok_effective_price(fable_p, mix = mix_agent)
  expect_true(0.2 <= pa && pa <= 40)
  expect_near(tok_effective_price(fable_p, mix = Tses), b$P_tok,
               tolerance = 1e-10)
})

test_that("TP-T17: schedule schema, validation and lookup", {
  S8 <- sched8()
  expect_identical(ncol(S8), 26L)
  v <- .tok_validate_schedule(S8)
  expect_true(all(v[pass_rules]))
  expect_false(v[["V12_warning"]])
  expect_false(v[["V14_warning"]])
  f60 <- tok_price(schedule = S8, model = "Fable 5.2", cache_ttl = 60)
  expect_near(unname(f60$p), c(8, 40, 16, 0.20), tolerance = 1e-10)
  expect_message(f5 <- tok_price(schedule = S8, model = "Fable 5.2"),
                 "shortest")
  expect_near(unname(f5$p), c(8, 40, 10, 0.20), tolerance = 1e-10)
  expect_near(f5$cache_ttl, 5)
  expect_identical(f5$date, as.Date("2026-12-02"))
  expect_warning(hk <- tok_price(schedule = S8, model = "Haiku 5.5"), "request rule")
  expect_near(hk$long$threshold, 100000)
  expect_near(unname(hk$long$p), c(0.5, 2.5, 0.625, 0.05), tolerance = 1e-10)
  # Lookup by model_id gives the same row.
  expect_near(tok_price(schedule = S8, model = "anthropic/opus-5.5")$p,
               c(`in` = 4, out = 20, cw = 5, cr = 0.2), tolerance = 1e-10)
  expect_error(tok_price(schedule = S8, model = "Nonexistent 1"),
               "0 base rows in force on 2026-12-02")
  S8b <- S8
  S8b$valid_from[1] <- as.Date("2026-11-01")
  S8b$valid_to[1] <- as.Date("2026-10-01")
  expect_false(.tok_validate_schedule(S8b)[["V5"]])
  # Marginal band rule: not implemented.
  S8m <- S8
  S8m$band_rule[8] <- "marginal"
  expect_error(tok_price(schedule = S8m, model = "Haiku 5.5"), "marginal")
  # Grade S warns.
  S8s <- S8
  S8s$grade[5] <- "S"
  expect_warning(tok_price(schedule = S8s, model = "Opus 5.5"), "grade S")
})

test_that("TP-T18: snapshot rule and band contiguity", {
  S2 <- sched8(acc_opus = "2026-12-01")
  v <- .tok_validate_schedule(S2)
  expect_true(all(v[pass_rules]))
  op <- tok_price(schedule = S2, model = "Opus 5.5")
  expect_identical(op$date, as.Date("2026-12-02"))
  expect_near(unname(op$p), c(4, 20, 5, 0.20), tolerance = 1e-10)
  # The v0.1 rule (end = access_date, default date = latest access_date)
  # finds no Opus base row: the audit's failure.
  d01 <- max(S2$access_date)
  end01 <- ifelse(is.na(S2$valid_to), S2$access_date, S2$valid_to)
  in01 <- S2$model == "Opus 5.5" & S2$tier == "standard" & end01 >= d01 &
    end01 <= d01
  expect_identical(sum(in01), 0L)
  expect_near(unname(tok_price(schedule = S2, model = "Opus 5.5",
                                date = "2026-12-01")$p),
               c(4, 20, 5, 0.20), tolerance = 1e-10)
  expect_error(suppressMessages(tok_price(schedule = S2, model = "Fable 5.2",
                                          date = "2026-12-01")),
               "0 base rows in force on 2026-12-01")
  expect_error(tok_price(schedule = S2, model = "Opus 5.5",
                         date = "2026-12-03"),
               "0 base rows in force on 2026-12-03")
  S2c <- S2
  S2c$access_date[5] <- as.Date("2026-12-03")
  expect_false(.tok_validate_schedule(S2c)[["V13"]])
  S2d <- S2
  S2d$access_date[5:6] <- as.Date("2026-11-10")
  expect_true(.tok_validate_schedule(S2d)[["V14_warning"]])
  # Synthetic model "Test 1" [cal].
  gap <- rbind(
    tok_row("Test 1", "standard", "global", 0, 199999, 5, 1, 5, 1.25, 0.1,
            provider = "Synthetic"),
    tok_row("Test 1", "standard", "global", 200001, Inf, 5, 2, 10, 1.25, 0.1,
            provider = "Synthetic"))
  con <- gap
  con$prompt_min[2] <- 200000
  expect_false(.tok_validate_schedule(gap)[["V4"]])
  expect_true(.tok_validate_schedule(con)[["V4"]])
  expect_warning(tl <- tok_price(schedule = con, model = "Test 1"), "request rule")
  expect_near(tl$long$threshold, 199999)
  bills <- vapply(c(199999, 199999.5, 200000), function(x) {
    tok_bill(c(`in` = x), tl)$bill
  }, numeric(1))
  expect_near(bills, c(0.1999990, 0.3999990, 0.4000000), tolerance = 1e-10)
  # N-T1: an announced valid_to after the snapshot is cut at the snapshot.
  S2e <- S2
  S2e$valid_to[5] <- as.Date("2026-12-31")
  S2e$valid_from[5] <- as.Date("2026-06-01")
  expect_error(tok_price(schedule = S2e, model = "Opus 5.5",
                         date = "2026-12-15"), "0 base rows")
})

## ---- propositions --------------------------------------------------------

test_that("P-T1: bill identity", {
  b <- tok_bill(Tses, fable_p, fees = c(a = 0.5))
  expect_near(sum(b$by_type) + b$fees, b$bill, tolerance = 1e-12)
  rq <- rbind(c(`in` = 1e5, out = 2e4, cw = 5e4, cr = 3e5),
              c(`in` = 3e4, out = 1e4, cw = 0, cr = 9e5))
  expect_near(tok_bill(rq, fable_p)$bill, tok_bill(colSums(rq), fable_p)$bill,
               tolerance = 1e-12)
  expect_near(tok_bill(Tses, fable_p, region = 1.3)$token_cost,
               1.3 * tok_bill(Tses, fable_p)$token_cost, tolerance = 1e-12)
  expect_near(tok_bill(2 * Tses, fable_p)$token_cost,
               2 * tok_bill(Tses, fable_p)$token_cost, tolerance = 1e-12)
  z <- tok_bill(c(`in` = 0, out = 0), fable_p, fees = 1)
  expect_near(z$bill, 1)
  expect_true(is.na(z$P) && is.na(z$P_tok))
  expect_error(tok_bill(c(cw = 10, `in` = 1, out = 1),
                        c(`in` = 1, out = 2)), "cw")
  expect_near(tok_bill(c(`in` = 1e6, out = 0, cw = 0),
                        c(`in` = 1, out = 2))$bill, 1)
})

test_that("P-T2: effective price is a weighted mean of the m * p_k", {
  for (mx in list(mix_blend, mix_agent, Tses)) {
    P <- tok_effective_price(fable_p, mix = mx, region = 1.1)
    pos <- names(mx)[mx > 0]
    expect_true(P >= 1.1 * min(fable_p[pos]) - 1e-12)
    expect_true(P <= 1.1 * max(fable_p[pos]) + 1e-12)
    expect_near(tok_effective_price(fable_p, mix = 5 * mx),
                 tok_effective_price(fable_p, mix = mx), tolerance = 1e-12)
    expect_near(tok_effective_price(2 * fable_p, mix = mx),
                 2 * tok_effective_price(fable_p, mix = mx), tolerance = 1e-12)
  }
  expect_near(max(fable_p) / min(fable_p), 200)
  expect_near(max(opus_p) / min(opus_p), 100)
})

test_that("P-T3: count form, three equivalent statements", {
  p <- c(`in` = 1, out = 1, cw = 1.25, cr = 0.1)
  o <- tok_cache_breakeven(p, n = seq(1, 5, by = 0.25))
  ns <- o$n_star
  expect_identical(o$pays_n, o$n > ns)
  expect_identical(o$pays_n, (o$n - 1) > o$reads_star)
  expect_identical(o$pays_n, (o$n - 1) / o$n > o$hit_star)
  expect_near(tok_cache_breakeven(3 * p)$n_star, ns, tolerance = 1e-12)
  expect_near(tok_cache_breakeven(p, m = 0.3)$n_star, ns)
  expect_near(tok_cache_breakeven(p, n = 3, m = 0.3)$saving,
               0.3 * tok_cache_breakeven(p, n = 3)$saving, tolerance = 1e-12)
})

test_that("P-T4: hit-rate form", {
  p <- c(`in` = 1, out = 1, cw = 2, cr = 0.1)
  h <- seq(0, 1, by = 0.01)
  o <- tok_cache_breakeven(p, hit = h)
  expect_identical(o$pays_hit, h > o$hit_star)
  expect_near(o$hit_star, 1 - 1 / o$n_star, tolerance = 1e-12)
  g <- c(10, 50, 79, 81, 200)
  for (lt in c("sliding", "fixed")) {
    og <- tok_cache_breakeven(p, ttl = 60, mean_gap = g, lifetime = lt)
    expect_identical(og$pays_hit, g < og$gap_star)
  }
  nv <- tok_cache_breakeven(c(`in` = 1, out = 1, cw = 1.25, cr = 1), hit = h)
  expect_false(any(nv$pays_hit))
})

test_that("P-T6: long-prompt step is discontinuous and not additive", {
  hk <- tok_price(p = haiku_p, long = list(threshold = 100000, factor = 5))
  below <- tok_bill(c(`in` = 100000, out = 1000), hk)$bill
  above <- tok_bill(c(`in` = 100000 + 1e-6, out = 1000), hk)$bill
  expect_near(above - below, 4 * below, tolerance = 1e-9)
  two <- rbind(c(`in` = 60000, out = 500), c(`in` = 60000, out = 500))
  expect_lt(tok_bill(two, hk)$bill, tok_bill(colSums(two), hk)$bill)
  # Factor by type.
  hv <- tok_price(p = haiku_p, long = list(threshold = 1e5,
                                           factor = c(`in` = 5, out = 5,
                                                      cw = 5, cr = 5)))
  expect_near(hv$long$p, hk$long$p)
})

test_that("P-T7: batch saving share lies in [0, 1 - batch]", {
  rq <- rbind(c(`in` = 1e6, out = 1e5), c(`in` = 2e5, out = 3e5),
              c(`in` = 5e5, out = 0))
  pr <- c(`in` = 4, out = 20)
  for (sel in list(c(TRUE, FALSE, TRUE), c(FALSE, FALSE, FALSE), 2L)) {
    o <- tok_batch_saving(rq, pr, batch = 0.4, batchable = sel)
    expect_near(o$share_of_cost, 0.6 * o$c_b / o$c_total, tolerance = 1e-12)
    expect_true(o$share_of_cost >= 0 && o$share_of_cost <= 0.6 + 1e-12)
  }
  expect_error(tok_batch_saving(rq, pr, batch = 0.4, batchable = TRUE,
                                share = 0.5), "not both")
})

test_that("P-T8: three-part tariff is convex with a decreasing average", {
  Tg <- seq(0, 6e7, by = 1e5)
  b <- tok_threepart(100, 2e7, 8, T = Tg)$bill$bill
  d1 <- diff(b)
  expect_true(all(d1 >= -1e-12))
  expect_true(all(diff(d1) >= -1e-9))
  expect_lt(max(abs(d1)), 8 * 1e5 / 1e6 + 1e-9)
  Tin <- seq(1e6, 2e7, by = 1e6)
  av <- tok_threepart(100, 2e7, 8, T = Tin)$bill$average
  expect_true(all(diff(av) < 0))
  hc <- tok_threepart(100, 2e7, Inf, T = c(2e7, 2e7 + 1))$bill$bill
  expect_near(hc, c(100, Inf))
})

test_that("P-T9: case table is exact on a grid", {
  Tg <- seq(0, 6e7, by = 2.5e5)
  syn <- list(c(20, 1e7, 6, 4), c(20, 1e7, 3, 4), c(50, 1e7, 3, 4),
              c(50, 1e7, 6, 4), c(20, 1e7, Inf, 4), c(40, 1e7, 6, 4),
              c(20, Inf, 6, 4))
  for (s in syn) {
    o <- tok_subscription_breakeven(tok_threepart(s[1], s[2], s[3]),
                                    P = s[4], T = Tg)
    inside <- if (o$case == "never") rep(FALSE, length(Tg)) else
      Tg > o$T_lo & (Tg < o$T_hi | (isTRUE(o$hi_inclusive) & Tg == o$T_hi))
    expect_identical(o$cheaper, inside)
  }
})

test_that("P-T10: fixed-usage menu is the lower envelope", {
  menu <- list(tok_threepart(20, 1e7, 6, name = "A"),
               tok_threepart(60, 4e7, 2, name = "B"))
  Tg <- seq(0, 1e8, by = 5e5)
  m <- tok_menu(menu, T = Tg, P = 4)
  env <- pmin(4 * Tg / 1e6, .tok_tp_bill(Tg, 20, 1e7, 6),
              .tok_tp_bill(Tg, 60, 4e7, 2))
  expect_near(m$choice$bill, env, tolerance = 1e-12)
  expect_true(all(diff(m$choice$bill) >= -1e-12))
  # Ties: lowest fee first (metered and A both cost 20 at 5e6 tokens).
  expect_identical(tok_menu(menu, T = 5e6, P = 4)$choice$plan, "metered")
})

test_that("P-T12: drift raises the text price by m_tok", {
  d <- tok_drift(m_tok = 1.25, p_new = 8, p_ref = 8)
  expect_near(d$text_change, 0.25, tolerance = 1e-12)
  expect_near(d$dlog_text - d$dlog_list, log(1.25), tolerance = 1e-12)
  b_ref <- tok_bill(c(`in` = 1e6, out = 2e5), c(`in` = 8, out = 40))
  b_new <- tok_bill(1.25 * c(`in` = 1e6, out = 2e5), c(`in` = 8, out = 40))
  expect_near(b_new$bill / b_ref$bill, 1.25, tolerance = 1e-12)
  expect_near(tok_bill(c(`in` = 1e6, out = 2e5), c(`in` = 8, out = 40),
                        drift = 1.25)$bill, b_new$bill, tolerance = 1e-12)
})

## ---- input validation and printing ----------------------------------------

test_that("tok_price validates its inputs (KF-T1, U8)", {
  expect_error(tok_price(p = 8), "named")
  expect_error(tok_price(p = c(8, 40)), "named")
  expect_error(tok_price(p = c(`in` = 8)), "named")
  expect_error(tok_price(p = c(`in` = 0, out = 40)), "> 0")
  expect_error(tok_price(p = c(`in` = 8, out = 40, cw = -1)), ">= 0")
  expect_error(tok_price(), "exactly one")
  expect_error(tok_price(p = fable_p, p_in = 8, p_out = 40), "exactly one")
  expect_error(tok_price(p = fable_p, tier = "gold"), "tier")
  pm <- tok_price(p_in = 8, p_out = 40, cw_mult = 1.25)
  expect_near(unname(pm$p), c(8, 40, 10, NA))
  expect_error(tok_price(p = fable_p, long = list(threshold = 1)), "long")
  expect_error(tok_bill(c(1, 2), fable_p), "named")
  expect_error(tok_bill(c(`in` = -1), fable_p), "non-negative")
  expect_error(tok_bill(Tses, fable_p, batch = 0), "batch")
  expect_error(tok_bill(Tses, fable_p, fast = 0.5), "fast")
})

test_that("print and summary methods run", {
  hk <- tok_price(p = haiku_p, long = list(threshold = 1e5, factor = 5))
  expect_output(print(hk), "<tok_price> USD")
  b <- tok_bill(Tses, fable_p)
  expect_output(print(b), "<tok_bill> 1 request")
  expect_output(print(summary(b)), "Bill by token type")
  expect_output(print(b), "cost by type \\(USD\\): in 1.6 \\| out 6")
  # No partial match of `hit` on `hit_star` when only `n` is given.
  out_n <- capture.output(print(tok_cache_breakeven(fable_p, n = 2)))
  expect_false(any(grepl("hit:", out_n)))
  expect_output(print(tok_cache_breakeven(fable_p, n = 2, ttl = 5,
                                          mean_gap = 3)), "<tok_cache> case")
  expect_output(print(tok_batch_saving(Tses, fable_p, batch = 0.5)),
                "<tok_batch> batch")
  expect_output(print(tok_threepart(20, NA, T = 1e6)),
                "note: Allowance unknown")
  expect_output(print(tok_subscription_breakeven(tok_threepart(20, NA),
                                                 P = 4)),
                "<tok_breakeven> case: allowance_unknown")
  expect_output(print(tok_menu(list(tok_threepart(20, 1e7)), T = 1e6, P = 4)),
                "<tok_menu> demand")
  expect_output(print(tok_drift(m_tok = 1.3, p_new = 4, p_ref = 5)),
                "<tok_drift> m_tok")
  expect_output(print(tok_sim(5, "sessions", seed = 1)), "<tok_sim> design")
})

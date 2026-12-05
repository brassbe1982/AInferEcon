# Tests of the idx_ layer against IDX v1.0 (frozen 3 Dec 2026): test points TP-I01 to TP-I16
# (section 7) and the directly checkable propositions (section 6). Expected values come from the
# appendix reference code of the spec (B.2, B.4, B.6). Labels: simulator inputs and outputs [sim];
# toy panels [cal]; list prices of TP-I02 and TP-I13 (a), (b) are data, grade P.

## ---- helpers --------------------------------------------------------------------------------------
expect_close <- function(object, expected, tol) {
  d <- max(abs(as.numeric(object) - as.numeric(expected)))
  expect_true(is.finite(d) && d <= tol,
              info = sprintf("max abs difference %.3g exceeds %.3g", d, tol))
}

seeded <- function(seed, expr) {
  genv <- globalenv()
  had <- exists(".Random.seed", envir = genv, inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = genv, inherits = FALSE) else NULL
  on.exit(if (had) assign(".Random.seed", old, envir = genv) else
    if (exists(".Random.seed", envir = genv, inherits = FALSE)) rm(".Random.seed", envir = genv))
  set.seed(seed)
  expr
}

cache <- new.env()
cached <- function(key, expr) {
  if (!exists(key, envir = cache, inherits = FALSE)) assign(key, expr, envir = cache)
  get(key, envir = cache)
}
sim_default <- function() cached("d", idx_sim())
sim_noisy <- function() cached("dn", idx_sim(list(sd_e = 0.30, sd_v = 0.05), seed = 20261202))
idx_noisy <- function() cached("in", list(
  mm = idx_matched(sim_noisy()), hp = idx_hedonic(sim_noisy()),
  ha = idx_hedonic(sim_noisy(), window = "adjacent"), ht = idx_hedonic(sim_noisy(), time = "trend"),
  f = idx_frontier(sim_noisy(), qbar = 2.3), s = idx_task(sim_noisy())))

toy <- data.frame(model = c("A", "A", "A", "B", "B", "B", "C", "C", "D", "D"),
                  period = c(0, 1, 2, 0, 1, 2, 0, 1, 1, 2), yr = c(0, 1, 2, 0, 1, 2, 0, 1, 1, 2),
                  P = c(10, 10, 8, 4, 3, 3, 2, 1.5, 1, 0.9),
                  spend = c(50, 40, 30, 30, 30, 30, 20, 10, 20, 40))

wp1_panel <- function() seeded(5, {
  nC <- 6; nN <- 3; nX <- 2
  q <- rnorm(nC + nN + nX)
  idx0 <- c(1:nC, (nC + nN + 1):(nC + nN + nX))
  p0 <- 0.8 * q[idx0] + rnorm(nC + nX, 0, .2)
  p1C <- p0[1:nC] - 0.05 + rnorm(nC, 0, .02)
  p1N <- 0.8 * q[(nC + 1):(nC + nN)] - 0.6 + rnorm(nN, 0, .2)
  data.frame(model = c(paste0("m", idx0), paste0("m", 1:nC), paste0("m", (nC + 1):(nC + nN))),
             period = c(rep(0, nC + nX), rep(1, nC + nN)),
             q = c(q[idx0], q[1:nC], q[(nC + 1):(nC + nN)]), P = exp(c(p0, p1C, p1N)))
})

cs_panel <- function() seeded(9, {
  cs <- data.frame(model = rep(paste0("m", 1:7), each = 4), period = rep(0:3, 7),
                   q = rep(rnorm(7), each = 4))
  cs$P <- exp(0.9 * cs$q + rnorm(28, 0, .3))
  cs
})

ft <- data.frame(model = c("a", "b", "c", "d", "e", "a", "b", "c", "d", "a", "b"),
                 period = c(0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2),
                 q = c(50, 60, 60, 70, 80, 50, 60, 60, 70, 50, 60),
                 P = c(1, 3, 3, 6, 12, 1, 2.5, 3, 6, 0.8, 2))

## One row of the 26-column token_prices schema (TOK v1.0, section 2).
srow <- function(id, p_in, p_out, vf, vt, acc, snap, tf = NA_real_, tr = NA_character_) {
  data.frame(provider = sub("/.*", "", id), model = sub(".*/", "", id), model_id = id,
             tier = "standard", region = "global", prompt_min = 0, prompt_max = Inf,
             band_rule = NA_character_, cache_ttl_min = NA_real_, p_in = p_in, p_out = p_out,
             p_cw = NA_real_, p_cr = NA_real_, currency = "USD", basis = "posted",
             rule_note = NA_character_, tok_factor = tf, tok_ref = tr, valid_from = as.Date(vf),
             valid_to = as.Date(vt), source_url = "https://example.org/pricing",
             access_date = as.Date(acc), snapshot_date = as.Date(snap), grade = "P",
             date_grade = NA_character_, note = NA_character_, stringsAsFactors = FALSE)
}
mix31 <- c(`in` = 0.75, out = 0.25, cw = 0, cr = 0)
P_on <- function(pn, id, days) {
  vapply(as.Date(days), function(x) {
    v <- pn$P[pn$model == id & pn$period == x]
    if (length(v)) v else NA_real_
  }, numeric(1))
}

## ---- test points --------------------------------------------------------------------------------------
test_that("TP-I01 toy matched-model chain (Jevons, Tornqvist, variance, units)", {
  expect_warning(idx_matched(toy), "clusters")
  j <- suppressWarnings(idx_matched(toy))
  expect_identical(j$concept, "MM")
  expect_close(j$links$link, c(-0.191788, -0.109501), 1e-6)
  expect_close(j$links$link, c(2 / 3 * log(0.75), (log(0.8) + log(0.9)) / 3), 1e-12)
  expect_close(j$index$log_index, c(0, -0.191788, -0.301289), 1e-6)
  expect_close(j$index$index, c(1, 0.825482, 0.739864), 1e-6)
  expect_equal(j$links$n_matched, c(3L, 3L))
  tq <- suppressWarnings(idx_matched(toy, variant = "tornqvist"))
  expect_close(tq$links$link, c(-0.143841, -0.115838), 1e-6)
  ## variance of link 1 from the influence values = s^2/3 (P-I9 b)
  expect_close(j$index$se[2]^2, 0.009195664, 1e-9)
  expect_close(j$index$se[2]^2, var(c(0, log(.75), log(.75))) / 3, 1e-12)
  ## P-I1 (a): unchanged when P is multiplied by 1000
  toy2 <- toy
  toy2$P <- toy2$P * 1000
  expect_close(suppressWarnings(idx_matched(toy2))$links$link, j$links$link, 1e-6)
})

test_that("TP-I02 real matched-model link, 30 Nov to 2 Dec 2026, 3:1 blend", {
  ## list prices, data grade P (facts L1-L4, L12-L14); P = 0.75 p_in + 0.25 * 5 p_in
  real <- data.frame(model = rep(c("Fable 5.2", "Opus 5.5", "Sonnet 5.5", "Haiku 5.5", "Gemini 4 Carbon",
                                   "Gemini 4 Argon", "Gemini 4 Neon", "Gemini 4 Hydrogen"), each = 2),
                     period = rep(0:1, 8), p_in = c(8, 8, 4, 4, 2, 2, .1, .1, 2, 4, 2, 4, 3, 3, 1.5, 1.5))
  real$P <- 0.75 * real$p_in + 0.25 * 5 * real$p_in
  expect_close(real$P[real$period == 1], c(16, 8, 4, 0.2, 8, 8, 6, 3), 1e-12)
  r8 <- suppressWarnings(idx_matched(real))
  expect_close(r8$links$link, 0.173287, 1e-6)
  expect_close(exp(r8$links$link), 1.189207, 1e-6)
  r4 <- suppressWarnings(idx_matched(real[grepl("Gemini", real$model), ]))
  expect_close(r4$links$link, 0.346574, 1e-6)
  expect_close(exp(r4$links$link), 1.414214, 1e-6)
})

test_that("TP-I03 Lemma identity on the check panel (P-I4)", {
  wp1 <- wp1_panel()
  h <- suppressWarnings(idx_hedonic(wp1, window = "pooled"))
  L <- h$links
  expect_close(L$dH, -0.0976829, 1e-7)
  expect_close(L$MM, -0.0347441, 1e-7)
  expect_close(L$entry, -0.0830542, 1e-7)
  expect_close(L$exit, 0.0201154, 1e-7)
  expect_close(L$MM + L$entry + L$exit, L$dH, 1e-12)
  expect_close(suppressWarnings(idx_matched(wp1))$links$link, -0.0347441, 1e-7)
})

test_that("TP-I04 constant set of models: hedonic equals Jevons (P-I5)", {
  cs <- cs_panel()
  mm <- suppressWarnings(idx_matched(cs))$index$log_index
  expect_close(suppressWarnings(idx_hedonic(cs, G = ~ q))$index$log_index, mm, 1e-12)
  expect_close(suppressWarnings(idx_hedonic(cs, G = ~ q + I(q^2) + I(q^3)))$index$log_index, mm, 1e-12)
  expect_close(suppressWarnings(idx_hedonic(cs, G = ~ q + I(q^2), window = "adjacent"))$index$log_index, mm, 1e-12)
})

test_that("TP-I05 noise-free vintage ladder: exact truths (P-I10, P-I11)", {
  s <- sim_default()
  d <- s$data
  expect_s3_class(s, "idx_sim")
  expect_identical(names(d), c("model", "cohort", "pos", "period", "yr", "q", "P", "E", "spend"))
  expect_equal(nrow(d), 4056L)
  expect_equal(length(unique(d$model)), 468L)
  expect_true(all(table(d$period) == 312))
  tr <- idx_truth(s)
  expect_close(tr$vsh, 0.773889636608, 1e-10)
  expect_close(tr$rate_MM, 0.07, 1e-10)
  expect_close(tr$rate_H, 0.506393001346, 1e-10)
  expect_close(tr$rate_F, 2, 1e-10)
  expect_close(tr$rate_S, 2.6, 1e-10)
  expect_close(tr$G1_plim, 2.255327501122, 1e-10)
  expect_close(c(tr$entry_link, tr$exit_link), rep(-0.018183041723, 2), 1e-10)
  expect_close(tr$qbar, 2.3, 1e-12)
  expect_length(tr$note, 0)
  ## matched-model
  mm <- idx_matched(s)
  expect_close(diff(mm$index$log_index), rep(-0.005833333333, 12), 1e-10)
  expect_true(all(mm$links$n_matched == 299L))
  tq <- idx_matched(s, variant = "tornqvist")
  expect_close(tq$index$log_index, mm$index$log_index, 1e-10)
  ## hedonic, pooled and adjacent; decomposition
  hp <- idx_hedonic(s)
  ha <- idx_hedonic(s, window = "adjacent")
  expect_close(diff(hp$index$log_index), rep(-0.042199416779, 12), 1e-10)
  expect_close(diff(ha$index$log_index), diff(hp$index$log_index), 1e-10)
  expect_close(hp$coef[["q"]], 2.255327501122, 1e-10)
  expect_close(hp$links$entry, rep(-0.018183041723, 12), 1e-10)
  expect_close(hp$links$exit, rep(-0.018183041723, 12), 1e-10)
  expect_lt(max(abs(hp$links$dH - (hp$links$MM + hp$links$entry + hp$links$exit))), 1e-10)
  expect_lt(max(abs(ha$links$dH - (ha$links$MM + ha$links$entry + ha$links$exit))), 1e-10)
  ## frontier and per task
  f <- idx_frontier(s, qbar = tr$qbar)
  ts <- idx_task(s)
  for (m in c("trend", "endpoint")) {
    expect_close(idx_decline_rate(mm, method = m)$rate, 0.07, 1e-10)
    expect_close(idx_decline_rate(hp, method = m)$rate, 0.506393001346, 1e-10)
    expect_close(idx_decline_rate(ha, method = m)$rate, 0.506393001346, 1e-10)
    expect_close(idx_decline_rate(f, method = m)$rate, 2, 1e-10)
    expect_close(idx_decline_rate(ts, method = m)$rate, 2.6, 1e-10)
  }
  ht <- idx_hedonic(s, time = "trend")
  expect_close(idx_decline_rate(ht)$rate, 0.506393001346, 1e-10)
  expect_identical(f$index$argmin[c(1, 7, 13)], c("c+000_k13", "c+006_k07", "c+012_k01"))
  expect_close(log(f$index$value[c(1, 13)]), c(8.05, 6.05), 1e-10)
  expect_close(log(f$index$value[c(1, 13)]), 0 + 3.5 * 2.3 - 2 * c(0, 12) / 12, 1e-10)
  expect_equal(f$index$n_qualifying, c(1, 3, 6, 10, 15, 21, 28, 36, 45, 55, 66, 78, 91))
  f3 <- idx_frontier(s, qbar = tr$qbar + 3 * 0.1)
  expect_true(all(is.na(f3$index$value[1:3])))
  expect_equal(f3$index$n_qualifying[1:4], c(0, 0, 0, 1))
  fhi <- idx_frontier(s, qbar = max(d$q) + 0.05)
  expect_true(all(is.na(fhi$index$value)))
  lnF6 <- vapply(tr$qbar + 0.1 * c(-2, 0, 2, 4), function(b) log(idx_frontier(s, qbar = b)$index$value[7]), 0)
  expect_close(lnF6, c(6.35, 7.05, 7.75, 8.45), 1e-10)
  ## the truth's own indices
  expect_close(idx_decline_rate(tr$indices$H)$rate, tr$rate_H, 1e-10)
})

test_that("TP-I06 noisy panel: generator state, recovery, reference rates, trend variant, window", {
  set.seed(1)
  s0 <- get(".Random.seed", envir = globalenv())
  dn <- idx_sim(list(sd_e = 0.30, sd_v = 0.05), seed = 20261202)
  expect_identical(get(".Random.seed", envir = globalenv()), s0)
  expect_equal(dn$data, sim_noisy()$data)
  x <- idx_noisy()
  r <- list(MM_trend = idx_decline_rate(x$mm), MM_endpoint = idx_decline_rate(x$mm, method = "endpoint"),
            H_pooled_trend = idx_decline_rate(x$hp), H_pooled_endpoint = idx_decline_rate(x$hp, method = "endpoint"),
            H_adjacent_trend = idx_decline_rate(x$ha), H_adjacent_endpoint = idx_decline_rate(x$ha, method = "endpoint"))
  ref_rate <- c(0.077476, 0.075991, 0.517258, 0.516274, 0.518668, 0.516576)
  ref_se <- c(0.003801, 0.004833, 0.034372, 0.032021, 0.034568, 0.032178)
  expect_close(vapply(r, `[[`, 0, "rate"), ref_rate, 1e-6)
  expect_close(vapply(r, `[[`, 0, "se"), ref_se, 1e-6)
  expect_close(c(r$H_pooled_trend$lo, r$H_pooled_trend$hi), c(0.449716, 0.584800), 1e-6)
  expect_equal(unname(vapply(r, function(z) as.numeric(z$n_clusters), 0)), c(442, 442, 468, 468, 468, 468))
  tr <- idx_truth(dn)
  truth6 <- c(tr$rate_MM, tr$rate_MM, rep(tr$rate_H, 4))
  z <- abs(vapply(r, `[[`, 0, "rate") - truth6) / vapply(r, `[[`, 0, "se")
  expect_close(z, c(1.97, 1.24, 0.32, 0.31, 0.36, 0.32), 0.005)
  expect_true(all(z <= 4))
  rF <- c(idx_decline_rate(x$f)$rate, idx_decline_rate(x$f, method = "endpoint")$rate)
  rS <- c(idx_decline_rate(x$s)$rate, idx_decline_rate(x$s, method = "endpoint")$rate)
  expect_close(rF, c(1.954398, 1.950911), 1e-6)
  expect_close(rS, c(2.757688, 2.392395), 1e-6)
  expect_true(all(abs(rF - 2) <= 0.15) && all(abs(rS - 2.6) <= 0.25))
  ## trend variant (audit I-05)
  rt <- idx_decline_rate(x$ht)
  expect_close(c(rt$rate, rt$se, rt$lo, rt$hi), c(0.517258, 0.034321, 0.449814, 0.584701), 1e-6)
  expect_equal(rt$n_clusters, 468L)
  expect_equal(rt$df, 467)
  rte <- idx_decline_rate(x$ht, method = "endpoint")
  expect_close(c(rte$rate, rte$se), c(rt$rate, rt$se), 1e-12)
  expect_close(rt$rate, -x$ht$slope, 1e-12)
  expect_close(rt$se, sqrt(sum(x$ht$infl_slope^2)), 1e-12)
  ## window of periods 6 to 12 (audit I-06 iii)
  wm <- idx_decline_rate(x$mm, window = c(6, 12))
  wp <- idx_decline_rate(x$hp, window = c(6, 12))
  wa <- idx_decline_rate(x$ha, window = c(6, 12))
  expect_close(c(wm$rate, wm$se, wm$lo, wm$hi), c(0.070329, 0.007542, 0.055499, 0.085160), 1e-6)
  expect_close(c(wp$rate, wp$se, wp$lo, wp$hi), c(0.526105, 0.055389, 0.417262, 0.634947), 1e-6)
  expect_close(c(wa$rate, wa$se, wa$lo, wa$hi), c(0.514594, 0.052852, 0.410682, 0.618506), 1e-6)
  expect_equal(c(wm$n_clusters, wp$n_clusters, wa$n_clusters), c(364L, 468L, 390L))
})

test_that("TP-I07 influence-value covariances equal sandwich (P-I9)", {
  skip_if_not_installed("sandwich")
  dn <- sim_noisy()$data
  x <- idx_noisy()
  dn$per <- factor(dn$period)
  fit <- lm(log(P) ~ per + q, dn)
  Vs <- sandwich::vcovCL(fit, cluster = ~model, type = "HC1")
  it <- grep("^per", names(coef(fit)))
  expect_lt(max(abs(crossprod(x$hp$infl[, -1]) - Vs[it, it])), 1e-10)
  ## adjacent chain against the stacked, fully interacted regression (HC0, no adjustment)
  s <- sort(unique(dn$period))
  st <- do.call(rbind, lapply(2:length(s), function(jj) {
    p <- dn[dn$period %in% s[c(jj - 1, jj)], ]
    p$link <- jj
    p$late <- (p$period == s[jj]) * 1
    p
  }))
  st$link <- factor(st$link)
  fs <- lm(log(P) ~ 0 + link + link:late + link:q, st)
  V0 <- sandwich::vcovCL(fs, cluster = ~model, type = "HC0", cadjust = FALSE)
  il <- grep(":late$", names(coef(fs)))
  expect_lt(max(abs(coef(fs)[il] - diff(x$ha$index$log_index))), 1e-10)
  il0 <- x$ha$infl_link
  for (jj in 2:length(s)) {
    p <- dn[dn$period %in% s[c(jj - 1, jj)], ]
    Gs <- length(unique(p$model))
    il0[, jj - 1] <- il0[, jj - 1] / sqrt(Gs / (Gs - 1) * (nrow(p) - 1) / (nrow(p) - 3))
  }
  expect_lt(max(abs(crossprod(il0) - V0[il, il])), 1e-10)
  ## trend variant
  fit_t <- lm(log(P) ~ yr + q, dn)
  se_s <- sqrt(sandwich::vcovCL(fit_t, cluster = ~model, type = "HC1")["yr", "yr"])
  expect_lt(abs(idx_decline_rate(x$ht)$se - se_s), 1e-10)
})

test_that("TP-I08 frontier toy: ties, gaps, bars, locf", {
  f55 <- idx_frontier(ft, qbar = 55)
  f60 <- idx_frontier(ft, qbar = 60)
  f65 <- idx_frontier(ft, qbar = 65)
  f75 <- idx_frontier(ft, qbar = 75)
  expect_identical(f55$concept, "F")
  expect_equal(f55$index$value, c(3, 2.5, 2))
  expect_equal(f55$index$n_qualifying, c(4, 3, 1))
  expect_equal(f60$index$value, c(3, 2.5, 2))
  expect_identical(f60$index$argmin[1], "b|c")
  expect_equal(f65$index$value, c(6, 6, NA))
  expect_equal(f75$index$value, c(12, NA, NA))
  l65 <- idx_frontier(ft, qbar = 65, fill = "locf")
  expect_equal(l65$index$value, c(6, 6, 6))
  expect_identical(l65$index$filled, c(FALSE, FALSE, TRUE))
  expect_equal(idx_frontier(ft, qbar = 75, fill = "locf")$index$value, c(12, 12, 12))
  expect_null(f55$infl)
})

test_that("TP-I09 price per successful task (P-I7)", {
  tk <- data.frame(model = c("big", "mid", "small"), period = 0, cost_attempt = c(0.90, 0.20, 0.02),
                   success = c(0.90, 0.60, 0.05), tokens_attempt = c(60000, 50000, 40000))
  s1 <- idx_task(tk)
  expect_identical(s1$concept, "S")
  expect_close(s1$index$value, 1 / 3, 1e-10)
  expect_identical(s1$index$argmin, "mid")
  expect_close(s1$data$PS, c(1, 1 / 3, 0.4), 1e-10)
  tk$P <- 1e6 * tk$cost_attempt / tk$tokens_attempt
  tk$E <- 1e6 * tk$success / tk$tokens_attempt
  expect_close(tk$P, c(15, 4, 0.5), 1e-10)
  expect_close(tk$E, c(15, 12, 1.25), 1e-10)
  s2 <- idx_task(tk[, c("model", "period", "P", "E")])
  expect_close(s2$data$PS, s1$data$PS, 1e-10)
  expect_close(s2$index$value, s1$index$value, 1e-10)
  ## zero success: infinite cost per success, excluded and counted
  tk0 <- tk
  tk0$success[2] <- 0
  s0 <- idx_task(tk0)
  expect_identical(s0$index$argmin, "small")
  expect_true(any(grepl("zero success", s0$notes)))
})

test_that("TP-I10 conversion of published numbers (P-I8 a, b)", {
  ## Zhu, Epoch, a16z, Gundlach, OpenRouter: data grade P; Demirer: grade A; conversions [arith]
  z1 <- idx_decline_rate(rate = 0.07, concept = "MM", source = "Zhu (2026)", grade = "P")
  expect_s3_class(z1, "idx_rate")
  expect_close(c(z1$fold, z1$pct), c(1.0725, 6.7606), 1e-4)
  z2 <- idx_decline_rate(rate = 0.51, concept = "H", interval = c(0.11, 0.89), source = "Zhu (2026)", grade = "P")
  expect_close(c(z2$fold, z2$pct, z2$fold_lo, z2$fold_hi), c(1.6653, 39.9504, 1.1163, 2.4351), 1e-4)
  fr <- function(f, per = 1) idx_decline_rate(fold = f, per = per, concept = "F")$rate
  expect_close(c(fr(40), fr(9), fr(900), fr(13), fr(10), fr(5), fr(3)),
               c(3.6889, 2.1972, 6.8024, 2.5649, 2.3026, 1.6094, 1.0986), 1e-4)
  q47 <- idx_decline_rate(pct = 47, per = 0.25, concept = "F", source = "Epoch", grade = "P")
  expect_close(c(q47$rate, q47$fold), c(2.5395, 12.6735), 1e-4)
  dem <- idx_decline_rate(fold = 1000, per = 2, concept = "F", source = "Demirer et al.", grade = "A")
  expect_close(c(dem$rate, dem$fold), c(3.4539, 31.6228), 1e-4)
  orr <- idx_decline_rate(pct = 83, concept = "UV", source = "OpenRouter", grade = "P")
  expect_close(c(orr$rate, orr$fold), c(1.7720, 5.8824), 1e-4)
  expect_close(idx_decline_rate(fold = 44 / 7.6, concept = "UV")$rate, 1.7560, 1e-4)
  expect_error(idx_decline_rate(rate = 0.07), "concept")
  expect_error(idx_decline_rate(rate = 0.07, fold = 2, concept = "MM"), "exactly one")
  expect_output(print(dem), "per = 2")
})

test_that("TP-I11 comparison table and the no-mixing rule (P-I12, R1 to R3)", {
  s <- sim_default()
  mm <- idx_matched(s)
  h <- idx_hedonic(s)
  f <- idx_frontier(s, qbar = 2.3)
  st <- idx_task(s)
  cmp <- idx_compare(mm = mm, h = h, f = f, s = st)
  expect_s3_class(cmp, "idx_compare")
  tb <- cmp$table
  expect_equal(nrow(tb), 4L)
  expect_identical(tb$concept, c("MM", "H", "F", "S"))
  expect_close(tb$rate, c(0.070000, 0.506393, 2.000000, 2.600000), 1e-6)
  expect_close(tb$fold, c(1.07251, 1.65930, 7.38906, 13.46374), 1e-5)
  expect_close(tb$pct, c(6.76062, 39.73345, 86.46647, 92.57264), 1e-5)
  w <- cmp$wedges[cmp$wedges$label == "H - MM", "wedge"]
  expect_close(w, 0.43639300, 1e-6)
  expect_close(w, -(h$links$entry[1] + h$links$exit[1]) * 12, 1e-10)
  expect_true("concept" %in% names(cmp$levels))
  expect_error(mm + h, "are not defined")
  expect_error(c(mm, h), "are not defined")
  expect_error(idx_decline_rate(list(mm, h)), "not a list of indices")
  h2 <- h
  h2$concept <- NULL
  expect_error(idx_compare(mm = mm, h2 = h2), "concept")
  expect_error(idx_compare(mm = mm, x = list(a = 1)), "concept label")
})

test_that("TP-I12 Newey-West trend interval and leave-one-model-out range (frontier)", {
  f <- idx_noisy()$f
  r <- idx_decline_rate(f, ci = "nw", loo = TRUE)
  expect_close(c(r$rate, r$se, r$lo, r$hi), c(1.954398, 0.223292, 1.462934, 2.445861), 1e-6)
  expect_equal(r$nw_lag, 2)
  expect_equal(r$df, 11)
  expect_close(r$loo$range, c(1.829465, 2.519876), 1e-6)
  expect_identical(r$loo$models, sort(c("c+000_k13", "c+005_k09", "c+006_k07", "c+007_k06", "c+008_k05", "c+012_k02")))
  expect_identical(c(r$loo$min_without, r$loo$max_without), c("c+012_k02", "c+000_k13"))
  expect_close(r$loo$full, 1.954398, 1e-6)
  expect_true(r$loo$range[1] <= r$loo$full && r$loo$full <= r$loo$range[2])
  expect_output(print(r), "NOT a sampling interval")
  if (requireNamespace("sandwich", quietly = TRUE)) {
    ix <- f$index
    fit <- lm(ix$log_index ~ ix$yr)
    expect_close(r$se, sqrt(sandwich::NeweyWest(fit, lag = 2, prewhite = FALSE, adjust = TRUE)[2, 2]), 1e-10)
  }
  expect_error(idx_decline_rate(f, ci = "cluster"), "sampling interval")
  expect_error(idx_decline_rate(idx_noisy()$mm, loo = TRUE), "loo")
})

test_that("TP-I13 idx_panel: snapshot rule and tokenizer guard", {
  argon <- rbind(srow("google/gemini-4-argon", 2, 10, "2026-10-01", "2026-11-30", "2026-11-30", "2026-11-30"),
                 srow("google/gemini-4-argon", 4, 20, "2026-12-01", NA, "2026-12-02", "2026-12-02"))
  d5 <- c("2026-09-30", "2026-10-31", "2026-11-30", "2026-12-02", "2026-12-31")
  pa <- idx_panel(argon, dates = d5, mix = mix31)
  expect_identical(names(pa), c("model", "provider", "period", "yr", "P", "q"))
  expect_equal(P_on(pa, "google/gemini-4-argon", d5), c(NA, 4, 4, 8, NA))
  expect_identical(attr(pa, "idx_meta")$basis, "list prices")
  expect_close(pa$yr, as.numeric(as.Date(d5[2:4]) - as.Date(d5[1])) / 365.25, 1e-12)
  pb <- idx_panel(argon, mix = mix31)
  expect_equal(P_on(pb, "google/gemini-4-argon", c("2026-11-30", "2026-12-02")), c(4, 8))
  expect_equal(sort(unique(pb$period)), as.Date(c("2026-11-30", "2026-12-02")))
  two <- rbind(srow("a/x", 2, 10, "2026-06-01", NA, "2026-12-01", "2026-12-02"),
               srow("b/y", 4, 20, "2026-06-01", NA, "2026-12-02", "2026-12-02"))
  d2 <- c("2026-11-30", "2026-12-02")
  pc <- idx_panel(two, dates = d2, mix = mix31)
  expect_equal(P_on(pc, "a/x", d2), c(4, 4))
  expect_equal(P_on(pc, "b/y", d2), c(8, 8))
  tk1 <- rbind(srow("p/one", 2, 10, "2026-06-01", NA, "2026-12-02", "2026-12-02", 1, "tokref-A"),
               srow("p/two", 4, 20, "2026-06-01", NA, "2026-12-02", "2026-12-02", 1.3, "tokref-A"))
  pd <- idx_panel(tk1, dates = "2026-12-02", mix = mix31, text_units = TRUE)
  expect_close(c(P_on(pd, "p/one", "2026-12-02"), P_on(pd, "p/two", "2026-12-02")), c(4, 10.4), 1e-12)
  tk2 <- tk1
  tk2$tok_ref[2] <- "tokref-B"
  expect_error(idx_panel(tk2, dates = "2026-12-02", mix = mix31, text_units = TRUE), "tokref-A, tokref-B")
  pe <- idx_panel(tk2, dates = "2026-12-02", mix = mix31)
  expect_equal(c(P_on(pe, "p/one", "2026-12-02"), P_on(pe, "p/two", "2026-12-02")), c(4, 8))
  expect_error(idx_panel(argon), "mix")
  ## capability join
  pq <- idx_panel(two, dates = d2, mix = mix31, capability = data.frame(model_id = "a/x", q = 50))
  expect_equal(pq$q[pq$model == "a/x"], c(50, 50))
  expect_true(all(is.na(pq$q[pq$model == "b/y"])))
})

test_that("TP-I14 Monte Carlo coverage of the cluster-robust intervals", {
  skip_on_cran()
  small <- function(...) utils::modifyList(list(life = 8, n_pos = 4, n_periods = 12, sd_e = 0.30, sd_v = 0.05), list(...))
  mc <- function(par, reps, seed) {
    tr <- idx_truth(par)
    truth <- c(tr$rate_MM, tr$rate_MM, tr$rate_H, tr$rate_H)
    seeded(seed, {
      R <- array(NA_real_, c(reps, 4, 4))
      for (r in seq_len(reps)) {
        s <- idx_sim(par)
        mm <- idx_matched(s)
        x <- list(idx_decline_rate(mm), idx_decline_rate(mm, method = "endpoint"),
                  idx_decline_rate(idx_hedonic(s, decompose = FALSE)),
                  idx_decline_rate(idx_hedonic(s, window = "adjacent", decompose = FALSE)))
        for (k in 1:4) R[r, k, ] <- c(x[[k]]$rate, x[[k]]$se, x[[k]]$lo, x[[k]]$hi)
      }
      list(truth = truth,
           bias = colMeans(R[, , 1]) - truth,
           ratio = colMeans(R[, , 2]) / apply(R[, , 1], 2, sd),
           coverage = vapply(1:4, function(k) mean(R[, k, 3] <= truth[k] & truth[k] <= R[, k, 4]), 0))
    })
  }
  expect_equal(length(unique(idx_sim(small(), seed = 1)$data$model)), 76L)
  d1 <- mc(small(), 1000, 101)
  d2 <- mc(small(g_vin = -0.07), 1000, 102)
  d3 <- mc(small(rigid = TRUE, sd_v = 0), 1000, 103)
  expect_close(d1$truth[3], 0.44115, 1e-5)
  expect_close(d2$truth[3], 0.07, 1e-12)
  for (d in list(d1, d2, d3)) {
    expect_true(all(d$coverage >= 0.92 & d$coverage <= 0.98))
    expect_true(all(abs(d$bias) < 0.01))
  }
  expect_true(all(d2$ratio >= 0.9 & d2$ratio <= 1.1))
  expect_true(all(c(d1$ratio[1:2], d3$ratio[1:2]) >= 0.9 & c(d1$ratio[1:2], d3$ratio[1:2]) <= 1.1))
  expect_true(all(c(d1$ratio[3:4], d3$ratio[3:4]) >= 0.9 & c(d1$ratio[3:4], d3$ratio[3:4]) <= 1.2))
  ## reference coverage of B.4 (same draws)
  expect_close(d1$coverage, c(0.951, 0.957, 0.969, 0.969), 1e-9)
})

test_that("TP-I15 invariances: row order, price units, transitivity, frontier bound (P-I1, P-I6, P-I8)", {
  dn <- sim_noisy()$data
  x <- idx_noisy()
  sh <- seeded(3, dn[sample(nrow(dn)), ])
  expect_close(idx_matched(sh)$index$log_index, x$mm$index$log_index, 1e-10)
  expect_close(idx_hedonic(sh)$index$log_index, x$hp$index$log_index, 1e-10)
  expect_close(idx_frontier(sh, qbar = 2.3)$index$value, x$f$index$value, 1e-10)
  d1000 <- dn
  d1000$P <- 1000 * d1000$P
  expect_close(diff(idx_hedonic(d1000)$index$log_index), diff(x$hp$index$log_index), 1e-10)
  expect_close(diff(idx_frontier(d1000, qbar = 2.3)$index$log_index), diff(x$f$index$log_index), 1e-10)
  expect_close(idx_decline_rate(idx_hedonic(d1000))$rate, idx_decline_rate(x$hp)$rate, 1e-10)
  cs <- cs_panel()
  lv <- suppressWarnings(idx_matched(cs))$index$log_index
  expect_close(lv[4], mean(log(cs$P[cs$period == 3]) - log(cs$P[cs$period == 0])), 1e-10)
  m0 <- x$f$index$argmin[1]
  expect_identical(m0, "c+000_k13")
  own <- log(dn$P[dn$model == m0 & dn$period == 12]) - log(dn$P[dn$model == m0 & dn$period == 0])
  chg <- x$f$index$log_index[13] - x$f$index$log_index[1]
  expect_close(c(chg, own), c(-1.950911, -0.017838), 1e-6)
  expect_true(chg <= own)
})

test_that("TP-I16 conditions of the frontier and per-task truths", {
  designs <- list(list(), list(g_vin = -0.02, g_inc = -0.30), list(g_vin = -0.02, g_inc = -0.30, GE1 = 3.6),
                  list(G1 = -0.5))
  nF <- "rate_F not available: needs G1 > 0 and g_vin <= g_inc"
  nS <- "rate_S not available: needs GE1 > G1 and (GE1 - G1) * g_q > g_vin - g_inc"
  exp_truth <- list(c(2, 2.6), c(NA, 0.62), c(NA, NA), c(NA, 7.4))
  exp_note <- list(character(0), nF, c(nF, nS), nF)
  exp_comp <- list(c(2, 2.6), c(0.3, 0.62), c(0.3, 0.14), c(2.6, 7.4))
  exp_H <- c(0.5063930013, 0.2366890983, 0.2366890983, 0.5063930013)
  exp_MM <- c(0.07, 0.30, 0.30, 0.07)
  for (i in seq_along(designs)) {
    s <- idx_sim(designs[[i]])
    tr <- idx_truth(s)
    expect_equal(is.na(c(tr$rate_F, tr$rate_S)), is.na(exp_truth[[i]]))
    ok <- !is.na(exp_truth[[i]])
    if (any(ok)) expect_close(c(tr$rate_F, tr$rate_S)[ok], exp_truth[[i]][ok], 1e-10)
    expect_identical(as.character(tr$note), exp_note[[i]])
    rF <- idx_decline_rate(idx_frontier(s, qbar = tr$qbar))$rate
    rS <- idx_decline_rate(idx_task(s))$rate
    expect_close(c(rF, rS), exp_comp[[i]], 1e-10)
    rH <- idx_decline_rate(tr$indices$H)$rate
    rM <- idx_decline_rate(tr$indices$MM)$rate
    expect_close(c(tr$rate_H, rH), rep(exp_H[i], 2), 1e-10)
    expect_close(c(tr$rate_MM, rM), rep(exp_MM[i], 2), 1e-10)
  }
})

## ---- further checks of the propositions and rules ----------------------------------------------------
test_that("P-I2 Tornqvist link lies between the extreme changes and equals Jevons for equal changes", {
  tq <- suppressWarnings(idx_matched(toy, variant = "tornqvist"))
  expect_true(tq$links$link[1] >= log(0.75) && tq$links$link[1] <= 0)
  eq <- data.frame(model = rep(c("a", "b", "c"), each = 2), period = rep(0:1, 3),
                   P = c(1, 0.9, 2, 1.8, 5, 4.5), spend = c(1, 2, 3, 4, 5, 9))
  expect_close(suppressWarnings(idx_matched(eq, variant = "tornqvist"))$links$link,
               suppressWarnings(idx_matched(eq))$links$link, 1e-12)
  bad <- toy
  bad$spend[1] <- NA
  expect_error(suppressWarnings(idx_matched(bad, variant = "tornqvist")), "spend")
})

test_that("P-I3 index changes equal differences of period means of quality-adjusted log prices", {
  wp1 <- wp1_panel()
  h <- suppressWarnings(idx_hedonic(wp1))
  r <- log(wp1$P) - h$coef[["q"]] * wp1$q
  expect_close(diff(h$index$log_index), diff(tapply(r, wp1$period, mean)), 1e-12)
})

test_that("P-I6 frontier: monotone in the bar, entry cannot raise it", {
  dn <- sim_noisy()$data
  v <- vapply(seq(1.5, 2.9, by = 0.1), function(b) idx_frontier(dn, qbar = b)$index$value[7], 0)
  expect_true(all(diff(v) >= 0))
  f0 <- idx_frontier(ft, qbar = 55)$index$value
  add <- rbind(ft, data.frame(model = "z", period = 1, q = 90, P = 2))
  f1 <- idx_frontier(add, qbar = 55)$index$value
  expect_true(all(f1 <= f0))
  expect_equal(f1[2], 2)
})

test_that("P-I8 rates do not depend on the base period; D1 and D3 are enforced", {
  x <- idx_noisy()
  hb <- idx_hedonic(sim_noisy(), base = 5)
  expect_close(hb$index$log_index[6], 0, 1e-12)
  r0 <- idx_decline_rate(x$hp)
  r5 <- idx_decline_rate(hb)
  expect_close(c(r5$rate, r5$se), c(r0$rate, r0$se), 1e-12)
  dup <- rbind(toy, toy[1, ])
  expect_error(idx_matched(dup), "more than one row for one")
  noyr <- toy[, c("model", "period", "P")]
  mm <- suppressWarnings(idx_matched(noyr))
  expect_true(all(is.na(mm$index$yr)))
  expect_error(idx_decline_rate(mm), "yr")
  expect_error(suppressWarnings(idx_hedonic(cs_panel(), time = "trend")), "yr")
})

test_that("Seed convention of idx_sim: seed restores the state, NULL advances the caller's stream", {
  par <- list(life = 8, n_pos = 4, n_periods = 12, sd_e = 0.3, sd_v = 0.05)
  a <- seeded(7, {
    s <- get(".Random.seed", envir = globalenv())
    x <- idx_sim(par)
    list(x = x, moved = !identical(s, get(".Random.seed", envir = globalenv())))
  })
  b <- seeded(7, idx_sim(par))
  expect_true(a$moved)
  expect_equal(a$x$data, b$data)
  expect_equal(idx_sim(par, seed = 11)$data, idx_sim(par, seed = 11)$data)
  expect_error(idx_sim(list(nope = 1)), "unknown")
  expect_output(print(idx_sim(par, seed = 1)), "simulation")
})

test_that("Rule R6 and the label map (section 1.1, statement 4)", {
  expect_error(.idx_r6_check("H", "E"), "quality twice")
  expect_error(.idx_r6_check("frontier", "q"), "quality twice")
  expect_error(.idx_r6_check("S", "q"), "quality twice")
  expect_error(.idx_r6_check("S", "E"), "per-task map")
  expect_identical(.idx_r6_check("S", "E", map = "K"), "allowed")
  expect_identical(.idx_r6_check("MM", "E"), "allowed")
  expect_identical(.idx_r6_check("matched", "q"), "allowed")
  expect_warning(.idx_r6_check("unit_value", "E"), "unit value")
  ph <- toy
  ph$q <- c(1, 1, 1, 2, 2, 2, 3, 3, 4, 4)
  ph$concept <- "H"
  expect_error(idx_hedonic(ph), "quality twice")
  expect_error(idx_frontier(ph, qbar = 2), "quality twice")
  ps <- data.frame(model = "a", period = 0, P = 2, E = 4, concept = "S")
  expect_error(idx_task(ps), "per-task map")
  ps$concept <- "MM"
  expect_close(idx_task(ps)$index$value, 0.5, 1e-12)
  w <- tryCatch(idx_matched(transform(toy, concept = "UV")), warning = function(w) conditionMessage(w))
  expect_match(w, "unit value")
})

test_that("Labels travel with the numbers; methods print; same concept gives separate rows (R5)", {
  x <- idx_noisy()
  df <- as.data.frame(x$hp)
  expect_true(all(df$concept == "H"))
  expect_true("variant" %in% names(df))
  for (o in x) {
    expect_true(nzchar(o$concept))
    expect_output(print(o), "concept")
  }
  expect_output(print(summary(x$mm)), "Trend decline rate")
  f2 <- idx_frontier(sim_noisy(), qbar = 2.5)
  expect_message(cmp <- idx_compare(a = x$f, b = f2), "nothing is pooled")
  expect_equal(nrow(cmp$table), 2L)
  expect_output(print(cmp), "never pooled")
  r <- idx_decline_rate(x$mm)
  expect_error(r + r, "are not defined")
  expect_error(c(r, r), "are not defined")
  expect_s3_class(as.data.frame(r), "data.frame")
})

test_that("Rank-deficient designs are errors that name the problem", {
  one_q <- data.frame(model = c("a", "b", "a", "b"), period = c(0, 0, 1, 1), q = 1, P = c(1, 2, 1, 2))
  expect_error(suppressWarnings(idx_hedonic(one_q)), "rank-deficient")
  varq <- data.frame(model = c("a", "a", "b", "b", "c", "c"), period = c(0, 1, 0, 1, 0, 1),
                     q = c(1, 1.5, 2, 2, 3, 3), P = 1:6)
  expect_error(suppressWarnings(idx_hedonic(varq)), "constant within a model")
})

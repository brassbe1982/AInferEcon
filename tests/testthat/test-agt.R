## Tests of the agt_ layer (agent task economics): one test_that per test
## point of AGT_v1.0.md, section 8 (TP-A01 to TP-A25), with the spec's
## tolerances, plus the shipped METR data sets and rule U8 (counts only).
## Labels: METR files are data, grade P; fits on them are [P-fit]; check
## inputs, wages, token splits and synthetic counts are calibration; simulator
## inputs and outputs are simulation.
## D18 and D19 are fetch-only: TP-A11, TP-A15 and the D18 part
## of TP-A14 run only when the files are found under ie_data_path().

agt_near <- function(object, expected, tol, rel = FALSE) {
  a <- unname(as.numeric(object))
  e <- unname(as.numeric(expected))
  ok <- length(a) == length(e) && identical(is.na(a), is.na(e))
  d <- NA_real_
  if (ok) {
    fin <- is.finite(a) & is.finite(e)
    ok <- all(a[!fin & !is.na(a)] == e[!fin & !is.na(e)])
    dd <- abs(a[fin] - e[fin])
    if (rel) dd <- dd / pmax(abs(e[fin]), .Machine$double.xmin)
    d <- if (length(dd)) max(dd) else 0
    ok <- ok && d <= tol
  }
  testthat::expect(isTRUE(ok), sprintf(
    "max %s difference %s > %g.\n  actual:   %s\n  expected: %s",
    if (rel) "relative" else "absolute", format(d), tol,
    paste(format(a, digits = 15), collapse = ", "),
    paste(format(e, digits = 15), collapse = ", ")))
  invisible(object)
}

agt_fetch_file <- function(id, file) {
  f <- ie_data_path(id, file, must_exist = FALSE)
  if (!is.na(f) && file.exists(f)) return(f)
  f <- ie_data_path(file, must_exist = FALSE)
  if (!is.na(f) && file.exists(f)) return(f)
  NA_character_
}

## D19 (Q4 2026 Figure 26): standard-estimate panels as data frames.
agt_d19_panels <- function(f) {
  j <- jsonlite::fromJSON(f, simplifyVector = TRUE)
  lapply(seq_len(nrow(j$panels)), function(i) {
    pts <- j$panels$tables[[i]]$rows[[1]]
    pub <- j$panels$tables[[i]]$rows[[2]]
    list(title = j$panels$title[i], pub = pub,
         d = data.frame(time = pts$task_time_minutes / 60,
                        minutes = pts$task_time_minutes,
                        success = pts$success_rate, wgt = pts$fit_weight,
                        task = pts$task, fam = sub("/.*", "", pts$task),
                        stringsAsFactors = FALSE))
  })
}

agt_four_fits <- function(d, ...) {
  list(L = agt_horizon_fit(d, model = "logistic", ...),
       W = agt_horizon_fit(d, model = "weibull", ...),
       Hz = agt_horizon_fit(d, model = "hazard", ...),
       C = agt_horizon_fit(d, model = "hazard_ceiling", ...))
}

agt_seeded <- function(seed, expr) .agt_with_seed(seed, expr)

pO <- c(`in` = 4, out = 20, cw = 5, cr = 0.2)    # Opus 5.5 list prices [P]
pF <- c(`in` = 8, out = 40, cw = 10, cr = 0.2)   # Fable 5.2 list prices [P]

agt_logs <- function() {
  data.frame(session = c("3f9a1c2e7b5d4a60", "a07c44e19b2f8d13",
                         "5be2d90f1c6a7e48", "c81f3a5d6e7b9024",
                         "0d4e6f8a2b1c3e57"),
             model = "claude-opus-5-5", date = as.Date("2026-11-30") + 0:4,
             `in` = c(12000, 30000, 8000, 45000, 20000),
             out = c(25000, 60000, 15000, 90000, 40000),
             cw = c(80000, 150000, 50000, 220000, 100000),
             cr = c(1.2e6, 3.5e6, 0.6e6, 6.0e6, 2.2e6),
             n_calls = c(30, 70, 15, 120, 45), n_roots = c(3, 5, 2, 8, 4),
             minutes = c(25, 60, 12, 95, 40), check.names = FALSE,
             stringsAsFactors = FALSE)
}

## ---------------------------------------------------------------------------

test_that("TP-A01 success curves and durations at a success level", {
  tt <- c(0, 4, 20, 40, 80, 400)
  hz <- agt_success(tt, h = 40, model = "hazard")
  wb <- agt_success(tt, h = 40, model = "weibull", shape = 0.7)
  lg <- agt_success(tt, h = 40, model = "logistic", shape = 0.61888)
  expect_s3_class(hz, "agt_success")
  agt_near(hz$S, c(1, 0.9330329915, 0.7071067812, 0.5, 0.25, 0.0009765625), 1e-10)
  agt_near(wb$S, c(1, 0.8708364915, 0.6526709776, 0.5, 0.3243211933,
                   0.0309938904), 1e-10)
  agt_near(lg$S, c(1, 0.8061247916, 0.6056288639, 0.5, 0.3943711361,
                   0.1938752084), 1e-10)
  t80 <- c(agt_success(h = 40, model = "hazard", level = 0.8)$t_at,
           agt_success(h = 40, model = "weibull", shape = 0.7, level = 0.8)$t_at,
           agt_success(h = 40, model = "logistic", shape = 0.61888,
                       level = 0.8)$t_at)
  agt_near(t80, c(12.8771237955, 7.9224296360, 4.2583184244), 1e-10)
  agt_near(t80 / 40, c(0.3219280949, 0.1980607409, 0.1064579606), 1e-10)
  expect_identical(agt_success(tt, h = 40, model = "weibull", shape = 1)$S,
                   hz$S)
  agt_near(-log(hz$S[2]) / 4, 0.0173286795, 1e-10)
  expect_output(print(lg), "agt_success")
})

test_that("TP-A02 frontier and cost per success at the check inputs", {
  f0 <- agt_frontier(w = 100, P = 20, omega_a = 0.5, h = 40, model = "hazard")
  agt_near(c(f0$t_star, f0$ratio, f0$elasticity_P),
           c(132.8771237955, 10, -0.4342944819), 1e-10)
  expect_identical(f0$case, "interval")
  f2 <- agt_frontier(100, 10, 0.5, h = 40, model = "hazard")
  agt_near(f2$t_star - f0$t_star, 40, 1e-10)
  c0 <- agt_cost(f0$t_star, P = 20, omega_a = 0.5, w = 100, h = 40,
                 model = "hazard")
  agt_near(c(c0$ratio, c0$attempts, c0$tokens, c0$cost),
           c(1, 10, 664.3856189775, 13287.7123795495), 1e-9)
  fv <- agt_frontier(100, 20, 0.5, mu_v = 0.05, h = 40, model = "hazard")
  agt_near(c(fv$t_star, fv$bound, fv$elasticity_P),
           c(109.4786237666, 172.8771237955, -0.3514098591), 1e-10)
  agt_near(agt_frontier(100, 1e-12, 0.5, mu_v = 0.05, h = 40,
                        model = "hazard")$t_star, 172.8771237955, 1e-10)
  fi <- agt_frontier(100, 20, 0.5, h = 40, model = "hazard",
                     detection = "immediate")
  agt_near(fi$t_star, 208.6108421687, 1e-8)
  fi5 <- agt_frontier(100, 20, 0.5, mu_v = 0.05, h = 40, model = "hazard",
                      detection = "immediate")
  agt_near(fi5$t_star, 204.6608700117, 1e-8)
  expect_identical(fi5$bound, Inf)
  agt_near(agt_cost(fi$t_star, 20, 0.5, w = 100, h = 40, model = "hazard",
                    detection = "immediate")$ratio, 1, 1e-8)
  ce <- agt_cost(60, 20, 0.5, w = 100, h = 40, model = "hazard")
  ci <- agt_cost(60, 20, 0.5, w = 100, h = 40, model = "hazard",
                 detection = "immediate")
  agt_near(c(ce$cost, ci$cost, ci$hours_per_attempt),
           c(1697.0562748477, 1055.1450981993, 37.3050127036), 1e-9)
  agt_near(agt_cost(60, 20, 0.5, w = 100, fee = 0.5, h = 40,
                    model = "hazard")$cost, 1698.4704884101, 1e-9)
  fn <- agt_frontier(10, 20, 0.5, h = 40, model = "hazard")
  expect_identical(fn$case, "never")
  expect_identical(fn$t_star, 0)
  expect_output(print(f0), "every attempt verified")
})

test_that("TP-A03 frontier under three curves; elasticities", {
  cur <- list(list("hazard", NULL), list("weibull", 0.7),
              list("logistic", 0.61888))
  ex <- rbind(c(132.8771237955, 1.3010299957, -0.4342944819, 109.4786237666,
                172.8771237955),
              c(222.2814257152, 1.4563561193, -0.6204206884, 168.5506665073,
                323.7209145506),
              c(1392.9840887334, 3.3446617472, -1.7953579226, 659.6347195970,
                4659.0605960558))
  el5 <- c(-0.35140986, -0.50201408, -1.26731147)
  for (i in seq_along(cur)) {
    m <- cur[[i]][[1]]; s <- cur[[i]][[2]]
    a <- agt_frontier(100, 20, 0.5, h = 40, model = m, shape = s)
    b <- agt_frontier(100, 10, 0.5, h = 40, model = m, shape = s)
    v <- agt_frontier(100, 20, 0.5, mu_v = 0.05, h = 40, model = m, shape = s)
    agt_near(c(a$t_star, b$t_star / a$t_star, a$elasticity_P, v$t_star, v$bound),
             ex[i, ], 1e-9)
    g <- function(P) log(agt_frontier(100, P, 0.5, mu_v = 0.05, h = 40,
                                      model = m, shape = s)$t_star)
    num <- (g(20 * exp(1e-6)) - g(20 * exp(-1e-6))) / 2e-6
    agt_near(v$elasticity_P, num, 1e-7)
    agt_near(v$elasticity_P, el5[i], 5e-9)
  }
})

test_that("TP-A04 early detection: hours per attempt (simulation re-run)", {
  ci <- agt_cost(60, 20, 0.5, w = 100, h = 40, model = "hazard",
                 detection = "immediate")
  agt_near(ci$hours_per_attempt, 37.305013, 5e-7)
  sim <- agt_seeded(1, mean(pmin(stats::rexp(2e6, log(2) / 40), 60)))
  agt_near(sim, 37.306546, 5e-7)
  expect_lt(abs(sim - ci$hours_per_attempt), 0.01)
})

test_that("TP-A05 branching multiplier", {
  x <- agt_multiplier(0.6, T0 = 5000)
  agt_near(c(x$M, x$var, x$elasticity, x$tokens), c(2.5, 9.375, 1.5, 12500),
           1e-10)
  agt_near(agt_multiplier(0.6, var_off = 0)$var, 0, 1e-12)
  d3 <- agt_multiplier(0.6, depth = 3)
  agt_near(c(d3$M, d3$var, d3$elasticity), c(2.176, 3.44256, 0.9044117647), 1e-10)
  d5 <- agt_multiplier(1.2, depth = 5)
  agt_near(c(d5$M, d5$var, d5$elasticity), c(9.92992, 143.366956032, 3.021172376),
           1e-9)
  b1 <- agt_multiplier(1, depth = 5)
  agt_near(c(b1$M, b1$var), c(6, 55), 1e-10)
  d200 <- agt_multiplier(0.6, depth = 200)
  agt_near(c(d200$M, d200$var), c(2.5, 9.375), 1e-10)
  expect_error(agt_multiplier(1.2), "depth cap")
  ## v1 mean multiplier (KF-A10): 2.5 ln 1.8 over U[0.1, 0.5]; 2 ln 2 over U[0, 0.5]
  m1 <- stats::integrate(function(b) 1 / (1 - b), 0.1, 0.5)$value / 0.4
  m0 <- stats::integrate(function(b) 1 / (1 - b), 0, 0.5)$value / 0.5
  agt_near(c(m1, m0), c(1.469467, 1.386294), 5e-7)
  expect_output(print(x), "agt_multiplier")
  skip_on_cran()
  tot <- agt_seeded(2, replicate(1e5, {
    n <- 1; z <- 1
    while (z > 0) { z <- stats::rpois(1, 0.6 * z); n <- n + z }
    n
  }))
  agt_near(c(mean(tot), stats::var(tot), 1 - 1 / mean(tot)),
           c(2.50586, 9.36528, 0.600935), 5e-6)
})

test_that("TP-A06 batching efficiency in tokens", {
  b <- agt_batch_eff(c(1, 2, 10, 52, 1e6), o = 0.8, T0 = 1e4)
  expect_s3_class(b, "agt_batch")
  agt_near(b$Pi, c(1, 1.666666667, 3.571428571, 4.642857143, 4.99998), 5e-10)
  agt_near(b$bound, rep(5, 5), 1e-12)
  agt_near(b$vartheta, c(0.8, 0.666666666667, 0.285714285714, 0.071428571429,
                         0.000003999984), 1e-12)
  agt_near(b$vartheta_secant, c(NA, 0.7369655942, 0.5528419687, 0.3885687772,
                                0.1164947112), 1e-10)
  agt_near(b$T_eff[1:4], c(10000, 12000, 28000, 112000), 1e-10)
  agt_near(b$T_eff[5], 2000008000, 1e-12, rel = TRUE)
  ## o needed for Pi = 52 and Pi = 50 at D = 52
  o52 <- 1 - (52 / 52 - 1) / 51; o50 <- 1 - (52 / 50 - 1) / 51
  agt_near(c(o52, o50), c(1, 0.9992156863), 1e-10)
  agt_near(agt_batch_eff(52, o = o50)$Pi, 50, 1e-10)
  agt_near(agt_batch_eff(52, o = 1)$Pi, 52, 1e-12)
  lp <- function(D) log(agt_batch_eff(D, o = 0.8)$Pi)
  num <- (lp(10 * exp(1e-6)) - lp(10 * exp(-1e-6))) / 2e-6
  agt_near(num, 0.2857142858, 1e-8)
  expect_output(print(b), "agt_batch")
})

test_that("TP-A07 batching in money: cached separate calls (A-02)", {
  o <- agt_batch_eff(c(2, 10, 52), T_com = 8000, T_sub_in = 500,
                     T_sub_out = 1500, price = pO)
  agt_near(o$cost_separate, c(0.128, 0.64, 3.328), 1e-10)
  agt_near(o$cost_cached, c(0.1056, 0.3744, 1.7856), 1e-10)
  agt_near(o$cost_batched, c(0.096, 0.352, 1.696), 1e-10)
  agt_near(o$Pi, c(1.6666666667, 3.5714285714, 4.6428571429), 1e-10)
  agt_near(o$Pi_cost, c(1.3333333333, 1.8181818182, 1.9622641509), 1e-10)
  agt_near(o$o_c, rep(0.5, 3), 1e-12)
  agt_near(o$Pi_cache, c(1.1, 1.0636363636, 1.0528301887), 1e-10)
  agt_near(o$Pi_cache_limit, rep(1.05, 3), 1e-12)
  expect_equal(attr(o, "o"), 0.8)
  agt_near(1 - (8000 / 1e4 + 0) , 0.2, 1e-12)
  expect_error(agt_batch_eff(2, o = 0.86, T0 = 1e4, T_sub_out = 1500), "output tokens cannot be shared")
  agt_near(agt_batch_eff(2, o = 0.85, T0 = 1e4, T_sub_out = 1500)$Pi,
           2 / 1.15, 1e-12)
  f52 <- agt_batch_eff(52, T_com = 8000, T_sub_in = 500, T_sub_out = 1500,
                       price = pF)
  agt_near(c(f52$cost_separate, f52$cost_cached, f52$cost_batched, f52$Pi,
             f52$Pi_cost, f52$Pi_cache, f52$Pi_cache_limit),
           c(6.656, 3.4896, 3.392, 4.6428571429, 1.9622641509, 1.0287735849,
             1.025), 1e-10)
  ## v0.2: the saving is the write premium plus the D - 1 reads
  agt_near(o$saving_cached, c(0.0096, 0.0224, 0.0896), 1e-12)
  agt_near(o$saving_write, rep(0.008, 3), 1e-12)
  agt_near(o$saving_reads, c(0.0016, 0.0144, 0.0816), 1e-12)
  agt_near(o$saving_cached / o$cost_cached,
           c(0.0909090909, 0.0598290598, 0.0501792115), 1e-10)
  splits <- list(c(8000, 500, 1500), c(50000, 100, 200), c(20000, 200, 300),
                 c(2000, 500, 4000))
  ex <- rbind(c(1.1, 1.075, 1.0636363636, 1.0528301887, 1.0500149985, 1.05),
              c(1.2873563218, 1.4054054054, 1.5737704918, 2.3059701493,
                3.2633484163, 3.2727272727),
              c(1.2564102564, 1.3157894737, 1.3783783784, 1.5166051661,
                1.5877790834, 1.5882352941),
              c(1.0139534884, 1.0086124402, 1.006763285, 1.0052434457,
                1.0048799524, 1.0048780488))
  dirs <- c("decreasing", "increasing", "increasing", "decreasing")
  for (i in seq_along(splits)) {
    sp <- splits[[i]]
    z <- agt_batch_eff(c(2, 5, 10, 52, 1e4), T_com = sp[1], T_sub_in = sp[2],
                       T_sub_out = sp[3], price = pO)
    agt_near(c(z$Pi_cache, z$Pi_cache_limit[1]), ex[i, ], 1e-10)
    expect_identical(attr(z, "cache_direction"), dirs[i])
    if (dirs[i] == "increasing") expect_true(all(diff(z$Pi_cache) > 0)) else
      expect_true(all(diff(z$Pi_cache) < 0))
  }
  agt_near(attr(agt_batch_eff(2, T_com = 8000, T_sub_in = 500, T_sub_out = 1500,
                              price = pO), "cache_condition"), c(6400, 25600), 1e-9)
  agt_near(attr(agt_batch_eff(2, T_com = 50000, T_sub_in = 100, T_sub_out = 200,
                              price = pO), "cache_condition"), c(40000, 3520), 1e-9)
  ## identity of P-A9(b) against the direct ratio
  DD <- c(2:200, 1e4)
  z <- agt_batch_eff(DD, T_com = 50000, T_sub_in = 100, T_sub_out = 200,
                     price = pO)
  cs <- (4 * 100 + 20 * 200) / 1e6
  idt <- 1 + ((5 - 4) + (DD - 1) * 0.2) * 50000 / (4 * 50000 + DD * 1e6 * cs)
  agt_near(z$Pi_cache, idt, 1e-12)
})

test_that("TP-A08 batch widths: target, hazard (all), retry of failed", {
  expect_identical(agt_batch_threshold(0.8, share = 0.9)$D_target, 36)
  expect_identical(agt_batch_threshold(0.8, target = 4)$D_target, 16)
  expect_identical(agt_batch_threshold(0.8, target = 5)$D_target, Inf)
  agt_near(agt_batch_eff(c(36, 16), o = 0.8)$Pi, c(4.5, 4), 1e-12)
  th <- agt_batch_threshold(0.8, t1 = 0.25, h = 40)
  agt_near(c(th$lam, th$D_opt_cont, th$ratio_at_opt, th$D_be_cont),
           c(0.0043321699, 28.4520085736, 0.2569335127, 370.0265927067), 1e-8)
  expect_identical(c(th$D_opt, th$D_be), c(28, 370))
  fp <- (1 - 0.8) / (1 + (th$D_opt_cont - 1) * 0.2) + th$lam - 1 / th$D_opt_cont
  expect_lt(abs(fp), 1e-12)
  r10 <- agt_truth(design = "batch", par = list(D = 10, t1 = 0.25))$ratio
  r52 <- agt_truth(design = "batch", par = list(D = 52, t1 = 0.25))$ratio
  agt_near(c(r10, r52), c(0.2911326869, 0.2686383369), 1e-10)
  t2 <- agt_batch_threshold(0.003, t1 = 0.25, h = 40)
  expect_false(t2$pays); expect_identical(t2$D_opt, 1)
  t3 <- agt_batch_threshold(1, t1 = 0.25, h = 40)
  agt_near(c(t3$D_opt_cont, t3$D_be_cont), c(230.8312065422, 1720.8210130348),
           1e-8)
  t4 <- agt_batch_threshold(0.8, t1 = 4, h = 40)
  agt_near(c(t4$lam, t4$D_opt_cont, t4$D_be_cont),
           c(0.0693147181, 5.8554313462, 21.7875762645), 1e-8)
  expect_identical(t4$D_opt, 6)
  dd <- seq(1, 400, by = 0.5)
  expect_gte(min(diff(.agt_f_all(dd, 0.8, th$lam), differences = 2)), 0)
  ER <- c(1.0086644476, 1.0425843808, 1.2026770725, 1.5832983970)
  r1 <- c(0.6017216774, 0.2830461998, 0.2184227406, 0.2063058165)
  r4 <- c(0.6251055592, 0.3154845679, 0.2315484559, 0.2099110585)
  for (k in 1:4) {
    D <- c(2, 10, 52, 200)[k]
    a <- agt_truth(design = "batch", par = list(D = D, t1 = 0.25, retry = "failed"))
    b <- agt_truth(design = "batch", par = list(D = D, t1 = 4, retry = "failed"))
    agt_near(c(a$rounds, a$ratio, b$ratio), c(ER[k], r1[k], r4[k]), 1e-10)
  }
  rf <- vapply(2:300, function(D) agt_truth(design = "batch",
               par = list(D = D, retry = "failed"))$ratio, numeric(1))
  agt_near(max(rf), 0.6251055592, 1e-10)
  expect_true(all(diff(rf) < 0))
  tf <- agt_batch_threshold(0.8, t1 = 0.25, h = 40, retry = "failed")
  expect_true(tf$pays)
  expect_identical(c(tf$D_opt, tf$D_be), c(Inf, Inf))
  expect_output(print(th), "agt_threshold")
})

test_that("TP-A09 context limits: widest batch and longest chain", {
  x <- agt_context_limit(1e6, 1e4, o = 0.8, T_out0 = 1500, T_win_out = 128000)
  expect_identical(c(x$D_ctx, x$D_out, x$D_max), c(496, 85, 85))
  agt_near(agt_batch_eff(c(496, 497), o = 0.8, T0 = 1e4)$T_eff, c(1e6, 1002000),
           1e-8)
  ch <- agt_context_limit(1e6, 1e4, mode = "chain")
  expect_identical(ch$n_max, 100)
  agt_near(c(ch$processed, ch$fresh, ch$reread, ch$reread_share),
           c(50500000, 1e6, 49500000, 0.9801980198), 1e-8)
  agt_near(ch$reread_share, 99 / 101, 1e-12)
  c5 <- agt_context_limit(1e6, 1e4, mode = "chain", carry = 0.05)
  expect_identical(c5$n_max, 36)
  agt_near(c(c5$C_n, c5$processed), c(958363.2272, 12925627.7711), 1e-4)
  agt_near(c5$reread_share, 0.9258555759, 1e-10)
  agt_near(1e4 * (1.05^37 - 1) / 0.05, 1016281.3886, 1e-4)
  expect_gt(1e4 * (1.05^37 - 1) / 0.05, 1e6)
  expect_output(print(c5), "chain")
})

test_that("TP-A10 log summary on synthetic session totals (counts only)", {
  logs <- agt_logs()
  expect_warning(s <- agt_log_summary(logs, price = pO), "fewer than 10 sessions")
  expect_s3_class(s, "agt_log")
  agt_near(s$totals, c(115000, 230000, 600000, 13500000), 0)
  expect_identical(names(s$totals), c("in", "out", "cw", "cr"))
  agt_near(s$T, 14445000, 0)
  agt_near(s$mix, c(0.0079612323, 0.0159224645, 0.0415368640, 0.9345794393),
           1e-10)
  agt_near(c(s$P, s$read_share, s$tokens_per_session, s$tokens_per_call),
           c(0.7448944271, 0.9497010200, 2889000, 51589.2857142857), 1e-10)
  agt_near(c(s$calls_per_root, s$se_calls_per_root, s$df),
           c(12.7272727273, 1.2262531592, 4), 1e-10)
  agt_near(s$ci_calls_per_root, c(9.3226481458, 16.1318973087), 1e-10)
  agt_near(stats::qt(0.975, 4), 2.7764451052, 1e-10)
  agt_near(c(s$b_hat, s$se_b_hat), c(0.9214285714, 0.0075702363), 1e-10)
  agt_near(s$ci_b_hat, c(0.8927343407, 0.9380110113), 1e-10)
  l2 <- logs; l2$task_hours <- c(2, 5, 1, 8, 3)
  agt_near(suppressWarnings(agt_log_summary(l2, pO))$omega_hat, 0.7602631579,
           1e-10)
  ## refused inputs: the message names the column, never the value
  l3 <- logs; l3$prompt_text <- "x"
  bad <- list(l3, within(logs, session[1] <- "s1 secret prompt text"),
              within(logs, model[2] <- paste(rep("m", 70), collapse = "")),
              within(logs, model[3] <- "<script>"),
              within(logs, model[4] <- "Opus 5.5 merger draft"),
              within(logs, model[5] <- "Opus 5.5"))
  for (b in bad) {
    msg <- tryCatch({ suppressWarnings(agt_log_summary(b)); "" },
                    error = function(e) conditionMessage(e))
    expect_true(nzchar(msg))
    expect_true(grepl("token counts only|'session'|'model'", msg))
    expect_false(grepl("secret|mmmmm|<script>|merger|Opus", msg))
  }
  lt <- logs; lt$session <- 1:5
  expect_s3_class(suppressWarnings(agt_log_summary(lt)), "agt_log")
  by <- suppressWarnings(agt_log_summary(logs, pO, by = "date"))
  expect_identical(nrow(by$table), 5L)
  agt_near(sum(by$table$T), s$T, 0)
  expect_output(print(s), "counts only")
})

test_that("TP-A11 METR's logistic reproduced on D19 (fetch-only)", {
  f <- agt_fetch_file("D19", "5cdbe6583f0ebb33.json")
  skip_if(is.na(f), "D19 is fetch-only; set AINFERECON_DATA_DIR")
  skip_if_not_installed("jsonlite")
  pan <- agt_d19_panels(f)
  expect_identical(length(pan), 6L)
  ## all six panels: unpenalised weighted logistic in ln minutes
  for (p in pan) {
    L <- agt_horizon_fit(p$d, weight = "wgt", cluster = "fam")
    icpt_min <- L$coef[["icpt"]] - L$coef[["lslope"]] * log(60)
    ## spec section 2.2: within 7.1e-6 and 7.6e-7 (printed to two digits;
    ## the largest slope difference is 7.63e-7)
    expect_lt(abs(icpt_min - p$pub$logit_intercept), 7.1e-6)
    expect_lt(abs(L$coef[["lslope"]] - p$pub$logit_slope_per_ln_minute), 7.65e-7)
    expect_lt(abs(L$h_minutes - p$pub$horizon_minutes), 0.005)
  }
  std <- pan[grepl("^Standard estimates", vapply(pan, `[[`, "", "title"))]
  expect_identical(length(std), 2L)
  ex <- list(
    "GPT-6 Astra" = list(
      icpt = 2.38170307, lslope = -0.64445950, icpt_min = 5.02034231,
      pub = c(5.02034, -0.644459, 2416.33), h = 40.27213609, nu = 0.64445950,
      se_nu = 0.2262093348, h80 = 4.68592644, se = c(0.86850071, 0.48709878),
      dci = c(7.079241, 229.098689, 15.429510, 105.113185),
      fci = c(11.729266, 5087.562568, 18.794376, 189.191083),
      W = c(38.99712480, 0.56708463, 0.3024802098), z = -1.875318,
      Hz = 33.20366257, wll = c(-67.808922, -67.159121, -75.485348),
      Wstart = -67.1591212330,
      C = c(0.972923115, 40.96695902, 39.34457347, 0.520304256, 13.88565003,
            111.4816705, 0.7631785568), Cwll = -68.0127124531,
      dLC = 0.2037904783),
    "Claude Opus 5.5" = list(
      icpt = 2.26661246, lslope = -0.61887999, icpt_min = 4.80052039,
      pub = c(4.80052, -0.618880, 2337.38), h = 38.95638250, nu = 0.61887999,
      se_nu = 0.1865960722, h80 = 4.14721690, se = c(0.88338964, 0.47329308),
      dci = c(6.646871, 228.317933, 15.336814, 98.951433),
      fci = c(10.898953, 1851.420466, 18.125228, 162.075597),
      W = c(37.09833296, 0.55022610, 0.2638107230), z = -2.264601,
      Hz = 31.28226669, wll = c(-70.254164, -69.484884, -78.894940),
      Wstart = -69.4848843153,
      C = c(0.9671858431, 40.31446172, 38.37392643, 0.5398065224, 13.02457654,
            113.0599698, 0.6284163011), Cwll = -70.9593778584,
      dLC = 0.7052140689))
  for (p in std) {
    e <- ex[[p$pub$model]]
    expect_false(is.null(e))
    d <- p$d
    expect_identical(nrow(d), 250L)
    expect_identical(length(unique(d$task)), 182L)
    expect_identical(length(unique(d$fam)), 59L)
    expect_warning(agt_horizon_fit(d, weight = "wgt"), "rows repeat")
    F <- agt_four_fits(d, weight = "wgt", cluster = "fam")
    L <- F$L
    L0 <- agt_horizon_fit(d, weight = "wgt", cluster = "fam", vcov = "HC1")
    Ld <- agt_horizon_fit(d, weight = "wgt", cluster = "fam", ci = "delta")
    L0d <- agt_horizon_fit(d, weight = "wgt", cluster = "fam", vcov = "HC1",
                           ci = "delta")
    icpt_min <- L$coef[["icpt"]] - L$coef[["lslope"]] * log(60)
    agt_near(icpt_min, e$pub[1], 5e-6)
    agt_near(L$coef[["lslope"]], e$pub[2], 1e-6)
    agt_near(L$h_minutes, e$pub[3], 0.005)
    agt_near(c(L$coef, icpt_min), c(e$icpt, e$lslope, e$icpt_min), 1e-6, rel = TRUE)
    agt_near(c(L$h, L$shape, L$se_shape, L$h80), c(e$h, e$nu, e$se_nu, e$h80),
             1e-6, rel = TRUE)
    agt_near(c(L$se_ln_h, L0$se_ln_h), e$se, 1e-6, rel = TRUE)
    expect_identical(L$df, 58)
    agt_near(c(Ld$ci_h, L0d$ci_h), e$dci, 1e-6, rel = TRUE)
    agt_near(c(L$ci_h, L0$ci_h), e$fci, 1e-6, rel = TRUE)
    agt_near(c(F$W$h, F$W$shape, F$W$se_ln_shape), e$W, 1e-6, rel = TRUE)
    agt_near(F$W$wald_shape1, e$z, 1e-4)
    agt_near(F$Hz$h, e$Hz, 1e-6, rel = TRUE)
    agt_near(c(L$wll, F$W$wll, F$Hz$wll), e$wll, 1e-6)
    agt_near(F$W$wll_starts, rep(e$Wstart, 2), 1e-8)
    expect_true(F$W$converged)
    agt_near(c(F$C$shape, F$C$hc, F$C$h, F$C$se_ln_h, F$C$ci_h, F$C$se_logit_Sbar),
             e$C, 1e-6, rel = TRUE)
    agt_near(F$C$wll, e$Cwll, 1e-8)
    agt_near(L$wll - F$C$wll, e$dLC, 1e-8)
    expect_lt(diff(range(F$C$wll_starts)), 1e-8)
    expect_lt(F$C$max_score, 1e-12)
    expect_true(L$extrapolated == FALSE)
    agt_near(L$time_range[2], 200, 1e-9)
  }
})

test_that("TP-A12 METR's TH1.1 per-agent fits on metr_tasks (D17)", {
  mt <- metr_tasks
  expect_identical(nrow(mt), 5207L)
  agents <- unique(mt$agent)
  expect_identical(length(agents), 23L)
  mh <- metr_horizon
  res <- do.call(rbind, lapply(agents, function(a) {
    d <- mt[mt$agent == a, ]
    d$succ <- d$n_success / d$n_runs
    F <- agt_four_fits(d, time = "human_minutes", success = "succ",
                       weight = "task_weight", cluster = "family",
                       time_unit = "minutes")
    L <- F$L
    icpt2 <- L$coef[["icpt"]] - L$coef[["lslope"]] * log(60)
    coef2 <- L$coef[["lslope"]] * log(2)
    cand <- mh[mh$release_date == d$release_date[1], ]
    j <- which.min(abs(log(cand$p50_minutes / L$h_minutes)))
    data.frame(agent = a, d_icpt = abs(icpt2 - d$icpt_pub[1]),
               d_coef = abs(coef2 - d$coef_pub[1]),
               rel = L$h_minutes / cand$p50_minutes[j] - 1,
               nu_W = F$W$shape, z = F$W$wald_shape1, wL = L$wll, wW = F$W$wll,
               wH = F$Hz$wll, wC = F$C$wll, Sbar = F$C$shape,
               dstart = diff(range(F$W$wll_starts)), conv = F$W$converged &&
                 F$C$converged)
  }))
  expect_lte(max(res$d_icpt), 1e-3)
  expect_lte(max(res$d_coef), 5e-4)
  expect_lte(max(abs(res$rel)), 5e-4)
  agt_near(c(max(res$d_icpt), max(res$d_coef), max(abs(res$rel))),
           c(0.000904, 0.000487, 0.000213), 5e-7)
  expect_identical(sum(res$nu_W < 1), 23L)
  expect_identical(sum(res$z < -1.96), 22L)
  expect_identical(sum(res$wL > res$wH), 23L)
  agt_near(range(res$wL - res$wH), c(1.0671, 27.1777), 5e-5)
  gLC <- res$wL - res$wC
  expect_identical(sum(gLC < 0), 2L)
  agt_near(c(range(gLC), stats::median(gLC)), c(-0.3323, 13.4083, 1.7529), 5e-5)
  expect_identical(sum(gLC < 1), 6L)
  agt_near(c(range(res$Sbar), stats::median(res$Sbar)), c(0.6460, 0.9938, 0.9531),
           5e-5)
  expect_identical(sum(res$wW > res$wL), 11L)
  expect_lt(max(res$dstart), 1e-8)
  expect_true(all(res$conv))
})

test_that("TP-A13 p80/p50 ratios of metr_horizon (D16)", {
  mh <- metr_horizon
  r <- mh$p80_minutes / mh$p50_minutes
  ch <- agt_success(h = 1, model = "hazard", level = 0.8)$t_at
  agt_near(ch, 0.3219280949, 1e-10)
  expect_identical(nrow(mh), 26L)
  expect_identical(sum(r < ch), 24L)
  agt_near(range(r), c(0.097209, 0.426168), 1e-6)
  agt_near(stats::median(log(4) / log(mh$p50_minutes / mh$p80_minutes)), 0.853109,
           1e-6)
  expect_setequal(mh$model_key[r >= ch], c("davinci_002", "gpt_3_5_turbo_instruct"))
})

test_that("TP-A14 doubling times: D16 (shipped) and D18 (fetch-only)", {
  mh <- metr_horizon
  f1 <- agt_horizon_fit(mh, what = "trend", h = "p50_minutes",
                        date = "release_date", subset = "is_sota", h_max = 960,
                        from = "2023-01-01")
  expect_identical(f1$n, 14L)
  expect_lt(abs(f1$dt_days - 128.744), 5e-4)
  agt_near(c(f1$dt_days, f1$se_dt, f1$ci_dt_days, f1$r2),
           c(128.743803, 9.899857, 110.269141, 154.654928, 0.933746), 1e-6)
  agt_near(attr(mh, "doubling_days")$from_2023_on,
           c(128.744, 104.428, 158.012), 0)
  fh <- agt_horizon_fit(mh, what = "trend", h = "p50_minutes",
                        date = "release_date", subset = "is_sota", h_max = 960,
                        from = "2023-01-01", vcov = "HC1")
  agt_near(fh$ci_dt_days, c(101.953874, 174.630660), 1e-6)
  f2 <- agt_horizon_fit(mh, what = "trend", h = "p50_minutes",
                        date = "release_date", subset = mh$is_sota, h_max = 960)
  expect_identical(f2$n, 17L)
  expect_lt(abs(f2$dt_days - 187.778), 5e-4)
  agt_near(f2$dt_days, 187.777544, 1e-6)
  f3 <- agt_horizon_fit(mh, what = "trend", h = "p50_minutes",
                        date = "release_date", subset = "is_sota",
                        from = as.Date("2023-01-01"))
  expect_identical(f3$n, 15L)
  agt_near(f3$dt_days, 124.765591, 1e-6)
  expect_output(print(f1), "doubling time")
  ## D18 (Q4 2026 Figure 10), fetch-only
  f <- agt_fetch_file("D18", "cad6b5d98261f80c.json")
  skip_if(is.na(f), "D18 is fetch-only; set AINFERECON_DATA_DIR")
  skip_if_not_installed("jsonlite")
  j18 <- jsonlite::fromJSON(f, simplifyVector = TRUE)
  mods <- j18$panels$tables[[1]]$rows[[1]]
  tr <- j18$panels$tables[[1]]$rows[[2]]
  d18 <- data.frame(h = mods$horizon_minutes, date = as.Date(mods$released),
                    frontier = mods$frontier)
  g <- agt_horizon_fit(d18, what = "trend", subset = "frontier")
  expect_identical(g$n, 12L)
  expect_lt(abs(g$dt_months - tr$doubling_months), 5e-6)
  expect_lt(abs(g$r2 - tr$r_squared), 5e-7)
  expect_lt(abs(g$fitted_ends[1] - tr$horizon_minutes_from), 1e-5)
  expect_lt(abs(g$fitted_ends[2] - tr$horizon_minutes_to), 5e-3)
  expect_identical(format(g$dates), c(tr$from, tr$to))
  agt_near(c(g$dt_months, g$se_dt_months, g$ci_dt_months, g$g_year),
           c(3.612747, 0.137587, 3.330163, 3.947736, 2.302338), 1e-6)
  gh <- agt_horizon_fit(d18, what = "trend", subset = "frontier", vcov = "HC1")
  agt_near(gh$ci_dt_months, c(3.352122, 3.917315), 1e-6)
  ## METR's intervals for the two Q4 2026 horizons [P] (fact F8)
  af <- mods[mods$model %in% c("GPT-6 Astra", "Claude Opus 5.5"), ]
  agt_near(sort(af$horizon_minutes / 60), c(38.956333, 40.272167), 1e-6)
})

test_that("TP-A15 frontier with four curves fitted on Opus 5.5 (D19, calibration)", {
  f <- agt_fetch_file("D19", "5cdbe6583f0ebb33.json")
  skip_if(is.na(f), "D19 is fetch-only; set AINFERECON_DATA_DIR")
  skip_if_not_installed("jsonlite")
  pan <- agt_d19_panels(f)
  p <- pan[vapply(pan, function(z) grepl("^Standard estimates", z$title) &&
                    identical(z$pub$model, "Claude Opus 5.5"), NA)][[1]]
  F <- agt_four_fits(p$d, weight = "wgt", cluster = "fam")
  ex <- list(Hz = rbind(c(241.4320538, Inf, -0.1869294914),
                        c(131.1038929, 135.1997073, -0.02986528419)),
             W = rbind(c(1521.674284, Inf, -0.3397321401),
                       c(501.6208388, 530.4650741, -0.05427820318)),
             L = rbind(c(219425.6207, Inf, -1.623533939),
                       c(3886.988866, 4537.503968, -0.1483051929)),
             C = rbind(c(309.2007061, Inf, -0.1881026558),
                       c(167.0172619, 172.2956695, -0.03021228209)))
  ext <- list(Hz = c(TRUE, FALSE), W = c(TRUE, TRUE), L = c(TRUE, TRUE),
              C = c(TRUE, FALSE))
  for (k in names(ex)) for (i in 1:2) {
    fr <- agt_frontier(w = 100, P = 0.95, omega_a = 0.5, mu_v = c(0, 0.05)[i],
                       curve = F[[k]])
    agt_near(c(fr$t_star, fr$bound, fr$elasticity_P), ex[[k]][i, ], 1e-8,
             rel = TRUE)
    expect_identical(fr$extrapolated, ext[[k]][i])
  }
  rL <- agt_frontier(100, 0.95, 0.5, curve = F$L)$t_star /
    agt_frontier(100, 0.95, 0.5, curve = F$C)$t_star
  agt_near(rL, 709.6543325, 1e-8, rel = TRUE)
  expect_output(print(agt_frontier(100, 0.95, 0.5, curve = F$L)), "calibration")
})

test_that("TP-A16 horizon fit on simulated data: recovery and coverage", {
  x <- agt_sim(200, "horizon", seed = 20261203)
  Lm <- agt_horizon_fit(x$data, weight = "n_runs", weight_type = "frequency",
                        vcov = "model")
  Lh <- agt_horizon_fit(x$data, weight = "n_runs", weight_type = "frequency")
  expect_identical(Lh$vcov_type, "HC1")
  agt_near(c(Lm$h, Lm$shape, Lm$se_ln_h, Lh$se_ln_h),
           c(1.85568396, 0.80507461, 0.08467229, 0.08348656), 1e-8)
  agt_near(Lh$ci_h, c(1.57532608, 2.19306111), 1e-8)
  expect_identical(Lh$df, 198)
  expect_identical(Lm$df, Inf)
  xw <- agt_sim(400, "horizon", par = list(model = "weibull", shape = 0.7),
                seed = 11)$data
  Ww <- agt_horizon_fit(xw, model = "weibull", weight = "n_runs")
  Hw <- agt_horizon_fit(xw, model = "hazard", weight = "n_runs")
  agt_near(c(Ww$h, Ww$shape, Ww$wald_shape1, Hw$h),
           c(1.96058800, 0.70445698, -11.242984, 2.15829988), 1e-6)
  xh <- agt_sim(400, "horizon", par = list(model = "hazard"), seed = 12)$data
  Wh <- agt_horizon_fit(xh, model = "weibull", weight = "n_runs")
  agt_near(c(Wh$shape, Wh$wald_shape1, Wh$h), c(0.97601267, -0.808361, 2.01756377),
           1e-6)
  skip_on_cran()
  rep1 <- function() {
    dd <- agt_sim(200, "horizon")$data
    fm <- agt_horizon_fit(dd, weight = "n_runs", weight_type = "frequency",
                          vcov = "model")
    fh <- agt_horizon_fit(dd, weight = "n_runs", weight_type = "frequency")
    lh <- log(fm$h)
    c(lnh = lh, se_m = fm$se_ln_h, se_hc = fh$se_ln_h,
      cov_m = abs(lh - log(2)) < stats::qnorm(0.975) * fm$se_ln_h,
      cov_hc = abs(lh - log(2)) < stats::qt(0.975, 198) * fh$se_ln_h,
      cov_fm = fm$ci_h[1] < 2 & 2 < fm$ci_h[2],
      cov_fh = fh$ci_h[1] < 2 & 2 < fh$ci_h[2])
  }
  mc <- agt_seeded(7, t(replicate(500, rep1())))
  agt_near(c(mean(mc[, "lnh"]), stats::sd(mc[, "lnh"]), mean(mc[, "se_m"]),
             mean(mc[, "se_hc"])), c(0.691279, 0.086983, 0.083650, 0.083641),
           5e-7)
  agt_near(colMeans(mc[, c("cov_m", "cov_hc", "cov_fm", "cov_fh")]),
           c(0.928, 0.928, 0.930, 0.930), 1e-12)
  mc2 <- agt_seeded(9, t(replicate(2000, rep1())))
  cv <- colMeans(mc2[, c("cov_m", "cov_fm", "cov_fh")])
  agt_near(cv, c(0.9460, 0.9470, 0.9450), 1e-12)
  expect_true(all(abs(cv - 0.95) <= 0.015))
})

test_that("TP-A17 trend fit on simulated data: recovery and coverage", {
  x <- agt_sim(15, "trend", seed = 20261204)$data
  ft <- agt_horizon_fit(x, what = "trend")
  agt_near(ft$dt_months, 4.00125165, 1e-8)
  agt_near(ft$ci_dt_months, c(3.598012, 4.506285), 1e-6)
  expect_identical(names(agt_truth("trend")), c("design", "dt_months", "g_year"))
  skip_on_cran()
  g0 <- log(2) / (4 * 365.25 / 12)
  mt <- agt_seeded(8, t(replicate(1000, {
    z <- agt_sim(15, "trend")$data
    f <- agt_horizon_fit(z, what = "trend")
    c(g = f$g_day, cov = abs(f$g_day - g0) < stats::qt(0.975, 13) * f$se_g,
      dt = f$dt_months)
  })))
  agt_near(c(mean(mt[, "g"]), g0), c(0.0056869909, 0.0056932007), 5e-11)
  agt_near(mean(mt[, "cov"]), 0.940, 1e-12)
  expect_lte(abs(mean(mt[, "cov"]) - 0.95), 0.02)
  agt_near(stats::median(mt[, "dt"]), 3.998066, 5e-7)
})

test_that("TP-A18 sessions, branching and batch designs against agt_truth", {
  chk <- function(v, truth, ref, tol = 1e-6) {
    se <- stats::sd(v) / sqrt(length(v))
    expect_lt(abs(mean(v) - truth), 4 * se)
    agt_near(mean(v), ref, tol)
  }
  b1 <- agt_sim(20000, "batch", seed = 20261209)
  tb1 <- agt_truth(b1)
  agt_near(c(tb1$tokens_per_subtask, tb1$rounds, tb1$ratio), c(5600, 2, 0.522498),
           5e-7)
  chk(b1$data$tokens_per_subtask, tb1$tokens_per_subtask, 5549.88, 1e-6)
  agt_near(mean(b1$data$rounds), 1.9821, 1e-10)
  b2 <- agt_sim(20000, "batch", par = list(retry = "failed"), seed = 20261209)
  tb2 <- agt_truth(b2)
  agt_near(c(tb2$tokens_per_subtask, tb2$rounds, tb2$ratio),
           c(3381.2799, 1.547166, 0.315485), 5e-5)
  chk(b2$data$tokens_per_subtask, tb2$tokens_per_subtask, 3372.57, 1e-6)
  agt_near(mean(b2$data$rounds), 1.5396, 1e-10)
  s1 <- agt_sim(20000, "sessions", seed = 20261205)
  ts1 <- agt_truth(s1)
  agt_near(c(ts1$attempts, ts1$tokens, ts1$cost), c(1.414214, 14.142136, 424.264069),
           5e-7)
  chk(s1$data$attempts, ts1$attempts, 1.412250)
  chk(s1$data$tokens, ts1$tokens, 14.1225)
  chk(s1$data$cost, ts1$cost, 423.675)
  skip_on_cran()
  s2 <- agt_sim(20000, "sessions", par = list(detection = "immediate"),
                seed = 20261206)
  ts2 <- agt_truth(s2)
  agt_near(c(ts2$hours, ts2$cost), c(23.903354, 339.033541), 5e-7)
  chk(s2$data$hours, ts2$hours, 23.963432)
  chk(s2$data$cost, ts2$cost, 339.634321)
  br <- agt_sim(50000, "branching", seed = 20261207)
  tbr <- agt_truth(br)
  agt_near(c(tbr$M, tbr$var, tbr$tokens), c(2.5, 9.375, 14164.3557), 5e-5)
  chk(br$data$calls, tbr$M, 2.4987)
  agt_near(stats::var(br$data$calls), 9.291864, 5e-7)
  chk(br$data$tokens, tbr$tokens, 14188.6604, 5e-5)
  agt_near(1 - 1 / mean(br$data$calls), 0.599792, 5e-7)
  bd <- agt_sim(50000, "branching", par = list(b = 1.2, depth = 5),
                seed = 20261208)
  tbd <- agt_truth(bd)
  agt_near(c(tbd$M, tbd$var), c(9.92992, 143.366956), 5e-7)
  chk(bd$data$calls, tbd$M, 9.95436)
  agt_near(stats::var(bd$data$calls), 144.226122, 5e-7)
})

test_that("TP-A19 simulator conventions: seed rule and names", {
  set.seed(1)
  s0 <- .Random.seed
  x1 <- agt_sim(200, "horizon", seed = 20261203)
  expect_identical(.Random.seed, s0)
  expect_identical(sum(x1$data$n_success), 1015L)
  agt_near(x1$data$time[1], 2.6114333663, 1e-10)
  set.seed(1)
  x2 <- agt_sim(5, "horizon")
  expect_false(identical(.Random.seed, s0))
  expect_null(x2$seed)
  nm <- list(horizon = c("design", "h", "shape", "model", "h80"),
             trend = c("design", "dt_months", "g_year"),
             sessions = c("design", "attempts", "hours", "tokens", "cost"),
             branching = c("design", "b", "M", "var", "tokens"),
             batch = c("design", "tokens_per_subtask", "separate_per_subtask",
                       "ratio", "rounds"))
  for (d in names(nm)) expect_identical(names(agt_truth(d)), nm[[d]])
  expect_identical(names(agt_truth(x1)), nm$horizon)
  expect_s3_class(x1, "agt_sim")
  expect_output(print(x1), "simulation inputs")
  expect_error(agt_sim(10, "horizon", par = list(foo = 1)), "Unknown")
})

test_that("TP-A20 validation", {
  expect_error(agt_frontier(100, 20, 0.5, h = 40), "required")
  expect_error(agt_success(1, h = 40), "required")
  expect_error(agt_cost(1, 20, 0.5, h = 40), "required")
  expect_error(agt_frontier(100, 20, 0.5, h = 40, model = "hazard_ceiling"),
               "shape")
  expect_error(agt_frontier(100, 20, 0.5, h = 40, model = "hazard_ceiling",
                            shape = 0.5), "shape")
  expect_error(agt_frontier(100, 20, 0.5, h = 40, model = "hazard_ceiling",
                            shape = 1.01), "shape")
  for (m in list(list("logistic", 0.6), list("weibull", 0.7),
                 list("hazard_ceiling", 0.96))) {
    expect_error(agt_frontier(100, 20, 0.5, h = 40, model = m[[1]],
                              shape = m[[2]], detection = "immediate"),
                 "immediate")
    expect_error(agt_cost(10, 20, 0.5, h = 40, model = m[[1]], shape = m[[2]],
                          detection = "immediate"), "immediate")
  }
  expect_error(agt_frontier(100, 20, 0.5, h = 40, model = "hazard",
                            verify = "some"), "verify")
  expect_error(agt_multiplier(1.2), "depth cap")
  expect_error(agt_batch_eff(2, o = 1.2), "'o'")
  expect_error(agt_batch_eff(2, o = 0.9, T0 = 1e4, T_sub_out = 1500), "output tokens cannot be shared")
  pr <- tok_price(p = pO, long = list(threshold = 2e5, factor = 2))
  expect_error(agt_batch_eff(100, T_com = 8000, T_sub_in = 500, T_sub_out = 1500,
                             price = pr), "prompt-size pricing")
  expect_s3_class(agt_batch_eff(10, T_com = 8000, T_sub_in = 500,
                                T_sub_out = 1500, price = pr), "agt_batch")
  logs <- agt_logs()
  for (v in c(paste(rep("a", 65), collapse = ""), "XYZ12345", "s1")) {
    l <- logs; l$session[1] <- v
    msg <- tryCatch({ suppressWarnings(agt_log_summary(l)); "" },
                    error = function(e) conditionMessage(e))
    expect_true(grepl("'session'", msg))
    expect_false(grepl(v, msg, fixed = TRUE))
  }
  l <- logs; l$cr <- I(as.list(l$cr))
  expect_error(agt_log_summary(l), "list columns")
  l <- logs; l$date <- as.POSIXct("2026-11-30 10:00:00", tz = "UTC") + 0:4
  expect_error(agt_log_summary(l), "'date'")
  expect_error(agt_log_summary(logs[, c("session", "model")]), "token column")
  ## positive slope: h = NA with a warning
  dpos <- data.frame(time = exp(seq(-2, 2, length.out = 30)),
                     success = seq(0.1, 0.9, length.out = 30))
  expect_warning(fp <- agt_horizon_fit(dpos), "not negative")
  expect_true(is.na(fp$h))
  ## "model" variance needs frequency weights
  s <- agt_sim(100, "horizon", seed = 3)$data
  expect_error(agt_horizon_fit(s, weight = "n_runs", vcov = "model"), "frequency")
  ## repeated rows without cluster: warning
  s2 <- rbind(s, s)
  expect_warning(agt_horizon_fit(s2, weight = "n_runs"), "rows repeat")
  s2$id <- rep(s$task, 2)
  expect_warning(agt_horizon_fit(s2, weight = "n_runs", id = "id"), "rows repeat")
  expect_silent(agt_horizon_fit(s, weight = "n_runs", id = "task"))
  ## Fieller set unbounded: (0, Inf) with a warning
  dfl <- data.frame(time = exp(seq(-2, 2, length.out = 20)),
                    success = 0.5 + rep(c(0.3, -0.3), 10) -
                      0.02 * seq(-2, 2, length.out = 20))
  expect_warning(ff <- agt_horizon_fit(dfl), "unbounded")
  expect_identical(ff$ci_h, c(0, Inf))
  ## ceiling fit with Sbar <= 1/2: h = NA with a warning
  dce <- data.frame(time = exp(seq(-3, 3, length.out = 40)),
                    success = 0.3 * exp(-0.01 * exp(seq(-3, 3, length.out = 40))))
  w <- character(0)
  fc <- withCallingHandlers(agt_horizon_fit(dce, model = "hazard_ceiling"),
                            warning = function(e) {
                              w <<- c(w, conditionMessage(e))
                              invokeRestart("muffleWarning")
                            })
  expect_true(any(grepl("no 50% horizon", w)))
  expect_true(is.na(fc$h))
  agt_near(fc$shape, 0.3, 1e-3)
  ## largest score above 1e-6: converged = FALSE with a warning
  ## (the rule is absolute, so weights of 1e12 put the attainable score above it)
  sw <- s; sw$w <- 1e12
  expect_warning(fnc <- agt_horizon_fit(sw, model = "hazard", weight = "w"),
                 "converged = FALSE")
  expect_false(fnc$converged)
  ## trend with a non-positive growth rate
  xt <- agt_sim(15, "trend", seed = 20261204)$data
  xt$h <- rev(xt$h)
  expect_warning(ftr <- agt_horizon_fit(xt, what = "trend"), "not positive")
  expect_true(is.na(ftr$dt_days))
  ## other argument checks
  expect_error(agt_horizon_fit(s, vcov = "cluster"), "cluster")
  expect_error(agt_horizon_fit(s, what = "trend"), "Column")
  expect_error(agt_success(-1, h = 40, model = "hazard"), "'t'")
  expect_error(agt_cost(1, 20, 0.5, mu_v = 0.1, h = 40, model = "hazard"), "'w'")
  expect_error(agt_success(1, h = 40, model = "hazard", shape = 2), "shape")
})

test_that("TP-A21 ceiling curve: closed forms and frontier", {
  tt <- c(0, 4, 20, 40, 80, 400)
  s <- agt_success(tt, h = 40, model = "hazard_ceiling", shape = 0.96)
  agt_near(s$S, c(0.96, 0.8993756190, 0.6928203230, 0.5, 0.2604166667,
                  0.0014101293), 1e-10)
  hc <- 40 / log2(2 * 0.96)
  agt_near(c(hc, log(2 * 0.96) / 40), c(42.5031683825, 0.0163081297), 1e-10)
  expect_message(lv <- agt_success(h = 40, model = "hazard_ceiling", shape = 0.96,
                                   level = c(0.8, 0.5, 0.97, 0.96))$t_at,
                 "no duration reaches")
  agt_near(lv, c(11.1797956415, 40, NA, NA), 1e-10)
  expect_silent(agt_success(h = 40, model = "hazard_ceiling", shape = 0.96,
                            level = 0.8))
  root <- function(mu, P = 20) {
    stats::uniroot(function(t) agt_cost(t, P, 0.5, w = 100, mu_v = mu, h = 40,
                                        model = "hazard_ceiling",
                                        shape = 0.96)$cost - 100 * t,
                   c(1e-6, 1e4), tol = 1e-12)$root
  }
  f0 <- agt_frontier(100, 20, 0.5, h = 40, model = "hazard_ceiling", shape = 0.96)
  agt_near(c(f0$ratio, f0$t_star, f0$elasticity_P), c(10, 138.6893007891,
                                                      -0.4421329540), 1e-10)
  expect_identical(f0$bound, Inf)
  agt_near(root(0), f0$t_star, 1e-8)
  f5 <- agt_frontier(100, 20, 0.5, mu_v = 0.05, h = 40, model = "hazard_ceiling",
                     shape = 0.96)
  agt_near(c(f5$ratio, f5$t_star, f5$elasticity_P),
           c(6.6666666667, 113.8265411235, -0.3591377409), 1e-10)
  agt_near(f5$bound, 181.1924692, 1e-7)
  agt_near(root(0.05), f5$t_star, 1e-8)
  g <- function(P) log(agt_frontier(100, P, 0.5, 0.05, h = 40,
                                    model = "hazard_ceiling", shape = 0.96)$t_star)
  agt_near((g(20 * exp(1e-5)) - g(20 * exp(-1e-5))) / 2e-5, f5$elasticity_P, 1e-8)
  fh <- agt_frontier(100, 10, 0.5, h = 40, model = "hazard_ceiling", shape = 0.96)
  agt_near(fh$t_star - f0$t_star, 42.5031683825, 1e-10)
  expect_identical(agt_frontier(10, 20, 0.5, h = 40, model = "hazard_ceiling",
                                shape = 0.96)$case, "never")
  expect_identical(agt_success(tt, h = 40, model = "hazard_ceiling", shape = 1)$S,
                   agt_success(tt, h = 40, model = "hazard")$S)
  agt_near(agt_frontier(100, 20, 0.5, h = 40, model = "hazard_ceiling",
                        shape = 1)$t_star,
           agt_frontier(100, 20, 0.5, h = 40, model = "hazard")$t_star, 0)
})

test_that("TP-A22 price elasticity of the frontier as P falls", {
  Ps <- 20 * 10^-(0:6)
  el <- function(m, s) vapply(Ps, function(P) {
    agt_frontier(100, P, 0.5, h = 40, model = m, shape = s)$elasticity_P
  }, numeric(1))
  agt_near(el("hazard", NULL),
           c(-0.4342944819, -0.2171472410, -0.1447648273, -0.1085736205,
             -0.0868588964, -0.0723824137, -0.0620420688), 1e-10)
  agt_near(el("weibull", 0.7),
           c(-0.6204206884, -0.3102103442, -0.2068068961, -0.1551051721,
             -0.1240841377, -0.1034034481, -0.0886315269), 1e-10)
  agt_near(el("logistic", 0.61888),
           c(-1.7953579226, -1.6321435660, -1.6174395699, -1.6159837287,
             -1.6158382887, -1.6158237461, -1.6158222919), 1e-10)
  agt_near(-1 / 0.61888, -1.6158221303, 1e-10)
  agt_near(el("hazard_ceiling", 0.96),
           c(-0.4421329540, -0.2190893328, -0.1456254136, -0.1090569819,
             -0.0871679725, -0.0725969226, -0.0621996006), 1e-10)
  ## t*(P/2)/t* under the Weibull at R = 10 (P = 20) and R = 1e4 (P = 0.02)
  ex <- rbind(c(1.9307154579, 1.1988951411), c(1.6135971128, 1.1410256786),
              c(1.4563561193, 1.1092203499))
  nus <- c(0.4, 0.55, 0.7)
  for (i in 1:3) {
    r <- vapply(c(20, 0.02), function(P) {
      agt_frontier(100, P / 2, 0.5, h = 40, model = "weibull", shape = nus[i])$t_star /
        agt_frontier(100, P, 0.5, h = 40, model = "weibull", shape = nus[i])$t_star
    }, numeric(1))
    agt_near(r, ex[i, ], 1e-10)
  }
})

test_that("TP-A23 verification rules (A-04): closed forms and root searches", {
  rules <- list(c("end", "every"), c("end", "success"), c("immediate", "every"),
                c("immediate", "success"))
  ex <- rbind(c(109.478624, 129.917101, 176.870001, 204.660870),
              c(167.376983, 302.794224, 253.501190, 416.958925),
              c(172.819445, 568.548472, 260.414913, 713.686833),
              c(172.877118, 1100.056967, 260.487962, 1278.854652))
  Ps <- c(20, 1, 0.01, 1e-6)
  for (i in seq_along(Ps)) for (k in seq_along(rules)) {
    f <- agt_frontier(100, Ps[i], 0.5, mu_v = 0.05, h = 40, model = "hazard",
                      detection = rules[[k]][1], verify = rules[[k]][2])
    agt_near(f$t_star, ex[i, k], 1e-6)
    rs <- stats::uniroot(function(t) {
      agt_cost(t, Ps[i], 0.5, w = 100, mu_v = 0.05, h = 40, model = "hazard",
               detection = rules[[k]][1], verify = rules[[k]][2])$cost - 100 * t
    }, c(1e-6, 1e4), tol = 1e-12)$root
    agt_near(rs, f$t_star, 1e-8)
  }
  bd <- vapply(rules, function(r) agt_frontier(100, 20, 0.5, mu_v = 0.05, h = 40,
                                               model = "hazard", detection = r[1],
                                               verify = r[2])$bound, numeric(1))
  agt_near(bd, c(172.8771237955, Inf, 260.4879696326, Inf), 1e-10)
  agt_near(agt_frontier(100, 20, 0.5, mu_v = 0.05, h = 40, model = "hazard")$t_star,
           109.4786237666, 1e-10)
  agt_near(c(agt_frontier(100, 20, 0.5, h = 40, model = "hazard",
                          detection = "immediate")$t_star,
             agt_frontier(100, 20, 0.5, mu_v = 0.05, h = 40, model = "hazard",
                          detection = "immediate")$t_star),
           c(208.6108421687, 204.6608700117), 1e-8)
  expect_identical(agt_frontier(100, 20, 0.5, h = 40, model = "hazard",
                                detection = "immediate")$verify, "success")
})

test_that("TP-A24 integer condition for batching to pay (A-03)", {
  z <- agt_batch_threshold(0.8, t1 = 0.6 * 40 / log(2), h = 40)
  agt_near(c(z$lam, log(2 / 1.2), z$f2, z$D_opt_cont),
           c(0.6, 0.5108256238, 0.0891743762, 1.2659863237), 1e-10)
  expect_true(z$pays_cont)
  expect_false(z$pays)
  expect_identical(c(z$D_opt, z$D_be), c(1, 1))
  pays <- vapply(list(c(0.8, 0.25), c(0.003, 0.25), c(0.8, 4), c(1, 0.25)),
                 function(cs) agt_batch_threshold(cs[1], t1 = cs[2], h = 40)$pays,
                 NA)
  expect_identical(pays, c(TRUE, FALSE, TRUE, TRUE))
  gr <- expand.grid(o = seq(0.01, 0.99, by = 0.02),
                    lam = seq(0.001, 1.2, length.out = 60))
  dis <- 0
  for (i in seq_len(nrow(gr))) {
    th <- agt_batch_threshold(gr$o[i], t1 = gr$lam[i] * 40 / log(2), h = 40)
    bf <- any(.agt_f_all(2:5000, gr$o[i], gr$lam[i]) < 0)
    dis <- dis + (th$pays != bf)
  }
  expect_identical(nrow(gr), 3000L)
  expect_identical(dis, 0)
})

test_that("TP-A25 trend with a non-positive growth rate (A-08)", {
  x <- agt_sim(15, "trend", seed = 20261204)$data
  agt_near(agt_horizon_fit(x, what = "trend")$dt_months, 4.00125165, 1e-8)
  xr <- x; xr$h <- rev(x$h)
  expect_warning(f <- agt_horizon_fit(xr, what = "trend"),
                 "estimated growth rate is not positive; no doubling time")
  agt_near(c(f$g_day, f$se_g, f$ci_g), c(-0.0052288458, 0.0006897432,
                                          -0.0067189454, -0.0037387462), 1e-8)
  expect_true(is.na(f$dt_days) && is.na(f$dt_months) && is.na(f$se_dt))
  expect_true(all(is.na(f$ci_dt_days)) && all(is.na(f$ci_dt_months)))
})

test_that("metr_horizon and metr_tasks: schema and provenance", {
  mh <- metr_horizon
  expect_identical(names(mh), c("model_key", "release_date", "series", "is_sota",
                                "p50_minutes", "p50_lo", "p50_hi", "p80_minutes",
                                "p80_lo", "p80_hi", "average_score", "source_url",
                                "access_date", "sha256", "grade"))
  expect_s3_class(mh$release_date, "Date")
  expect_type(mh$is_sota, "logical")
  expect_true(all(mh$series == "TH1.1") && all(mh$grade == "P"))
  expect_identical(unique(mh$sha256),
                   "aae31902b0519a4da73e16643915e5e8aca13cd3315c3aac893ce3d6dfe92ad9")
  expect_identical(unique(mh$access_date), as.Date("2026-12-03"))
  agt_near(attr(mh, "doubling_days")$all_time_stitched, 187.778, 0)
  mt <- metr_tasks
  expect_identical(names(mt), c("agent", "release_date", "task_id", "family",
                                "human_minutes", "n_success", "n_runs",
                                "task_weight", "icpt_pub", "coef_pub", "model_key"))
  expect_identical(attr(mt, "grade"), "P")
  expect_identical(attr(mt, "sha256"),
                   "4f85fbf03cbf8b43af102ff17db6bbb4963b3c98784e90f81fb71a146cf26b07")
  expect_identical(attr(mt, "source_url"),
                   "https://metr.org/assets/task_results_1_1.yaml")
  expect_true(all(mt$n_success <= mt$n_runs))
  expect_identical(mt$family, sub("/.*", "", mt$task_id))
})

test_that("agt_log_summary reads no files (counts are supplied by the caller)", {
  fns <- list(agt_log_summary, .agt_log_check, .agt_log_core, .agt_price)
  forbidden <- c("file", "readLines", "readRDS", "readBin", "readChar", "scan",
                 "read.csv", "read.table", "read.delim", "load", "source",
                 "list.files", "list.dirs", "dir", "dir.exists", "file.exists",
                 "file.info", "Sys.glob", "url", "gzfile", "unz", "pipe",
                 "system", "system2", "normalizePath", "path.expand",
                 "ie_data_path", "fromJSON", "read_yaml", "Sys.getenv")
  for (f in fns) {
    expect_length(intersect(all.names(body(f)), forbidden), 0)
  }
  expect_false(any(c("path", "file", "dir", "con") %in% names(formals(agt_log_summary))))
})

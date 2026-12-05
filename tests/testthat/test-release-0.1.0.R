# Tests of the release fixes of version 0.1.0: printed output (width and wording), the
# label of the hedonic regression with cohort effects, the growth units note, the
# distinct-maxima rule of dem_twopart(), the capability id map, subsetting an
# idx_panel, metr_tasks$model_key and the DESCRIPTION fields. The read dates of
# token_prices and model_capability are tested in test-data.R; the faster SE of
# dem_elasticity() in test-dem-elasticity-speed.R.

## Internal codes that printed output must not contain: spec labels (P-R3, A-A6, V-R5,
## TP-I05, KF-I7, IC-06, H-TKC, E-GE-12), decision numbers, bracketed basis labels and
## names of project files.
rel_codes <- paste0("\\b[A-Z]{1,3}-[A-Z]{0,3}-?[0-9]+[a-z]?\\b|\\bKF-|\\bIC-0|H-TKC|",
                    "PI decision|decision [0-9]|\\[(sim|arith|cal|ass)\\]|open point|",
                    "\\(rule [A-Z]?[0-9]|PENDING|_NOTES|\\.md\\b")

rel_print_lines <- function(obj, width) {
  old <- options(width = width)
  on.exit(options(old))
  utils::capture.output(print(obj))
}

## A line wider than the width is allowed only as a table row printed by base R
## (several runs of two spaces and no "name: value" or "=" text), which
## .ie_wrap_print() leaves as it is.
rel_table_row <- function(ln) {
  body <- sub("^ +", "", ln)
  lengths(regmatches(body, gregexpr("[^ ]  +[^ ]", body))) >= 2L && !grepl(": |=", body)
}

rel_objects <- function() {
  B  <- list(alpha_K = 0.33, a = 0.30, s_K = 0.20, delta_K = 0.05)
  BC <- c(B, list(g_H = 0.01, g_E = 0.02, g_chi = 0.05, s_c = 0.10, s_Z = 0.20,
                  chi_u = 1, zeta = 0.5, varsigma = 0.5, nu_A = 0.1))
  BX <- c(B, list(g_H = 0.01, g_E = 0.02, g_T = 0.20, g_Z = 0.01))
  pr <- tok_price(p = c(`in` = 3, out = 15, cw = 3.75, cr = 0.3))
  sim <- idx_sim(list(life = 8, n_pos = 4, n_periods = 12, sd_e = 0.3, sd_v = 0.05), seed = 1)
  s0 <- c(0.47, 0.27, 0.12, 0.04, 0.10)
  rs <- reb_sim("tokens_not_dollars", n_units = 40, n_periods = 6, seed = 4)
  rf <- reb_elasticities(rs, tokens = "tokens", price = "price", efficiency = "efficiency",
                         id = "id", time = "time", fe = "unit")
  k <- reb_sim("tkc_inverted_u", n_units = 80, seed = 1)
  k$ln_T <- log(k$tokens); k$ln_P <- log(k$price)
  tpd <- tpf_sim(300, "cost_min", seed = 1)
  as <- agt_sim(200, "horizon", seed = 1)
  af <- agt_horizon_fit(as$data, weight = "n_runs", weight_type = "frequency")
  list(
    agt_frontier = agt_frontier(w = 100, P = 20, omega_a = 0.5, h = 40, model = "hazard",
                                detection = "immediate"),
    agt_cost = agt_cost(60, P = 20, omega_a = 0.5, w = 100, h = 40, model = "hazard"),
    agt_horizon = af, agt_horizon_summary = summary(af),
    agt_multiplier = agt_multiplier(0.6, T0 = 5000),
    agt_batch = agt_batch_eff(c(1, 2, 10, 52), o = 0.8, T0 = 1e4),
    agt_threshold = agt_batch_threshold(0.8, t1 = 0.25, h = 40),
    cap_serving_cost = cap_serving_cost(T_in = 2, T_out = 0.5, chi_in = 30, chi_out = 6,
                                        R_c = 3, u = 0.8),
    dem_sim = dem_sim(300, family = "clayton", tau = 0.4, seed = 1),
    ge_cycle = ge_cycle(0.05, 0.54, 0.245, 1),
    gro_bgp = gro_bgp(BC, "capital"),
    gro_output = gro_output(K = 3, H = 2, T = 5, Z = 1.7, E = 1.2, par = B),
    gro_ideas = gro_ideas(Z = 2, H_Z = 0.1, K_cZ = 0.05,
                          par = list(zeta = 0.5, varsigma = 0.5, nu_A = 0.2),
                          growth = list(g_H = 0.01, g_KcZ = 0.10, g_zeta = 0)),
    gro_threshold = gro_compute_threshold(BC, H_Z = 0.1, K_cZ = 0.05, tol_elast = 0.01,
                                          growth = list(g_H = 0.01, g_KcZ = 0.07, g_zeta = 0),
                                          w = 2, uc_c = 0.8),
    gro_divide = gro_divide(BX, tgap = 0.5),
    gro_path = gro_transition(BX, init = list(K = 1, Z = 1, H = 1, E = 1, T = 1),
                              ideas = FALSE, horizon = 10, step = 0.1, out_step = 5),
    gro_sim = gro_sim(50, "convergence", seed = 1),
    idx_sim = sim,
    idx_hedonic = idx_hedonic(sim),
    idx_rate = idx_decline_rate(idx_hedonic(sim)),
    idx_compare = idx_compare(mm = idx_matched(sim), h = idx_hedonic(sim)),
    mkt_hhi = mkt_hhi(s0, "revenue"),
    mkt_truth = mkt_truth(),
    mkt_passthrough = mkt_passthrough("ab", s = s0, strategic = c(TRUE, TRUE, TRUE, TRUE, FALSE),
                                      epsilon = 1 / (1 - 0.42), sigma_M = 3),
    reb_fit = rf, reb_fit_summary = summary(rf),
    reb_backfire = reb_backfire(rf),
    reb_decomposition = reb_decompose(dlnT = log(44), dlnP = log(7.6) - log(44), epsilon = 1,
                                      price_index = "unit_value"),
    reb_utest = reb_utest(k, y = "ln_T", x = "age", controls = "ln_P", id = "id", time = "time",
                          fe = "unit"),
    reb_twolines = reb_twolines(k, y = "ln_T", x = "age", controls = "ln_P", id = "id",
                                time = "time", fe = "unit"),
    tok_price = tok_price(p_in = 3, p_out = 15, cw_mult = 1.25, cr_mult = 0.1,
                          long = list(threshold = 2e5, factor = 2)),
    tok_bill = tok_bill(c(`in` = 2e5, out = 5e4, cw = 1e5, cr = 9e5), pr),
    tok_cache = tok_cache_breakeven(pr, ttl = 5, mean_gap = 10),
    tpf_ces = tpf_ces(H = 160, T = 2e7, E = 2, a = 0.3, sigma_HT = 0.5),
    tpf_elasticity = tpf_elasticity(sigma_HT = 2, eta = 0.8, eps_H = 0.5, alpha_T = 0.4),
    tpf_fit_nls = tpf_fit(tpd$data, "nls"),
    tpf_fit_share = tpf_fit(tpf_sim(300, "hours_fixed", seed = 1)$data, "share",
                            price_index = "matched"),
    tpf_sim = tpd)
}

test_that("0.1.0: print methods respect getOption('width') and print no internal codes", {
  ## the pattern catches the codes that versions before 0.1.0 printed
  old_texts <- c("results on the inputs [arith]; not estimates (D-10).", "(P-R3 to P-R5, P-R13)",
                 "Assumptions A-A1 to A-A5 with A-A6", "not estimates (KF-I7).",
                 "(IC-06; PI decision 7)", "(rule R6)", "V-R5: x", "(decision rule of H-TKC)",
                 "assumption A-T3", "SPEC_PENDING_NOTES.md")
  expect_true(all(grepl(rel_codes, old_texts, perl = TRUE)))
  expect_false(any(grepl(rel_codes, c("cluster-robust by model (CR1), t(M - 1)", "HC1",
                                      "GPT 5 at 2 USD"), perl = TRUE)))
  objs <- suppressWarnings(suppressMessages(rel_objects()))
  for (nm in names(objs)) {
    for (w in c(40L, 60L, 80L)) {
      out <- rel_print_lines(objs[[nm]], w)
      expect_gt(length(out), 0L)
      wide <- out[nchar(out, type = "width") > w]
      wide <- wide[!vapply(wide, rel_table_row, logical(1))]
      expect_identical(wide, character(0), label = paste(nm, "at width", w))
    }
    out <- rel_print_lines(objs[[nm]], 80L)
    hits <- out[grepl(rel_codes, out, perl = TRUE)]
    expect_identical(hits, character(0), label = paste(nm, "internal codes"))
  }
})

test_that("0.1.0: .ie_wrap_print() wraps long text and keeps short lines and table rows", {
  long <- paste(rep("word", 40), collapse = " ")
  f <- function() {
    cat("  short line\n")
    cat("  ", long, "\n", sep = "")
    cat("a  b  c  d  e  f", strrep("x", 70), "\n")
  }
  old <- options(width = 40)
  on.exit(options(old))
  out <- utils::capture.output(res <- .ie_wrap_print("obj", f))
  expect_identical(res, "obj")
  expect_identical(out[1], "  short line")
  expect_true(all(nchar(out[2:(length(out) - 1L)]) <= 40))
  expect_true(all(startsWith(out[3:(length(out) - 1L)], "    ")))
  expect_identical(out[length(out)], paste("a  b  c  d  e  f", strrep("x", 70), ""))
})

test_that("0.1.0: the hedonic regression with cohort effects has a plain label", {
  sim <- idx_sim(list(life = 8, n_pos = 4, n_periods = 12), seed = NULL)
  hc <- idx_hedonic(sim, G = ~ q + cohort)
  hq <- idx_hedonic(sim, G = ~ q)
  expect_identical(hc$concept, "H")                       # the object is unchanged
  oc <- paste(rel_print_lines(hc, 200L), collapse = " ")
  oq <- paste(rel_print_lines(hq, 200L), collapse = " ")
  expect_match(oc, "hedonic regression with cohort effects", fixed = TRUE)
  expect_false(grepl("concept H", oc, fixed = TRUE))
  expect_match(oq, "concept H (hedonic)", fixed = TRUE)
  rc <- paste(rel_print_lines(idx_decline_rate(hc), 200L), collapse = " ")
  expect_match(rc, "hedonic regression with cohort effects", fixed = TRUE)
  sc <- paste(rel_print_lines(summary(hc), 200L), collapse = " ")
  expect_match(sc, "hedonic regression with cohort effects", fixed = TRUE)
  expect_false(.idx_has_cohort(list(G = "~q + I(q^2)")))
  expect_true(.idx_has_cohort(list(G = "~q + factor(vintage)")))
})

test_that("0.1.0: gro_bgp states which outputs are unit-free (GRO specification v1.1)", {
  B  <- list(alpha_K = 0.33, a = 0.30, s_K = 0.20, delta_K = 0.05)
  BC <- c(B, list(g_H = 0.01, g_E = 0.02, g_chi = 0.05, s_c = 0.10, s_Z = 0.20,
                  chi_u = 1, zeta = 0.5, varsigma = 0.5, nu_A = 0.1))
  fin <- paste(rel_print_lines(gro_bgp(BC, "capital"), 200L), collapse = " ")
  expect_match(fin, "Asymptotic, unit-free results", fixed = TRUE)
  ## AK case: level-dependent, g_Y given, depends on the levels in init
  pAK <- utils::modifyList(BC, list(sigma_HT = 2, g_Z = 0, g_E = 0, g_chi = 0, g_H = 0, s_Z = 0))
  bAK <- gro_bgp(pAK, "capital", ideas = FALSE, init = list(K = 50, Z = 10, H = 1, E = 1))
  expect_identical(bAK$status, "level_dependent")
  ak <- paste(rel_print_lines(bAK, 200L), collapse = " ")
  expect_match(ak, "not unit-free", fixed = TRUE)
  expect_match(ak, "levels of Z and E in 'init'", fixed = TRUE)
  ## knife-edge Theta = 1 without drivers: level-dependent, g_Y NA, depends on A_Z
  bK <- suppressWarnings(gro_bgp(utils::modifyList(BC, list(nu_A = 0.2345, g_H = 0, g_E = 0,
                                                            g_chi = 0)), "capital"))
  expect_identical(bK$status, "level_dependent")
  expect_true(is.na(bK$g_Y))
  ke <- paste(rel_print_lines(bK, 200L), collapse = " ")
  expect_match(ke, "on A_Z), so g_Y is not given", fixed = TRUE)
  expect_false(grepl("unit-free results", ke, fixed = TRUE))
})

test_that("0.1.0: distinct regular maxima follow the code's rule, with no sign condition (DEM v1.1)", {
  tab <- data.frame(regular = c(TRUE, TRUE, TRUE), loglik = c(-100, -101, -100.5),
                    tau_K = c(0.30, 0.32, 0.305))
  runs <- list(list(par = c(0, 0)), list(par = c(0.5, 0)), list(par = c(0.005, 0)))
  mx <- .dem_maxima_flags(tab, runs, pick = 1L)
  expect_true(mx$distinct)                                # same sign of tau, still flagged
  expect_identical(mx$tau_K, c(0.30, 0.32))               # selected run first; run 3 is too close
  expect_false(mx$several)
  tab2 <- tab; tab2$loglik[2] <- -102.5                   # 2.5 below: outside the 1.92 band
  expect_false(.dem_maxima_flags(tab2, runs, pick = 1L)$distinct)
  tab3 <- tab; tab3$tau_K[2] <- -0.30                     # opposite sign: flagged the same way
  expect_true(.dem_maxima_flags(tab3, runs, pick = 1L)$distinct)
})

test_that("0.1.0: the capability id map links posted ids to capability records", {
  m <- idx_capability_map()
  expect_identical(names(m), c("model_id", "capability_id", "reason"))
  expect_identical(nrow(m), 8L)
  expect_true(all(m$model_id %in% token_prices$model_id))
  expect_true(all(m$capability_id %in% model_capability$model_id))
  expect_false(any(m$model_id %in% model_capability$model_id))
  cap <- idx_capability_table()
  expect_identical(nrow(cap), nrow(model_capability) + 8L)
  expect_false(anyDuplicated(cap$model_id) > 0)
  j <- match(m$model_id, cap$model_id)
  expect_identical(cap$q[j], model_capability$q[match(m$capability_id, model_capability$model_id)])
  pan <- suppressMessages(idx_panel(token_prices, mix = c(`in` = 0.75, out = 0.25, cw = 0, cr = 0),
                                    capability = cap))
  expect_true(all(is.finite(pan$q[pan$model %in% m$model_id])))
})

test_that("0.1.0: subsetting an idx_panel keeps idx_meta", {
  pan <- suppressMessages(idx_panel(token_prices, mix = c(`in` = 0.75, out = 0.25, cw = 0, cr = 0)))
  expect_s3_class(pan, "idx_panel")
  meta <- attr(pan, "idx_meta")
  expect_false(is.null(meta))
  g <- pan[pan$provider == "Google", ]
  expect_identical(attr(g, "idx_meta"), meta)
  expect_s3_class(g, "idx_panel")
  expect_identical(attr(subset(pan, provider == "OpenAI"), "idx_meta"), meta)
  expect_identical(attr(pan[1:3, c("model", "period", "P")], "idx_meta"), meta)
  expect_false(is.data.frame(pan[["P"]]))
  expect_identical(pan[["P"]], as.data.frame(unclass(pan))$P)
  expect_identical(pan[, "P"], unclass(pan)$P)
  ## an index on a subset reads the settings instead of noting that they are unknown
  r <- suppressWarnings(idx_frontier(g, qbar = 0))
  expect_false(any(grepl("no 'idx_meta'", r$notes, fixed = TRUE)))
})

test_that("0.1.0: metr_tasks$model_key links every agent to metr_horizon", {
  expect_identical(ncol(metr_tasks), 11L)
  expect_false(anyNA(metr_tasks$model_key))
  expect_true(all(metr_tasks$model_key %in% metr_horizon$model_key))
  ag <- unique(metr_tasks[, c("agent", "model_key", "release_date", "icpt_pub", "coef_pub")])
  expect_identical(nrow(ag), 23L)
  expect_false(anyDuplicated(ag$model_key) > 0)
  j <- match(ag$model_key, metr_horizon$model_key)
  expect_identical(ag$release_date, metr_horizon$release_date[j])
  expect_true(all(abs(2^(-ag$icpt_pub / ag$coef_pub) / metr_horizon$p50_minutes[j] - 1) < 0.01))
})

test_that("0.1.0: DESCRIPTION points to the public repository", {
  d <- utils::packageDescription("AInferEcon")
  expect_identical(d$URL, "https://github.com/brassbe1982/AInferEcon")
  expect_identical(d$BugReports, "https://github.com/brassbe1982/AInferEcon/issues")
})

test_that("0.1.0: help pages cite no internal project codes", {
  db <- if (dir.exists(file.path("..", "..", "man"))) {
    tools::Rd_db(dir = file.path("..", ".."))
  } else {
    tryCatch(tools::Rd_db("AInferEcon"), error = function(e) NULL)
  }
  skip_if(is.null(db) || !length(db), "help pages not available")
  pat <- paste0("PI decision|PI default|the PI|WP-[0-9]|G1/G2|\\bTP-[A-Z]|\\bKF-[A-Z]|",
                "\\[(sim|arith|cal|ass)\\]|Claude Code|\\bD-(3|7|10)\\b|audit|erratum|",
                "E-GE-[0-9]|\\b(GRO|DEM|REB|IDX|TOK|MKT|TPF|AGT|GE) v[01]\\.[0-9]|",
                "construct C[0-9]|Prop\\. C[0-9]|H-TKC|_NOTES|PENDING")
  hits <- character(0)
  for (nm in names(db)) {
    txt <- paste(as.character(db[[nm]]), collapse = "")
    m <- regmatches(txt, gregexpr(pat, txt, perl = TRUE))[[1]]
    if (length(m)) hits <- c(hits, paste(nm, unique(m)))
  }
  expect_identical(hits, character(0))
})

test_that("0.1.0: ge_path() and ge_mc() leave the caller's random-number state unchanged", {
  set.seed(99)
  s0 <- .Random.seed
  p1 <- ge_path(seed = 1)
  expect_identical(.Random.seed, s0)
  p2 <- ge_path(seed = 1)
  expect_identical(p1$macro, p2$macro)                  # same seed, same path
  m <- suppressWarnings(suppressMessages(ge_mc(R = 2)))
  expect_identical(.Random.seed, s0)
  ## seed = NULL uses and advances the caller's stream, as before
  set.seed(5); a <- ge_path(seed = NULL)$macro
  set.seed(5); b <- ge_path(seed = NULL)$macro
  expect_identical(a, b)
  expect_false(identical(.Random.seed, s0))
})

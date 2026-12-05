# =============================================================================
#  mc_idx.R -- Monte Carlo of the price indices with sampling intervals
#              (layer idx_; cells IDX-1 to IDX-4)
#  Rscript mc_idx.R [reps] [cores] [outdir] [cells]
#
#  DGP: the vintage ladder of idx_sim() with a model effect e ~ N(0, sd_e) and a
#  row effect v ~ N(0, sd_v) (or the rigid step path), so that errors are
#  correlated within a model and the intervals must be clustered by model.
#  Estimators: idx_hedonic() pooled time dummy, adjacent-period and linear
#  trend; idx_matched() (Jevons). Intervals: CR1 by model with t(M - 1), from
#  the index itself (log index at the middle and last period) and from
#  idx_decline_rate() (trend and endpoint rates).
#  Truth: every estimator is linear in log prices with fixed regressors, so its
#  expectation is its value on the noise-free ladder, idx_sim() with
#  sd_e = sd_v = 0 and rigid = FALSE (no random draw enters it). idx_truth()
#  gives the closed-form rates rate_H and rate_MM; the diagnostic truth_gap_*
#  checks that the two agree. Every number is a simulation output. The
#  frontier and per-task indices have no sampling interval
#  in the package and are not studied.
#
#  Specification. With G = ~ q the hedonic regression omits the vintage term of
#  the ladder (g_vin c / npy), so it targets the pseudo-true rate_H and its
#  residuals carry a fixed approximation error. The CR1 variance counts that
#  error as if models were sampled afresh, while the ladder is the same in every
#  replication: the intervals are then conservative for the conditional
#  (fixed-ladder) sampling variance (in a pilot run: SE/SD about 2 on the
#  default ladder). These variants are reported, not gated. The correctly
#  specified hedonic regression is G = ~ q + cohort (variant H_vintage): its
#  noise-free index is exactly the matched-model path g_inc t / npy, its
#  residuals are e + v, and it is gated together with the matched-model index.
# =============================================================================

if (!exists("MC_DIR", inherits = FALSE)) MC_DIR <- local({
  f <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(f)) dirname(normalizePath(sub("^--file=", "", f[1]))) else getwd()
})
if (!exists("mc_args", mode = "function")) source(file.path(MC_DIR, "mc_common.R"))

IDX_VARIANTS <- list(
  H_pooled   = list(f = function(p) idx_hedonic(p, decompose = FALSE), methods = c("trend", "endpoint"), levels = TRUE),
  H_adjacent = list(f = function(p) idx_hedonic(p, window = "adjacent", decompose = FALSE), methods = "trend", levels = TRUE),
  H_trend    = list(f = function(p) idx_hedonic(p, time = "trend", decompose = FALSE), methods = "trend", levels = FALSE),
  H_vintage  = list(f = function(p) idx_hedonic(p, G = ~ q + cohort, decompose = FALSE), methods = c("trend", "endpoint"),
                    levels = TRUE),
  MM_jevons  = list(f = function(p) idx_matched(p), methods = c("trend", "endpoint"), levels = TRUE))
IDX_GATED <- c("H_vintage", "MM_jevons")     # correctly specified for the ladder

idx_fun <- function(cell, seed) {
  s <- idx_sim(cell$par, seed = seed)
  tr <- suppressWarnings(idx_truth(s))
  s0 <- idx_sim(utils::modifyList(cell$par, list(sd_e = 0, sd_v = 0, rigid = FALSE)), seed = 1L)
  S <- nrow(s0$data[!duplicated(s0$data$period), , drop = FALSE])
  pos <- c(logidx_mid = floor((S + 1) / 2), logidx_last = S)
  rows <- list()
  gaps <- c(truth_gap_H = NA_real_, truth_gap_Hvintage = NA_real_, truth_gap_MM = NA_real_)
  for (v in names(IDX_VARIANTS)) {
    V <- IDX_VARIANTS[[v]]
    cap <- mc_capture(V$f(s))
    if (!is.na(cap$error)) { rows[[length(rows) + 1L]] <- mc_error_rows(v, cap$error); next }
    est <- cap$value
    tru <- suppressWarnings(V$f(s0))
    for (m in V$methods) {
      r <- mc_capture(idx_decline_rate(est, method = m))
      if (!is.na(r$error)) { rows[[length(rows) + 1L]] <- mc_error_rows(v, r$error); next }
      r <- r$value
      rt <- suppressWarnings(idx_decline_rate(tru, method = m, ci = "none"))$rate
      rows[[length(rows) + 1L]] <- mc_rows(v, paste0("rate_", m), truth = rt, estimate = r$rate, se = r$se,
                                           se_type = "cr1_t", df = r$df, ci_type = "interval", lo = r$lo, hi = r$hi)
      if (m == "trend" && v == "H_pooled") gaps["truth_gap_H"] <- abs(rt - tr$rate_H)
      if (m == "trend" && v == "H_vintage") gaps["truth_gap_Hvintage"] <- abs(rt - tr$rate_MM)   # = -g_inc
      if (m == "trend" && v == "MM_jevons") gaps["truth_gap_MM"] <- abs(rt - tr$rate_MM)
    }
    if (V$levels) {
      ix <- est$index
      rows[[length(rows) + 1L]] <- mc_rows(v, names(pos), truth = tru$index$log_index[pos],
                                           estimate = ix$log_index[pos], se = ix$se[pos], se_type = "cr1_t",
                                           df = est$n_clusters - 1, ci_type = "interval", lo = ix$lo[pos], hi = ix$hi[pos])
    }
    rows[[length(rows) + 1L]] <- mc_diag(v, list(n_clusters = est$n_clusters, n_warnings = length(cap$warnings)))
  }
  rows[[length(rows) + 1L]] <- mc_diag("truth", as.list(gaps))
  do.call(rbind, rows)
}

idx_cell <- function(id, code, label, par, spec, g4, rec_reps = 1000L, expect = "") {
  p <- utils::modifyList(list(npy = 12, life = 24, n_pos = 13, n_periods = 13), par)
  models <- p$n_pos * (p$life + p$n_periods - 1)
  list(id = id, code = code, layer = "idx", label = label, par = par, n = models, spec = spec, g4 = g4,
       g4_fits = IDX_GATED, g4_se = "cr1_t", rec_reps = rec_reps, chunk = 500L,
       estimator = "idx_hedonic (G = ~q: pooled, adjacent, trend; G = ~q + cohort: pooled), idx_matched (Jevons); idx_decline_rate",
       dgp = paste0("idx_sim(list(", paste(names(par), unlist(par), sep = " = ", collapse = ", "), ")); ",
                    models, " models"),
       truth_source = "estimator on the noise-free ladder idx_sim(sd_e = 0, sd_v = 0, rigid = FALSE); idx_truth() rate_H, rate_MM as a check",
       metrics = "bias, RMSE, SE/SD and CR1 t(M-1) interval coverage of rates and log-index levels",
       expect = expect, fun = idx_fun)
}

MC_CELLS <- list(
  idx_ladder_default = idx_cell("idx_ladder_default", 201L,
    "IDX-1 default ladder (13 positions, life 24, 13 periods), sd_e = 0.3, sd_v = 0.05",
    list(sd_e = 0.3, sd_v = 0.05), spec = "correct (H_vintage, MM) + pseudo-true target (G = ~q)", g4 = TRUE,
    expect = "H_vintage and MM: unbiased, targets met (468 clusters); G = ~q variants: unbiased for rate_H, CR1 conservative (SE/SD about 2)"),
  idx_ladder_small = idx_cell("idx_ladder_small", 202L,
    "IDX-2 small ladder (4 positions, life 8, 12 periods), sd_e = 0.3, sd_v = 0.05",
    list(life = 8, n_pos = 4, n_periods = 12, sd_e = 0.3, sd_v = 0.05),
    spec = "correct (H_vintage, MM) + pseudo-true target (G = ~q)", g4 = TRUE,
    expect = "H_vintage and MM: targets met (76 clusters); G = ~q variants: CR1 conservative (SE/SD about 1.2)"),
  idx_ladder_rigid = idx_cell("idx_ladder_rigid", 203L,
    "IDX-3 default ladder with rigid step prices (p_change 0.1) and sd_e = 0.3: serially correlated errors",
    list(sd_e = 0.3, rigid = TRUE, p_change = 0.1), spec = "correct (H_vintage, MM) + pseudo-true target (G = ~q)",
    g4 = TRUE, expect = "unbiased (E[own] equals the smooth path); H_vintage and MM meet the targets because CR1 allows any within-model correlation"),
  idx_ladder_fewclusters = idx_cell("idx_ladder_fewclusters", 204L,
    "IDX-4 tiny ladder (2 positions, life 6, 8 periods): 26 clusters",
    list(life = 6, n_pos = 2, n_periods = 8, sd_e = 0.3, sd_v = 0.05), spec = "correct (stress: few clusters)",
    g4 = FALSE, expect = "unbiased; the package warns (< 30 clusters); coverage somewhat below 0.95 is possible")
)

if (sys.nframe() == 0L) {
  args <- mc_args()
  mc_run_layer(MC_CELLS, "idx", file.path(MC_DIR, "mc_idx.R"), args)
  source(file.path(MC_DIR, "mc_summarise.R"))
  mc_summarise(args$outdir)
}

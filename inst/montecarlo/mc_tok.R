# =============================================================================
#  mc_tok.R -- Monte Carlo of the tokenizer-drift estimator (layer tok_,
#              cells TOK-1, TOK-2)
#  Rscript mc_tok.R [reps] [cores] [outdir] [cells]
#
#  tok_drift() estimates the drift factor m_tok (tokens per reference token for
#  the same text) by the ratio of totals, with a delta-method standard error
#  and a normal interval. It is the only estimator with a standard error in the
#  tok_ layer; the other tok_ functions are deterministic. DGP: tok_sim()
#  "corpus" (lognormal document lengths, multiplicative noise with mean one).
#  Truth: tok_truth(sim)$m_tok. Every number is a simulation output.
# =============================================================================

if (!exists("MC_DIR", inherits = FALSE)) MC_DIR <- local({
  f <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(f)) dirname(normalizePath(sub("^--file=", "", f[1]))) else getwd()
})
if (!exists("mc_args", mode = "function")) source(file.path(MC_DIR, "mc_common.R"))

tok_fun <- function(cell, seed) {
  s <- tok_sim(cell$n, "corpus", par = cell$par, seed = seed)
  tr <- tok_truth(s)
  cap <- mc_capture(tok_drift(tokens_new = s$data$tokens_new, tokens_ref = s$data$tokens_ref))
  if (!is.na(cap$error)) return(mc_error_rows("ratio", cap$error))
  f <- cap$value
  mc_rows("ratio", "m_tok", truth = tr$m_tok, estimate = f$m_tok, se = f$se, se_type = "delta", df = Inf,
          ci_type = "interval", lo = f$lo, hi = f$hi)
}

tok_cell <- function(id, code, label, n, spec, g4, par = list(), expect = "") {
  list(id = id, code = code, layer = "tok", label = label, n = n, par = par, spec = spec, g4 = g4,
       g4_fits = "ratio", g4_se = "delta", rec_reps = 1000L, chunk = 1000L,
       estimator = "tok_drift (ratio of totals, delta-method SE, normal interval)",
       dgp = sprintf("tok_sim(%d, 'corpus') (m_tok = 1.3, sdlog_ref = 1, sd_noise = 0.08)", n),
       truth_source = "tok_truth(sim)$m_tok", metrics = "bias, RMSE, SE/SD, interval coverage",
       expect = expect, fun = tok_fun)
}

MC_CELLS <- list(
  tok_drift_n200 = tok_cell("tok_drift_n200", 701L, "TOK-1 tokenizer drift, 200 documents (correct)", 200L,
    spec = "correct", g4 = TRUE, expect = "targets met"),
  tok_drift_n30 = tok_cell("tok_drift_n30", 702L, "TOK-2 tokenizer drift, 30 documents (small-sample stress)", 30L,
    spec = "correct (stress: small n)", g4 = FALSE,
    expect = "ratio estimator nearly unbiased; the normal interval may under-cover slightly with skewed lengths")
)

if (sys.nframe() == 0L) {
  args <- mc_args()
  mc_run_layer(MC_CELLS, "tok", file.path(MC_DIR, "mc_tok.R"), args)
  source(file.path(MC_DIR, "mc_summarise.R"))
  mc_summarise(args$outdir)
}

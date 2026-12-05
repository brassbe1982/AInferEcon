# =============================================================================
#  mc_summarise.R -- summary tables of the AInferEcon Monte Carlo lab
#  Rscript mc_summarise.R [outdir] [workers]
#     outdir  run folder holding raw/<cell>.rds (written by the mc_<layer>.R scripts)
#     workers PSOCK workers assumed for the projected wall time of a full run (default 20)
#
#  Reads every raw file and writes, in <outdir>:
#   mc_cells.csv        design of every cell (estimator, DGP, truth source, n, specification, gated or not, reps)
#   mc_bias.csv         bias (with its Monte Carlo SE), relative and median bias
#   mc_rmse.csv         RMSE (with its Monte Carlo SE) and the SD of the errors
#   mc_se_sd.csv        mean SE / SD (with its Monte Carlo SE), per SE type
#   mc_coverage.csv     coverage of the 95% intervals (with Monte Carlo SEs), per interval type
#   mc_size_power.csv   rejection rates of the tests, size or power, with targets
#   mc_g4.csv           gate (coverage 0.92-0.98, SE/SD 0.9-1.1) in the gated cells
#   mc_diagnostics.csv  fit diagnostics (regular fits, flags, F statistics, ...)
#   mc_errors.csv       failed replications
#   mc_timing.csv       seconds per replication, parallel efficiency, projected wall time
#   MC_TABLES.md        the same in markdown
#  Every number is a simulation output (column `basis` in every CSV).
#  Gate verdicts: "pass" inside the band; "MC-consistent" outside the band but
#  within two Monte Carlo SEs of it; "off" farther out.
# =============================================================================

if (!exists("MC_DIR", inherits = FALSE)) MC_DIR <- local({
  f <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(f)) dirname(normalizePath(sub("^--file=", "", f[1]))) else getwd()
})
if (!exists("mc_metrics", mode = "function")) source(file.path(MC_DIR, "mc_common.R"))

mc_fmt <- function(x, d = 3) vapply(x, function(v) {
  if (is.na(v)) return("")
  if (v != 0 && (abs(v) >= 1e7 || abs(v) < 1e-3)) return(formatC(v, digits = d - 1, format = "e"))
  if (abs(v) >= 1000) return(sprintf("%.0f", v))
  trimws(formatC(signif(v, d), digits = d, format = "fg", flag = "#"))
}, "")
mc_fmt_f <- function(x, d = 3) ifelse(is.na(x), "", formatC(x, digits = d, format = "f"))
mc_fmt_pm <- function(x, s, d = 3) ifelse(is.na(x), "", paste0(mc_fmt_f(x, d), " (", mc_fmt_f(s, d), ")"))

mc_md_table <- function(df) {
  if (is.null(df) || !nrow(df)) return("(none)")
  df[] <- lapply(df, function(v) { v <- as.character(v); v[is.na(v)] <- ""; gsub("|", "/", v, fixed = TRUE) })
  c(paste0("| ", paste(names(df), collapse = " | "), " |"),
    paste0("|", paste(rep("---", ncol(df)), collapse = "|"), "|"),
    apply(df, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
}

mc_summarise <- function(outdir, workers = 20L) {
  files <- sort(list.files(file.path(outdir, "raw"), "\\.rds$", full.names = TRUE))
  if (!length(files)) { message("mc_summarise: no raw files in ", outdir); return(invisible(NULL)) }
  R <- list(cells = list(), point = list(), interval = list(), test = list(), diag = list(), errors = list(),
            timing = list())
  pkgv <- character(0); master <- integer(0)
  for (f in files) {
    x <- readRDS(f)
    m <- x$meta
    pkgv <- c(pkgv, x$pkg_version); master <- c(master, x$master)
    mt <- mc_metrics(x$raw, m)
    for (k in c("point", "interval", "test", "diag", "errors")) if (!is.null(mt[[k]])) R[[k]][[m$id]] <- mt[[k]]
    reps_done <- length(unique(x$raw$rep))
    rs <- x$raw[!duplicated(x$raw$rep), "seconds"]
    ch <- x$chunks
    wc <- sum(ch$wall * ch$cores)
    eff <- if (wc > 0) min(1, sum(ch$rep_seconds) / wc) else NA_real_
    rs_obs <- wc / reps_done                 # worker-seconds per replication, idle time included
    R$cells[[m$id]] <- data.frame(layer = m$layer, cell = m$id, code = m$code, label = m$label, n = m$n %||% NA,
      spec = m$spec, g4_gated = isTRUE(m$g4), g4_fits = paste(m$g4_fits %||% "", collapse = " "),
      g4_se = paste(m$g4_se %||% "", collapse = " "), estimator = m$estimator %||% "", dgp = m$dgp %||% "",
      truth_source = m$truth_source %||% "", metrics = m$metrics %||% "", expected = m$expect %||% "",
      rec_reps = m$rec_reps, reps_done = reps_done, stringsAsFactors = FALSE)
    R$timing[[m$id]] <- data.frame(layer = m$layer, cell = m$id, reps_done = reps_done,
      cores = paste(unique(ch$cores), collapse = "/"), wall_s = sum(ch$wall), rep_s_mean = mean(rs),
      rep_s_median = stats::median(rs), rep_s_max = max(rs), efficiency = eff, rec_reps = m$rec_reps,
      cpu_h_rec = m$rec_reps * mean(rs) / 3600,
      proj_wall_min = m$rec_reps * mean(rs) / workers / 60,
      proj_wall_min_obs = m$rec_reps * max(rs_obs, mean(rs)) / workers / 60, workers_assumed = workers,
      stringsAsFactors = FALSE)
  }
  bind <- function(l) if (length(l)) { z <- do.call(rbind, unname(l)); rownames(z) <- NULL; z$basis <- MC_BASIS; z } else NULL
  cells <- bind(R$cells); point <- bind(R$point); iv <- bind(R$interval); tst <- bind(R$test)
  dg <- bind(R$diag); er <- bind(R$errors); tm <- bind(R$timing)
  ord <- c("dem", "idx", "reb", "tpf", "agt", "mkt", "tok")
  sortl <- function(z) if (is.null(z)) z else z[order(match(z$layer, ord), z$cell), , drop = FALSE]
  cells <- sortl(cells); point <- sortl(point); iv <- sortl(iv); tst <- sortl(tst); dg <- sortl(dg); er <- sortl(er); tm <- sortl(tm)
  w <- function(z, name) if (!is.null(z)) utils::write.csv(z, file.path(outdir, name), row.names = FALSE)
  w(cells, "mc_cells.csv")
  if (!is.null(point)) {
    w(point[, c("layer", "cell", "spec", "fit", "param", "reps", "n_valid", "truth", "truth_varies", "mean_estimate",
                "bias", "bias_mcse", "rel_bias", "median_bias", "share_ok", "basis")], "mc_bias.csv")
    w(point[, c("layer", "cell", "spec", "fit", "param", "n_valid", "rmse", "rmse_mcse", "sd", "basis")], "mc_rmse.csv")
  }
  if (!is.null(iv)) {
    se <- iv[is.finite(iv$se_sd), c("layer", "cell", "spec", "fit", "param", "se_type", "n_se", "mean_se", "median_se",
                                    "sd", "se_sd", "se_sd_mcse", "g4_applies", "g4_se_sd", "basis")]
    w(se, "mc_se_sd.csv")
    cv <- iv[iv$n_cover > 0, c("layer", "cell", "spec", "fit", "param", "se_type", "ci_type", "n_cover", "coverage",
                               "coverage_mcse", "coverage_mcse_nominal", "median_width", "share_infinite",
                               "g4_applies", "g4_coverage", "basis")]
    w(cv, "mc_coverage.csv")
    g4 <- iv[iv$g4_applies, c("layer", "cell", "fit", "param", "se_type", "n_cover", "coverage", "coverage_mcse_nominal",
                              "g4_coverage", "se_sd", "se_sd_mcse", "g4_se_sd", "basis")]
    w(g4, "mc_g4.csv")
  }
  w(tst, "mc_size_power.csv"); w(dg, "mc_diagnostics.csv"); w(er, "mc_errors.csv"); w(tm, "mc_timing.csv")

  ## ---- markdown ----
  md <- c("# AInferEcon Monte Carlo lab: summary tables", "",
          paste0("Run folder: `", outdir, "`. Written ", format(Sys.time(), "%Y-%m-%d %H:%M"), " by `mc_summarise.R`."),
          paste0("AInferEcon ", paste(unique(pkgv), collapse = ", "), "; master seed ", paste(unique(master), collapse = ", "),
                 "; ", R.version.string, "."), "",
          "**Every number below is a simulation output; none is an estimate from data.** Truths come from the layers' `*_sim()` / `*_truth()` functions.",
          "Monte Carlo standard errors in parentheses. Targets: coverage 0.92-0.98 and SE/SD 0.9-1.1 in correctly specified cells; verdict `pass` (inside the band), `MC-consistent` (outside, within 2 Monte Carlo SEs) or `off`.", "")
  if (!is.null(cells)) {
    md <- c(md, "## Cells", "", mc_md_table(data.frame(cell = cells$cell, label = cells$label, spec = cells$spec,
                                                       n = cells$n, targets = ifelse(cells$g4_gated, "gated", "reported"),
                                                       reps = cells$reps_done, recommended = cells$rec_reps)), "")
  }
  if (!is.null(iv) && any(iv$g4_applies)) {
    g <- iv[iv$g4_applies, ]
    cnt <- function(v) paste0(sum(v == "pass", na.rm = TRUE), " pass, ", sum(v == "MC-consistent", na.rm = TRUE),
                              " MC-consistent, ", sum(v == "off", na.rm = TRUE), " off")
    md <- c(md, "## Coverage and SE/SD targets", "", paste0("- Coverage (", nrow(g), " gated rows): ", cnt(g$g4_coverage), "."),
            paste0("- SE/SD (", sum(!is.na(g$g4_se_sd)), " gated rows with an SE): ", cnt(g$g4_se_sd[!is.na(g$g4_se_sd)]), "."), "")
    off <- g[(g$g4_coverage %in% "off") | (g$g4_se_sd %in% "off"), ]
    if (nrow(off)) {
      md <- c(md, "Gated rows off target:", "", mc_md_table(data.frame(cell = off$cell, fit = off$fit, param = off$param,
        se_type = off$se_type, coverage = mc_fmt_pm(off$coverage, off$coverage_mcse_nominal),
        se_sd = mc_fmt_pm(off$se_sd, off$se_sd_mcse), g4_cov = off$g4_coverage, g4_sesd = off$g4_se_sd)), "")
    }
  }
  if (!is.null(point)) {
    md <- c(md, "## Estimates: bias, RMSE, SE/SD and coverage", "")
    for (L in unique(point$layer)) {
      p <- point[point$layer == L, ]
      j <- merge(p[, c("cell", "fit", "param", "n_valid", "truth", "truth_varies", "bias", "bias_mcse", "rmse")],
                 iv[iv$layer == L, c("cell", "fit", "param", "se_type", "se_sd", "se_sd_mcse", "coverage",
                                     "coverage_mcse_nominal", "g4_coverage", "g4_se_sd")],
                 by = c("cell", "fit", "param"), all.x = TRUE, sort = FALSE)
      j <- j[order(j$cell, j$fit, j$param, j$se_type), ]
      md <- c(md, paste0("### Layer `", L, "`"), "", mc_md_table(data.frame(
        cell = j$cell, fit = j$fit, param = j$param, R = j$n_valid,
        truth = paste0(mc_fmt(j$truth, 4), ifelse(j$truth_varies, " (mean)", "")),
        bias = mc_fmt_pm(j$bias, j$bias_mcse, 4), RMSE = mc_fmt_f(j$rmse, 4), se_type = j$se_type,
        `SE/SD` = mc_fmt_pm(j$se_sd, j$se_sd_mcse), coverage = mc_fmt_pm(j$coverage, j$coverage_mcse_nominal),
        targets = ifelse(is.na(j$g4_coverage), "", paste0(j$g4_coverage, ifelse(is.na(j$g4_se_sd), "", paste0(" / ", j$g4_se_sd)))),
        check.names = FALSE)), "")
    }
  }
  if (!is.null(tst)) {
    md <- c(md, "## Tests: size and power (alpha = 0.05)", "", mc_md_table(data.frame(cell = tst$cell, fit = tst$fit,
      test = tst$param, kind = tst$kind, R = tst$reps, rejection = mc_fmt_pm(tst$rejection, tst$rejection_mcse, 4),
      target = ifelse(is.na(tst$target_lo), "", paste0("[", tst$target_lo, ", ", tst$target_hi, "]")),
      verdict = tst$verdict)), "")
  }
  if (!is.null(dg)) {
    md <- c(md, "## Diagnostics (mean over replications; flags are shares)", "", mc_md_table(data.frame(cell = dg$cell,
      fit = dg$fit, diagnostic = dg$param, mean = mc_fmt(dg$mean, 4), median = mc_fmt(dg$median, 4),
      min = mc_fmt(dg$min, 4), max = mc_fmt(dg$max, 4))), "")
  }
  if (!is.null(er)) {
    e2 <- er[er$n_error_rows > 0, ]
    md <- c(md, "## Failed replications", "", if (nrow(e2)) mc_md_table(data.frame(cell = e2$cell, reps = e2$n_reps,
      reps_with_error = e2$n_reps_with_error, first_error = substr(e2$first_error, 1, 120))) else "None.", "")
  }
  if (!is.null(tm)) {
    md <- c(md, paste0("## Timing (projection for ", workers, " workers at the recommended replications)"), "",
            mc_md_table(data.frame(cell = tm$cell, reps = tm$reps_done, cores = tm$cores, wall_s = mc_fmt_f(tm$wall_s, 1),
              `s/rep` = mc_fmt(tm$rep_s_mean, 3), efficiency = mc_fmt_f(tm$efficiency, 2), recommended = tm$rec_reps,
              `CPU h` = mc_fmt_f(tm$cpu_h_rec, 2), `wall min` = mc_fmt_f(tm$proj_wall_min, 1),
              `wall min (observed eff.)` = mc_fmt_f(tm$proj_wall_min_obs, 1), check.names = FALSE)),
            "", paste0("Total projected wall time: ", mc_fmt_f(sum(tm$proj_wall_min), 1), " min (",
                       mc_fmt_f(sum(tm$proj_wall_min_obs), 1), " min at the parallel efficiency observed in this run; the ideal figure assumes full load balancing, which long runs approach)."), "")
  }
  writeLines(md, file.path(outdir, "MC_TABLES.md"), useBytes = TRUE)
  message("mc_summarise: ", length(files), " cell(s) summarised in ", outdir)
  invisible(list(cells = cells, point = point, interval = iv, test = tst, diag = dg, errors = er, timing = tm))
}

if (sys.nframe() == 0L) {
  a <- commandArgs(trailingOnly = TRUE)
  outdir <- if (length(a) >= 1 && nzchar(a[1])) a[1] else file.path(getwd(), "mc_run")
  workers <- if (length(a) >= 2) as.integer(a[2]) else 20L
  mc_summarise(normalizePath(outdir, winslash = "/", mustWork = TRUE), workers)
}

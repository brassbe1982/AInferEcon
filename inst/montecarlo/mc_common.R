# =============================================================================
#  mc_common.R -- shared infrastructure of the AInferEcon Monte Carlo lab
#
#  Sourced by every layer script (mc_dem.R, mc_idx.R, mc_reb.R, mc_tpf.R,
#  mc_agt.R, mc_mkt.R, mc_tok.R), by mc_summarise.R and by the PSOCK workers.
#  Defines:
#   * mc_args(): the command line [reps] [cores] [outdir] [cells];
#   * mc_seed(): the replication seed, a deterministic function of the master
#     seed, the cell code and the replication number;
#   * mc_load_pkg(): loads AInferEcon from the private library of the run;
#   * mc_capture(), mc_rows(): run an estimator, keep its warnings, and return
#     result rows in the long format of the lab;
#   * mc_run_layer(): runs the cells of a layer on a PSOCK cluster, in chunks,
#     with resumable raw files <outdir>/raw/<cell>.rds;
#   * the metrics: bias, RMSE, coverage with its Monte Carlo standard error,
#     SE/SD, size and power (mc_metrics()).
#  Every number produced by the lab is a simulation output; truths come
#  from the layers' *_sim() / *_truth() functions, never typed by hand.
# =============================================================================

MC_MASTER_SEED_DEFAULT <- 20261204L
MC_PKG_EXPECTED <- "0.0.0.9005"
MC_BASIS <- "simulation [sim]"
MC_G4 <- list(cover = c(0.92, 0.98), se_sd = c(0.90, 1.10), level = 0.95)

`%||%` <- function(a, b) if (is.null(a)) b else a

## ---- command line -------------------------------------------------------------------------
## Rscript mc_<layer>.R [reps] [cores] [outdir] [cells]
##   reps   "rec" (default: each cell's recommended count) or a whole number for every cell
##   cores  PSOCK workers (default 1 = sequential in the main process)
##   outdir run folder (default ./mc_run); raw files go to <outdir>/raw
##   cells  optional comma-separated cell ids (default: all cells of the layer)
## Environment: AINFERECON_MC_LIB (private library; default <outdir>/lib),
##              AINFERECON_MC_SEED (master seed; default 20261204).
mc_args <- function(a = commandArgs(trailingOnly = TRUE)) {
  get <- function(i) if (length(a) >= i && nzchar(a[i]) && a[i] != "-") a[i] else NA_character_
  reps <- get(1)
  if (is.na(reps)) reps <- "rec"
  if (reps != "rec") {
    r <- suppressWarnings(as.integer(reps))
    if (is.na(r) || r < 1L) stop("[reps] must be 'rec' or a whole number >= 1, not '", reps, "'.")
    reps <- r
  }
  cores <- if (is.na(get(2))) 1L else as.integer(get(2))
  if (is.na(cores) || cores < 1L) stop("[cores] must be a whole number >= 1.")
  outdir <- if (is.na(get(3))) file.path(getwd(), "mc_run") else get(3)
  outdir <- normalizePath(outdir, winslash = "/", mustWork = FALSE)
  cells <- if (is.na(get(4))) NULL else strsplit(get(4), ",", fixed = TRUE)[[1]]
  master <- as.integer(Sys.getenv("AINFERECON_MC_SEED", as.character(MC_MASTER_SEED_DEFAULT)))
  lib <- Sys.getenv("AINFERECON_MC_LIB", file.path(outdir, "lib"))
  list(reps = reps, cores = cores, outdir = outdir, cells = cells, master = master,
       lib = normalizePath(lib, winslash = "/", mustWork = FALSE))
}

## ---- seeds ----------------------------------------------------------------------------------
## seed(r) = master + 100000 * code + r, with code the fixed integer code of the cell
## (layer digit x 100 + cell number) and r = 1, 2, ... the replication. The seed does not
## depend on the worker that runs the replication, so results do not depend on [cores].
mc_seed <- function(master, code, r) {
  if (code < 1 || code > 19999) stop("cell code out of range: ", code)
  if (any(r < 1 | r > 99999)) stop("replication number out of range (1 to 99,999)")
  as.integer(master + 100000L * as.integer(code) + as.integer(r))
}

## ---- package ---------------------------------------------------------------------------------
mc_load_pkg <- function(lib, quiet = FALSE) {
  if (nzchar(lib) && dir.exists(file.path(lib, "AInferEcon"))) {
    .libPaths(c(lib, .libPaths()))
  } else if (!quiet) {
    message("mc: no private library at ", lib, "; using the default library paths")
  }
  suppressPackageStartupMessages(library(AInferEcon))
  v <- as.character(utils::packageVersion("AInferEcon"))
  if (!identical(v, MC_PKG_EXPECTED) && !quiet) {
    warning("mc: AInferEcon ", v, " loaded; the lab was designed on ", MC_PKG_EXPECTED, call. = FALSE)
  }
  invisible(list(version = v, path = dirname(system.file(package = "AInferEcon"))))
}

## ---- capture and result rows ------------------------------------------------------------------
## Evaluates expr; muffles messages; keeps warning texts; turns an error into a value.
mc_capture <- function(expr) {
  warns <- character(0)
  val <- withCallingHandlers(
    tryCatch(expr, error = function(e) structure(list(msg = conditionMessage(e)), class = "mc_error")),
    warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") },
    message = function(m) invokeRestart("muffleMessage"))
  err <- if (inherits(val, "mc_error")) val$msg else NA_character_
  list(value = if (is.na(err)) val else NULL, warnings = warns, error = err)
}

## Long format of the lab: one row per (fit, param, se_type) and replication.
##  kind     "est" (estimate with se and/or interval), "test" (estimate = p-value, reject),
##           "diag" (diagnostic value; logical flags as 0/1) or "error"
##  ci_type  "wald" (interval estimate +- crit(df) se), "interval" ([lo, hi] given),
##           "two_rays" ((-Inf, lo] U [hi, Inf)), "whole_line", "none"
mc_rows <- function(fit, param, kind = "est", truth = NA_real_, estimate = NA_real_, se = NA_real_,
                    se_type = NA_character_, df = Inf, ci_type = NA_character_, lo = NA_real_,
                    hi = NA_real_, reject = NA, h0_true = NA, ok = TRUE, note = "") {
  n <- max(length(param), length(estimate), length(se), length(fit))
  if (is.na(ci_type[1])) ci_type <- if (kind == "est") ifelse(is.finite(se), "wald", "none") else "none"
  data.frame(fit = rep_len(as.character(fit), n), param = rep_len(as.character(param), n),
             kind = rep_len(kind, n), truth = rep_len(as.numeric(truth), n),
             estimate = rep_len(as.numeric(estimate), n), se = rep_len(as.numeric(se), n),
             se_type = rep_len(as.character(se_type), n), df = rep_len(as.numeric(df), n),
             ci_type = rep_len(as.character(ci_type), n), lo = rep_len(as.numeric(lo), n),
             hi = rep_len(as.numeric(hi), n), reject = rep_len(as.logical(reject), n),
             h0_true = rep_len(as.logical(h0_true), n), ok = rep_len(as.logical(ok), n),
             note = rep_len(substr(as.character(note), 1, 300), n), stringsAsFactors = FALSE)
}
mc_diag <- function(fit, values) {
  values <- unlist(values)
  mc_rows(fit = fit, param = names(values), kind = "diag", estimate = as.numeric(values))
}
mc_error_rows <- function(fit, msg) mc_rows(fit = fit, param = "fit", kind = "error", ok = FALSE, note = msg)
mc_sqrt_diag <- function(V) { d <- diag(as.matrix(V)); ifelse(is.finite(d) & d >= 0, sqrt(d), NA_real_) }
mc_warn_note <- function(w) if (length(w)) paste(unique(substr(w, 1, 120)), collapse = " | ") else ""

## ---- one replication (runs on a worker) -------------------------------------------------------
## MC_CELLS (a named list of cells) is defined by the layer script; cell$fun(cell, seed) returns
## mc_rows(). The generator is Mersenne-Twister / Inversion / Rejection and is set from the seed
## before the cell's function runs; simulators that take a seed are given the same seed.
mc_one_rep <- function(r, id, master) {
  cell <- MC_CELLS[[id]]
  cell$rep <- as.integer(r)
  seed <- mc_seed(master, cell$code, r)
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
  set.seed(seed)
  t0 <- proc.time()[["elapsed"]]
  out <- tryCatch(cell$fun(cell, seed), error = function(e) mc_error_rows("rep", conditionMessage(e)))
  if (is.null(out) || !nrow(out)) out <- mc_error_rows("rep", "no rows returned")
  out$cell <- id
  out$rep <- as.integer(r)
  out$seed <- seed
  out$seconds <- proc.time()[["elapsed"]] - t0
  out
}

mc_worker_init <- function(lib, dir, layer_file) {
  if (nzchar(lib) && dir.exists(file.path(lib, "AInferEcon"))) .libPaths(c(lib, .libPaths()))
  suppressPackageStartupMessages(library(AInferEcon))
  assign("MC_DIR", dir, envir = globalenv())
  source(file.path(dir, "mc_common.R"), local = globalenv())
  source(layer_file, local = globalenv())
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
  invisible(Sys.getpid())
}

## Metadata of a cell (everything but its function), stored in the raw file.
mc_meta <- function(cell, layer) {
  m <- cell[setdiff(names(cell), "fun")]
  m$layer <- layer
  m
}

## ---- run one layer ----------------------------------------------------------------------------
mc_run_cell <- function(cell, reps, cl, args, layer, ncores) {
  dir.create(file.path(args$outdir, "raw"), recursive = TRUE, showWarnings = FALSE)
  f_out <- file.path(args$outdir, "raw", paste0(cell$id, ".rds"))
  prev <- if (file.exists(f_out)) readRDS(f_out) else NULL
  if (!is.null(prev) && !identical(as.integer(prev$master), as.integer(args$master))) {
    stop("mc: ", f_out, " was made with master seed ", prev$master, ", not ", args$master,
         "; use another outdir.")
  }
  raw <- prev$raw
  chunks <- prev$chunks
  done <- if (!is.null(raw)) sort(unique(raw$rep)) else integer(0)
  todo <- setdiff(seq_len(reps), done)
  if (!length(todo)) {
    message(format(Sys.time(), "%H:%M:%S"), "  skip ", cell$id, " (", length(done), " replications on file)")
    return(invisible(NULL))
  }
  size <- max(as.integer(cell$chunk %||% 250L), as.integer(ncores))   # a chunk is saved when it ends
  groups <- split(todo, ceiling(seq_along(todo) / size))
  message(format(Sys.time(), "%H:%M:%S"), "  cell ", cell$id, ": replications ", min(todo), "-", max(todo),
          " on ", ncores, " worker(s), ", length(groups), " chunk(s)")
  for (ch in groups) {
    t0 <- Sys.time()
    res <- if (is.null(cl)) {
      lapply(ch, mc_one_rep, id = cell$id, master = args$master)
    } else {
      parallel::parLapplyLB(cl, ch, mc_one_rep, id = cell$id, master = args$master, chunk.size = 1L)
    }
    wall <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    res <- do.call(rbind, res)
    raw <- rbind(raw, res)
    rs <- res[!duplicated(res$rep), "seconds"]
    chunks <- rbind(chunks, data.frame(first = min(ch), last = max(ch), n = length(ch), cores = ncores,
                                       wall = wall, rep_seconds = sum(rs), started = format(t0),
                                       stringsAsFactors = FALSE))
    saveRDS(list(meta = mc_meta(cell, layer), master = args$master, raw = raw, chunks = chunks,
                 pkg_version = as.character(utils::packageVersion("AInferEcon")),
                 R = R.version.string, saved = format(Sys.time())), f_out)
    n_err <- sum(res$kind == "error")
    message(format(Sys.time(), "%H:%M:%S"), "    reps ", min(ch), "-", max(ch), ": ", round(wall, 1), " s wall, ",
            round(mean(rs), 3), " s per replication", if (n_err) paste0(", ", n_err, " error row(s)") else "")
  }
  invisible(NULL)
}

## Runs the selected cells of a layer. layer_file is the absolute path of the layer script.
mc_run_layer <- function(cells, layer, layer_file, args = mc_args()) {
  info <- mc_load_pkg(args$lib)
  dir.create(file.path(args$outdir, "raw"), recursive = TRUE, showWarnings = FALSE)
  ids <- names(cells)
  if (!is.null(args$cells)) {
    unknown <- setdiff(args$cells, ids)
    ids <- intersect(ids, args$cells)
    if (!length(ids)) {
      message("mc: no cell of layer ", layer, " selected (", paste(unknown, collapse = ", "), ")")
      return(invisible(NULL))
    }
  }
  t_start <- Sys.time()
  message("mc ", layer, ": AInferEcon ", info$version, " from ", info$path, "; master seed ", args$master,
          "; reps ", args$reps, "; cores ", args$cores, "; outdir ", args$outdir)
  cl <- NULL
  ncores <- 1L
  if (args$cores > 1L) {
    ncores <- args$cores
    cl <- parallel::makePSOCKcluster(ncores)
    on.exit(parallel::stopCluster(cl), add = TRUE)
    parallel::clusterCall(cl, mc_worker_init, lib = args$lib, dir = dirname(layer_file), layer_file = layer_file)
  }
  for (id in ids) {
    reps <- if (identical(args$reps, "rec")) cells[[id]]$rec_reps else args$reps
    mc_run_cell(cells[[id]], reps, cl, args, layer, ncores)
  }
  info_lines <- c(layer = layer, cells = paste(ids, collapse = ","), reps = as.character(args$reps),
                  cores = args$cores, master_seed = args$master, started = format(t_start),
                  finished = format(Sys.time()), R = R.version.string, AInferEcon = info$version,
                  library = info$path, basis = MC_BASIS)
  writeLines(paste(names(info_lines), info_lines, sep = ": "),
             file.path(args$outdir, paste0("mc_info_", layer, ".txt")))
  invisible(NULL)
}

## ---- metrics -------------------------------------------------------------------------------
## Monte Carlo standard errors: bias sd(err)/sqrt(R); RMSE sd(err^2)/(2 RMSE sqrt(R)) (delta method);
## coverage and rejection rates sqrt(p (1 - p)/R), and at the nominal level sqrt(0.95 0.05/R);
## SE/SD ratio q sqrt(1/(2 (R - 1)) + var(se)/(R mean(se)^2)) (sampling error of the SD and of the
## mean SE, ignoring their covariance).
mc_crit <- function(df, level = 0.95) ifelse(is.finite(df), stats::qt(1 - (1 - level) / 2, pmax(df, 1)),
                                             stats::qnorm(1 - (1 - level) / 2))

mc_covered <- function(d, level = 0.95) {
  ct <- d$ci_type
  out <- rep(NA, nrow(d))
  w <- ct == "wald" & is.finite(d$estimate) & is.finite(d$se) & is.finite(d$truth)
  out[w] <- abs(d$estimate[w] - d$truth[w]) <= mc_crit(d$df[w], level) * d$se[w]
  i <- ct == "interval" & !is.na(d$lo) & !is.na(d$hi) & is.finite(d$truth)
  out[i] <- d$lo[i] <= d$truth[i] & d$truth[i] <= d$hi[i]
  r <- ct == "two_rays" & !is.na(d$lo) & !is.na(d$hi) & is.finite(d$truth)
  out[r] <- d$truth[r] <= d$lo[r] | d$truth[r] >= d$hi[r]
  wl <- ct == "whole_line" & is.finite(d$truth)
  out[wl] <- TRUE
  out
}

mc_band <- function(x, mcse, band) {
  if (!is.finite(x)) return(NA_character_)
  if (x >= band[1] && x <= band[2]) return("pass")
  if (is.finite(mcse) && x + 2 * mcse >= band[1] && x - 2 * mcse <= band[2]) return("MC-consistent")
  "off"
}

## Summaries of the raw rows of one cell. meta: the cell's metadata.
mc_metrics <- function(raw, meta) {
  est <- raw[raw$kind == "est", , drop = FALSE]
  tst <- raw[raw$kind == "test", , drop = FALSE]
  dgn <- raw[raw$kind == "diag", , drop = FALSE]
  base <- data.frame(layer = meta$layer, cell = meta$id, spec = meta$spec, stringsAsFactors = FALSE)
  g4_fit <- function(fit) isTRUE(meta$g4) && fit %in% (meta$g4_fits %||% character(0))
  ## point estimates: one row per replication (the first se_type)
  pe <- NULL
  if (nrow(est)) {
    key <- paste(est$fit, est$param, sep = "\r")
    pe <- do.call(rbind, lapply(split(est, key), function(d) {
      d <- d[!duplicated(d$rep), , drop = FALSE]
      ok <- is.finite(d$estimate) & is.finite(d$truth)
      err <- d$estimate[ok] - d$truth[ok]
      R <- length(err)
      rmse <- if (R) sqrt(mean(err^2)) else NA_real_
      data.frame(base, fit = d$fit[1], param = d$param[1], reps = nrow(d), n_valid = R,
                 truth = if (R) mean(d$truth[ok]) else NA_real_,
                 truth_varies = R > 1 && stats::sd(d$truth[ok]) > 1e-12 * max(1, abs(mean(d$truth[ok]))),
                 mean_estimate = if (R) mean(d$estimate[ok]) else NA_real_,
                 bias = if (R) mean(err) else NA_real_,
                 bias_mcse = if (R > 1) stats::sd(err) / sqrt(R) else NA_real_,
                 rel_bias = if (R) mean(err) / abs(mean(d$truth[ok])) else NA_real_,
                 median_bias = if (R) stats::median(err) else NA_real_,
                 rmse = rmse,
                 rmse_mcse = if (R > 1 && rmse > 0) stats::sd(err^2) / (2 * rmse * sqrt(R)) else NA_real_,
                 sd = if (R > 1) stats::sd(err) else NA_real_,
                 share_ok = mean(d$ok, na.rm = TRUE), stringsAsFactors = FALSE)
    }))
  }
  ## intervals and standard errors: one row per (fit, param, se_type)
  iv <- NULL
  if (nrow(est)) {
    key <- paste(est$fit, est$param, est$se_type, sep = "\r")
    iv <- do.call(rbind, lapply(split(est, key), function(d) {
      okse <- is.finite(d$estimate) & is.finite(d$se) & is.finite(d$truth)
      err <- d$estimate[okse] - d$truth[okse]
      Rse <- length(err)
      sdv <- if (Rse > 1) stats::sd(err) else NA_real_
      mse <- if (Rse) mean(d$se[okse]) else NA_real_
      ratio <- if (Rse > 1 && sdv > 0) mse / sdv else NA_real_
      ratio_mcse <- if (is.finite(ratio)) ratio * sqrt(1 / (2 * (Rse - 1)) + stats::var(d$se[okse]) / (Rse * mse^2)) else NA_real_
      cv <- mc_covered(d)
      Rc <- sum(!is.na(cv))
      cover <- if (Rc) mean(cv, na.rm = TRUE) else NA_real_
      wid <- ifelse(d$ci_type == "interval", d$hi - d$lo,
                    ifelse(d$ci_type == "wald", 2 * mc_crit(d$df) * d$se, Inf))
      gate <- g4_fit(d$fit[1]) && d$se_type[1] %in% (meta$g4_se %||% character(0)) &&
        !(d$param[1] %in% (meta$g4_skip_params %||% character(0)))
      cm <- if (Rc) sqrt(MC_G4$level * (1 - MC_G4$level) / Rc) else NA_real_
      data.frame(base, fit = d$fit[1], param = d$param[1], se_type = d$se_type[1], ci_type = d$ci_type[1],
                 n_se = Rse, mean_se = mse, median_se = if (Rse) stats::median(d$se[okse]) else NA_real_,
                 sd = sdv, se_sd = ratio, se_sd_mcse = ratio_mcse,
                 n_cover = Rc, coverage = cover,
                 coverage_mcse = if (Rc) sqrt(cover * (1 - cover) / Rc) else NA_real_,
                 coverage_mcse_nominal = cm,
                 median_width = if (any(is.finite(wid))) stats::median(wid[is.finite(wid)]) else NA_real_,
                 share_infinite = mean(!is.finite(wid) & !is.na(cv)),
                 g4_applies = gate,
                 g4_coverage = if (gate) mc_band(cover, cm, MC_G4$cover) else NA_character_,
                 g4_se_sd = if (gate && is.finite(ratio)) mc_band(ratio, ratio_mcse, MC_G4$se_sd) else NA_character_,
                 stringsAsFactors = FALSE)
    }))
  }
  ## tests: size (H0 true) or power (H0 false)
  tt <- NULL
  if (nrow(tst)) {
    key <- paste(tst$fit, tst$param, sep = "\r")
    tt <- do.call(rbind, lapply(split(tst, key), function(d) {
      rj <- d$reject
      rj[is.na(rj)] <- FALSE                         # not testable or failed: no rejection
      R <- length(rj)
      p <- mean(rj)
      h0 <- if (all(is.na(d$h0_true))) NA else mean(d$h0_true, na.rm = TRUE) > 0.5
      tg <- meta$test_targets[[paste(d$fit[1], d$param[1], sep = ":")]] %||% meta$test_targets[[d$param[1]]]
      verdict <- if (is.null(tg)) NA_character_ else mc_band(p, sqrt(max(p * (1 - p), 0.05 * 0.95) / R), tg)
      data.frame(base, fit = d$fit[1], param = d$param[1], h0_true = h0,
                 kind = if (isTRUE(h0)) "size" else if (identical(h0, FALSE)) "power" else "unknown",
                 reps = R, n_testable = sum(!is.na(d$reject)), rejection = p,
                 rejection_mcse = sqrt(p * (1 - p) / R),
                 target_lo = if (is.null(tg)) NA_real_ else tg[1], target_hi = if (is.null(tg)) NA_real_ else tg[2],
                 verdict = verdict, stringsAsFactors = FALSE)
    }))
  }
  ## diagnostics
  dg <- NULL
  if (nrow(dgn)) {
    key <- paste(dgn$fit, dgn$param, sep = "\r")
    dg <- do.call(rbind, lapply(split(dgn, key), function(d) {
      x <- d$estimate
      f <- is.finite(x)
      data.frame(base, fit = d$fit[1], param = d$param[1], reps = nrow(d), n_finite = sum(f),
                 mean = if (any(f)) mean(x[f]) else NA_real_,
                 median = if (any(f)) stats::median(x[f]) else NA_real_,
                 sd = if (sum(f) > 1) stats::sd(x[f]) else NA_real_,
                 min = if (any(f)) min(x[f]) else NA_real_, max = if (any(f)) max(x[f]) else NA_real_,
                 stringsAsFactors = FALSE)
    }))
  }
  err <- raw[raw$kind == "error", , drop = FALSE]
  er <- data.frame(base, n_reps = length(unique(raw$rep)), n_error_rows = nrow(err),
                   n_reps_with_error = length(unique(err$rep)),
                   first_error = if (nrow(err)) err$note[1] else "", stringsAsFactors = FALSE)
  list(point = pe, interval = iv, test = tt, diag = dg, errors = er)
}

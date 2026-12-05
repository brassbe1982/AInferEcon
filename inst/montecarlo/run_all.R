# =============================================================================
#  run_all.R -- runs every layer of the AInferEcon Monte Carlo lab and
#               writes the summary tables
#  Rscript run_all.R [reps] [cores] [outdir] [layers]
#     reps    "rec" (default: each cell's recommended count) or a whole number for every cell
#     cores   PSOCK workers per layer script (default 1); at most about 20 on the 24-thread machine
#     outdir  run folder, e.g. results/run_1
#     layers  optional comma-separated subset of: tok,idx,mkt,tpf,agt,reb,dem (run in this order)
#
#  The package is loaded from the private library <outdir>/lib (or AINFERECON_MC_LIB).
#  If that library does not hold AInferEcon and AINFERECON_MC_TARBALL names a
#  source tarball (builds/AInferEcon_0.0.0.9005.tar.gz), it is installed there
#  with R CMD INSTALL --library=<outdir>/lib; nothing is installed in the user
#  library. Each layer runs in its own R process (log: <outdir>/logs/mc_<layer>.log);
#  raw files are resumable, so an interrupted run continues where it stopped.
#  Every number produced is a simulation output.
# =============================================================================

MC_DIR <- local({
  f <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(f)) dirname(normalizePath(sub("^--file=", "", f[1]))) else getwd()
})
source(file.path(MC_DIR, "mc_common.R"))
a <- commandArgs(trailingOnly = TRUE)
args <- mc_args(a[seq_len(min(3L, length(a)))])
all_layers <- c("tok", "idx", "mkt", "tpf", "agt", "reb", "dem")
layers <- if (length(a) >= 4 && nzchar(a[4])) intersect(all_layers, strsplit(a[4], ",", fixed = TRUE)[[1]]) else all_layers
dir.create(file.path(args$outdir, "logs"), recursive = TRUE, showWarnings = FALSE)

## private library
if (!dir.exists(file.path(args$lib, "AInferEcon"))) {
  tb <- Sys.getenv("AINFERECON_MC_TARBALL", "")
  if (!nzchar(tb) || !file.exists(tb)) {
    stop("run_all: no AInferEcon in ", args$lib, ". Install it there first: R CMD INSTALL --library=", args$lib,
         " <AInferEcon_0.0.0.9005.tar.gz>, or set AINFERECON_MC_TARBALL to the tarball.")
  }
  dir.create(args$lib, recursive = TRUE, showWarnings = FALSE)
  rc <- system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL", paste0("--library=", shQuote(args$lib)), shQuote(tb)),
                stdout = file.path(args$outdir, "logs", "install.log"), stderr = file.path(args$outdir, "logs", "install.log"))
  if (rc != 0) stop("run_all: R CMD INSTALL failed; see logs/install.log")
}
Sys.setenv(AINFERECON_MC_LIB = args$lib)

rscript <- file.path(R.home("bin"), "Rscript")
t0 <- Sys.time()
status <- character(0)
for (L in layers) {
  script <- file.path(MC_DIR, paste0("mc_", L, ".R"))
  log <- file.path(args$outdir, "logs", paste0("mc_", L, ".log"))
  message(format(Sys.time(), "%H:%M:%S"), "  layer ", L, " -> ", log)
  t1 <- Sys.time()
  rc <- system2(rscript, c("--vanilla", shQuote(script), as.character(args$reps), args$cores, shQuote(args$outdir)),
                stdout = log, stderr = log)
  status[L] <- sprintf("%s: exit %d, %.1f min", L, rc, as.numeric(difftime(Sys.time(), t1, units = "mins")))
  message("    ", status[L])
}
source(file.path(MC_DIR, "mc_summarise.R"))
mc_summarise(args$outdir)
writeLines(c(paste("run_all:", format(t0), "to", format(Sys.time())), paste("reps:", args$reps), paste("cores:", args$cores),
             paste("master seed:", args$master), paste("library:", args$lib), status, paste("basis:", MC_BASIS)),
           file.path(args$outdir, "run_all_info.txt"))

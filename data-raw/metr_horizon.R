## data-raw/metr_horizon.R
##
## Builds data/metr_horizon.rda from METR's Time Horizon 1.1 benchmark file
## (file D16 of the project):
##   benchmark_results_1_1.yaml   https://metr.org/assets/benchmark_results_1_1.yaml
## Licence: CC BY 4.0 ("Source: METR"); attribution in inst/COPYRIGHTS.
## Schema: one row per model, the fields listed in ?metr_horizon.
##
## The file is third-party data. It is read with yaml::read_yaml(eval.expr =
## FALSE) only (audit A-09): no R expression in it is evaluated and nothing in
## the raw folder is executed. The yaml package is used here only; it is not
## in the package's Imports or Suggests (rule U9).
##
## Access date. The provenance record (DATA_PROVENANCE.md) gives 2026-12-03,
## written by a machine clock that ran one day ahead; the file was in fact read
## on 2 Dec 2026 (PROJECT_NOTES.md section 10, entry "Clock correction"). The
## column access_date keeps the recorded value, as the specification requires
## (audit A-15).
##
## Run from the package root:
##   "C:\Program Files\R\R-4.6.2\bin\Rscript.exe" --vanilla data-raw/metr_horizon.R
## The raw folder can be overridden with the environment variable
## AINFERECON_RAW_DIR.

raw_dir <- Sys.getenv("AINFERECON_RAW_DIR",
  "../../05_Data-and-results/sources/raw")
f16 <- file.path(raw_dir, "D16", "benchmark_results_1_1.yaml")
stopifnot(file.exists(f16))

sha_expected <- "aae31902b0519a4da73e16643915e5e8aca13cd3315c3aac893ce3d6dfe92ad9"
sha <- unname(tools::sha256sum(f16))
if (!identical(sha, sha_expected)) stop("SHA-256 of D16 differs from DATA_PROVENANCE.md")

bmk <- yaml::read_yaml(f16, eval.expr = FALSE)
stopifnot(identical(bmk$benchmark_name, "METR-Horizon-v1.1"))

num1 <- function(x) {
  if (is.null(x)) return(NA_real_)
  stopifnot(is.numeric(x), length(x) == 1L)
  as.numeric(x)
}

rows <- lapply(names(bmk$results), function(k) {
  r <- bmk$results[[k]]
  m <- r$metrics
  data.frame(
    model_key = k,
    release_date = as.Date(as.character(r$release_date)),
    series = "TH1.1",
    is_sota = isTRUE(m$is_sota),
    p50_minutes = num1(m$p50_horizon_length$estimate),
    p50_lo = num1(m$p50_horizon_length$ci_low),
    p50_hi = num1(m$p50_horizon_length$ci_high),
    p80_minutes = num1(m$p80_horizon_length$estimate),
    p80_lo = num1(m$p80_horizon_length$ci_low),
    p80_hi = num1(m$p80_horizon_length$ci_high),
    average_score = num1(m$average_score$estimate),
    source_url = "https://metr.org/assets/benchmark_results_1_1.yaml",
    access_date = as.Date("2026-12-03"),
    sha256 = sha,
    grade = "P",
    stringsAsFactors = FALSE)
})
metr_horizon <- do.call(rbind, rows)
metr_horizon <- metr_horizon[order(metr_horizon$release_date,
                                   metr_horizon$model_key), , drop = FALSE]
rownames(metr_horizon) <- NULL

dt <- bmk$doubling_time_in_days
attr(metr_horizon, "doubling_days") <- list(
  from_2023_on = c(point = num1(dt$from_2023_on$point_estimate),
                   ci_low = num1(dt$from_2023_on$ci_low),
                   ci_high = num1(dt$from_2023_on$ci_high)),
  all_time_stitched = c(point = num1(dt$all_time_stitched$point_estimate)))
attr(metr_horizon, "benchmark_name") <- bmk$benchmark_name
attr(metr_horizon, "long_tasks_version") <- bmk$long_tasks_version
attr(metr_horizon, "swaa_version") <- bmk$swaa_version
attr(metr_horizon, "licence") <- "CC BY 4.0; Source: METR"

## ---- checks (AGT v1.0, sections 2.1 and 2.3) ----------------------------------
stopifnot(nrow(metr_horizon) == 26L, ncol(metr_horizon) == 15L,
          !anyDuplicated(metr_horizon$model_key),
          !anyNA(metr_horizon$release_date),
          all(metr_horizon$p50_minutes > 0), all(metr_horizon$p80_minutes > 0),
          all(metr_horizon$p50_lo <= metr_horizon$p50_minutes),
          all(metr_horizon$p50_minutes <= metr_horizon$p50_hi),
          all(metr_horizon$p80_lo <= metr_horizon$p80_minutes),
          all(metr_horizon$p80_minutes <= metr_horizon$p80_hi))
stopifnot(isTRUE(all.equal(attr(metr_horizon, "doubling_days")$from_2023_on[["point"]], 128.744)),
          isTRUE(all.equal(attr(metr_horizon, "doubling_days")$all_time_stitched[["point"]], 187.778)))
## ASCII only
stopifnot(all(!grepl("[^ -~]", metr_horizon$model_key)))

cat("metr_horizon:", nrow(metr_horizon), "rows,", ncol(metr_horizon), "columns;",
    sum(metr_horizon$is_sota), "with is_sota\n")
save(metr_horizon, file = file.path("data", "metr_horizon.rda"), compress = "xz")
cat("saved data/metr_horizon.rda (", file.size(file.path("data", "metr_horizon.rda")),
    "bytes )\n")

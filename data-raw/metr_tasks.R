## data-raw/metr_tasks.R
##
## Builds data/metr_tasks.rda: a trimmed task-level extract of METR's Time
## Horizon 1.1 task results (file D17 of the project):
##   task_results_1_1.yaml   https://metr.org/assets/task_results_1_1.yaml
## Licence: CC BY 4.0 ("Source: METR"); attribution in inst/COPYRIGHTS.
## Schema: as listed in ?metr_tasks: one row per
## agent and task, 5,207 rows; what agt_horizon_fit() needs to reproduce
## METR's per-agent logistic fits (test point TP-A12).
##
## Trimmed: the extract keeps, per agent, its name, release date and published
## coefficients (intercept and slope per log2 minute, 3 decimals), and per
## task its identifier, human time, successes, runs and weight. It adds the
## task family (text before "/"). Nothing else in the file is kept.
##
## The file is third-party data. It is read with yaml::read_yaml(eval.expr =
## FALSE) only (audit A-09): no R expression in it is evaluated and nothing in
## the raw folder is executed. The yaml package is used here only; it is not
## in the package's Imports or Suggests (rule U9).
##
## Access date: recorded as 2026-12-03 by a machine clock that ran one day
## ahead; read on 2 Dec 2026 (PROJECT_NOTES.md section 10, "Clock
## correction"). The attribute keeps the recorded value (audit A-15).
##
## Run from the package root:
##   "C:\Program Files\R\R-4.6.2\bin\Rscript.exe" --vanilla data-raw/metr_tasks.R
## The raw folder can be overridden with the environment variable
## AINFERECON_RAW_DIR.

raw_dir <- Sys.getenv("AINFERECON_RAW_DIR",
  "../../05_Data-and-results/sources/raw")
f17 <- file.path(raw_dir, "D17", "task_results_1_1.yaml")
stopifnot(file.exists(f17))

sha_expected <- "4f85fbf03cbf8b43af102ff17db6bbb4963b3c98784e90f81fb71a146cf26b07"
sha <- unname(tools::sha256sum(f17))
if (!identical(sha, sha_expected)) stop("SHA-256 of D17 differs from DATA_PROVENANCE.md")

tr <- yaml::read_yaml(f17, eval.expr = FALSE)
stopifnot(identical(tr$benchmark_name, "METR-Horizon-v1.1"))

num1 <- function(x) {
  stopifnot(is.numeric(x), length(x) == 1L, !is.na(x))
  as.numeric(x)
}

rows <- lapply(names(tr$agents), function(k) {
  a <- tr$agents[[k]]
  tk <- a$tasks
  data.frame(
    agent = k,
    release_date = as.Date(as.character(a$release_date)),
    task_id = vapply(tk, function(z) as.character(z$task_id), character(1)),
    family = NA_character_,
    human_minutes = vapply(tk, function(z) num1(z$human_minutes), numeric(1)),
    n_success = vapply(tk, function(z) as.integer(num1(z$n_successes)), integer(1)),
    n_runs = vapply(tk, function(z) as.integer(num1(z$n_runs)), integer(1)),
    task_weight = vapply(tk, function(z) num1(z$task_weight), numeric(1)),
    icpt_pub = num1(a$intercept),
    coef_pub = num1(a$coefficient),
    stringsAsFactors = FALSE)
})
metr_tasks <- do.call(rbind, rows)
metr_tasks$family <- sub("/.*", "", metr_tasks$task_id)
rownames(metr_tasks) <- NULL

## ---- model_key (version 0.1.0): link to metr_horizon --------------------------
## The task file names agents ("GPT-5.2", "Claude Opus 4.6 (Inspect)"); the
## benchmark file (D16, metr_horizon) names the same runs by a key ("gpt_5_2",
## "claude_opus_4_6_inspect"). Neither file gives the link, so it is stated here
## by hand and checked below: each pair must have the same release date, and the
## 50% horizon implied by the published coefficients, 2^(-icpt_pub / coef_pub)
## minutes, must be within 1% of metr_horizon$p50_minutes (the coefficients are
## rounded to 3 decimals). The column is appended as the 11th column; the first
## ten are unchanged.
agent_key <- c(
  "GPT-4 0314" = "gpt_4", "GPT-4 1106 (Inspect)" = "gpt_4_1106_inspect",
  "Claude 3 Opus (Inspect)" = "claude_3_opus_inspect",
  "GPT-4 Turbo (Inspect)" = "gpt_4_turbo_inspect",
  "GPT-4o (Inspect)" = "gpt_4o_inspect",
  "Claude 3.5 Sonnet (Old) (Inspect)" = "claude_3_5_sonnet_20240620_inspect",
  "o1-preview" = "o1_preview",
  "Claude 3.5 Sonnet (New) (Inspect)" = "claude_3_5_sonnet_20241022_inspect",
  "o1 (Inspect)" = "o1_inspect", "Claude 3.7 Sonnet (Inspect)" = "claude_3_7_sonnet_inspect",
  "o3 (Inspect)" = "o3_inspect", "Claude 4 Opus (Inspect)" = "claude_4_opus_inspect",
  "Claude 4.1 Opus (Inspect)" = "claude_4_1_opus_inspect",
  "GPT-5 (Inspect)" = "gpt_5_2025_08_07_inspect", "Gemini 3 Pro" = "gemini_3_pro",
  "GPT-5.1-Codex-Max (Inspect)" = "gpt_5_1_codex_max_inspect",
  "Claude Opus 4.5 (Inspect)" = "claude_opus_4_5_inspect", "GPT-5.2" = "gpt_5_2",
  "GPT-5.3-Codex" = "gpt_5_3_codex", "Claude Opus 4.6 (Inspect)" = "claude_opus_4_6_inspect",
  "Gemini 3.1 Pro" = "gemini_3_1_pro", "GPT-5.4" = "gpt_5_4",
  "Claude Mythos Preview (early)" = "claude_mythos_preview_early_inspect")
stopifnot(setequal(names(agent_key), unique(metr_tasks$agent)), !anyDuplicated(agent_key))
metr_tasks$model_key <- unname(agent_key[metr_tasks$agent])
e_h <- new.env()
load(file.path("data", "metr_horizon.rda"), envir = e_h)
mh <- e_h$metr_horizon
ag <- unique(metr_tasks[, c("agent", "model_key", "release_date", "icpt_pub", "coef_pub")])
j <- match(ag$model_key, mh$model_key)
stopifnot(!anyNA(j), all(ag$release_date == mh$release_date[j]),
          all(abs(2^(-ag$icpt_pub / ag$coef_pub) / mh$p50_minutes[j] - 1) < 0.01))

attr(metr_tasks, "source_url") <- "https://metr.org/assets/task_results_1_1.yaml"
attr(metr_tasks, "access_date") <- as.Date("2026-12-03")
attr(metr_tasks, "sha256") <- sha
attr(metr_tasks, "grade") <- "P"
attr(metr_tasks, "licence") <- "CC BY 4.0; Source: METR"
attr(metr_tasks, "benchmark_name") <- tr$benchmark_name
attr(metr_tasks, "long_tasks_version") <- tr$long_tasks_version
attr(metr_tasks, "swaa_version") <- tr$swaa_version

## ---- checks (AGT v1.0, sections 2.1 and 2.3) ----------------------------------
stopifnot(nrow(metr_tasks) == 5207L, ncol(metr_tasks) == 11L,
          length(unique(metr_tasks$agent)) == 23L,
          !anyNA(metr_tasks),
          all(metr_tasks$human_minutes > 0),
          all(metr_tasks$n_runs >= 1L),
          all(metr_tasks$n_success >= 0L & metr_tasks$n_success <= metr_tasks$n_runs),
          all(metr_tasks$task_weight >= 0),
          !anyDuplicated(metr_tasks[, c("agent", "task_id")]))
stopifnot(all(!grepl("[^ -~]", c(metr_tasks$agent, metr_tasks$task_id))))

cat("metr_tasks:", nrow(metr_tasks), "rows,", ncol(metr_tasks), "columns;",
    length(unique(metr_tasks$agent)), "agents;",
    length(unique(metr_tasks$task_id)), "tasks;",
    length(unique(metr_tasks$family)), "families\n")
save(metr_tasks, file = file.path("data", "metr_tasks.rda"), compress = "xz")
cat("saved data/metr_tasks.rda (", file.size(file.path("data", "metr_tasks.rda")),
    "bytes )\n")

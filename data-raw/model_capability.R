## data-raw/model_capability.R
##
## Builds data/model_capability.rda: a trimmed, joined extract of two Epoch AI
## datasets, both licensed CC BY 4.0 (attribution in inst/COPYRIGHTS):
##   D03  Epoch Capabilities Index, eci_scores.csv
##        https://epoch.ai/data/eci_scores.csv  (https://epoch.ai/eci)
##   D04  Data on AI models, all_ai_models.csv
##        https://epoch.ai/data/all_ai_models.csv  (https://epoch.ai/data/ai-models)
## Both accessed 2 Dec 2026 (recorded as 3 Dec by a clock that ran one day
## ahead; corrected in version 0.1.0); local copies in
## 05_Data-and-results/sources/raw/D03 and raw/D04 (outside the package).
## Modified: subset and joined.
##
## The raw files are third-party data. They are only read with utils::read.csv;
## nothing in that folder is executed.
##
## Run from the package root:
##   "C:\Program Files\R\R-4.6.2\bin\Rscript.exe" --vanilla data-raw/model_capability.R
## The raw folder can be overridden with the environment variable
## AINFERECON_RAW_DIR. Base R only.
##
## ---- Rules -----------------------------------------------------------------------
## Base table and LLM filter.
##   - The base is the ECI table: one row per model with an ECI score. The ECI is
##     estimated from language-model benchmarks, so every row is an LLM.
##   - A row is dropped only if its matched D04 record has a non-empty Domain
##     that contains neither "Language" nor "Multimodal". A blank Domain does
##     not drop a row: GPT-5.2, o3-pro and DeepSeek-V3.2 have blank Domains.
## Join (D03 -> D04, on model name), tried in this order; the first hit wins:
##   1. "exact": ECI `Model` equals D04 `Model`.
##   2. "normalised": equal after lower-casing and removing every character
##      other than a-z, 0-9 and "." (e.g. "Qwen2.5-Coder-32B" =
##      "Qwen2.5-Coder (32B)").
##   3. "base_name": the ECI name with a trailing parenthetical removed
##      (a dated checkpoint such as "Gemini 2.5 Flash (Sep 2025)") equals, after
##      normalisation, exactly one D04 model name. The checkpoint then takes the
##      family's D04 metadata (organisation, parameters, compute). Its release
##      date and ECI stay those of the checkpoint (from D03).
##   4. Otherwise "none": D04 columns are NA.
## If a D04 name occurs more than once, the first record whose Domain contains
## "Language" is used.
## Column sources.
##   - From D03: release date, organisation, country, weights and accessibility.
##   - From D04: parameter counts and training compute only.
## model_id.
##   - Built as "<provider slug>/<model slug>", lower case.
##   - Provider slugs: anthropic, openai, google (Google DeepMind and Google),
##     xai. Any other organisation is slugified; for several organisations, the
##     first one is used.
##   - Model slug: the ECI name, lower case. Each run of characters other than
##     a-z, 0-9 and "." becomes "-". The prefix "claude-" is dropped for
##     Anthropic, so "Claude Fable 5.2" -> "anthropic/fable-5.2", which joins to
##     token_prices.
## The unmatched models and the token_prices model_ids without a capability row
## are printed at the end of the run.

raw_dir <- Sys.getenv("AINFERECON_RAW_DIR",
  "../../05_Data-and-results/sources/raw")
f_eci <- file.path(raw_dir, "D03", "eci_scores.csv")
f_mod <- file.path(raw_dir, "D04", "all_ai_models.csv")
stopifnot(file.exists(f_eci), file.exists(f_mod))

eci <- utils::read.csv(f_eci, colClasses = "character", na.strings = c("", "NA"),
                       check.names = FALSE, encoding = "UTF-8", stringsAsFactors = FALSE)
mod <- utils::read.csv(f_mod, colClasses = "character", na.strings = c("", "NA"),
                       check.names = FALSE, encoding = "UTF-8", stringsAsFactors = FALSE)
need_eci <- c("Model", "eci", "eci_ci_low", "eci_ci_high", "date", "Organization",
              "Country (of organization)", "Model accessibility", "Accessibility group")
need_mod <- c("Model", "Domain", "Parameters", "Active parameters", "Training compute (FLOP)")
stopifnot(all(need_eci %in% names(eci)), all(need_mod %in% names(mod)))
stopifnot(!anyDuplicated(eci$Model))

norm <- function(x) gsub("[^a-z0-9.]", "", tolower(x))
strip_paren <- function(x) sub("[[:space:]]*\\([^()]*\\)[[:space:]]*$", "", x)

## D04 lookup: first record per name, preferring language-domain records
mod$lang <- grepl("Language", mod$Domain, fixed = TRUE)
mod <- mod[order(!mod$lang), , drop = FALSE]
mod_u <- mod[!duplicated(mod$Model), , drop = FALSE]
n_mod_norm <- table(norm(mod_u$Model))

j <- match(eci$Model, mod_u$Model)
rule <- ifelse(is.na(j), NA_character_, "exact")
j2 <- match(norm(eci$Model), norm(mod_u$Model))
use <- is.na(j) & !is.na(j2) & n_mod_norm[norm(eci$Model)] == 1
j[use] <- j2[use]; rule[use] <- "normalised"
base <- strip_paren(eci$Model)
j3 <- match(norm(base), norm(mod_u$Model))
uniq3 <- !is.na(j3) & as.integer(n_mod_norm[norm(base)]) == 1
use <- is.na(j) & base != eci$Model & uniq3
j[use] <- j3[use]; rule[use] <- "base_name"
rule[is.na(j)] <- "none"
m <- mod_u[j, , drop = FALSE]

## LLM filter
keep <- is.na(j) | is.na(m$Domain) | grepl("Language|Multimodal", m$Domain)
n_dropped <- sum(!keep)

slug <- function(x) {
  x <- gsub("[^a-z0-9.]+", "-", tolower(x))
  gsub("^-+|-+$", "", x)
}
org1 <- sub(",.*$", "", eci$Organization)
prov <- ifelse(is.na(org1), "unknown",
        ifelse(org1 == "Anthropic", "anthropic",
        ifelse(org1 == "OpenAI", "openai",
        ifelse(org1 %in% c("Google DeepMind", "Google"), "google",
        ifelse(org1 == "xAI", "xai", slug(org1))))))
mslug <- slug(eci$Model)
mslug <- ifelse(prov == "anthropic", sub("^claude-", "", mslug), mslug)

num <- function(x) suppressWarnings(as.numeric(x))
wmap <- c("Closed weights" = "closed", "Open weights" = "open", "Other" = "other")

mc <- data.frame(
  model_id              = paste0(prov, "/", mslug),
  model                 = eci$Model,
  organization          = eci$Organization,
  country               = eci[["Country (of organization)"]],
  release_date          = as.Date(eci$date, format = "%Y-%m-%d"),
  q                     = num(eci$eci),
  q_low                 = num(eci$eci_ci_low),
  q_high                = num(eci$eci_ci_high),
  q_scale               = "ECI",
  weights               = unname(wmap[eci[["Accessibility group"]]]),
  accessibility         = eci[["Model accessibility"]],
  parameters            = num(m$Parameters),
  active_parameters     = num(m[["Active parameters"]]),
  training_compute_flop = num(m[["Training compute (FLOP)"]]),
  d04_model             = m$Model,
  match_rule            = rule,
  source_url            = "https://epoch.ai/data/eci_scores.csv",
  access_date           = as.Date("2026-12-02"),
  grade                 = "P",
  stringsAsFactors = FALSE
)
mc <- mc[keep, , drop = FALSE]
mc <- mc[order(mc$release_date, mc$model, decreasing = c(TRUE, FALSE), method = "radix"), ]
rownames(mc) <- NULL

## ---- checks ------------------------------------------------------------------------
stopifnot(
  !anyDuplicated(mc$model_id), !anyDuplicated(mc$model),
  grepl("^[a-z0-9.-]+/[a-z0-9.-]+$", mc$model_id),
  !is.na(mc$q), !is.na(mc$release_date),
  is.na(mc$q_low) | mc$q_low <= mc$q, is.na(mc$q_high) | mc$q <= mc$q_high,
  mc$weights %in% c("closed", "open", "other"),
  is.na(mc$parameters) | mc$parameters > 0,
  is.na(mc$active_parameters) | is.na(mc$parameters) | mc$active_parameters <= mc$parameters,
  !vapply(mc, is.factor, TRUE)
)

model_capability <- mc
dir.create("data", showWarnings = FALSE)
save(model_capability, file = file.path("data", "model_capability.rda"), compress = "xz")

## ---- report ------------------------------------------------------------------------
cat(sprintf("model_capability: %d rows, %d columns (ECI rows %d; dropped by LLM filter %d)\n",
            nrow(mc), ncol(mc), nrow(eci), n_dropped))
print(table(mc$match_rule))
cat("Unmatched in D04 (match_rule == 'none'):\n")
print(mc$model[mc$match_rule == "none"])
cat("Matched by base_name / normalised:\n")
print(mc[mc$match_rule %in% c("base_name", "normalised"), c("model", "d04_model", "match_rule")], row.names = FALSE)
tp_file <- file.path("data", "token_prices.rda")
if (file.exists(tp_file)) {
  e <- new.env(); load(tp_file, envir = e)
  ids <- unique(e$token_prices$model_id)
  cat(sprintf("token_prices model_ids with a capability row: %d of %d\n", sum(ids %in% mc$model_id), length(ids)))
  cat("Without a capability row:\n"); print(sort(ids[!ids %in% mc$model_id]))
}

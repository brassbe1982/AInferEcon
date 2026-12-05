## Documentation of the data sets shipped in data/.
## Build scripts: data-raw/token_prices.R and data-raw/model_capability.R.

#' Posted token prices of four model providers (snapshot of 2 Dec 2026)
#'
#' A hand-compiled schedule of API list prices: one row per posted price
#' vector. A row covers one provider, model, service tier, data region,
#' prompt-size band and cache lifetime, over one validity interval. The
#' schema (the columns below) is fixed across package versions. The data set
#' is the input of the `tok_` and `idx_` layers. The package code itself
#' holds no provider price.
#'
#' @format A data frame with 237 rows and 26 columns (Anthropic 92, OpenAI
#'   81, Google 50, xAI 14). Prices are in US dollars per 10^6 tokens.
#' \describe{
#'   \item{provider}{character. Company whose page posts the price:
#'     "Anthropic", "OpenAI", "Google" or "xAI".}
#'   \item{model}{character. Model name exactly as printed on the page, for
#'     example "Claude Fable 5.2", "gpt-6.2-astra", "Gemini 4 Argon" or
#'     "grok-4.7".}
#'   \item{model_id}{character. Stable lower-case key `provider/model`, for
#'     example "anthropic/fable-5.2". It has one value per (provider, model)
#'     and joins to [model_capability].}
#'   \item{tier}{character. Service tier: "standard", "batch", "flex",
#'     "priority" or "fast". OpenAI's "Fast" tier was named "Priority" until
#'     30 Jul 2026.}
#'   \item{region}{character. Data region: "global", or "us" for
#'     Anthropic's US-only inference (`inference_geo = "us"`).}
#'   \item{prompt_min}{numeric. Smallest prompt size, in tokens per request,
#'     to which the row applies. It is 0 for the base band.}
#'   \item{prompt_max}{numeric. Largest prompt size to which the row applies;
#'     `Inf` if unbounded. The base-band limits are 100000 (Claude Haiku 5.5),
#'     200000 (Gemini 3.1 Pro Preview), 272000 (GPT-5.4 and later with a
#'     long-context price) and 199999 (xAI, "<200k"). Each upper band starts
#'     one token above.}
#'   \item{band_rule}{character. How an upper band is charged. "request"
#'     means the whole request is charged at the band's prices: the page says
#'     so for Claude Haiku 5.5 and xAI. `NA` if the model has one band or the
#'     page does not say (OpenAI, Google).}
#'   \item{cache_ttl_min}{numeric. Lifetime in minutes (5 or 60) of the
#'     cache write priced by `p_cw`. `NA` if no cache-write price is posted
#'     (OpenAI, Google and xAI).}
#'   \item{p_in}{numeric, > 0. Fresh input tokens.}
#'   \item{p_out}{numeric, > 0. Output tokens, reasoning tokens included.}
#'   \item{p_cw}{numeric, >= 0 or `NA`. Cache-write tokens. Posted only by
#'     Anthropic; `NA` elsewhere.}
#'   \item{p_cr}{numeric, >= 0 or `NA`. Cache-read tokens: "cache hits"
#'     (Anthropic), "cached input" (OpenAI, xAI) or "context caching"
#'     (Google). `NA` where the page shows no price (for example
#'     `gpt-5.5-pro`).}
#'   \item{currency}{character. Always "USD".}
#'   \item{basis}{character. "posted" if every non-`NA` price of the row is
#'     printed on the page as a dollar figure. "rule" if at least one price
#'     was computed from a printed multiplier.}
#'   \item{rule_note}{character. For `basis = "rule"`, which prices were
#'     computed and from which printed rule. Examples: Anthropic cache prices
#'     under batch and fast mode; US rows at 1.1 times the global price.
#'     `NA` otherwise.}
#'   \item{tok_factor}{numeric. Tokens per reference token for the model's
#'     tokenizer. For Anthropic it is 1.3 for Claude 4.7 and later models (the
#'     page says the newer tokenizer produces "approximately 30% more tokens";
#'     the value is approximate) and 1 for earlier models. `NA` for the other
#'     providers.}
#'   \item{tok_ref}{character. Reference tokenizer, "anthropic-pre-4.7";
#'     `NA` when `tok_factor` is `NA`.}
#'   \item{valid_from}{Date. First day the row applied; `NA` if not
#'     established.}
#'   \item{valid_to}{Date. Last day the row applied; `NA` if no end date was
#'     known at the snapshot. The Gemini 3.6 and 3.8 Flash rows carry the
#'     posted end date 2026-12-31. The in-force rule cuts every row at its
#'     `snapshot_date`.}
#'   \item{source_url}{character. Page from which the row was read.}
#'   \item{access_date}{Date. Day the page was read.}
#'   \item{snapshot_date}{Date. Closing day of the compilation round,
#'     2026-12-02 (see Dates in Details).}
#'   \item{grade}{character. Evidence grade of the prices: "P" (primary
#'     provider page) for all rows except the historical Gemini 4 Carbon row
#'     ("S", see Details).}
#'   \item{date_grade}{character. Evidence grade of `valid_from` and
#'     `valid_to`: "P" if stated on a primary page, "S" if from press only.
#'     `NA` if both dates are `NA`.}
#'   \item{note}{character. Free-text remarks: qualifiers printed on the
#'     page, prices announced for 2027, and tiers or fees outside the schema.}
#' }
#'
#' @details
#' **In-force rule.** Let `end` be the earlier of `valid_to` and
#' `snapshot_date`, or `snapshot_date` if `valid_to` is `NA`. Let `start` be
#' `valid_from`, or, if that is `NA`, the earlier of `access_date` and `end`.
#' A row is in force on day `d` if `start <= d <= end`. A row is never
#' extended beyond its `snapshot_date`.
#'
#' **Key.** A row is identified by (`model_id`, `tier`, `region`,
#' `prompt_min`, `cache_ttl_min`), together with `valid_from` or, if that is
#' `NA`, `snapshot_date`. No two rows with the same key have overlapping
#' in-force intervals.
#'
#' **Historical rows.**
#' * Gemini 4 Argon at $2/$10, introductory, from 2026-10-01 to 2026-11-30.
#'   The price and start date are from Google's launch post (grade P). The
#'   end date is from press only, so `date_grade` is "S".
#' * Gemini 4 Carbon at $2/$10, ending 2026-11-30. The price is not on any
#'   primary page that was read, so the row is graded "S".
#' * The current $4/$20 standard rows of both models start on 2026-12-01
#'   (date grade "S").
#' * Fable 5.2 standard rows start on its launch date, 2026-11-09 (press, date
#'   grade "S").
#' * The predecessors Fable 5 and 5.1 ($10/$50) and gpt-6-astra ($10/$50) are
#'   still listed. Their rows are current, with no dates.
#'
#' **Not included.**
#' * Retired Anthropic models.
#' * Tiers outside the schema: OpenAI "Ultrafast" and Google "Contributor".
#' * OpenAI's 10% regional-processing uplift, because the page ties it to
#'   release dates it does not print.
#' * US-region rows for Anthropic models other than the 5.2/5.5 generation;
#'   use the 1.1 multiplier.
#' * Cache-storage fees per hour (Google).
#' * Prices announced for 2027.
#' * Fees that are not per token, and subscription plans.
#'
#' **Compilation.** The prices were typed by hand from the four pages,
#' which were read as HTML on 2 Dec 2026. No scraper was used: the providers'
#' terms bar programmatic extraction.
#' * Every price also recorded in a separate fact verification of 2 Dec
#'   2026 (its list-price and pricing-rule facts) matches it.
#' * A random 10% of rows (24 of 237) were re-read against the pages; all
#'   matched (`data-raw/token_prices_RECHECK.md`).
#' * `data-raw/token_prices.R` checks the schema with base R (contiguous
#'   prompt-size bands, ordered dates, no overlapping validity intervals,
#'   a base band for every upper band, and the other schema checks of
#'   [tok_price()]), plus checks that each rule-based price
#'   reproduces its printed multiplier.
#'
#' Prices change often. The data set is a dated snapshot, not an equilibrium.
#'
#' **Dates.** Versions before 0.1.0 gave `access_date` and `snapshot_date`
#' as 2026-12-03: the machine clock ran one day ahead when the pages were
#' read. Version 0.1.0 corrects them to 2026-12-02. No price changed.
#'
#' @source Hand-compiled by the package author (MIT licence) from these pages,
#'   all read on 2 Dec 2026 (grade P):
#' * Anthropic, <https://platform.claude.com/docs/en/about-claude/pricing>
#' * OpenAI, <https://developers.openai.com/api/docs/pricing>
#' * Google, <https://aistudio.google.com/docs/pricing>
#' * xAI, <https://docs.grok.com/docs/models>
#'
#' The historical Gemini 4 Argon row uses Google's launch post,
#' <https://blog.google/intl/ja-jp/company-news/technology/gemini4argon/>,
#' read on 2 Dec 2026. Product and model names belong to their owners.
#'
#' @seealso [model_capability]
#' @examples
#' head(token_prices[, c("model", "tier", "region", "p_in", "p_out")])
#' ## standard global base-band prices with a 5-minute cache (Anthropic)
#' subset(token_prices, provider == "Anthropic" & tier == "standard" &
#'          region == "global" & prompt_min == 0 & cache_ttl_min == 5,
#'        select = c(model, p_in, p_out, p_cw, p_cr))
"token_prices"

#' Model capability: Epoch Capabilities Index with model metadata
#'
#' An extract of two Epoch AI data sets, trimmed and joined: the Epoch
#' Capabilities Index (ECI), with its credible intervals and release dates,
#' and the AI models database, which supplies parameter counts and training
#' compute. It has one row per language model with an ECI score. `q` is the
#' capability index used by the `idx_` layer (hedonic and frontier price
#' indices); it joins to [token_prices] by `model_id`.
#'
#' @format A data frame with 263 rows and 19 columns:
#' \describe{
#'   \item{model_id}{character. Lower-case key `provider/model`, for example
#'     "anthropic/fable-5.2" or "openai/gpt-6.2-astra". It is built from the
#'     organisation and the ECI model name (rules in Details).}
#'   \item{model}{character. Model name as in the ECI file.}
#'   \item{organization}{character. Developer, as in the ECI file; `NA` if
#'     blank there.}
#'   \item{country}{character. Country of the organisation (ECI file).}
#'   \item{release_date}{Date. Release date (ECI file).}
#'   \item{q}{numeric. Epoch Capabilities Index, the point estimate.}
#'   \item{q_low, q_high}{numeric. Lower and upper limits of the ECI credible
#'     interval.}
#'   \item{q_scale}{character. Scale of `q`, always "ECI".}
#'   \item{weights}{character. "closed", "open" or "other" (ECI file,
#'     "Accessibility group").}
#'   \item{accessibility}{character. Finer access category, for example "API
#'     access" or "Open weights (unrestricted)" (ECI file).}
#'   \item{parameters}{numeric. Total parameters (AI models file); `NA` if
#'     not reported or not matched.}
#'   \item{active_parameters}{numeric. Active parameters for
#'     mixture-of-experts models (AI models file).}
#'   \item{training_compute_flop}{numeric. Training compute in FLOP (AI
#'     models file).}
#'   \item{d04_model}{character. Name of the matched record in the AI
#'     models file; `NA` if unmatched.}
#'   \item{match_rule}{character. How the record was matched: "exact" (219
#'     rows), "normalised" (1), "base_name" (19) or "none" (24).}
#'   \item{source_url}{character. "https://epoch.ai/data/eci_scores.csv".}
#'   \item{access_date}{Date. 2026-12-02 (see Source).}
#'   \item{grade}{character. "P": the producer's own published data.}
#' }
#'
#' @details
#' **Join rules** (ECI file to AI models file, on model name). The first
#' rule that finds a match wins:
#' 1. "exact": the names are identical.
#' 2. "normalised": the names are equal after lower-casing and removing all
#'    characters other than letters, digits and ".".
#' 3. "base_name": the ECI name with a trailing parenthetical removed (a
#'    dated checkpoint such as "Gemini 2.5 Flash (Sep 2025)") matches exactly
#'    one record. The checkpoint then takes that record's parameters and
#'    compute. Its own ECI and release date are kept.
#' 4. "none": the AI-models columns are `NA`.
#'
#' The 24 unmatched models are mostly older open models and dated Qwen
#' checkpoints, for example "DeepSeek V4.1 Flash 1017", "Mistral Large 4
#' Preview", "Qwen 3.6 Max (Preview)" and "PaLM 2-L". The build script prints
#' the full list. No model was dropped by the language-model filter.
#'
#' **model_id.** The provider slugs are "anthropic", "openai", "google"
#' (Google DeepMind) and "xai". Other organisations are slugified. The model
#' slug is the lower-cased ECI name, with runs of other characters replaced
#' by "-". The prefix "claude-" is dropped for Anthropic.
#'
#' 53 of the 64 `model_id`s in [token_prices] have a row here. The other
#' 11 differ in name or are not in the ECI file:
#' * Mythos 5, 5.1 and 5.2;
#' * "gemini-3.1-pro-preview", "gemini-3-flash-preview" and
#'   "gemini-2.5-flash-lite" (the ECI has "Gemini 3.1 Pro", "Gemini 3 Flash"
#'   and a dated checkpoint);
#' * "gpt-4o" (dated checkpoints);
#' * "grok-4.3" ("Grok 4.3 Beta");
#' * the three "grok-4.20-0309" variants ("Grok 4.20").
#'
#' No crosswalk is imposed. `idx_panel()` gives these models `q = NA`.
#'
#' @source Epoch AI, "Epoch Capabilities Index",
#'   <https://epoch.ai/data/eci_scores.csv> (<https://epoch.ai/eci>);
#'   and Epoch AI, "Data on AI models",
#'   <https://epoch.ai/data/all_ai_models.csv> (<https://epoch.ai/data/ai-models>).
#'   Both accessed 2 Dec 2026 (versions before 0.1.0 gave 3 Dec, written
#'   by a machine clock that ran one day ahead). Licensed under CC BY 4.0
#'   (<https://creativecommons.org/licenses/by/4.0/>). Modified: subset and
#'   joined. Attribution: Epoch AI. See `inst/COPYRIGHTS`. Grade P.
#'
#' @seealso [token_prices]
#' @examples
#' head(model_capability[, c("model_id", "release_date", "q", "weights")])
#' ## join capability to standard base-band prices
#' p <- subset(token_prices, tier == "standard" & region == "global" &
#'               prompt_min == 0 & (is.na(cache_ttl_min) | cache_ttl_min == 5) &
#'               (is.na(valid_to) | valid_to >= snapshot_date))
#' head(merge(p[, c("model_id", "p_in", "p_out")],
#'            model_capability[, c("model_id", "q")], by = "model_id"))
"model_capability"

#' Calibration inputs of the CompEcon general equilibrium engine (scenario)
#'
#' One row per calibrated number of the general equilibrium engine of the
#' CompEcon replication code: the provider values (revenue share, blended
#' price, initial utilisation and the strategic flag) and the 48 scalar
#' parameters of [ge_params()], each with its anchor, status, graded source
#' and verification. [ge_providers()] and [ge_params()] are built from this
#' data set.
#'
#' **These are scenario values, not a description of the market.** Every row
#' carries `scenario = "CompEcon calibration scenario, November 2026"`. The
#' provider names are kept because they are needed to read the original
#' calibration table; no code path depends on a name.
#'
#' @format A data frame with 68 rows and 12 columns:
#' \describe{
#'   \item{id}{character. Row identifier "GC01" to "GC68".}
#'   \item{anchor}{character. Anchor of [ge_sources()] ("A01" to "A11"),
#'     or `NA` for a value without an anchor.}
#'   \item{parameter}{character. Package name of the parameter: "s", "P",
#'     "u0", "strategic" for provider rows; the names of [ge_params()] for
#'     scalar rows.}
#'   \item{provider}{character. Provider row of the scenario ("Anthropic",
#'     "OpenAI", "Google", "xAI", "Open-weight fringe"); `NA` for scalars.}
#'   \item{value}{numeric. The value used by the engine. Logical values are
#'     stored as 0/1; `subsidy` and `P_cap` (zero for every provider) as one
#'     scalar; `sigma_M_policy` and `kappa_policy` as `NA` (no policy).}
#'   \item{unit}{character. Unit or meaning.}
#'   \item{status}{character. "calibration" (a value chosen in the earlier
#'     CompEcon implementation with an anchor), "assumed" (no anchor) or
#'     "simulation input" (`alpha_T`, `rho_I`, `iota_pi`: inputs of that
#'     implementation's own simulated data set).}
#'   \item{fact_id}{character. Row of the project's facts-verification table
#'     that bears on the anchor, or `NA`.}
#'   \item{grade}{character. Grade of that row: "A", "P", "S" or "none".}
#'   \item{verified}{logical. `TRUE` if an A- or P-graded row confirms the
#'     source figure that the engine quotes (only `g_Kc`, anchor A07). It
#'     does not mean that the model value follows from the source.}
#'   \item{as_of}{Date. 2026-12-02.}
#'   \item{scenario}{character. "CompEcon calibration scenario, November
#'     2026".}
#' }
#'
#' @details
#' Rows: 20 provider rows (`s`, `P`, `u0` for the five provider rows, which
#' are the 15 calibrated provider values, plus the five `strategic` flags,
#' status "assumed") and 48 scalar rows in the order of [ge_params()].
#'
#' Anchors and grades (from [ge_sources()]): spend shares A01 (no graded
#' source; the quoted Menlo shares do not rescale to the values used);
#' blended prices A03 (grade P for current list prices of later models;
#' the values are not derivable from the stated source); utilisation A08
#' (grade S; the quoted GPU price disagrees with the verified one);
#' `spend0_annual` A09 (S); `capex0_annual` A06 (S); `g_chi` A04 (P; a
#' price decline is not throughput growth); `g_Kc` A07 (P, verified, but the
#' parameter is not derived from the figure); `alpha_T` A10 and `rho_I`,
#' `iota_pi` A11 (no graded source; simulation inputs). Every other
#' parameter is "assumed" with grade "none".
#'
#' Labels: the numbers are *calibration* values or *assumed* values; none is
#' an estimate from data. Model outputs built on them ([ge_path()],
#' [ge_mc()], [ge_truth()]) are calibration or simulation output.
#'
#' @source The CompEcon replication engine (`ge_engine.R`,
#'   `default_providers()` and `default_params()`, by the package author)
#'   and the anchor table of [ge_sources()]. Build
#'   script: `data-raw/ge_calibration.R`.
#'
#' @seealso [ge_providers()], [ge_params()], [ge_sources()]
#' @examples
#' head(ge_calibration[, c("parameter", "provider", "value", "status",
#'                         "grade", "verified")])
#' table(ge_calibration$status)
"ge_calibration"

#' METR 50% and 80% time horizons of AI models (Time Horizon 1.1)
#'
#' METR's published time horizons for 26 models on its Time Horizon 1.1 task
#' suite: the human task duration at which the model's fitted success
#' probability is 50% (`p50`) or 80% (`p80`), with METR's 95% intervals,
#' release dates and the record-setting flag. It is the model-level input of
#' [agt_horizon_fit()] with `what = "trend"` (doubling time) and of the
#' package's tests that reproduce METR's published horizons and doubling
#' times.
#'
#' @format A data frame with 26 rows (one per model, ordered by release date)
#'   and 15 columns. Horizons are in minutes of human task time, as
#'   published.
#' \describe{
#'   \item{model_key}{character. METR's key, for example
#'     "claude_opus_4_6_inspect".}
#'   \item{release_date}{Date. Release date as given by METR.}
#'   \item{series}{character. Always "TH1.1" (the Q4 2026 pooled TH1.1 + TH2
#'     horizons are not shipped).}
#'   \item{is_sota}{logical. METR's `is_sota` flag (record-setting model).}
#'   \item{p50_minutes, p50_lo, p50_hi}{numeric. 50% horizon and METR's 95%
#'     interval, minutes.}
#'   \item{p80_minutes, p80_lo, p80_hi}{numeric. 80% horizon and METR's 95%
#'     interval, minutes.}
#'   \item{average_score}{numeric. METR's average score.}
#'   \item{source_url}{character.
#'     "https://metr.org/assets/benchmark_results_1_1.yaml".}
#'   \item{access_date}{Date. 2026-12-03 as recorded (see Source).}
#'   \item{sha256}{character. SHA-256 of the source file.}
#'   \item{grade}{character. "P": the producer's own data file.}
#' }
#' Attribute `doubling_days`: METR's doubling times in days,
#' `from_2023_on` (point 128.744, 95% interval 104.428 to 158.012) and
#' `all_time_stitched` (point 187.778). Further attributes:
#' `benchmark_name`, `long_tasks_version`, `swaa_version`, `licence`.
#'
#' @details
#' **What the numbers are.** METR fits, per model, a logistic regression of
#' task success on log human time with its task weights; `p50` and `p80` are
#' the durations at which the fitted curve crosses 50% and 80%.
#' [agt_horizon_fit()] reproduces the `p50` values from [metr_tasks] to
#' 2.2e-4 relative. The intervals are METR's hierarchical bootstrap over
#' models, task families and runs; this package does not reproduce them and
#' never presents its own intervals as METR's.
#'
#' **Doubling time.** METR's `from_2023_on` doubling time uses the models
#' with `is_sota`, `p50 <= 960` minutes ("excludes points with central
#' estimate p50 > 16 hrs") and release from 1 Jan 2023;
#' `all_time_stitched` drops the date filter. The sample is record-setting
#' models only, a selection on the outcome.
#'
#' Labels: every value is data, grade P. Fits computed from it are labelled P-fit:
#' they are not numbers METR publishes.
#'
#' @source METR, "Time Horizon 1.1" benchmark results,
#'   <https://metr.org/assets/benchmark_results_1_1.yaml>. Accessed on
#'   2 December 2026; the column `access_date` keeps the date 2026-12-03
#'   written by a machine clock that ran one day ahead. Licensed under
#'   CC BY 4.0
#'   (<https://creativecommons.org/licenses/by/4.0/>). Source: METR.
#'   Modified: selected fields, one row per model, provenance columns
#'   added. Build script `data-raw/metr_horizon.R` (read with
#'   `yaml::read_yaml(eval.expr = FALSE)`). See `inst/COPYRIGHTS`. Grade P.
#'
#' @seealso [metr_tasks], [agt_horizon_fit()]
#' @examples
#' head(metr_horizon[, c("model_key", "release_date", "is_sota",
#'                       "p50_minutes", "p80_minutes")])
#' ## METR's from_2023_on doubling time (days), reproduced
#' agt_horizon_fit(metr_horizon, what = "trend", h = "p50_minutes",
#'                 date = "release_date", subset = "is_sota", h_max = 960,
#'                 from = "2023-01-01")$dt_days
"metr_horizon"

#' METR task-level results of 23 agents (Time Horizon 1.1, trimmed)
#'
#' A trimmed extract of METR's Time Horizon 1.1 task results: for each of 23
#' agents and each task it attempted, the human time of the task, the number
#' of successful runs, the number of runs and METR's task weight, with the
#' agent's published logistic coefficients. It holds what [agt_horizon_fit()]
#' needs to reproduce METR's per-agent fits.
#'
#' @format A data frame with 5,207 rows (one per agent and task; 228 tasks in
#'   79 families) and 11 columns:
#' \describe{
#'   \item{agent}{character. Agent name as in METR's file, for example
#'     "GPT-5.2" or "Claude Opus 4.6 (Inspect)".}
#'   \item{release_date}{Date. Release date of the agent's model.}
#'   \item{task_id}{character. METR's task identifier, "family/task".}
#'   \item{family}{character. Task family: the text before "/". Use it as
#'     the cluster for standard errors.}
#'   \item{human_minutes}{numeric. Human time of the task, minutes.}
#'   \item{n_success}{integer. Successful runs.}
#'   \item{n_runs}{integer. Runs.}
#'   \item{task_weight}{numeric. METR's task weight (importance weight, not
#'     a frequency).}
#'   \item{icpt_pub, coef_pub}{numeric. METR's published intercept and slope
#'     of the agent's logistic fit, per log2 minute (3 decimals).}
#'   \item{model_key}{character. The agent's key in [metr_horizon]
#'     (`metr_horizon$model_key`), for example "gpt_5_2". Added in version
#'     0.1.0; METR's files do not state the link, so it was matched by hand
#'     and checked: same release date, and the 50% horizon implied by
#'     `icpt_pub` and `coef_pub` within 1% of `metr_horizon$p50_minutes`.
#'     Three models of [metr_horizon] have no task rows.}
#' }
#' Attributes: `source_url`, `access_date` (2026-12-03 as recorded),
#' `sha256`, `grade` ("P"), `licence`, `benchmark_name`,
#' `long_tasks_version`, `swaa_version`.
#'
#' @details
#' The unpenalised weighted logistic fit of success shares on log minutes
#' with `task_weight` as weights ([agt_horizon_fit()], model "logistic")
#' reproduces the published coefficients to within the 3-decimal rounding
#' plus 4e-4 and METR's `p50` in [metr_horizon] to 2.2e-4 relative. Weights
#' are importance weights, so the "model" variance is not allowed; use the
#' cluster-robust variance with `cluster = "family"`.
#'
#' Labels: every value is data, grade P. Fits computed from it are labelled P-fit.
#'
#' @source METR, "Time Horizon 1.1" task results,
#'   <https://metr.org/assets/task_results_1_1.yaml>. Accessed on 2 December
#'   2026; the attribute `access_date` keeps the date 2026-12-03 written by
#'   a machine clock that ran one day ahead. Licensed under CC BY 4.0
#'   (<https://creativecommons.org/licenses/by/4.0/>). Source: METR.
#'   Modified: trimmed to the fields listed above, one row per agent and
#'   task, `family` and `model_key` added. Build script `data-raw/metr_tasks.R` (read with
#'   `yaml::read_yaml(eval.expr = FALSE)`). See `inst/COPYRIGHTS`. Grade P.
#'
#' @seealso [metr_horizon], [agt_horizon_fit()]
#' @examples
#' table(metr_tasks$agent)[1:3]
#' d <- metr_tasks[metr_tasks$agent == "GPT-5.2", ]
#' d$succ <- d$n_success / d$n_runs
#' f <- agt_horizon_fit(d, time = "human_minutes", success = "succ",
#'                      weight = "task_weight", cluster = "family",
#'                      time_unit = "minutes")
#' f$h_minutes    # METR's p50 for GPT-5.2: 352.249 minutes
"metr_tasks"

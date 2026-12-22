# METR task-level results of 23 agents (Time Horizon 1.1, trimmed)

A trimmed extract of METR's Time Horizon 1.1 task results: for each of
23 agents and each task it attempted, the human time of the task, the
number of successful runs, the number of runs and METR's task weight,
with the agent's published logistic coefficients. It holds what
[`agt_horizon_fit()`](https://brassbe1982.github.io/AInferEcon/reference/agt_horizon_fit.md)
needs to reproduce METR's per-agent fits.

## Usage

``` r
metr_tasks
```

## Format

A data frame with 5,207 rows (one per agent and task; 228 tasks in 79
families) and 11 columns:

- agent:

  character. Agent name as in METR's file, for example "GPT-5.2" or
  "Claude Opus 4.6 (Inspect)".

- release_date:

  Date. Release date of the agent's model.

- task_id:

  character. METR's task identifier, "family/task".

- family:

  character. Task family: the text before "/". Use it as the cluster for
  standard errors.

- human_minutes:

  numeric. Human time of the task, minutes.

- n_success:

  integer. Successful runs.

- n_runs:

  integer. Runs.

- task_weight:

  numeric. METR's task weight (importance weight, not a frequency).

- icpt_pub, coef_pub:

  numeric. METR's published intercept and slope of the agent's logistic
  fit, per log2 minute (3 decimals).

- model_key:

  character. The agent's key in
  [metr_horizon](https://brassbe1982.github.io/AInferEcon/reference/metr_horizon.md)
  (`metr_horizon$model_key`), for example "gpt_5_2". Added in version
  0.1.0; METR's files do not state the link, so it was matched by hand
  and checked: same release date, and the 50% horizon implied by
  `icpt_pub` and `coef_pub` within 1% of `metr_horizon$p50_minutes`.
  Three models of
  [metr_horizon](https://brassbe1982.github.io/AInferEcon/reference/metr_horizon.md)
  have no task rows.

Attributes: `source_url`, `access_date` (2026-12-03 as recorded),
`sha256`, `grade` ("P"), `licence`, `benchmark_name`,
`long_tasks_version`, `swaa_version`.

## Source

METR, "Time Horizon 1.1" task results,
<https://metr.org/assets/task_results_1_1.yaml>. Accessed on 2 December
2026; the attribute `access_date` keeps the date 2026-12-03 written by a
machine clock that ran one day ahead. Licensed under CC BY 4.0
(<https://creativecommons.org/licenses/by/4.0/>). Source: METR.
Modified: trimmed to the fields listed above, one row per agent and
task, `family` and `model_key` added. Build script
`data-raw/metr_tasks.R` (read with
`yaml::read_yaml(eval.expr = FALSE)`). See `inst/COPYRIGHTS`. Grade P.

## Details

The unpenalised weighted logistic fit of success shares on log minutes
with `task_weight` as weights
([`agt_horizon_fit()`](https://brassbe1982.github.io/AInferEcon/reference/agt_horizon_fit.md),
model "logistic") reproduces the published coefficients to within the
3-decimal rounding plus 4e-4 and METR's `p50` in
[metr_horizon](https://brassbe1982.github.io/AInferEcon/reference/metr_horizon.md)
to 2.2e-4 relative. Weights are importance weights, so the "model"
variance is not allowed; use the cluster-robust variance with
`cluster = "family"`.

Labels: every value is data, grade P. Fits computed from it are labelled
P-fit.

## See also

[metr_horizon](https://brassbe1982.github.io/AInferEcon/reference/metr_horizon.md),
[`agt_horizon_fit()`](https://brassbe1982.github.io/AInferEcon/reference/agt_horizon_fit.md)

## Examples

``` r
table(metr_tasks$agent)[1:3]
#> 
#>           Claude 3 Opus (Inspect) Claude 3.5 Sonnet (New) (Inspect) 
#>                               228                               226 
#> Claude 3.5 Sonnet (Old) (Inspect) 
#>                               223 
d <- metr_tasks[metr_tasks$agent == "GPT-5.2", ]
d$succ <- d$n_success / d$n_runs
f <- agt_horizon_fit(d, time = "human_minutes", success = "succ",
                     weight = "task_weight", cluster = "family",
                     time_unit = "minutes")
f$h_minutes    # METR's p50 for GPT-5.2: 352.249 minutes
#> [1] 352.2478
```

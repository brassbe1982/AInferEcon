# METR 50% and 80% time horizons of AI models (Time Horizon 1.1)

METR's published time horizons for 26 models on its Time Horizon 1.1
task suite: the human task duration at which the model's fitted success
probability is 50% (`p50`) or 80% (`p80`), with METR's 95% intervals,
release dates and the record-setting flag. It is the model-level input
of
[`agt_horizon_fit()`](https://brassbe1982.github.io/AInferEcon/reference/agt_horizon_fit.md)
with `what = "trend"` (doubling time) and of the package's tests that
reproduce METR's published horizons and doubling times.

## Usage

``` r
metr_horizon
```

## Format

A data frame with 26 rows (one per model, ordered by release date) and
15 columns. Horizons are in minutes of human task time, as published.

- model_key:

  character. METR's key, for example "claude_opus_4_6_inspect".

- release_date:

  Date. Release date as given by METR.

- series:

  character. Always "TH1.1" (the Q4 2026 pooled TH1.1 + TH2 horizons are
  not shipped).

- is_sota:

  logical. METR's `is_sota` flag (record-setting model).

- p50_minutes, p50_lo, p50_hi:

  numeric. 50% horizon and METR's 95% interval, minutes.

- p80_minutes, p80_lo, p80_hi:

  numeric. 80% horizon and METR's 95% interval, minutes.

- average_score:

  numeric. METR's average score.

- source_url:

  character. "https://metr.org/assets/benchmark_results_1_1.yaml".

- access_date:

  Date. 2026-12-03 as recorded (see Source).

- sha256:

  character. SHA-256 of the source file.

- grade:

  character. "P": the producer's own data file.

Attribute `doubling_days`: METR's doubling times in days, `from_2023_on`
(point 128.744, 95% interval 104.428 to 158.012) and `all_time_stitched`
(point 187.778). Further attributes: `benchmark_name`,
`long_tasks_version`, `swaa_version`, `licence`.

## Source

METR, "Time Horizon 1.1" benchmark results,
<https://metr.org/assets/benchmark_results_1_1.yaml>. Accessed on 2
December 2026; the column `access_date` keeps the date 2026-12-03
written by a machine clock that ran one day ahead. Licensed under CC BY
4.0 (<https://creativecommons.org/licenses/by/4.0/>). Source: METR.
Modified: selected fields, one row per model, provenance columns added.
Build script `data-raw/metr_horizon.R` (read with
`yaml::read_yaml(eval.expr = FALSE)`). See `inst/COPYRIGHTS`. Grade P.

## Details

**What the numbers are.** METR fits, per model, a logistic regression of
task success on log human time with its task weights; `p50` and `p80`
are the durations at which the fitted curve crosses 50% and 80%.
[`agt_horizon_fit()`](https://brassbe1982.github.io/AInferEcon/reference/agt_horizon_fit.md)
reproduces the `p50` values from
[metr_tasks](https://brassbe1982.github.io/AInferEcon/reference/metr_tasks.md)
to 2.2e-4 relative. The intervals are METR's hierarchical bootstrap over
models, task families and runs; this package does not reproduce them and
never presents its own intervals as METR's.

**Doubling time.** METR's `from_2023_on` doubling time uses the models
with `is_sota`, `p50 <= 960` minutes ("excludes points with central
estimate p50 \> 16 hrs") and release from 1 Jan 2023;
`all_time_stitched` drops the date filter. The sample is record-setting
models only, a selection on the outcome.

Labels: every value is data, grade P. Fits computed from it are labelled
P-fit: they are not numbers METR publishes.

## See also

[metr_tasks](https://brassbe1982.github.io/AInferEcon/reference/metr_tasks.md),
[`agt_horizon_fit()`](https://brassbe1982.github.io/AInferEcon/reference/agt_horizon_fit.md)

## Examples

``` r
head(metr_horizon[, c("model_key", "release_date", "is_sota",
                      "p50_minutes", "p80_minutes")])
#>                model_key release_date is_sota p50_minutes p80_minutes
#> 1                   gpt2   2019-02-14    TRUE    0.053778    0.012800
#> 2            davinci_002   2020-05-28    TRUE    0.144057    0.056238
#> 3 gpt_3_5_turbo_instruct   2022-03-15    TRUE    0.599247    0.255380
#> 4                  gpt_4   2023-03-14    TRUE    3.987428    0.889561
#> 5     gpt_4_1106_inspect   2023-11-06    TRUE    4.044959    0.783032
#> 6  claude_3_opus_inspect   2024-03-04   FALSE    3.952262    0.638973
## METR's from_2023_on doubling time (days), reproduced
agt_horizon_fit(metr_horizon, what = "trend", h = "p50_minutes",
                date = "release_date", subset = "is_sota", h_max = 960,
                from = "2023-01-01")$dt_days
#> [1] 128.7438
```

# Fit success curves on log human time (time horizon) or the horizon trend

Two fits: success curves at the task level and the trend of the horizon
across models.

## Usage

``` r
agt_horizon_fit(
  data,
  what = c("horizon", "trend"),
  model = c("logistic", "weibull", "hazard", "hazard_ceiling"),
  time = "time",
  success = "success",
  weight = NULL,
  weight_type = c("importance", "frequency"),
  id = NULL,
  cluster = NULL,
  time_unit = c("hours", "minutes"),
  vcov = NULL,
  ci = c("fieller", "delta"),
  level = 0.95,
  h = "h",
  date = "date",
  subset = NULL,
  h_max = Inf,
  from = NULL
)
```

## Arguments

- data:

  A data frame.

- what:

  "horizon" (task level) or "trend" (model level).

- model:

  Success curve for "horizon": "logistic" (default), "weibull", "hazard"
  or "hazard_ceiling".

- time, success, weight:

  Column names: human time (\> 0), success share in `[0, 1]`, optional
  weight (\>= 0).

- weight_type:

  "importance" (default: weights such as METR's) or "frequency" (run
  counts; allows `vcov = "model"`).

- id:

  Optional column name of a task identifier.

- cluster:

  Optional column name of the cluster (task family).

- time_unit:

  "hours" or "minutes" (converted to hours).

- vcov:

  `NULL` or, for "horizon", "HC1", "cluster" or "model"; for "trend",
  "classical" (the default) or "HC1".

- ci:

  "fieller" (default) or "delta" (logistic; other curves always use the
  delta interval).

- level:

  Confidence level.

- h, date:

  Column names for "trend": horizon (\> 0, any unit) and release date
  (class Date).

- subset:

  For "trend": `NULL`, a logical vector with one value per row, or the
  name of a logical column (for example "is_sota").

- h_max:

  For "trend": drop rows with `h > h_max` (unit of `h`).

- from:

  For "trend": drop rows released before this date.

## Value

An object of class `agt_horizon`. For "horizon": `what`, `model`, `coef`
(logistic `icpt`, `lslope` for ln hours; Weibull `ln_h`, `ln_shape`;
hazard `ln_h`; ceiling `ln_hc`, `logit_Sbar`), `vcov`, `vcov_type`,
`weight_type`, `df`, `h` (hours, the 50% horizon), `h_minutes`,
`se_ln_h`, `ci_h`, `shape` (`nu_L`, `nu_W`, 1 or `Sbar`), `se_shape`
(logistic), `se_ln_shape` (Weibull), `se_logit_Sbar` (ceiling), `hc`
(ceiling), `h80` and `ci_h80` (delta; `NA` for the ceiling curve when
`Sbar <= 0.8`), `wll`, `wll_starts`, `n`, `n_clusters`, `time_range`
(hours), `extrapolated`, `converged`, `max_score`, `wald_shape1`
(Weibull). For "trend": `g_day`, `g_year`, `se_g`, `ci_g`, `dt_days`,
`dt_months`, `se_dt` (days), `se_dt_months`, `ci_dt_days`,
`ci_dt_months`, `r2`, `n`, `vcov_type`, `dates`, `fitted_ends`,
`rows_used`, `dropped`.

## Details

**`what = "horizon"`** (task level). Rows are tasks, (task, score
threshold) points or runs, with human time `t` (\> 0), a success share
in `[0, 1]` and an optional weight. The fit maximises the weighted
Bernoulli quasi-log-likelihood
`wll = sum_i wgt_i [succ_i ln S(t_i) + (1 - succ_i) ln(1 - S(t_i))]`
under one of the curves of
[`agt_success()`](https://brassbe1982.github.io/AInferEcon/reference/agt_success.md):

- "logistic" (default here: METR's estimator):
  `logit S = icpt + lslope * ln t` by IRLS
  ([`stats::glm.fit`](https://rdrr.io/r/stats/glm.html),
  `epsilon = 1e-14`), `h = exp(-icpt / lslope)`, `nu_L = -lslope`. With
  METR's weights it reproduces METR's published coefficients and 50%
  horizons.

- "weibull": `(ln h, ln nu_W)` by BFGS with the analytic score from two
  starts (the logistic estimates and the hazard estimate with
  `nu_W = 1`); the larger `wll` is kept.
  `wald_shape1 = ln nu_W / se(ln nu_W)` is the Wald z for one common
  constant hazard.

- "hazard": `ln h` by `optimize`.

- "hazard_ceiling": `(ln hc, logit Sbar)` by BFGS from three starts,
  then Newton steps on the score; `h = hc log2(2 Sbar)`.

Standard errors: sandwich "HC1" (`n/(n - k)`, t with `n - k` df),
"cluster" (`G/(G - 1) (n - 1)/(n - k)`, t with `G - 1` df) or "model"
(inverse information, normal reference; only with
`weight_type = "frequency"`, that is run counts). `vcov = NULL` gives
"cluster" if `cluster` is given, else "HC1". METR's threshold data hold
several rows per task, so `cluster` must be the task family; the
function warns when `id` (or, without `id`, `time`) repeats and
`cluster` is `NULL`.

Interval for h: `ci = "fieller"` (logistic only; the set of `ln t` where
the Wald test of `icpt + lslope ln t = 0` does not reject; `(0, Inf)`
with a warning when it is unbounded) or "delta"
(`exp(ln h +- crit se(ln h))`). The other curves use the delta interval.

**Reading.** The logistic estimates identify METR's h whatever the true
curve, but the curve beyond the longest task is not identified by the
tasks. `wald_shape1` tests one common constant hazard for the pooled
curve against the Weibull alternative only: a success ceiling or
task-level constant hazards with heterogeneous difficulty also give
`nu_W < 1`, so a rejection is not evidence that the per-task hazard
falls with time. `wll` values are descriptive fit, never a test (the
weights are not frequencies). The intervals are this package's, not
METR's hierarchical bootstrap.

**`what = "trend"`** (model level). Ordinary least squares of `ln h` on
the release date in days; doubling time `ln 2 / g_h` in days and months
(`365.25/12` days). Rows are dropped by `subset`, then `h > h_max`, then
`date < from`. METR's samples are record-setting models only, a
selection on the outcome; the interval is conditional on that selection
and ignores the uncertainty of each model's horizon. If the estimated
growth rate is not positive the doubling-time elements are `NA`, with a
warning.

## See also

Other agt:
[`agt_batch_eff()`](https://brassbe1982.github.io/AInferEcon/reference/agt_batch_eff.md),
[`agt_batch_threshold()`](https://brassbe1982.github.io/AInferEcon/reference/agt_batch_threshold.md),
[`agt_context_limit()`](https://brassbe1982.github.io/AInferEcon/reference/agt_context_limit.md),
[`agt_cost()`](https://brassbe1982.github.io/AInferEcon/reference/agt_cost.md),
[`agt_frontier()`](https://brassbe1982.github.io/AInferEcon/reference/agt_frontier.md),
[`agt_log_summary()`](https://brassbe1982.github.io/AInferEcon/reference/agt_log_summary.md),
[`agt_multiplier()`](https://brassbe1982.github.io/AInferEcon/reference/agt_multiplier.md),
[`agt_sim()`](https://brassbe1982.github.io/AInferEcon/reference/agt_sim.md),
[`agt_success()`](https://brassbe1982.github.io/AInferEcon/reference/agt_success.md),
[`agt_truth()`](https://brassbe1982.github.io/AInferEcon/reference/agt_truth.md),
[`print.agt_multiplier()`](https://brassbe1982.github.io/AInferEcon/reference/agt-methods.md)

## Examples

``` r
# Simulated task data (simulation, not data).
s <- agt_sim(200, "horizon", seed = 1)
f <- agt_horizon_fit(s$data, weight = "n_runs", weight_type = "frequency")
f
#> <agt_horizon> model "logistic", n = 200; vcov "HC1", weights "frequency"
#>   h = 1.997514 hours ( 119.8509 min ),  95 pct CI 1.723963 to 2.31241 (fieller) 
#>   shape 0.8748565 ; h80 0.4095515 hours; wll -722.9725818 (descriptive fit, not
#>     a test)
#>   time range 0.01839867 to 30.27816 hours; converged TRUE 
# METR's TH1.1 task data for one agent (data, grade P): reproduces the
# published coefficients.
d <- metr_tasks[metr_tasks$agent == "GPT-5.2", ]
d$succ <- d$n_success / d$n_runs
agt_horizon_fit(d, time = "human_minutes", success = "succ",
                weight = "task_weight", cluster = "family",
                time_unit = "minutes")
#> <agt_horizon> model "logistic", n = 228, 79 clusters; vcov "cluster", weights
#>   "importance"
#>   h = 5.870796 hours ( 352.2478 min ),  95 pct CI 3.28936 to 14.21288 (fieller) 
#>   shape 0.8278436 ; h80 1.100105 hours; wll -46.22698305 (descriptive fit, not a
#>     test)
#>   time range 0.0003333333 to 30 hours; converged TRUE 
# Doubling time of METR's TH1.1 record-setting models (D16 rule).
agt_horizon_fit(metr_horizon, what = "trend", h = "p50_minutes",
                date = "release_date", subset = "is_sota", h_max = 960,
                from = "2023-01-01")
#> <agt_horizon> trend of ln h on release date (OLS, vcov "classical"), n = 14
#>   growth 1.966479 per year; doubling time 4.229776 months ( 128.7438 days ), 95
#>     pct CI 3.622805 to 5.081065 months; R2 0.9337456
#>   The interval treats the horizons as data and is conditional on the selection
#>     of models; it is not METR's bootstrap interval.
```

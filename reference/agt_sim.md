# Simulate agent-task data with known truth

Generates data whose true values
[`agt_truth()`](https://brassbe1982.github.io/AInferEcon/reference/agt_truth.md)
returns in closed form All parameter values are simulation inputs, not
estimates. The order of the draws is fixed, so that a seed reproduces
the data:

## Usage

``` r
agt_sim(
  n,
  design = c("horizon", "trend", "sessions", "branching", "batch"),
  par = list(),
  seed = NULL
)
```

## Arguments

- n:

  Number of tasks, models, roots or batches.

- design:

  One of "horizon", "trend", "sessions", "branching", "batch".

- par:

  Named list of overrides of the default simulation inputs.

- seed:

  `NULL` (use and advance the caller's random-number stream) or a seed;
  with a seed the caller's random-number state is restored on exit.

## Value

An object of class `agt_sim`: a list with `data`, `design`, `par` (all
inputs) and `seed`.

## Details

- "horizon": (1) `lt = runif(n, log(t_min), log(t_max))`,
  `t = exp(lt)`; (2) `k = rbinom(n, n_runs, S(t))`. Columns `task`,
  `time` (hours), `n_runs`, `n_success`, `success = k / n_runs`.
  Defaults `model = "logistic"`, `h = 2`, `shape = 0.8`, `n_runs = 8`,
  `t_min = 1/60`, `t_max = 32`; any curve of
  [`agt_success()`](https://brassbe1982.github.io/AInferEcon/reference/agt_success.md)
  is allowed.

- "trend": (1) `yr = sort(runif(n, 0, years))`; (2) `rnorm(n, 0, sd)`;
  `ln h = ln h0 + g yr + noise` with `g = ln 2 / (dt_months / 12)`;
  `date = 2024-01-01 + 365.25 yr`. Columns `model`, `date`, `h`.
  Defaults `dt_months = 4`, `h0 = 1`, `sd = 0.3`, `years = 3`.

- "sessions": per task, one `rexp(1, ln 2 / h)` failure time per attempt
  until one exceeds `t`; hours per attempt are `t` ("end") or the
  failure time ("immediate"); tokens `omega * hours`; cost adds
  `mu_v w t` per attempt ("end") or once ("immediate"). Columns `task`,
  `attempts`, `hours`, `tokens` (10^6), `cost`. Defaults `t = 20`,
  `h = 40`, `omega = 0.5`, `P = 20`, `w = 100`, `mu_v = 0.05`,
  `detection = "end"`.

- "branching": per root, generation sizes `z <- rpois(1, b z)` while
  `z > 0` and the depth cap is not reached; then
  `rlnorm(N, meanlog_T0, sdlog_T0)` tokens for its `N` calls. Columns
  `root`, `calls`, `tokens`. Defaults `b = 0.6`, `depth = Inf`,
  `meanlog_T0 = log(5000)`, `sdlog_T0 = 0.5`.

- "batch": per batch, per round, `rbinom(1, D_r, S_1)` successes with
  `S_1 = 2^(-t1/h)`; a round costs `T0 (o + (1 - o) D_r)` tokens; "all"
  stops when all `D` succeed, "failed" re-batches the failures. Columns
  `batch`, `rounds`, `tokens`, `tokens_per_subtask`. Defaults `D = 10`,
  `o = 0.8`, `t1 = 4`, `h = 40`, `T0 = 1e4`, `retry = "all"`.

## See also

Other agt:
[`agt_batch_eff()`](https://brassbe1982.github.io/AInferEcon/reference/agt_batch_eff.md),
[`agt_batch_threshold()`](https://brassbe1982.github.io/AInferEcon/reference/agt_batch_threshold.md),
[`agt_context_limit()`](https://brassbe1982.github.io/AInferEcon/reference/agt_context_limit.md),
[`agt_cost()`](https://brassbe1982.github.io/AInferEcon/reference/agt_cost.md),
[`agt_frontier()`](https://brassbe1982.github.io/AInferEcon/reference/agt_frontier.md),
[`agt_horizon_fit()`](https://brassbe1982.github.io/AInferEcon/reference/agt_horizon_fit.md),
[`agt_log_summary()`](https://brassbe1982.github.io/AInferEcon/reference/agt_log_summary.md),
[`agt_multiplier()`](https://brassbe1982.github.io/AInferEcon/reference/agt_multiplier.md),
[`agt_success()`](https://brassbe1982.github.io/AInferEcon/reference/agt_success.md),
[`agt_truth()`](https://brassbe1982.github.io/AInferEcon/reference/agt_truth.md),
[`print.agt_multiplier()`](https://brassbe1982.github.io/AInferEcon/reference/agt-methods.md)

## Examples

``` r
agt_sim(100, "horizon", seed = 1)
#> <agt_sim> design "horizon", n = 100, seed = 1 (simulation inputs, not estimates)
#>   task        time n_runs n_success success
#> 1    1  0.12404911      8         7   0.875
#> 2    2  0.27774331      8         7   0.875
#> 3    3  1.26677330      8         6   0.750
#> 4    4 15.98705623      8         4   0.500
#> 5    5  0.07656518      8         7   0.875
#> 6    6 14.84337659      8         0   0.000
agt_sim(500, "batch", par = list(retry = "failed"), seed = 2)
#> <agt_sim> design "batch", n = 500, seed = 2 (simulation inputs, not estimates)
#>   batch rounds tokens tokens_per_subtask
#> 1     1      1  28000               2800
#> 2     2      2  38000               3800
#> 3     3      1  28000               2800
#> 4     4      3  50000               5000
#> 5     5      2  38000               3800
#> 6     6      2  38000               3800
```

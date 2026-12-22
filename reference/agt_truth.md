# True values of an agt_sim design

Returns in closed form the values that
[`agt_sim()`](https://brassbe1982.github.io/AInferEcon/reference/agt_sim.md)
data recover. All values are simulation truths.

## Usage

``` r
agt_truth(x = NULL, design = NULL, par = list())
```

## Arguments

- x:

  An `agt_sim` object, a design name, or `NULL` (then `design`).

- design:

  Design name when `x` is `NULL`.

- par:

  Named list of overrides (ignored when `x` is an `agt_sim` object,
  whose own inputs are used).

## Value

A named list; names as above.

## Details

- "horizon": `design`, `h`, `shape`, `model`, `h80` (the duration at
  `S = 0.8`).

- "trend": `design`, `dt_months`, `g_year = ln 2 / (dt_months / 12)`.

- "sessions": `design`, `attempts`, `hours` (per success), `tokens`,
  `cost`, from
  [`agt_cost()`](https://brassbe1982.github.io/AInferEcon/reference/agt_cost.md)
  with the constant hazard and the default `verify`.

- "branching": `design`, `b`, `M`, `var` (Poisson offspring, from
  [`agt_multiplier()`](https://brassbe1982.github.io/AInferEcon/reference/agt_multiplier.md)),
  `tokens = M exp(meanlog_T0 + sdlog_T0^2 / 2)`.

- "batch": `design`, `tokens_per_subtask`,
  `separate_per_subtask = T0 / S_1`, `ratio`, `rounds`; "all":
  `T0 (1 + (D - 1)(1 - o)) / S_1^D / D` and `1 / S_1^D` rounds;
  "failed": `T0 ((1 - o)/S_1 + o E[R_D] / D)` and `E[R_D]` rounds.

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
[`agt_sim()`](https://brassbe1982.github.io/AInferEcon/reference/agt_sim.md),
[`agt_success()`](https://brassbe1982.github.io/AInferEcon/reference/agt_success.md),
[`print.agt_multiplier()`](https://brassbe1982.github.io/AInferEcon/reference/agt-methods.md)

## Examples

``` r
agt_truth("horizon")
#> $design
#> [1] "horizon"
#> 
#> $h
#> [1] 2
#> 
#> $shape
#> [1] 0.8
#> 
#> $model
#> [1] "logistic"
#> 
#> $h80
#> [1] 0.3535534
#> 
agt_truth(design = "batch", par = list(retry = "failed", D = 52, t1 = 0.25))
#> $design
#> [1] "batch"
#> 
#> $tokens_per_subtask
#> [1] 2193.71
#> 
#> $separate_per_subtask
#> [1] 10043.42
#> 
#> $ratio
#> [1] 0.2184227
#> 
#> $rounds
#> [1] 1.202677
#> 
```

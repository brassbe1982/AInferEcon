# Success curves of an AI agent on tasks of human duration t

Probability that one attempt by an agent succeeds on a task that takes a
human `t` hours, under one of four success curves of the scale form
`S(t) = calS(t / h)` with `S(h) = 1/2`:

## Usage

``` r
agt_success(
  t,
  h = NULL,
  model = NULL,
  shape = NULL,
  curve = NULL,
  level = NULL
)
```

## Arguments

- t:

  Non-negative task durations in human hours. May be omitted when
  `level` is given.

- h:

  50% horizon in hours (\> 0).

- model:

  One of "hazard", "weibull", "logistic", "hazard_ceiling". Required
  unless `curve` is given.

- shape:

  The Weibull shape `nu_W` or the logistic shape `nu_L` (\> 0), or the
  ceiling `Sbar` in `(1/2, 1]` for "hazard_ceiling". `NULL` (or 1) for
  "hazard".

- curve:

  Optional fitted curve, an `agt_horizon` object from
  [`agt_horizon_fit()`](https://brassbe1982.github.io/AInferEcon/reference/agt_horizon_fit.md)
  with `what = "horizon"`; it supplies `h`, `model` and `shape`.

- level:

  Optional success levels strictly between 0 and 1.

## Value

An object of class `agt_success`: a list with `S` (over `t`, or `NULL`),
`t_at` (over `level`, or `NULL`), `t`, `level`, `model`, `h`, `shape`.

## Details

- "hazard": `S(t) = 2^(-t/h)`, a constant hazard `ln 2 / h` per
  task-hour.

- "weibull": `S(t) = 2^(-(t/h)^shape)`; `shape = 1` is the constant
  hazard.

- "logistic": `S(t) = 1 / (1 + (t/h)^shape)`, so that
  `logit S = shape * (ln h - ln t)`: METR's estimator.

- "hazard_ceiling": `S(t) = Sbar * (2 Sbar)^(-t/h)`, a constant hazard
  `ln(2 Sbar) / h` with success ceiling `Sbar = shape` in `(1/2, 1]`.
  The half-life of its hazard part is `hc = h / log2(2 Sbar)`.

There is no default curve: curves that fit METR's tasks about equally
well give delegation frontiers that differ by orders of magnitude beyond
the longest task.

With `level`, the function returns the task durations at which
`S = level`. At `level = 0.8` this is METR's 80% horizon. Under the
ceiling curve no positive duration reaches a level at or above `Sbar`;
the function then returns `NA` with a message.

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
[`agt_truth()`](https://brassbe1982.github.io/AInferEcon/reference/agt_truth.md),
[`print.agt_multiplier()`](https://brassbe1982.github.io/AInferEcon/reference/agt-methods.md)

## Examples

``` r
# h = 40 hours rounds METR's Opus 5.5 horizon (data, grade P);
# the shapes are calibration values.
agt_success(c(0, 4, 20, 40, 80), h = 40, model = "hazard")
#> <agt_success> model "hazard", h = 40 hours
#>   t         S
#>   0 1.0000000
#>   4 0.9330330
#>  20 0.7071068
#>  40 0.5000000
#>  80 0.2500000
agt_success(c(4, 40), h = 40, model = "logistic", shape = 0.61888)
#> <agt_success> model "logistic", h = 40 hours, shape = 0.61888
#>   t         S
#>   4 0.8061248
#>  40 0.5000000
agt_success(h = 40, model = "hazard_ceiling", shape = 0.96,
            level = c(0.8, 0.5))
#> <agt_success> model "hazard_ceiling", h = 40 hours, shape = 0.96
#>  level    t_at
#>    0.8 11.1798
#>    0.5 40.0000
```

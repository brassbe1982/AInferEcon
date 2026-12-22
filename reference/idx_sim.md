# Simulate a vintage-ladder price panel with known truth

Simulates a vintage ladder: in every period (including `life - 1`
periods before period 0) a cohort of `n_pos` models is launched, each
one rung of capability higher than the last; a model is sold for `life`
periods. For model (cohort `c`, position `pos`):
`q = q0 + step (c + pos)`, `ln P = G0 + G1 q + g_vin c / npy + own + e`,
with `own = g_inc (t - c) / npy + v` (or a rigid step path with
`rigid = TRUE`), `ln E = GE0 + GE1 q` (successful tasks per 10^6 tokens)
and `spend = exp(-spend_decay (t - c))`. Every value is a simulation
input or output (simulation); the defaults `g_inc = -0.07` and
`g_vin = -2` are calibration values, chosen so that the matched-model
and hedonic rates are near published values. Recovering them tests the
estimators; it is not evidence about the market.

## Usage

``` r
idx_sim(par = list(), seed = NULL)
```

## Arguments

- par:

  Named list of overrides of the defaults: `npy` 12, `life` 24, `n_pos`
  13, `n_periods` 13, `step` 0.1, `q0` 1, `G0` 0, `G1` 3.5, `GE0` 0,
  `GE1` 4, `g_inc` -0.07, `g_vin` -2, `sd_e` 0, `sd_v` 0, `spend_decay`
  0.1, `rigid` `FALSE`, `p_change` 0.1.

- seed:

  `NULL` (use and advance the caller's random-number stream) or a seed;
  with a seed the caller's random-number state is restored on exit.

## Value

An object of class `idx_sim`: a list with `data` (the panel, columns
`model`, `cohort`, `pos`, `period`, `yr`, `q`, `P`, `E`, `spend`), `par`
and `seed`. The index functions accept it directly.

## Details

Random draws, in this order: `e = rnorm(models, 0, sd_e)` in model order
(cohort, then position); then `runif(rows)` if `rigid`, else
`v = rnorm(rows, 0, sd_v)`, in row order (cohort, position, period).

## See also

Other idx:
[`idx_capability_map()`](https://brassbe1982.github.io/AInferEcon/reference/idx_capability_map.md),
[`idx_compare()`](https://brassbe1982.github.io/AInferEcon/reference/idx_compare.md),
[`idx_decline_rate()`](https://brassbe1982.github.io/AInferEcon/reference/idx_decline_rate.md),
[`idx_frontier()`](https://brassbe1982.github.io/AInferEcon/reference/idx_frontier.md),
[`idx_hedonic()`](https://brassbe1982.github.io/AInferEcon/reference/idx_hedonic.md),
[`idx_matched()`](https://brassbe1982.github.io/AInferEcon/reference/idx_matched.md),
[`idx_methods`](https://brassbe1982.github.io/AInferEcon/reference/idx_methods.md),
[`idx_panel()`](https://brassbe1982.github.io/AInferEcon/reference/idx_panel.md),
[`idx_task()`](https://brassbe1982.github.io/AInferEcon/reference/idx_task.md),
[`idx_truth()`](https://brassbe1982.github.io/AInferEcon/reference/idx_truth.md)

## Examples

``` r
s <- idx_sim(list(life = 8, n_pos = 4, n_periods = 12, sd_e = 0.3, sd_v = 0.05), seed = 3)
s
#> Simulated vintage-ladder panel (simulation): 384 rows, 76 models, 12 periods.
#> All values are simulation inputs or outputs, not estimates.
#> g_inc -0.07, g_vin -2, G1 3.5, GE1 4, sd_e 0.3, sd_v 0.05, rigid FALSE; seed 3
head(s$data)
#>       model cohort pos period         yr   q         P         E     spend
#> 1 c-007_k01     -7   1      0 0.00000000 0.4  9.955317  4.953032 0.4965853
#> 2 c-007_k02     -7   2      0 0.00000000 0.5 16.564197  7.389056 0.4965853
#> 3 c-007_k03     -7   3      0 0.00000000 0.6 25.895447 11.023176 0.4965853
#> 4 c-007_k04     -7   4      0 0.00000000 0.7 25.087034 16.444647 0.4965853
#> 5 c-006_k01     -6   1      0 0.00000000 0.5 17.470463  7.389056 0.5488116
#> 6 c-006_k01     -6   1      1 0.08333333 0.5 15.647116  7.389056 0.4965853
```

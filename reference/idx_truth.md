# Known truth of the vintage-ladder simulator

Returns the rates that the indices recover on the vintage ladder of
[`idx_sim()`](https://brassbe1982.github.io/AInferEcon/reference/idx_sim.md).
With `vsh = (life^2 - 1)/(life^2 + n_pos^2 - 2)`, the share of the
within-period variance of capability due to vintage, and
`g_q = step * npy`: `rate_MM = -g_inc`;
`rate_H = -[(1 - vsh) g_vin + vsh g_inc]`;
`G1_plim = G1 + (g_vin - g_inc) vsh / g_q`; entry and exit terms per
link `(1 - vsh)(g_vin - g_inc)/(2 npy)`; `rate_F = -g_vin` at the bar
`qbar = q0 + step n_pos`, only if `G1 > 0` and `g_vin <= g_inc`;
`rate_S = -[g_vin + (G1 - GE1) g_q]`, only if `GE1 > G1` and
`(GE1 - G1) g_q > g_vin - g_inc` (sufficient conditions). Outside its
conditions a rate is `NA` and `note` names the failed condition. Without
noise the values hold exactly in every link; with noise they are
expectations or probability limits. These truths describe the simulator
only, not the market; they are simulation inputs, not estimates.

## Usage

``` r
idx_truth(x)
```

## Arguments

- x:

  An `idx_sim` object, or a named list of simulator parameters
  (overrides of the defaults of
  [`idx_sim()`](https://brassbe1982.github.io/AInferEcon/reference/idx_sim.md)).

## Value

A named list: `vsh`, `g_q`, `rate_MM`, `rate_H`, `rate_F`, `rate_S`,
`G1_plim`, `entry_link`, `exit_link`, `qbar`, `note` (character, empty
when every condition holds), `label` (says that the values are
simulation inputs) and `indices`, the matched-model (Jevons), pooled
hedonic, frontier (at `qbar`) and per-task indices computed on the
noise-free panel.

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
[`idx_sim()`](https://brassbe1982.github.io/AInferEcon/reference/idx_sim.md),
[`idx_task()`](https://brassbe1982.github.io/AInferEcon/reference/idx_task.md)

## Examples

``` r
tr <- idx_truth(list(life = 8, n_pos = 4, n_periods = 12))
tr[c("vsh", "rate_MM", "rate_H", "rate_F", "rate_S")]
#> $vsh
#> [1] 0.8076923
#> 
#> $rate_MM
#> [1] 0.07
#> 
#> $rate_H
#> [1] 0.4411538
#> 
#> $rate_F
#> [1] 2
#> 
#> $rate_S
#> [1] 2.6
#> 
```

# Price per successful task

The per-task index is the lowest price per successful task among the
models sold in a period: `P^S_jt = cost_attempt / success` (USD per
successful task), or `P / E` with `P` the effective price at the model's
own token mix on the task set and `E` the successful tasks per 10^6
tokens on the same task set. `P^S` is never computed at a reference mix
such as a 3:1 blend: at another mix the equality
`P / E = cost_attempt / success` fails. If both pairs of columns are
present, `cost_attempt` and `success` are used. A success rate of zero
gives an infinite cost per success; such models, and missing values, are
excluded and counted. Ties and gaps are handled as in
[`idx_frontier()`](https://brassbe1982.github.io/AInferEcon/reference/idx_frontier.md).
There is no sampling interval. No measured `P^S` series exists: success
rates with token counts per task must come from the user.

## Usage

``` r
idx_task(panel, fill = c("none", "locf"), base = NULL)
```

## Arguments

- panel:

  Data frame with `model`, `period`, and either `cost_attempt` (USD per
  attempt) and `success` (in \[0, 1\]), or `P` and `E`. An `idx_sim`
  object is accepted (it uses `P / E`).

- fill:

  `"none"` (default) or `"locf"`.

- base:

  Base period; `NULL` uses the first period with a value.

## Value

An object of class `idx_index` with `concept = "S"`; `index` also holds
`value` (USD per successful task), `n_models`, `n_qualifying` (models
with a finite price per success), `argmin` and `filled`; `infl` is
`NULL`; `data` holds `model`, `period`, `PS` and, when present, `E`.

## Details

When the per-task minimum is later used as a price with `E`, the
efficiency must be that of the `argmin` model of each period, which is
kept in `data`.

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
[`idx_truth()`](https://brassbe1982.github.io/AInferEcon/reference/idx_truth.md)

## Examples

``` r
## Per-task toy of three models (illustrative values, calibration)
tk <- data.frame(model = c("big", "mid", "small"), period = 0,
  cost_attempt = c(0.90, 0.20, 0.02), success = c(0.90, 0.60, 0.05))
idx_task(tk)$index
#>   period yr log_index index se lo hi     value n_models n_qualifying argmin
#> 1      0 NA         0     1 NA NA NA 0.3333333        3            3    mid
#>   filled
#> 1  FALSE
```

# Decomposition of token growth into demand, price, scope and efficiency terms

Splits log token growth between two dates into the four terms of the
token-rebound model:
`dlnT = demand shift + epsilon * dln(E/P) + xi * dlnE - dlnE` (demand
shift, cheaper tasks, scope, mechanical saving), with
`dln(P T) = dlnT + dlnP`. The demand shift is the residual. With
`price_index = "task"` the cheaper-tasks term is `-epsilon * dlnP^S`.

## Usage

``` r
reb_decompose(
  object = NULL,
  dlnT,
  dlnP,
  dlnE = NULL,
  epsilon = NULL,
  xi = NULL,
  vcov = NULL,
  price_index = NULL,
  dlnP_matched = NULL,
  matched_index = NULL,
  labels = NULL,
  level = 0.95
)
```

## Arguments

- object:

  Optional `reb_fit` from
  [`reb_elasticities()`](https://brassbe1982.github.io/AInferEcon/reference/reb_elasticities.md):
  `epsilon`, `xi`, their variance and the price index are taken from it
  (`basis = "estimate"`).

- dlnT, dlnP:

  Numeric vectors of log changes of tokens and of the price, one element
  per period (or unit).

- dlnE:

  Optional log changes of E.

- epsilon, xi:

  Calibrated elasticities when `object` is `NULL`
  (`basis = "calibration"`).

- vcov:

  Optional variance of (`epsilon`, `xi`): a 2 x 2 matrix, or the
  variance of `epsilon` alone.

- price_index:

  `"matched"` (default), `"task"` or `"unit_value"`.

- dlnP_matched:

  Optional log change of a matched-model index (with a unit value).

- matched_index:

  Short name of the matched-model index used (for example
  `"laspeyres_q0"`, `"jevons"` or `"tornqvist"`); required with
  `dlnP_matched`.

- labels:

  Optional labels of the periods.

- level:

  Unused at present; kept for interface stability.

## Value

A data frame of class `c("reb_decomposition", "data.frame")`, one row
per label and term, with `label`, `term`, `value`, `se`, `share` (value
divided by `dlnT`), `identified`, `basis` and `index`; a block `total`
(from the summed changes) is added when there is more than one label.
Attributes: `price_index`, `composite` (what the composite term
contains) and `changes` (`dlnT`, `dlnP`, `dlnSpend = dlnT + dlnP` by
label).

## Details

**What is identified** (given that `epsilon` and `xi` are consistent for
the same units and period; a calibrated `epsilon` makes every row a
calibration). With a matched-model or per-task price and an observed E:
all four terms. With a matched-model price and no E: the price response
`-epsilon * dlnP` and a composite `dlnB + eta_E * dlnE`. With a per-task
price and no E: the cheaper-tasks term and a composite
`dlnB + (xi - 1) * dlnE`. With a unit value: none of the four terms
(both rows `identified = FALSE`; composite
`dlnB + eta_E * dlnE + epsilon * dln mix`), plus the arc value
`dlnT / (-dlnP^UV)`, which equals `1 + dlnSpend / (-dlnP^UV)`
identically. With a unit value and `dlnP_matched`: the price response at
the matched-model change and a separate `mix` row `dlnP^UV - dlnP^MM`,
whose column `index` records `matched_index` (the mix term depends on
the matched-model index used). The two-term decomposition is the
recommended default unless an efficiency series E is observed.

**The arc elasticity is not epsilon.** It confounds the price response
with the mix shift, the demand shift and the net effect of efficiency,
and has tokens on both sides: it exceeds one exactly when spend rose
while the unit value fell.

Standard errors treat the log changes as fixed:
`se(cheaper tasks) = |dln(E/P)| se(epsilon)`,
`se(scope) = |dlnE| se(xi)`, `se(mechanical saving) = 0`, and the delta
method for the demand shift; without E, `se = |dlnP| se(epsilon)` for
both rows.

## See also

Other reb:
[`reb_backfire()`](https://brassbe1982.github.io/AInferEcon/reference/reb_backfire.md),
[`reb_elasticities()`](https://brassbe1982.github.io/AInferEcon/reference/reb_elasticities.md),
[`reb_iv()`](https://brassbe1982.github.io/AInferEcon/reference/reb_iv.md),
[`reb_methods`](https://brassbe1982.github.io/AInferEcon/reference/reb_methods.md),
[`reb_sim()`](https://brassbe1982.github.io/AInferEcon/reference/reb_sim.md),
[`reb_twolines()`](https://brassbe1982.github.io/AInferEcon/reference/reb_twolines.md),
[`reb_utest()`](https://brassbe1982.github.io/AInferEcon/reference/reb_utest.md)

## Examples

``` r
## OpenRouter 2026 figures (data, grade P): paid tokens x 44, spend x 7.6. The price is a
## unit value; epsilon = 1 is a calibration, not an estimate.
reb_decompose(dlnT = log(44), dlnP = log(7.6) - log(44), epsilon = 1,
  price_index = "unit_value")
#> <reb_decomposition> price index: unit_value; basis: calibration
#>  label           term    value se share identified       basis index
#>      1 price_response 1.756041 NA 0.464      FALSE calibration  <NA>
#>      1      composite 2.028148 NA 0.536      FALSE calibration  <NA>
#>      1            arc 2.154955 NA    NA      FALSE calibration  <NA>
#> The composite term contains dlnB + eta_E * dlnE + epsilon * dln mix.
#> An arc value above one is not evidence of epsilon > 1: the arc elasticity
#>   confounds the price response with the mix shift, the demand shift and the net
#>   effect of efficiency, and exceeds one exactly when spend rose while the unit
#>   value fell.
## Hand example (arithmetic test values).
reb_decompose(dlnT = 1.2, dlnP = -0.5, dlnE = 0.4, epsilon = 0.9, xi = 0.35)
#> <reb_decomposition> price index: matched; basis: calibration
#>  label              term value se   share identified       basis index
#>      1      demand_shift  0.65 NA  0.5417       TRUE calibration  <NA>
#>      1     cheaper_tasks  0.81 NA  0.6750       TRUE calibration  <NA>
#>      1             scope  0.14 NA  0.1167       TRUE calibration  <NA>
#>      1 mechanical_saving -0.40  0 -0.3333       TRUE calibration  <NA>
```

# Frontier price index at a capability bar

The frontier index is the lowest price among the models sold in a period
whose capability reaches the bar:
`P^F_t(qbar) = min { P_jt : q_j >= qbar }` (the frontier index). A model
at the bar qualifies (`tol` guards the comparison against floating-point
error). Ties in price (relative difference below 1e-12) leave the index
unchanged and are listed in `argmin`, sorted and separated by "\|". A
period without a qualifying model is `NA`; `fill = "locf"` carries the
last value forward (and flags it), which assumes that the last frontier
model could still be bought. The index can rise; no running minimum is
taken. For a given period the frontier is non-decreasing in `qbar`.
There is no sampling interval: a minimum over models has no standard
sampling distribution.

## Usage

``` r
idx_frontier(panel, qbar, fill = c("none", "locf"), tol = 1e-09, base = NULL)
```

## Arguments

- panel:

  Data frame with `model`, `period`, `P`, `q` (constant within a model)
  and optionally `yr`. An `idx_sim` object is accepted.

- qbar:

  Capability bar, a scalar on the scale of `q`.

- fill:

  `"none"` (default) or `"locf"`.

- tol:

  Relative tolerance of the comparison `q >= qbar`.

- base:

  Base period; `NULL` uses the first period with a value.

## Value

An object of class `idx_index` with `concept = "F"`; `index` also holds
`value` (the frontier price, USD per 10^6 tokens), `n_models`,
`n_qualifying`, `argmin` and `filled`; `infl` is `NULL`; `data` holds
the rows needed to recompute the index (used by the leave-one-model-out
range of
[`idx_decline_rate()`](https://brassbe1982.github.io/AInferEcon/reference/idx_decline_rate.md)).

## See also

Other idx:
[`idx_capability_map()`](https://brassbe1982.github.io/AInferEcon/reference/idx_capability_map.md),
[`idx_compare()`](https://brassbe1982.github.io/AInferEcon/reference/idx_compare.md),
[`idx_decline_rate()`](https://brassbe1982.github.io/AInferEcon/reference/idx_decline_rate.md),
[`idx_hedonic()`](https://brassbe1982.github.io/AInferEcon/reference/idx_hedonic.md),
[`idx_matched()`](https://brassbe1982.github.io/AInferEcon/reference/idx_matched.md),
[`idx_methods`](https://brassbe1982.github.io/AInferEcon/reference/idx_methods.md),
[`idx_panel()`](https://brassbe1982.github.io/AInferEcon/reference/idx_panel.md),
[`idx_sim()`](https://brassbe1982.github.io/AInferEcon/reference/idx_sim.md),
[`idx_task()`](https://brassbe1982.github.io/AInferEcon/reference/idx_task.md),
[`idx_truth()`](https://brassbe1982.github.io/AInferEcon/reference/idx_truth.md)

## Examples

``` r
## Frontier toy panel (illustrative values, calibration)
ft <- data.frame(model = c("a", "b", "c", "d", "e", "a", "b", "c", "d", "a", "b"),
  period = c(0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2),
  q = c(50, 60, 60, 70, 80, 50, 60, 60, 70, 50, 60),
  P = c(1, 3, 3, 6, 12, 1, 2.5, 3, 6, 0.8, 2))
idx_frontier(ft, qbar = 60)$index
#>   period yr  log_index     index se lo hi value n_models n_qualifying argmin
#> 1      0 NA  0.0000000 1.0000000 NA NA NA   3.0        5            4    b|c
#> 2      1 NA -0.1823216 0.8333333 NA NA NA   2.5        4            3      b
#> 3      2 NA -0.4054651 0.6666667 NA NA NA   2.0        2            1      b
#>   filled
#> 1  FALSE
#> 2  FALSE
#> 3  FALSE
idx_frontier(ft, qbar = 65, fill = "locf")$index
#>   period yr log_index index se lo hi value n_models n_qualifying argmin filled
#> 1      0 NA         0     1 NA NA NA     6        5            2      d  FALSE
#> 2      1 NA         0     1 NA NA NA     6        4            1      d  FALSE
#> 3      2 NA         0     1 NA NA NA     6        2            0      d   TRUE
```

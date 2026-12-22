# Matched-model price index (Jevons or Tornqvist chain)

Chains links between consecutive periods over the models sold in both
(the matched-model index). The Jevons link is the mean log price change
of the matched models; the Tornqvist link weights each change by the
mean of the model's expenditure shares within the matched set in the two
periods. Only adjacent periods are matched: a model that leaves and
returns is an exit and then an entry. A link with no matched model is
`NA` (with a warning) and so is every later level; nothing is imputed.
The index never uses `q`.

## Usage

``` r
idx_matched(
  panel,
  variant = c("jevons", "tornqvist"),
  weight_type = c("expenditure", "quantity"),
  base = NULL
)
```

## Arguments

- panel:

  Data frame with one row per model and period: `model`, `period` (Date,
  integer or numeric), `P` (\> 0, USD per 10^6 tokens at the reference
  mix, fees excluded), optionally `yr`, and `spend` for the Tornqvist
  variant. An `idx_sim` object is accepted.

- variant:

  `"jevons"` (default) or `"tornqvist"`.

- weight_type:

  For Tornqvist: `"expenditure"` (`spend` is expenditure) or
  `"quantity"` (`spend` is a quantity and `P * spend` is used).

- base:

  Base period (a value of `period`); `NULL` uses the first.

## Value

An object of class `idx_index`: a list with `index` (data frame with
`period`, `yr`, `log_index`, `index`, `se`, `lo`, `hi` (bounds of the 95
percent interval of `log_index`;
[`exp()`](https://rdrr.io/r/base/Log.html) gives those of `index`),
`n_models`, `n_matched`), `concept = "MM"`, `variant`, `settings`,
`infl` (influence values, models by periods), `n_clusters`, `links`
(`from`, `to`, `link`, `n_matched`), `base`, `call`, `infl_link` (link
influence values), `clus` and `notes`.

## Details

Standard errors cluster by model: the link influence value of a matched
model is `sqrt(n/(n-1)) * a * (d - link)` (weights treated as fixed),
the influence value of the level is their sum over links, and the
interval of a log index uses t with (number of clusters - 1) degrees of
freedom. Warnings are given when there are fewer than 30 clusters.

## See also

Other idx:
[`idx_capability_map()`](https://brassbe1982.github.io/AInferEcon/reference/idx_capability_map.md),
[`idx_compare()`](https://brassbe1982.github.io/AInferEcon/reference/idx_compare.md),
[`idx_decline_rate()`](https://brassbe1982.github.io/AInferEcon/reference/idx_decline_rate.md),
[`idx_frontier()`](https://brassbe1982.github.io/AInferEcon/reference/idx_frontier.md),
[`idx_hedonic()`](https://brassbe1982.github.io/AInferEcon/reference/idx_hedonic.md),
[`idx_methods`](https://brassbe1982.github.io/AInferEcon/reference/idx_methods.md),
[`idx_panel()`](https://brassbe1982.github.io/AInferEcon/reference/idx_panel.md),
[`idx_sim()`](https://brassbe1982.github.io/AInferEcon/reference/idx_sim.md),
[`idx_task()`](https://brassbe1982.github.io/AInferEcon/reference/idx_task.md),
[`idx_truth()`](https://brassbe1982.github.io/AInferEcon/reference/idx_truth.md)

## Examples

``` r
## Toy panel of four models (illustrative values, calibration)
toy <- data.frame(model = c("A", "A", "A", "B", "B", "B", "C", "C", "D", "D"),
  period = c(0, 1, 2, 0, 1, 2, 0, 1, 1, 2), yr = c(0, 1, 2, 0, 1, 2, 0, 1, 1, 2),
  P = c(10, 10, 8, 4, 3, 3, 2, 1.5, 1, 0.9),
  spend = c(50, 40, 30, 30, 30, 30, 20, 10, 20, 40))
suppressWarnings(idx_matched(toy))
#> Price index, concept MM (matched-model): Jevons chain
#> Settings: mix unknown; tier unknown; region unknown; cache_ttl unknown; basis
#>   unknown
#> Base period: 0
#> Clusters (models): 4; se, lo, hi refer to log_index (cluster-robust, t(M - 1)).
#>  period yr log_index    index        se        lo        hi n_models n_matched
#>       0  0  0.000000 1.000000 0.0000000  0.000000  0.000000        3        NA
#>       1  1 -0.191788 0.825482 0.0958940 -0.496966  0.113390        4         3
#>       2  2 -0.301289 0.739864 0.0508343 -0.463067 -0.139512        3         3
#> Note: The panel has no 'idx_meta' attribute: its settings are unknown.
suppressWarnings(idx_matched(toy, variant = "tornqvist"))$links
#>   from to       link n_matched
#> 1    0  1 -0.1438410         3
#> 2    1  2 -0.1158378         3
```

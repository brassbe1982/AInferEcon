# Decline rate of a price index, or of a published number

From an index (`x` an `idx_index`): the rate is minus the slope of the
log index on `yr` over the periods of `window` with values, by least
squares (`method = "trend"`) or between the first and last period
(`"endpoint"`). It is reported in log points per year, positive when the
index falls; `fold = exp(rate)` and `pct = 100 * (1 - exp(-rate))`. The
rate does not depend on the base period or on the unit of `P`. Values
filled by `locf` are excluded unless `use_filled = TRUE`.

## Usage

``` r
idx_decline_rate(
  x = NULL,
  method = c("trend", "endpoint"),
  window = NULL,
  level = 0.95,
  ci = NULL,
  loo = FALSE,
  use_filled = FALSE,
  rate = NULL,
  fold = NULL,
  pct = NULL,
  per = 1,
  concept = NULL,
  interval = NULL,
  source = NULL,
  grade = NULL
)
```

## Arguments

- x:

  An `idx_index` object, or `NULL` for a published number.

- method:

  `"trend"` (default) or `"endpoint"`.

- window:

  `NULL` (all periods) or the first and last period of the window, e.g.
  `c(6, 12)`.

- level:

  Confidence level of the interval.

- ci:

  `NULL` (default by concept), `"cluster"`, `"nw"` or `"none"`.

- loo:

  Logical; leave-one-model-out range (F and S only).

- use_filled:

  Logical; use values filled by `locf`.

- rate, fold, pct:

  A published decline: a rate in log points, a fold decline, or a
  percent decline, over `per` years. Exactly one.

- per:

  Length in years of the period the published number refers to; without
  it a published number is taken to be per year.

- concept:

  Concept of a published number: `"MM"`, `"H"`, `"F"`, `"S"` or `"UV"`
  (unit value; REB labels are accepted).

- interval:

  Two numbers in the unit of the published input.

- source, grade:

  Source and evidence grade of a published number.

## Value

An object of class `idx_rate`: a list with `rate`, `se`, `lo`, `hi`,
`fold`, `fold_lo`, `fold_hi`, `pct`, `method`, `window` (first and last
period used), `n_periods`, `ci_method`, `df`, `n_clusters`, `n_filled`,
`use_filled`, `loo` (`range`, `min_without`, `max_without`, `full`,
`rates`, `models`; or `NULL`), `concept`, `variant`, `settings`,
`source`, `grade`, `level`, `nw_lag`, `per`, `input` and `periods_used`.

## Details

Intervals (`ci`): `"cluster"` (default for MM and H) is cluster-robust
by model, with t(M - 1), where M counts the clusters of the estimation
that produced the window's values; `"nw"` (trend method, at least five
periods) is a Newey-West trend-fit interval (Bartlett weights, lag
`floor(4 (n/100)^(2/9))`, t with n - 2 degrees of freedom) that
describes how well a constant rate fits the series and is not a sampling
interval; `"none"` (default for F and S). `loo = TRUE` (F and S) gives
the leave-one-model-out range over the models that are the `argmin` in
some period of the window, a sensitivity range and not an interval,
printed beside the full-sample rate.

From a published number (`x = NULL`): exactly one of `rate`, `fold` and
`pct`, with `per` the length in years of the period it refers to:
`rate / per`, `log(fold) / per` or `-log(1 - pct/100) / per`. `concept`
is required (a number without a concept label is refused), `interval` is
converted in the same way, `source` and `grade` are stored.

A list of indices is an error: use
[`idx_compare()`](https://brassbe1982.github.io/AInferEcon/reference/idx_compare.md).

## See also

Other idx:
[`idx_capability_map()`](https://brassbe1982.github.io/AInferEcon/reference/idx_capability_map.md),
[`idx_compare()`](https://brassbe1982.github.io/AInferEcon/reference/idx_compare.md),
[`idx_frontier()`](https://brassbe1982.github.io/AInferEcon/reference/idx_frontier.md),
[`idx_hedonic()`](https://brassbe1982.github.io/AInferEcon/reference/idx_hedonic.md),
[`idx_matched()`](https://brassbe1982.github.io/AInferEcon/reference/idx_matched.md),
[`idx_methods`](https://brassbe1982.github.io/AInferEcon/reference/idx_methods.md),
[`idx_panel()`](https://brassbe1982.github.io/AInferEcon/reference/idx_panel.md),
[`idx_sim()`](https://brassbe1982.github.io/AInferEcon/reference/idx_sim.md),
[`idx_task()`](https://brassbe1982.github.io/AInferEcon/reference/idx_task.md),
[`idx_truth()`](https://brassbe1982.github.io/AInferEcon/reference/idx_truth.md)

## Examples

``` r
## Published values (data, grade P): Zhu (2026) matched-model 0.07 per year
idx_decline_rate(rate = 0.07, concept = "MM", source = "Zhu (2026)", grade = "P")
#> Decline rate, concept MM (matched-model): published
#> rate 0.07 log points per year (positive = decline); 1.07251-fold per year;
#>   6.76062% per year
#> No interval.
#> Published value: rate = 0.07 over per = 1 year(s); source: Zhu (2026); grade: P
## "47 percent per quarter" (Epoch, grade P) as a rate per year
idx_decline_rate(pct = 47, per = 0.25, concept = "F", source = "Epoch", grade = "P")
#> Decline rate, concept F (frontier): published
#> rate 2.53951 log points per year (positive = decline); 12.6735-fold per year;
#>   92.1095% per year
#> No interval.
#> Published value: pct = 47 over per = 0.25 year(s); source: Epoch; grade: P
## From a simulated index (simulation)
sim <- idx_sim(list(life = 8, n_pos = 4, n_periods = 12, sd_e = 0.3, sd_v = 0.05),
               seed = 2)
idx_decline_rate(idx_matched(sim), method = "endpoint")
#> Decline rate, concept MM (matched-model): Jevons chain
#> rate 0.0268894 log points per year (positive = decline); 1.02725-fold per year;
#>   2.65311% per year
#> 95% interval -0.0151291 to 0.068908 (0.984985x to 1.07134x); cluster-robust by
#>   model (CR1), se 0.0210513, t(67), 68 clusters
#> Method: endpoint; window  0 to 11; 12 periods
#> Data: simulation.
```

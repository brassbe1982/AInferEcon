# Compare price indices side by side, without mixing concepts

Takes two or more `idx_index` or `idx_rate` objects and returns one row
per input. The rate of an `idx_index` input is computed by
[`idx_decline_rate()`](https://brassbe1982.github.io/AInferEcon/reference/idx_decline_rate.md)
on a common window: `window`, or by default the periods in which every
index input has a value (fewer than two common periods is an error).
`idx_rate` inputs keep their own window and are flagged
`window_differs`. Wedges are differences of rates between rows, labelled
by the two concepts (for example "H - MM"); for H and MM from the same
panel the wedge is the entry and exit terms of the decomposition of
[`idx_hedonic()`](https://brassbe1982.github.io/AInferEcon/reference/idx_hedonic.md)
per year.

## Usage

``` r
idx_compare(
  ...,
  window = NULL,
  method = c("trend", "endpoint"),
  level = 0.95,
  wedge = TRUE
)
```

## Arguments

- ...:

  Two or more named `idx_index` or `idx_rate` objects.

- window:

  `NULL` or the first and last period of a common window.

- method:

  `"trend"` (default) or `"endpoint"`.

- level:

  Confidence level.

- wedge:

  Logical; compute the wedges.

## Value

An object of class `idx_compare`: a list with `table` (one row per
input: `name`, `concept`, `variant`, `mix`, `tier`, `qbar`, `G`,
`window`, `n_periods`, `rate`, `se`, `lo`, `hi`, `fold`, `pct`,
`ci_method`, `source`, `grade`, `window_differs`), `wedges` (`from`,
`to`, `label`, `wedge`), `levels` (long data frame of rebased log
indices with a `concept` column; never one series) and `window`.

## Details

The function refuses to mix concepts: an input without a concept label
is an error; arithmetic on, and [`c()`](https://rdrr.io/r/base/c.html)
of, index or rate objects are errors; no number pools concepts. The same
concept with different settings gives separate rows, with a message.

## See also

Other idx:
[`idx_capability_map()`](https://brassbe1982.github.io/AInferEcon/reference/idx_capability_map.md),
[`idx_decline_rate()`](https://brassbe1982.github.io/AInferEcon/reference/idx_decline_rate.md),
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
sim <- idx_sim(list(life = 8, n_pos = 4, n_periods = 12))   # noise-free (simulation)
mm <- idx_matched(sim)
h <- idx_hedonic(sim)
zhu <- idx_decline_rate(rate = 0.51, concept = "H", source = "Zhu (2026)", grade = "P")
idx_compare(mm = mm, h = h, zhu = zhu)
#> idx_compare(): the same concept appears more than once; each input is a separate row and nothing is pooled.
#> Comparison of price indices: one row per input; concepts are never pooled.
#>  name concept                  variant   window     rate          se       lo
#>    mm      MM             Jevons chain  0 to 11 0.070000 1.51924e-18 0.070000
#>     h       H pooled time dummy, G: ~q  0 to 11 0.441154 4.63889e-02 0.348742
#>   zhu       H                published     <NA> 0.510000          NA       NA
#>        hi    fold      pct ci_method     source grade window_differs
#>  0.070000 1.07251  6.76062   cluster   computed  <NA>          FALSE
#>  0.533565 1.55450 35.67063   cluster   computed  <NA>          FALSE
#>        NA 1.66529 39.95044      none Zhu (2026)     P           TRUE
#> Wedges (differences of rates, log points per year):
#>  from  to  label     wedge
#>    mm   h H - MM 0.3711538
#>    mm zhu H - MM 0.4400000
#>     h zhu  H - H 0.0688462
```

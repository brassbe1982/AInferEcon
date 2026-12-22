# Mean and 5%/95% bands of a column by group

For each group of `by`, the mean and the 0.05 and 0.95 quantiles
([`stats::quantile()`](https://rdrr.io/r/stats/quantile.html), type 7,
`na.rm = TRUE`) of column `value` (the engine's `band()`). It applies no
failure rule: it takes a plain data frame and does not read the `solver`
attribute of
[`ge_mc()`](https://brassbe1982.github.io/AInferEcon/reference/ge_mc.md),
so it averages over whatever rows it is given. Remove failed paths
first, for example the runs in `attr(mc, "failed_runs")`.

## Usage

``` r
ge_band(df, value, by)
```

## Arguments

- df:

  A data frame, for example `ge_mc()$macro`.

- value:

  Name of the column to summarise.

- by:

  Name(s) of the grouping column(s).

## Value

A data frame with the `by` columns, `mean`, `lo` and `hi`.

## See also

Other ge:
[`ge_calibrate()`](https://brassbe1982.github.io/AInferEcon/reference/ge_calibrate.md),
[`ge_cycle()`](https://brassbe1982.github.io/AInferEcon/reference/ge_cycle.md),
[`ge_mc()`](https://brassbe1982.github.io/AInferEcon/reference/ge_mc.md),
[`ge_params()`](https://brassbe1982.github.io/AInferEcon/reference/ge_params.md),
[`ge_path()`](https://brassbe1982.github.io/AInferEcon/reference/ge_path.md),
[`ge_providers()`](https://brassbe1982.github.io/AInferEcon/reference/ge_providers.md),
[`ge_solve()`](https://brassbe1982.github.io/AInferEcon/reference/ge_solve.md),
[`ge_sources()`](https://brassbe1982.github.io/AInferEcon/reference/ge_sources.md),
[`ge_truth()`](https://brassbe1982.github.io/AInferEcon/reference/ge_truth.md),
[`ge_welfare()`](https://brassbe1982.github.io/AInferEcon/reference/ge_welfare.md),
[`summary.ge_mc()`](https://brassbe1982.github.io/AInferEcon/reference/summary.ge_mc.md)

## Examples

``` r
df <- data.frame(g = rep(1:2, each = 5), v = 1:10)
ge_band(df, "v", "g")
#>   g mean  lo  hi
#> 1 1    3 1.2 4.8
#> 2 2    8 6.2 9.8
```

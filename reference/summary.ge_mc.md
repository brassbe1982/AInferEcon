# Summary statistics of a GE Monte Carlo

The statistics of Section 7 of the replication script, in base R, plus
the capacity-first ordering (an addition of this package). Quarter 0:
`HHI0`, `lerner0`, `dwlc0 = 100 mean(DWL_cournot)/mean(W_FB)`. By
quarter: means over runs of `DWL_cournot/W_FB` (`c`), `DWL_compute/W_FB`
(`k`), their sum (`tot`) and its 5% and 95% quantiles.
`dwlk_peak = 100 max k` and the year of the peak, `tot_peak`. Per run,
present values with weights `(1 + discount)^(-quarter/4)`: `cum_c`,
`cum_k`, `cum_tot` (means, in percent of `W_FB`) and the 5% and 95%
quantiles of the total. Scarcity premium: mean over the active strategic
rows by quarter (filter on `strategic`, not on a provider name), its
peak and year. `token_growth`: mean tokens in the last quarter over mean
tokens in quarter 0. Capacity-first ordering: `power0_K`, `capacity0_K`
(quarter 0, percent of `W_FB`), `cum_power_K`, `cum_capacity_K` and
their 5% and 95% quantiles.

## Usage

``` r
# S3 method for class 'ge_mc'
summary(object, discount = 0.05, failed = c("stop", "exclude", "include"), ...)

# S3 method for class 'summary.ge_mc'
print(x, ...)
```

## Arguments

- object:

  An object of class `ge_mc`.

- discount:

  Discount rate per year, `> -1`. Default 0.05.

- failed:

  `"stop"`, `"exclude"` or `"include"`.

- ...:

  Ignored.

- x:

  An object of class `summary.ge_mc`.

## Value

An object of class `c("summary.ge_mc", "list")` with the statistics,
`by_quarter`, `n_solves`, `n_failed`, `failed_runs`, `failed`,
`runs_used` and `includes_failed`.

## Details

All values are *simulation* output (quarter-0 values: *calibration*
output). The original engine's ordering (`cum_c`, `cum_k`) and the
capacity-first ordering (`cum_power_K`, `cum_capacity_K`) must be
reported together, each with its benchmark named.

**Failed solves.** With `failed = "stop"` (default) the function stops
if any solve failed. `"exclude"` drops every path with a failed solve;
`"include"` keeps them with a warning.

## See also

Other ge:
[`ge_band()`](https://brassbe1982.github.io/AInferEcon/reference/ge_band.md),
[`ge_calibrate()`](https://brassbe1982.github.io/AInferEcon/reference/ge_calibrate.md),
[`ge_cycle()`](https://brassbe1982.github.io/AInferEcon/reference/ge_cycle.md),
[`ge_mc()`](https://brassbe1982.github.io/AInferEcon/reference/ge_mc.md),
[`ge_params()`](https://brassbe1982.github.io/AInferEcon/reference/ge_params.md),
[`ge_path()`](https://brassbe1982.github.io/AInferEcon/reference/ge_path.md),
[`ge_providers()`](https://brassbe1982.github.io/AInferEcon/reference/ge_providers.md),
[`ge_solve()`](https://brassbe1982.github.io/AInferEcon/reference/ge_solve.md),
[`ge_sources()`](https://brassbe1982.github.io/AInferEcon/reference/ge_sources.md),
[`ge_truth()`](https://brassbe1982.github.io/AInferEcon/reference/ge_truth.md),
[`ge_welfare()`](https://brassbe1982.github.io/AInferEcon/reference/ge_welfare.md)

## Examples

``` r
# \donttest{
s <- summary(ge_mc(R = 2))
s$cum_tot
#> [1] 15.77264
# }
```

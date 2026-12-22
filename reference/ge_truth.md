# The 47 manifest entries reproduced by the cap\_, ge\_ and mkt\_ layers

The entries of the original engine's replication manifest
(`results_manifest.json`, shipped unchanged as
`inst/extdata/compecon_results_manifest.json`) that lie in the scope of
the three layers, with the stored value, the manifest's text, a group
label, and the package call that reproduces it (to within 1e-8 in
manifest units). The values are held as literals, so the function does
not need `jsonlite`.

## Usage

``` r
ge_truth(which = c("all", "deterministic", "paths"))
```

## Arguments

- which:

  `"all"` (47 rows), `"deterministic"` (35) or `"paths"` (12).

## Value

A data frame with columns `key`, `value`, `text`, `group`, `call`,
`deterministic`, `label` and `note`.

## Details

All values are *calibration* output (groups A to E: deterministic) or
*simulation* output (group F: path seeds 2027 to 2226; the two
conditional `h3` rows depend on a regression coefficient estimated by
the replication script on its simulated data). They are the "calibration
scenario of November 2026, simulation", not estimates from data. Group A
is the linear Cournot teaching benchmark.

The rows `h3_period_fe` and `h3_period_hpj` reproduce a name-shadowing
bug of the replication script: its `cyc()` uses the true `phi = 0.31`
and `psi = 0.18` with the estimated `lambda`. They are reproduced
conditionally on the manifest's `h3_lam` and `h3_lam_hpj`; with all
three estimates the periods are 11.5019653325163 and 11.6461758493733.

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
[`ge_welfare()`](https://brassbe1982.github.io/AInferEcon/reference/ge_welfare.md),
[`summary.ge_mc()`](https://brassbe1982.github.io/AInferEcon/reference/summary.ge_mc.md)

## Examples

``` r
tr <- ge_truth()
table(tr$group)
#> 
#>  A  B  C  D  E  F 
#> 18  4  8  2  3 12 
tr[tr$key %in% c("ge_lerner0", "ge_HHI0", "ge_dwlc0", "ge_cum_tot"),
   c("key", "value", "label")]
#>           key      value       label
#> 33    ge_HHI0  0.3198000 calibration
#> 34 ge_lerner0  0.3764173 calibration
#> 35   ge_dwlc0 12.2053202 calibration
#> 42 ge_cum_tot 16.0277792  simulation
```

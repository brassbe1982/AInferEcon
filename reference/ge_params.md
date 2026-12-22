# Model parameters of the general equilibrium engine

The 48 parameters of the engine's `default_params()` under the names of
the package notation,
[`ie_notation()`](https://brassbe1982.github.io/AInferEcon/reference/ie_notation.md)
(for example `iota_Psi` for the engine's `phi`, `rho_I` for `lambda_I`,
`L_b` for `ttb`), read from the dataset
[ge_calibration](https://brassbe1982.github.io/AInferEcon/reference/ge_calibration.md).
Values are *calibration* values, *assumed* values or *simulation inputs*
(column `status` of the dataset); none is an estimate. `alpha_T = 0.42`
is the coefficient that the original engine's own simulated data set was
built with. `delta` is per **year**;
[`ge_cycle()`](https://brassbe1982.github.io/AInferEcon/reference/ge_cycle.md)
takes the quarterly `delta/4`.

## Usage

``` r
ge_params(version = "compecon", ...)
```

## Arguments

- version:

  Calibration version; only `"compecon"`.

- ...:

  Named values that replace entries of the list. Unknown names are an
  error; values are checked when used.

## Value

A named list of 48 entries.

## See also

Other ge:
[`ge_band()`](https://brassbe1982.github.io/AInferEcon/reference/ge_band.md),
[`ge_calibrate()`](https://brassbe1982.github.io/AInferEcon/reference/ge_calibrate.md),
[`ge_cycle()`](https://brassbe1982.github.io/AInferEcon/reference/ge_cycle.md),
[`ge_mc()`](https://brassbe1982.github.io/AInferEcon/reference/ge_mc.md),
[`ge_path()`](https://brassbe1982.github.io/AInferEcon/reference/ge_path.md),
[`ge_providers()`](https://brassbe1982.github.io/AInferEcon/reference/ge_providers.md),
[`ge_solve()`](https://brassbe1982.github.io/AInferEcon/reference/ge_solve.md),
[`ge_sources()`](https://brassbe1982.github.io/AInferEcon/reference/ge_sources.md),
[`ge_truth()`](https://brassbe1982.github.io/AInferEcon/reference/ge_truth.md),
[`ge_welfare()`](https://brassbe1982.github.io/AInferEcon/reference/ge_welfare.md),
[`summary.ge_mc()`](https://brassbe1982.github.io/AInferEcon/reference/summary.ge_mc.md)

## Examples

``` r
str(ge_params()[1:6])
#> List of 6
#>  $ n_quarters   : num 40
#>  $ alpha_T      : num 0.42
#>  $ sigma_M      : num 3
#>  $ kappa        : num 0
#>  $ spend0_annual: num 100
#>  $ capex0_annual: num 600
ge_params(sigma_M_policy = 6)$sigma_M_policy
#> [1] 6
```

# Static calibration of the general equilibrium engine

Inverts the CES share equation and the markup rule so that the
equilibrium of
[`ge_solve()`](https://brassbe1982.github.io/AInferEcon/reference/ge_solve.md)
at the calibrated weights, costs, capacities and demand shifter returns
the input prices and shares: `epsilon = 1/(1 - alpha_T)`; normalised
shares `s`; Lerner indices
`L0 = mkt_lerner_ab(s, strategic, epsilon, sigma_M, kappa)`; costs
`c0 = P (1 - L0)`; weights
`varpi0 = s P^(sigma_M - 1)/sum(s P^(sigma_M - 1))`; CES price index
`P0`; quarterly spend `spend0 = spend0_annual/4`; `Q0 = spend0/P0`;
tokens `tokens0 = s spend0/P`; capacity `K_c0 = tokens0/u0`;
`B0 = Q0 P0^epsilon`.

## Usage

``` r
ge_calibrate(prov = ge_providers(), par = ge_params())

# S3 method for class 'ge_calibration_fit'
print(x, ...)
```

## Arguments

- prov:

  Provider table with columns `provider`, `strategic`, `s`, `P`, `u0`
  (see
  [`ge_providers()`](https://brassbe1982.github.io/AInferEcon/reference/ge_providers.md)).

- par:

  Parameter list (see
  [`ge_params()`](https://brassbe1982.github.io/AInferEcon/reference/ge_params.md));
  uses `alpha_T`, `sigma_M`, `kappa` and `spend0_annual`.

- x:

  An object of class `ge_calibration_fit`.

- ...:

  Ignored.

## Value

An object of class `c("ge_calibration_fit", "list")` with `prov`, `s0`,
`L0`, `c0`, `varpi0`, `P0`, `Q0`, `tokens0`, `K_c0`, `B0` and `epsilon`.

## Details

`epsilon = 1/(1 - alpha_T)` is the demand elasticity of a price-taking
developer with Cobb-Douglas technology and fixed hours, a special case
and a *calibration* choice. All outputs are *calibration* values.

## See also

Other ge:
[`ge_band()`](https://brassbe1982.github.io/AInferEcon/reference/ge_band.md),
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
cal <- ge_calibrate()
cal$L0[c(1, 3)]   # manifest ge_L_anthropic, ge_L_google (calibration)
#> [1] 0.4492667 0.3629333
```

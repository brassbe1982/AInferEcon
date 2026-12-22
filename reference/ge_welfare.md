# Welfare of an allocation of tokens

Money-metric surplus for quasi-linear utility over the CES aggregate
with inverse demand `P_ces = (B/Q)^(1/epsilon)`: gross surplus
`GS = [epsilon/(epsilon - 1)] B^(1/epsilon) Qc^((epsilon - 1)/epsilon)`
with `Qc` the CES aggregate of supplied tokens; `W = GS - sum(c T_s)`,
`CS = GS - sum(P T_s)`, `PS = sum((P - c) T_s)`. Welfare is gross of the
cost of compute capacity. Needs `epsilon > 1`.

## Usage

``` r
ge_welfare(T_s, P, c, varpi, B, epsilon, sigma_M)
```

## Arguments

- T_s:

  Supplied tokens.

- P:

  Prices.

- c:

  Marginal costs.

- varpi:

  CES weights.

- B:

  Demand shifter.

- epsilon:

  Market demand elasticity, `> 1`.

- sigma_M:

  Elasticity of substitution across providers.

## Value

Named numeric vector `c(W =, CS =, PS =, Qc =)`.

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
[`summary.ge_mc()`](https://brassbe1982.github.io/AInferEcon/reference/summary.ge_mc.md)

## Examples

``` r
cal <- ge_calibrate()
eq <- ge_solve(cal$varpi0, cal$c0, cal$K_c0, cal$B0, cal$epsilon, 3,
               ge_providers()$strategic)
ge_welfare(eq$T_s, eq$P, cal$c0, cal$varpi0, cal$B0, cal$epsilon, 3)
#>         W        CS        PS        Qc 
#> 43.934243 34.523810  9.410433  5.029662 
```

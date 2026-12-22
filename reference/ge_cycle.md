# Investment cycle: one companion matrix for any build lag

Roots, modulus, period and stability of the linearised
compute-investment block: \$\$\hat K\_{\tau+1} = (1 - \delta + \rho_I)
\hat K\_\tau - \rho_I (1 - \delta) \hat K\_{\tau-1} - \Lambda \hat
K\_{\tau - L_b},\$\$ with loop gain
`Lambda = delta Psi_K (iota_Psi + iota_pi)` supplied by the caller (the
function does not compute it from its parts). The companion matrix has
dimension `L_b + 1`; its eigenvalues are the roots of
`lambda^(L_b - 1) (lambda - (1 - delta)) (lambda - rho_I) + Lambda = 0`.
With `L_b = 1` this is the quadratic of the original engine, trace
`1 - delta + rho_I` and determinant `rho_I (1 - delta) + Lambda`.

## Usage

``` r
ge_cycle(delta_q, rho_I = 0, Lambda, L_b = 1L)

# S3 method for class 'ge_cycle'
print(x, ...)
```

## Arguments

- delta_q:

  Quarterly depreciation coefficient, `0 < delta_q < 1`.

- rho_I:

  Persistence of the order rate, `0 <= rho_I < 1`. Default 0.

- Lambda:

  Loop gain, finite.

- L_b:

  Build lag in quarters, a whole number `>= 1`. Default 1.

- x:

  An object of class `ge_cycle`.

- ...:

  Ignored.

## Value

An object of class `c("ge_cycle", "list")` with `companion`, `roots`
(sorted by decreasing modulus, then decreasing imaginary part, then
decreasing real part), `modulus` and `period` of the dominant root,
`stable`, `oscillatory`, `Lambda_max`, `omega_star`,
`Lambda_min = -delta_q (1 - rho_I)`, `poly` (coefficients of the
characteristic polynomial in increasing powers, as for
[`polyroot()`](https://rdrr.io/r/base/polyroot.html)) and the inputs.

## Details

**Units.** `delta_q` is the **quarterly** depreciation coefficient, that
is `ge_params()$delta/4 = 0.05`; passing the annual 0.20 by mistake
gives a different system.

**Stability.** For `Lambda >= 0` the system is stable iff
`Lambda < Lambda_max`, where `Lambda_max = Lambda*(L_b)` is strictly
decreasing in `L_b` (for `L_b = 1`, `1 - rho_I (1 - delta_q)`). On the
whole real line it is stable iff
`-delta_q (1 - rho_I) < Lambda < Lambda_max`; a warning is given for
`Lambda < 0` (wrong sign of the restoring force).

**Reading.** At the original engine's values (`delta_q = 0.05`,
`rho_I = 0.54`, `Lambda = 0.245`; *calibration*, not estimates) the
one-lag system is damped with an 11.55-quarter period, but at the
engine's own four-quarter build lag the same system is explosive
(modulus 1.0568). What is explosive is the original pair of coefficients
(0.95 on capital and 0.5 on investment); with the log-linearised weight
`delta_g = (g_Kc + delta)/(1 + g_Kc)` the system is damped at both lags.
The engine's investment block (orders usable `L_b + 1` quarters later)
is not this linear system.

The period is `2 pi/|Arg(dominant root)|` when `|Arg| > 1e-10`, else
`Inf`; a negative real dominant root therefore has period 2.

## See also

Other ge:
[`ge_band()`](https://brassbe1982.github.io/AInferEcon/reference/ge_band.md),
[`ge_calibrate()`](https://brassbe1982.github.io/AInferEcon/reference/ge_calibrate.md),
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
ge_cycle(0.05, 0.54, 0.5 * 1 * (0.31 + 0.18), 1)   # one-lag quadratic
#> Investment cycle (ge_cycle): delta_q = 0.05, rho_I = 0.54, Lambda = 0.245, L_b =
#>   1
#>   dominant root 0.745+0.4505274686i; modulus 0.8706319544; period 11.55222947
#>     quarters
#>   stable: TRUE; oscillatory: TRUE; stability interval (-0.023, 0.487)
ge_cycle(0.05, 0.54, 0.245, 4)$modulus             # explosive at L_b = 4
#> [1] 1.056832
ge_cycle(0.05, 0, 0.30, 1)$period                  # engine's cycle_roots(0.05, -0.30)
#> [1] 12.05547
```

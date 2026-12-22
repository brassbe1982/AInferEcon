# Labour share, wage and their responses to tokens

Returns the labour share `LS = (1 - alpha_K) alpha_H`, the corrected
wage and its elasticities with respect to tokens at given levels:
`e_wT_K = (1/sigma_HT - alpha_K) alpha_T`, the elasticity of `w` with
respect to tokens at given `K_Y` (in the capital regime with respect to
`chi_u` at given `K`, with the same value);
`e_wT_KY = alpha_T/sigma_HT`, the elasticity at a given K/Y;
`e_LS_T = -rho alpha_T` with `rho = 1 - 1/sigma_HT`;
`sigma_wage_switch = 1/alpha_K`, the `sigma_HT` above which tokens lower
the wage at given capital; and `LS_inf`, the labour share as `E T/H`
grows without bound (`(1 - alpha_K)(1 - a)` if `sigma_HT = 1`,
`1 - alpha_K` if `sigma_HT < 1`, 0 if `sigma_HT > 1`).

## Usage

``` r
gro_labour_share(
  K,
  H,
  T = NULL,
  Z = 1,
  E = 1,
  par,
  tokens = c("exogenous", "capital")
)

# S3 method for class 'gro_labour'
print(x, ...)
```

## Arguments

- K:

  Capital (all capital, including compute, in the capital regime),
  `> 0`.

- H:

  Production hours, `> 0`.

- T:

  Tokens per year, `> 0`, in the exogenous regime; `NULL` in the capital
  regime.

- Z:

  Knowledge, `> 0`. Default 1.

- E:

  Efficiency (successful tasks per 10^6 tokens), `> 0`. Default 1. `K`,
  `H`, `T`, `Z` and `E` are recycled to a common length.

- par:

  Named list of parameters: `alpha_K` (`0 <= alpha_K < 1`), `a` (in (0,
  1)), `sigma_HT` (default 1); in the capital regime also `s_c`, `chi_u`
  and `s_Z` (default 0). Other entries of the `gro_` parameter list (see
  [`gro_bgp()`](https://brassbe1982.github.io/AInferEcon/reference/gro_bgp.md))
  are allowed and ignored. Unknown names are an error.

- tokens:

  `"exogenous"` (default) or `"capital"`.

- x:

  An object of class `gro_labour`.

- ...:

  Ignored.

## Value

An object of class `gro_labour` with `LS`, `w`, `e_wT_K`, `e_wT_KY`,
`e_LS_T`, `sigma_wage_switch`, `LS_inf`, `tokens` and `par`.

## Details

There are two thresholds, not one: the labour share falls with tokens if
and only if `sigma_HT > 1`, while the wage at given capital falls only
if `sigma_HT > 1/alpha_K`; at a given K/Y the wage rises for every
`sigma_HT` (a single threshold at `sigma_HT = 1` for both, as in an
earlier draft model, is false).

## See also

Other gro:
[`gro_bgp()`](https://brassbe1982.github.io/AInferEcon/reference/gro_bgp.md),
[`gro_compute_threshold()`](https://brassbe1982.github.io/AInferEcon/reference/gro_compute_threshold.md),
[`gro_divide()`](https://brassbe1982.github.io/AInferEcon/reference/gro_divide.md),
[`gro_ideas()`](https://brassbe1982.github.io/AInferEcon/reference/gro_ideas.md),
[`gro_output()`](https://brassbe1982.github.io/AInferEcon/reference/gro_output.md),
[`gro_sim()`](https://brassbe1982.github.io/AInferEcon/reference/gro_sim.md),
[`gro_transition()`](https://brassbe1982.github.io/AInferEcon/reference/gro_transition.md),
[`gro_truth()`](https://brassbe1982.github.io/AInferEcon/reference/gro_truth.md)

## Examples

``` r
B <- list(alpha_K = 0.33, a = 0.30, s_K = 0.20, delta_K = 0.05)
## Test value at sigma_HT = 2 (calibration): e_wT_K 0.0724282446828
gro_labour_share(K = 3, H = 2, T = 5, Z = 1.7, E = 1.2,
                 par = c(B, list(sigma_HT = 2)))
#> Labour share and wage responses (gro_labour), tokens: exogenous 
#>   LS: 0.384548   w: 0.975097   LS_inf: 0 
#>   e_wT_K: 0.0724282   e_wT_KY: 0.213024   e_LS_T: -0.213024 
#>   Tokens raise the wage at given capital since sigma_HT < 1/alpha_K (= 3.0303).
#>   At a given K/Y tokens raise the wage (alpha_T/sigma_HT > 0).
#>   The labour share falls with tokens since sigma_HT > 1.
```

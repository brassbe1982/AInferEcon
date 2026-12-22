# Output, factor shares and the corrected wage of the growth model

Evaluates the production block of the token-augmented growth model at
given levels: `Y = Z K_Y^alpha_K X^(1 - alpha_K)` with the CES composite
`X = ((1 - a) H^rho + a (E T)^rho)^(1/rho)`, where the CES exponent
`rho = 1 - 1/sigma_HT` (Cobb-Douglas when `sigma_HT` is within 1e-12 of
1). The composite is computed in logs, stably for every intensity
(log1p/expm1 near Cobb-Douglas, log-sum-exp otherwise).

## Usage

``` r
gro_output(
  K,
  H,
  T = NULL,
  Z = 1,
  E = 1,
  par,
  tokens = c("exogenous", "capital")
)

# S3 method for class 'gro_output'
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

  An object of class `gro_output`.

- ...:

  Ignored.

## Value

An object of class `gro_output`: a list with `Y`, `X`, `T`, `K_Y`,
`alpha_T`, `alpha_H`, `share_K` (= alpha_K), `share_T` (= (1 - alpha_K)
alpha_T), `share_H` (= LS), `LS`, `w`, `MPK` (dY/dK; in the capital
regime `(alpha_K + (1 - alpha_K) alpha_T) Y/K`), `MPT`, `tokens` and
`par`.

## Details

Two token regimes (model M2): `"exogenous"` (`K_Y = K`, `T` given) and
`"capital"` (tokens produced from accumulated compute:
`K_Y = (1 - s_c) K`, `T = chi_u (1 - s_Z) s_c K`; `T` is then an output
and must not be given).

The wage is the corrected marginal product of hours
`w = (1 - alpha_K)(1 - a) Z K_Y^alpha_K X^(1/sigma_HT - alpha_K) H^(-1/sigma_HT) = LS Y/H`.
The wage-level formula of an earlier draft model is known to be false
and is never evaluated.

Units: `E` is in successful tasks per 10^6 tokens and `T` in tokens per
year, so `E T` is 10^6 times the composite `T_S` of
[`tpf_ces()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_ces.md).
With `sigma_HT != 1` the weight `a` depends on these units. To set `a`
from a token share `alpha_T0` observed at a base intensity
`tph0 = E T/H`, use `a = plogis(qlogis(alpha_T0) - rho * log(tph0))`;
the normalisation point of
[`tpf_fit()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_fit.md)
is `k0 = log(tph0) - log(1e6)`.

## See also

Other gro:
[`gro_bgp()`](https://brassbe1982.github.io/AInferEcon/reference/gro_bgp.md),
[`gro_compute_threshold()`](https://brassbe1982.github.io/AInferEcon/reference/gro_compute_threshold.md),
[`gro_divide()`](https://brassbe1982.github.io/AInferEcon/reference/gro_divide.md),
[`gro_ideas()`](https://brassbe1982.github.io/AInferEcon/reference/gro_ideas.md),
[`gro_labour_share()`](https://brassbe1982.github.io/AInferEcon/reference/gro_labour_share.md),
[`gro_sim()`](https://brassbe1982.github.io/AInferEcon/reference/gro_sim.md),
[`gro_transition()`](https://brassbe1982.github.io/AInferEcon/reference/gro_transition.md),
[`gro_truth()`](https://brassbe1982.github.io/AInferEcon/reference/gro_truth.md)

## Examples

``` r
## Test values (calibration): Y 4.84719403151, w 1.13666700039
B <- list(alpha_K = 0.33, a = 0.30, s_K = 0.20, delta_K = 0.05)
gro_output(K = 3, H = 2, T = 5, Z = 1.7, E = 1.2, par = B)
#> Token-augmented output (gro_output), tokens: exogenous 
#>   Y: 4.84719 
#>   X: 2.78078   T: 5 
#>   shares K, T, H: 0.33 0.201 0.469  
#>   wage w (= LS Y/H): 1.13667 
#>   sigma_HT = 1 
## capital regime: T = chi_u (1 - s_Z) s_c K = 0.32
BC <- c(B, list(s_c = 0.10, s_Z = 0.20, chi_u = 1))
gro_output(K = 4, H = 1, E = 1.5, par = BC, tokens = "capital")$T
#> [1] 0.32
```

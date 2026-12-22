# Cost pass-through

Pass-through of marginal cost into prices.

## Usage

``` r
mkt_passthrough(
  model = c("ab", "constant_elasticity", "linear"),
  s = NULL,
  strategic = NULL,
  epsilon = NULL,
  sigma_M = NULL,
  kappa = 0,
  L = NULL,
  N = NULL
)
```

## Arguments

- model:

  `"ab"`, `"constant_elasticity"` or `"linear"`.

- s:

  Revenue shares (`"ab"`), summing to one within 1e-8.

- strategic:

  Logical vector of strategic rows; `NULL` means every row is strategic.

- epsilon:

  Own-price elasticity of market demand (positive).

- sigma_M:

  Elasticity of substitution (finite, `> 1`).

- kappa:

  Conduct parameter in the unit interval.

- L:

  Lerner index (`"constant_elasticity"`), `0 <= L < 1`.

- N:

  Number of providers (`"linear"`).

## Value

A list of class `c("mkt_passthrough", "list")`. For `"ab"`: `rate`
(matrix `d ln P_i/d ln c_k`), `Gamma`, `own = diag(rate)`, `index` and
`spectral_radius` of `Gamma`, plus `L`. For the other models:
`rate_common` and `rate_own` (absolute pass-through `dP/dc`).

## Details

- `"ab"`: differentiated model of
  [`mkt_lerner_ab()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_lerner_ab.md)
  with `epsilon_F = 0` at an **unconstrained** equilibrium. With
  `g_i = -ln(1 - L_i)`,
  `Gamma_ik = [(1/epsilon - 1/sigma_M)/(1 - L_i)] {(1 - kappa)(1 - sigma_M) s_i (1{i=k} - s_k) + kappa (1 - sigma_M) s_k (1{k strategic} - s_D)}`
  for strategic rows (0 for fringe rows), and
  `rate = d ln P/d ln c' = (I - Gamma)^(-1)`; rows of `rate` sum to one.
  `index_k = sum_i s_i rate_ik` is the effect on the CES price index.
  The `L_i` are uncapped (`L_max` does not apply); the function stops if
  a strategic `L_i >= 1` (possible only when `epsilon < 1`). With
  `kappa = 0` and `sigma_M > max(epsilon, 1)` every element of `rate`
  lies in the unit interval and the eigenvalues of `Gamma` are real and
  non-positive; otherwise this is not guaranteed and the function warns.
  Capacity-bound providers are outside this formula.

- `"constant_elasticity"`: `P = c/(1 - L)` with `L` fixed, so
  `dP/dc = 1/(1 - L)` and the log pass-through is one.

- `"linear"`: symmetric linear Cournot, `P = (d0 + sum c_i)/(N + 1)`: a
  common cost change passes through at `N/(N + 1)`, one provider's cost
  at `1/(N + 1)`. The price formula holds only when every provider is
  active.

At the illustrative calibration shares with `sigma_M = 3` (calibration)
own pass-through ranges from 0.83 (largest provider) to 0.97
(calibration outputs).

## See also

Other mkt:
[`mkt_conduct()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_conduct.md),
[`mkt_cournot()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_cournot.md),
[`mkt_dominant_fringe()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_dominant_fringe.md),
[`mkt_hhi()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_hhi.md),
[`mkt_lerner_ab()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_lerner_ab.md),
[`mkt_sim()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_sim.md),
[`mkt_truth()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_truth.md)

## Examples

``` r
# Illustrative calibration shares (calibration)
s0 <- c(0.47, 0.27, 0.12, 0.04, 0.10)
pt <- mkt_passthrough("ab", s = s0, strategic = c(TRUE, TRUE, TRUE, TRUE, FALSE),
                      epsilon = 1 / (1 - 0.42), sigma_M = 3)
pt$own
#> [1] 0.8261636 0.8684973 0.9266396 0.9722470 1.0000000
mkt_passthrough("linear", N = 4)$rate_common
#> [1] 0.8
```

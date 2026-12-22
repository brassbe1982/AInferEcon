# Lerner indices with conduct and a competitive fringe

Lerner indices of strategic providers in the nested-CES model of Atkeson
and Burstein (2008), extended with a conduct parameter `kappa` and a
fringe whose supply elasticity is `epsilon_F`:

## Usage

``` r
mkt_lerner_ab(
  s,
  strategic = rep(TRUE, length(s)),
  epsilon,
  sigma_M,
  kappa = 0,
  epsilon_F = 0,
  conduct = c("cournot", "bertrand"),
  L_max = 0.95
)
```

## Arguments

- s:

  Revenue shares, `s >= 0`, `sum(s) <= 1`.

- strategic:

  Logical vector: which rows are strategic providers (the others are the
  fringe).

- epsilon:

  Own-price elasticity of market token demand (positive).

- sigma_M:

  Elasticity of substitution across models (`> 0`, or `Inf`).

- kappa:

  Conduct parameter in the unit interval (0 Cournot, 1 joint pricing).

- epsilon_F:

  Supply elasticity of the fringe (`>= 0`, `Inf` allowed).

- conduct:

  `"cournot"` (default) or `"bertrand"`.

- L_max:

  Cap on the index, in `(0, 1]` or `Inf` (no cap).

## Value

A numeric vector of Lerner indices, same length and order as `s`, zero
for non-strategic rows.

## Details

`L_i = 1/sigma_M + (1/epsilon - 1/sigma_M) st_i epsilon/eps_D`, with
`st_i = s_i + kappa (s_D - s_i)` and
`eps_D = epsilon + s_F epsilon_F (sigma_M - epsilon)/(sigma_M + epsilon_F)`,
`s_D = sum(s[strategic])`, `s_F = 1 - s_D`. Fringe rows get `L_i = 0`.

With `epsilon_F = 0` (the default) this is the engine's `lerner_ab()`,
`L_i = st_i/epsilon + (1 - st_i)/sigma_M`, and the values are identical
bit for bit to the engine's. `epsilon_F = Inf` is a fringe that supplies
any quantity at constant marginal cost (a robustness case).
`sigma_M = Inf` gives the homogeneous formula
`L_i = st_i/(epsilon + s_F epsilon_F)` of
[`mkt_dominant_fringe()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_dominant_fringe.md);
with `sigma_M = Inf` and `epsilon_F = Inf` the index is 0 when `s_F > 0`
(`s_F > 1e-8` in floating point) and `st_i/epsilon` otherwise.
`conduct = "bertrand"` gives `L_i = 1/[sigma_M (1 - s_i) + epsilon s_i]`
(price competition; only for `kappa = 0`, `epsilon_F = 0`, finite
`sigma_M`).

Shares are **revenue shares** and are used as given (no
renormalisation). The returned value is `min(L_i, L_max)`. For `kappa`
in the unit interval and `epsilon_F >= 0`,
`L_i <= max(1/epsilon, 1/sigma_M)`, so the cap 0.95 binds only if
`epsilon` or `sigma_M` is below `1/0.95 = 1.0526`; the function then
warns and names the rows. A warning is also given when
`sigma_M <= epsilon` (markups fall with share; uniqueness of the
equilibrium is not guaranteed).

At the illustrative calibration shares `(0.47, 0.27, 0.12, 0.04, 0.10)`,
`epsilon = 1/(1 - 0.42)` and `sigma_M = 3` (calibration) the indices are
0.449, 0.400, 0.363, 0.343 and 0 (calibration outputs, not estimates).

## References

Atkeson, A. and Burstein, A. (2008). Pricing-to-market, trade costs, and
international relative prices. American Economic Review 98(5),
1998-2031.

## See also

Other mkt:
[`mkt_conduct()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_conduct.md),
[`mkt_cournot()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_cournot.md),
[`mkt_dominant_fringe()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_dominant_fringe.md),
[`mkt_hhi()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_hhi.md),
[`mkt_passthrough()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_passthrough.md),
[`mkt_sim()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_sim.md),
[`mkt_truth()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_truth.md)

## Examples

``` r
# Illustrative calibration shares (calibration)
s0 <- c(0.47, 0.27, 0.12, 0.04, 0.10)
st <- c(TRUE, TRUE, TRUE, TRUE, FALSE)
mkt_lerner_ab(s0, st, 1 / (1 - 0.42), 3)
#> [1] 0.4492667 0.3999333 0.3629333 0.3432000 0.0000000
mkt_lerner_ab(s0, st, 1 / (1 - 0.42), 3, epsilon_F = Inf)
#> [1] 0.4412787 0.3953445 0.3608939 0.3425202 0.0000000
# Homogeneous limit (test point)
mkt_lerner_ab(c(0.35, 0.25, 0.15, 0.25), c(TRUE, TRUE, TRUE, FALSE), 1.2, Inf, 0.3, 2)
#> [1] 0.2764706 0.2352941 0.1941176 0.0000000
```

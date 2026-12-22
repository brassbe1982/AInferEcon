# Dominant group with a competitive fringe (homogeneous good)

Lerner indices of a strategic group facing market demand
`T = B P^(-epsilon)` and fringe supply `T_F = B_F P^(epsilon_F)` (Landes
and Posner 1981, with a conduct parameter):

## Usage

``` r
mkt_dominant_fringe(s, epsilon, epsilon_F, kappa = 0, s_D = sum(s))
```

## Arguments

- s:

  Shares of the group members (`0 < s <= s_D`).

- epsilon:

  Own-price elasticity of market demand (positive).

- epsilon_F:

  Supply elasticity of the fringe (`>= 0`).

- kappa:

  Conduct parameter in the unit interval.

- s_D:

  Share of the group (`0 < s_D <= 1`); defaults to `sum(s)`.

## Value

A list of class `c("mkt_dominant_fringe", "list")` with `L`, `L_D`,
`residual_elasticity = [epsilon + (1 - s_D) epsilon_F]/s_i`,
`markup = 1/(1 - L)`, `basis = "quality-adjusted quantity"` and the
inputs `s`, `s_D`, `epsilon`, `epsilon_F`, `kappa`. Stops if any
`L_i >= 1` or `L_D >= 1` (no interior optimum).

## Details

`L_i = [s_i + kappa (s_D - s_i)]/[epsilon + (1 - s_D) epsilon_F]`,
`L_D = s_D/[epsilon + (1 - s_D) epsilon_F]`.

`L_D` is the Lerner index of the group if it priced jointly, for every
`kappa`: it equals every `L_i` when `kappa = 1` and is the index of a
single dominant firm with share `s_D`. For `kappa < 1` it is not the
share-weighted mean of the `L_i`. The default `kappa = 0` (Cournot
within the group) matches
[`mkt_lerner_ab()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_lerner_ab.md).

**Share basis.** Shares must be shares of **quality-adjusted quantity**;
with one price they equal revenue shares. Raw token shares across models
of different quality are wrong here. The function cannot check the
basis; the return value records `basis = "quality-adjusted quantity"`.

## References

Landes, W. M. and Posner, R. A. (1981). Market power in antitrust cases.
Harvard Law Review 94(5), 937-996.

## See also

Other mkt:
[`mkt_conduct()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_conduct.md),
[`mkt_cournot()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_cournot.md),
[`mkt_hhi()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_hhi.md),
[`mkt_lerner_ab()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_lerner_ab.md),
[`mkt_passthrough()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_passthrough.md),
[`mkt_sim()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_sim.md),
[`mkt_truth()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_truth.md)

## Examples

``` r
# Test point: shares (0.35, 0.25, 0.15), epsilon = 1.2, epsilon_F = 2
mkt_dominant_fringe(c(0.35, 0.25, 0.15), 1.2, 2)
#> Dominant group with a competitive fringe (homogeneous good)
#>   epsilon = 1.2, epsilon_F = 2, kappa = 0, s_D = 0.75
#>   share basis: quality-adjusted quantity
#>     s         L  markup residual_elasticity
#>  0.35 0.2058824 1.25926             4.85714
#>  0.25 0.1470588 1.17241             6.80000
#>  0.15 0.0882353 1.09677            11.33333
#>   L_D (joint-pricing Lerner index of the group) = 0.441176
mkt_dominant_fringe(c(0.35, 0.25, 0.15), 1.2, 2, kappa = 0.3)$L
#> [1] 0.2764706 0.2352941 0.1941176
```

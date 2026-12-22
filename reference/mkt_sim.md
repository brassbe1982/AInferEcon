# Simulate a dominant group with a fringe (known conduct and fringe elasticity)

Each period is one homogeneous-good market with `N` strategic providers
and a competitive fringe. Draw order (fixed, so that results are
reproducible):
`ratio <- runif(n_periods, fringe_ratio[1], fringe_ratio[2])` (fringe
scale `B_F/B`), then log cost shocks
`matrix(rnorm(n_periods * N, 0, sd_c), n_periods, N)`, then margin
measurement errors
`matrix(rnorm(n_periods * N, 0, sd_e), n_periods, N)`. Costs are
`c_i = c_bar_i exp(lc)`. With
`s_D(P) = 1 - ratio P^(epsilon + epsilon_F)` the price is the root of
`Upsilon(P) = s_D(P) [1 + (N - 1) kappa] - [epsilon + (1 - s_D) epsilon_F] sum_i (1 - c_i/P)`
on `(max c_i, ratio^(-1/(epsilon + epsilon_F)))`, found by
`stats::uniroot(tol = 1e-14)` with the lower end multiplied by
`1 + 1e-10` and the upper end by `1 - 1e-12`. Then `L_i = 1 - c_i/P`,
`s_i = [L_i (epsilon + (1 - s_D) epsilon_F) - kappa s_D]/(1 - kappa)`,
`T = B P^(-epsilon)` and `L_obs = L_i + e`.

## Usage

``` r
mkt_sim(
  n_periods = 200,
  N = 3,
  kappa = 0.3,
  epsilon_F = 2,
  epsilon = 1.2,
  c_bar = c(1, 1.04, 1.08),
  sd_c = 0.02,
  fringe_ratio = c(0.02, 0.12),
  sd_e = 0.01,
  B = 1,
  seed = NULL
)
```

## Arguments

- n_periods:

  Number of periods (markets).

- N:

  Number of strategic providers.

- kappa:

  Conduct parameter, `0 <= kappa < 1`.

- epsilon_F:

  Fringe supply elasticity (`>= 0`).

- epsilon:

  Own-price elasticity of market demand (positive).

- c_bar:

  Baseline marginal costs, length `N`.

- sd_c:

  Standard deviation of log cost shocks.

- fringe_ratio:

  Range `c(lower, upper)` of the fringe scale `B_F/B`.

- sd_e:

  Standard deviation of the margin measurement error.

- B:

  Demand shifter.

- seed:

  Optional seed.

## Value

A data frame of class `c("mkt_sim", "data.frame")` with columns
`period`, `provider`, `P`, `c`, `s`, `s_D`, `T`, `L`, `L_obs`, ordered
by period, then provider. Attribute `truth`: the generating parameters.

## Details

`Upsilon` is strictly decreasing, so each period has at most one root;
the function stops, naming the period, if there is no root or if the
root implies a non-positive share (not an interior equilibrium; possible
only when `kappa > 0`). With the defaults and `seed = 1` the data have
600 rows, `P` in `[1.3134, 1.6057]` and `s_D` in `[0.7057, 0.9060]`
(simulation). The generating values are simulation inputs, not
estimates. With `seed`, the caller's random-number state is restored on
exit.

## See also

Other mkt:
[`mkt_conduct()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_conduct.md),
[`mkt_cournot()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_cournot.md),
[`mkt_dominant_fringe()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_dominant_fringe.md),
[`mkt_hhi()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_hhi.md),
[`mkt_lerner_ab()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_lerner_ab.md),
[`mkt_passthrough()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_passthrough.md),
[`mkt_truth()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_truth.md)

## Examples

``` r
# Simulation with the default generating values (simulation inputs)
d <- mkt_sim(n_periods = 20, seed = 1)
head(d)
#> Simulated dominant group with a fringe (simulation): 6 rows, 20 periods x 3
#>   providers; truth kappa = 0.3, epsilon_F = 2, epsilon = 1.2
#>   period provider        P        c         s       s_D         T         L
#> 1      1        1 1.494031 1.030697 0.3242164 0.8317798 0.6176872 0.3101230
#> 2      1        2 1.494031 1.068648 0.2684622 0.8317798 0.6176872 0.2847214
#> 3      1        3 1.494031 1.088633 0.2391012 0.8317798 0.6176872 0.2713446
#> 4      2        1 1.437726 1.007827 0.3185778 0.8171672 0.6468275 0.2990132
#> 5      2        2 1.437726 1.037864 0.2718496 0.8171672 0.6468275 0.2781212
#> 6      2        3 1.437726 1.066861 0.2267397 0.8171672 0.6468275 0.2579529
#>       L_obs
#> 1 0.3148781
#> 2 0.2792962
#> 3 0.2649872
#> 4 0.2919137
#> 5 0.2901999
#> 6 0.2533364
```

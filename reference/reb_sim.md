# Simulate panels with known rebound and token-Kuznets truth

Simulates the rebound cells (a balanced panel of units and periods,
tokens from the first-order condition of the CES technology of hours and
tokens of
[`tpf_ces()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_ces.md))
and the TKC (tokens Kuznets-curve) cells (staggered adoption, balanced
in time since adoption). Every value produced is a simulation output;
every parameter is a simulation input, not an estimate. The order of the
random draws is fixed. `seed = NULL` leaves the generator alone;
otherwise the seed is set and the caller's generator state is restored
on exit.

## Usage

``` r
reb_sim(
  cell = c("tokens_not_dollars", "double_backfire", "no_backfire", "knife_edge",
    "legacy_ie", "tkc_inverted_u", "tkc_monotone", "tkc_calendar", "tkc_plateau"),
  n_units = 300L,
  n_periods = 20L,
  seed = NULL,
  ...,
  par = NULL
)

reb_truth(sim)
```

## Arguments

- cell:

  The simulated cell.

- n_units:

  Number of units.

- n_periods:

  Number of periods (rebound cells).

- seed:

  Optional seed.

- ...:

  Scales and rates of the simulation (defaults in brackets): `n_prov`
  (4), `g_P` (-0.05), `sd_supply` (0.10), `sd_price` (0.05), `load`
  (0.05), `g_E` (0.04), `sd_gE` (0.02), `sd_E` (0.03), `sd_mu` (0.5),
  `g_B` (0.03), `beta_x` (0.5), `sd_u` (0.3), `sd_common` (0), `A` (1),
  `H` (1); for the TKC cells `x_max` (11), `n_cohorts` (8), `b_max`
  (1.2), `x_0` (`NULL`: the cell's value), `sd_P` (0.05), `sd_Ecal`
  (0.02).

- par:

  Optional named list overriding fields of the cell (for example
  `list(xi = 0.2, x_0 = 1)`).

- sim:

  A `reb_sim` data frame.

## Value

`reb_sim()`: a data frame of class `c("reb_sim", "data.frame")` with the
attribute `truth`. `reb_truth()`: that attribute, a list of class
`reb_truth`. For rebound cells: `cell`, `kind`, `tech`, `a`, `eta`,
`sigma_HT`, `epsilon`, `xi`, `eta_E`, `load_B`, `const_B`, `beta` (true
coefficients on `ln_P`, `ln_E`, `shifter`), `token_backfire`,
`spend_backfire_price`, `spend_backfire_efficiency` (strict
inequalities), `ln_B`, `ln_BY`. For TKC cells: `epsilon`, `xi`, `eta_E`,
`g_age`, `g_cal`, `x_0`, `b_max`, `profile`, `slope_lo`, `slope_hi`,
`extremum`, `inverted_u_in_age`, `path_extremum`, `ln_B`.

## Details

**Rebound cells** (`tokens_not_dollars`, `double_backfire`,
`no_backfire`, `knife_edge`, `legacy_ie`). A unit runs a measure E^xi of
task lines with that CES technology and a product demand
`Y = B_Y P_Y^-eta`; `epsilon` follows from the technology and the
product demand and is not chosen freely: `1/((1 - a) + a/eta)` for
`tech = "cd"` and `sigma_HT` for `tech = "match"`. Then
`ln T = ln B - epsilon ln P + (epsilon + xi - 1) ln E`, with a
transaction price that loads on the demand shock (so least squares is
biased towards zero) and the posted price `price_list` as the
instrument. Periods are numbered 1 to `n_periods`; `g_P` is a growth
rate. Columns: `id`, `time`, `provider`, `tokens`, `price`, `spend`,
`efficiency`, `price_list`, `price_task` (price/efficiency), `shifter`.

**TKC cells** (`tkc_inverted_u`, `tkc_monotone`, `tkc_calendar`,
`tkc_plateau`). Unit i adopts in a cohort period and is observed at ages
0 to `x_max`; use deepens with age and saturates (`b_max`, `x_0`), users
learn (`g_age`) or models improve with calendar time (`g_cal`). The age
profile has an interior maximum if and only if `eta_E * g_age < 0` and
`b_max/x_0 > -eta_E * g_age`; with learning this needs `eta_E < 0` (no
token backfire). Columns: `id`, `time`, `age`, `cohort`, `tokens`,
`price`, `spend`, `efficiency`, `efficiency_cal`. `n_periods` is not
used by these cells.

## See also

Other reb:
[`reb_backfire()`](https://brassbe1982.github.io/AInferEcon/reference/reb_backfire.md),
[`reb_decompose()`](https://brassbe1982.github.io/AInferEcon/reference/reb_decompose.md),
[`reb_elasticities()`](https://brassbe1982.github.io/AInferEcon/reference/reb_elasticities.md),
[`reb_iv()`](https://brassbe1982.github.io/AInferEcon/reference/reb_iv.md),
[`reb_methods`](https://brassbe1982.github.io/AInferEcon/reference/reb_methods.md),
[`reb_twolines()`](https://brassbe1982.github.io/AInferEcon/reference/reb_twolines.md),
[`reb_utest()`](https://brassbe1982.github.io/AInferEcon/reference/reb_utest.md)

## Examples

``` r
s <- reb_sim("tokens_not_dollars", n_units = 20, n_periods = 5, seed = 1)
head(s)
#> <reb_sim> cell tokens_not_dollars: 6 rows (simulation)
#>   id time provider    tokens    price     spend efficiency price_list
#> 1  1    1        1 0.5545566 1.936332 1.0738054   1.112816   1.979725
#> 2  1    2        1 1.5261017 2.141054 3.2674662   1.165111   2.088507
#> 3  1    3        1 1.2728392 1.824582 2.3224001   1.263987   1.822336
#> 4  1    4        1 1.8245772 1.654111 3.0180537   1.320344   1.754390
#> 5  1    5        1 1.8503456 1.395777 2.5826706   1.394538   1.300373
#> 6  2    1        4 0.6579314 1.073810 0.7064936   1.010267   1.083516
#>   price_task    shifter
#> 1   1.740029 -0.5425200
#> 2   1.837640  1.2078678
#> 3   1.443514  1.1604026
#> 4   1.252788  0.7002136
#> 5   1.000889  1.5868335
#> 6   1.062897  0.5584864
reb_truth(s)
#> <reb_truth> cell tokens_not_dollars (panel; simulation inputs)
#>   tech: match
#>   a: 0.5
#>   eta: 0.8
#>   sigma_HT: 0.8
#>   epsilon: 0.8
#>   xi: 0.5
#>   eta_E: 0.3
#>   load_B: 1
#>   const_B: -0.5545177
#>   token_backfire: TRUE
#>   spend_backfire_price: FALSE
#>   spend_backfire_efficiency: TRUE
#>   beta: ln_P = -0.8, ln_E =  0.3, shifter =  0.5
k <- reb_sim("tkc_plateau", n_units = 10, seed = 1)
reb_truth(k)$profile
#>  [1] 0.000000 1.037598 1.178021 1.197025 1.199597 1.199946 1.199993 1.199999
#>  [9] 1.200000 1.200000 1.200000 1.200000
```

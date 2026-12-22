# Generating values, benchmark and claims of the market-structure layer

Returns the generating values of
[`mkt_sim()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_sim.md),
the teaching benchmark of
[`mkt_cournot()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_cournot.md),
the calibration values used in the tests, and the known-false claims
that no output of this layer may reproduce.

## Usage

``` r
mkt_truth()
```

## Value

A list of class `c("mkt_truth", "list")` with elements

- `sim`: default generating values of
  [`mkt_sim()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_sim.md)
  (simulation inputs): `kappa = 0.3`, `epsilon_F = 2`, `epsilon = 1.2`,
  `c_bar`, `sd_c`, `fringe_ratio`, `sd_e`, `n_periods`, `N`, `B`;

- `benchmark`: the linear benchmark at `d0 = 5`, `d1 = 0.4`, `c = 0.5`,
  `N = 4` with `P = 1.4`, `T = 9`, `L = 0.643`, `DWL_share = 0.04`
  (calibration output of a teaching benchmark; not a market price) and
  the full row in `outputs`;

- `calibration`: HHI values on both bases and three fringe treatments,
  the ratio of the two indices, and the Lerner rows with `epsilon_F = 0`
  (manifest) and `epsilon_F = Inf` (robustness case), with their
  revenue-weighted means and implied marginal costs (calibration);

- `not_reproduced`: a data frame with columns `claim`, `source` and
  `what_the_formulas_give`.

## See also

Other mkt:
[`mkt_conduct()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_conduct.md),
[`mkt_cournot()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_cournot.md),
[`mkt_dominant_fringe()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_dominant_fringe.md),
[`mkt_hhi()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_hhi.md),
[`mkt_lerner_ab()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_lerner_ab.md),
[`mkt_passthrough()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_passthrough.md),
[`mkt_sim()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_sim.md)

## Examples

``` r
tr <- mkt_truth()
tr$sim$kappa
#> [1] 0.3
tr$not_reproduced$claim
#> [1] "The market has N = 4 symmetric providers."                  
#> [2] "The equilibrium token price is P* = $1.40."                 
#> [3] "Market power plus compute scarcity costs 26-31% of welfare."
#> [4] "The Cournot loss is 18%."                                   
```

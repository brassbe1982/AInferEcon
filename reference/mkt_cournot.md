# Symmetric Cournot benchmark (teaching only)

Closed-form symmetric Cournot equilibrium with linear inverse demand
`P = d0 - d1 T` or iso-elastic demand `T = B P^(-epsilon)`. The result
is a **teaching benchmark**, not a description of the market for tokens:
the calibration has four asymmetric strategic providers and an
open-weight fringe. Its price is a calibration output at arbitrary
demand parameters, never a price of tokens.

## Usage

``` r
mkt_cournot(
  d0,
  d1,
  c,
  N,
  demand = c("linear", "isoelastic"),
  epsilon = NULL,
  B = 1
)
```

## Arguments

- d0, d1:

  Intercept and slope of the linear inverse demand (`d1 > 0`, `d0 > c`).
  Leave missing for iso-elastic demand.

- c:

  Marginal cost, a scalar (`c >= 0`; `c > 0` for iso-elastic demand).

- N:

  Number of symmetric providers: whole numbers `>= 1`; a vector gives
  one row per value.

- demand:

  `"linear"` (default) or `"isoelastic"`.

- epsilon:

  Own-price elasticity of iso-elastic demand (positive). Must be `NULL`
  for linear demand.

- B:

  Demand shifter of iso-elastic demand, `T = B P^(-epsilon)`.

## Value

A data frame of class `c("mkt_cournot", "data.frame")`, one row per `N`,
with columns `N`, `P`, `T` (market tokens), `T_i`, `L` (Lerner index),
`epsilon` (point elasticity at `P`, positive), `profit_i`, `DWL`, `W_FB`
and `DWL_share`. Attributes `demand` and
`status = "teaching benchmark"`. Engine columns map as `Q -> T`,
`q_i -> T_i`, `lerner -> L`, `elasticity -> -epsilon`.

## Details

Linear demand: `P = (d0 + N c)/(N + 1)`, `T = N (d0 - c)/[d1 (N + 1)]`,
`L = (d0 - c)/(d0 + N c) = 1/(N epsilon)` with the point elasticity
`epsilon = P/(d1 T)` (reported as a positive number; the engine and the
manifest store it with a negative sign), and `DWL/W_FB = 1/(N + 1)^2`.
These are the formulas of the engine's `cournot_linear()`. A linear
demand has point elasticity `epsilon` at the Cournot price if and only
if `c/d0 = (N epsilon - 1)/[N (1 + epsilon)]` (the condition for
recalibrating `c/d0`).

Iso-elastic demand: `L = 1/(N epsilon)`, `P = c/(1 - L)` (needs
`N epsilon > 1`) and, for `epsilon > 1`,
`DWL/W_FB = 1 - m^(-epsilon) (epsilon m - epsilon + 1)` with `m = P/c`.
For `epsilon <= 1` first-best surplus is infinite, so the welfare
columns are `NA` with a warning.

At the illustrative values `d0 = 5`, `d1 = 0.4`, `c = 0.5`, `N = 4`
(calibration) the benchmark gives `P = 1.4`, `L = 0.643` and a loss
share of 4 percent (calibration outputs). A "Cournot loss of 18 percent"
is not produced by this formula at these values.

## See also

Other mkt:
[`mkt_conduct()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_conduct.md),
[`mkt_dominant_fringe()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_dominant_fringe.md),
[`mkt_hhi()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_hhi.md),
[`mkt_lerner_ab()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_lerner_ab.md),
[`mkt_passthrough()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_passthrough.md),
[`mkt_sim()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_sim.md),
[`mkt_truth()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_truth.md)

## Examples

``` r
# Teaching benchmark at illustrative values (calibration)
mkt_cournot(5, 0.4, 0.5, 1:5)
#> Symmetric Cournot benchmark (linear demand): teaching benchmark; its outputs are
#>   calibration outputs, not market prices.
#>   N     P      T    T_i         L   epsilon  profit_i      DWL    W_FB
#> 1 1 2.750 5.6250 5.6250 0.8181818 1.2222222 12.656250 6.328125 25.3125
#> 2 2 2.000 7.5000 3.7500 0.7500000 0.6666667  5.625000 2.812500 25.3125
#> 3 3 1.625 8.4375 2.8125 0.6923077 0.4814815  3.164062 1.582031 25.3125
#> 4 4 1.400 9.0000 2.2500 0.6428571 0.3888889  2.025000 1.012500 25.3125
#> 5 5 1.250 9.3750 1.8750 0.6000000 0.3333333  1.406250 0.703125 25.3125
#>    DWL_share
#> 1 0.25000000
#> 2 0.11111111
#> 3 0.06250000
#> 4 0.04000000
#> 5 0.02777778
# Iso-elastic benchmark (test point)
mkt_cournot(c = 1, N = 4, epsilon = 1.2, demand = "isoelastic")
#> Symmetric Cournot benchmark (isoelastic demand): teaching benchmark; its outputs
#>   are calibration outputs, not market prices.
#>   N        P         T       T_i         L epsilon   profit_i      DWL W_FB
#> 1 4 1.263158 0.7555285 0.1888821 0.2083333     1.2 0.04970582 0.029418    5
#>     DWL_share
#> 1 0.005883599
```

# Scarcity premium: log premium of the engine, or the linear benchmark

Two of the three definitions of the scarcity premium (the third, the
latency premium under rigid prices, is
[`cap_fullprice()`](https://brassbe1982.github.io/AInferEcon/reference/cap_fullprice.md)).
They must not be mixed:

## Usage

``` r
cap_scarcity(
  model = c("premium", "linear"),
  P = NULL,
  P_U = NULL,
  shortfall = NULL,
  d0 = NULL,
  d1 = NULL,
  c = NULL,
  N = NULL
)

# S3 method for class 'cap_scarcity'
print(x, ...)
```

## Arguments

- model:

  `"premium"` or `"linear"`.

- P, P_U:

  Prices and unconstrained prices (`"premium"`), `> 0`, same length.

- shortfall:

  Capacity shortfall as a share of the Cournot output,
  `0 <= shortfall < 1` (`"linear"`).

- d0, d1, c, N:

  Linear inverse demand `P = d0 - d1 T`, marginal cost and number of
  providers (`"linear"`): `d1 > 0`, `d0 > c >= 0`, `N >= 1`.

- x:

  An object of class `cap_scarcity`.

- ...:

  Ignored.

## Value

For `"premium"`, the numeric vector `log(P/P_U)`. For `"linear"`, an
object of class `c("cap_scarcity", "list")` with `dT`, `Psi`, `dW`,
`dW_share` (share of first-best welfare), `P_K = P* + Psi` (the price
that clears the reduced output) and `inv_elasticity = d1 T*/P*`.

## Details

- `"premium"`: the log premium `ln(P/P_U)` of the general equilibrium
  engine, a rent to providers under flexible prices (column
  `scarcity_premium` of
  [`ge_path()`](https://brassbe1982.github.io/AInferEcon/reference/ge_path.md)).

- `"linear"`: the flexible-price linear benchmark of the original
  engine. The shortfall is a share of the Cournot output `T*` of
  `mkt_cournot(d0, d1, c, N)`, `dT = shortfall T*`; the premium is
  `Psi = d1 dT`, a rent; the welfare loss is
  `dW = dT (P* - c) + d1 dT^2/2`, the surplus forgone on the units
  between `T* - dT` and `T*`.

Both describe the flexible-price regime, which the data reject for
closed models. The linear benchmark is a teaching benchmark.

## See also

Other cap:
[`cap_capacity()`](https://brassbe1982.github.io/AInferEcon/reference/cap_capacity.md),
[`cap_fullprice()`](https://brassbe1982.github.io/AInferEcon/reference/cap_fullprice.md),
[`cap_latency()`](https://brassbe1982.github.io/AInferEcon/reference/cap_latency.md),
[`cap_serving_cost()`](https://brassbe1982.github.io/AInferEcon/reference/cap_serving_cost.md)

## Examples

``` r
cap_scarcity("premium", P = c(7.5, 0.6), P_U = c(6, 0.6))
#> [1] 0.2231436 0.0000000
## Calibration output of the teaching benchmark
cap_scarcity("linear", shortfall = 0.10, d0 = 5, d1 = 0.4, c = 0.5, N = 4)
#> Scarcity premium, flexible-price linear benchmark (teaching only)
#>             dT            Psi             dW       dW_share            P_K 
#>       0.900000       0.360000       0.972000       0.038400       1.760000 
#> inv_elasticity 
#>       2.571429 
```

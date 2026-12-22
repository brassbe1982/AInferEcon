# Token capacity of a compute stock

Token throughput of a stock of accelerators, `T = chi * u * K_c`. In the
general equilibrium engine capacity is `chi * K_c` (utilisation one) and
`K_c` is measured in units of quarter-0 token capacity, so that
`chi_0 = 1`.

## Usage

``` r
cap_capacity(K_c, chi, u = 1)
```

## Arguments

- K_c:

  Compute capital (accelerators, or units of quarter-0 capacity),
  `K_c >= 0`.

- chi:

  Tokens per accelerator-hour (or relative to quarter 0), `chi > 0`.

- u:

  Utilisation in `[0, 1]`. Default 1.

## Value

Numeric vector `chi * u * K_c` (recycled to a common length).

## See also

Other cap:
[`cap_fullprice()`](https://brassbe1982.github.io/AInferEcon/reference/cap_fullprice.md),
[`cap_latency()`](https://brassbe1982.github.io/AInferEcon/reference/cap_latency.md),
[`cap_scarcity()`](https://brassbe1982.github.io/AInferEcon/reference/cap_scarcity.md),
[`cap_serving_cost()`](https://brassbe1982.github.io/AInferEcon/reference/cap_serving_cost.md)

## Examples

``` r
cap_capacity(K_c = 1000, chi = 6, u = 0.8)   # test value: 4800
#> [1] 4800
```

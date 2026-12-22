# Delay function of utilisation

Default delay per million tokens, `ell(u) = ell0/(1 - u)`, and its
derivative `ell0/(1 - u)^2`. Any increasing function with
`ell(u) -> Inf` as `u -> 1` can replace it in
[`cap_fullprice()`](https://brassbe1982.github.io/AInferEcon/reference/cap_fullprice.md).

## Usage

``` r
cap_latency(u, ell0 = 1, deriv = FALSE)
```

## Arguments

- u:

  Utilisation, `0 <= u < 1`.

- ell0:

  Delay at zero utilisation, `> 0`. Default 1.

- deriv:

  If `TRUE`, return `ell'(u)` instead of `ell(u)`.

## Value

Numeric vector.

## See also

Other cap:
[`cap_capacity()`](https://brassbe1982.github.io/AInferEcon/reference/cap_capacity.md),
[`cap_fullprice()`](https://brassbe1982.github.io/AInferEcon/reference/cap_fullprice.md),
[`cap_scarcity()`](https://brassbe1982.github.io/AInferEcon/reference/cap_scarcity.md),
[`cap_serving_cost()`](https://brassbe1982.github.io/AInferEcon/reference/cap_serving_cost.md)

## Examples

``` r
cap_latency(0.5, 0.2)                 # 0.4
#> [1] 0.4
cap_latency(0.5, 0.2, deriv = TRUE)   # 0.8
#> [1] 0.8
```

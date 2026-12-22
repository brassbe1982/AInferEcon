# Capacity cost of serving input and output tokens

A request with `T_in` input and `T_out` output tokens needs
`T_in/chi_in + T_out/chi_out` accelerator-hours: prefill is bound by
compute and decode by memory bandwidth. At rental price `R_c` per
accelerator-hour and utilisation `u`,
`cost = (T_in/chi_in + T_out/chi_out) R_c / u`.

## Usage

``` r
cap_serving_cost(T_in, T_out, chi_in, chi_out, R_c, u = 1)

# S3 method for class 'cap_serving_cost'
print(x, ...)
```

## Arguments

- T_in, T_out:

  Input and output tokens, `>= 0`.

- chi_in, chi_out:

  Input and output tokens per accelerator-hour, `> 0`, in the same token
  unit as `T_in` and `T_out`.

- R_c:

  Rental price of one accelerator-hour, `> 0`.

- u:

  Utilisation in `(0, 1]`. Default 1.

- x:

  An object of class `cap_serving_cost`.

- ...:

  Ignored.

## Value

An object of class `c("cap_serving_cost", "list")` with `hours`, `cost`,
`cost_in = R_c/(u chi_in)` and `cost_out = R_c/(u chi_out)` (cost per
token unit), and `ratio = chi_in/chi_out = cost_out/cost_in`.

## Details

Posted output prices are about five times input prices (data, grade P).
The function does not assume that this ratio equals `chi_in/chi_out`;
`ratio` reports the cost ratio only.

## See also

Other cap:
[`cap_capacity()`](https://brassbe1982.github.io/AInferEcon/reference/cap_capacity.md),
[`cap_fullprice()`](https://brassbe1982.github.io/AInferEcon/reference/cap_fullprice.md),
[`cap_latency()`](https://brassbe1982.github.io/AInferEcon/reference/cap_latency.md),
[`cap_scarcity()`](https://brassbe1982.github.io/AInferEcon/reference/cap_scarcity.md)

## Examples

``` r
## Test values (arbitrary values, not data)
cap_serving_cost(T_in = 2, T_out = 0.5, chi_in = 30, chi_out = 6,
                 R_c = 3, u = 0.8)
#> Capacity cost of serving tokens (cap_serving_cost)
#>   accelerator-hours 0.15; cost 0.5625
#>   cost per input token 0.125, per output token 0.625 (ratio 5)
```

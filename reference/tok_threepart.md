# Three-part tariff

A subscription with a fee (USD per period), a token allowance and an
overage price (USD per 10^6 tokens): `Bill(T) = fee` for
`T <= allowance` and `fee + overage * (T - allowance) / 10^6` above it
(`Inf` when `overage = Inf`, a hard cap). The marginal price is 0 below
the allowance and `overage` from it on (right derivative); the average
price `10^6 * Bill / T` is not a marginal price. Special cases:
pay-per-token at price `P` is `(0, 0, P)`; a two-part tariff is
`(fee, 0, overage)`; a flat rate is `(fee, Inf, .)`; a hard cap is
`(fee, allowance, Inf)`. `allowance = NA` (unknown, as for every real
plan today) gives `bill = fee` and `marginal = NA`, with a note.

## Usage

``` r
tok_threepart(
  fee,
  allowance = Inf,
  overage = Inf,
  T = NULL,
  name = NULL,
  period = "month"
)
```

## Arguments

- fee:

  Fee per period in USD, \>= 0.

- allowance:

  Allowance in tokens per period, \>= 0; `Inf` (flat rate) and `NA`
  (unknown) allowed.

- overage:

  Overage price in USD per 10^6 tokens, \>= 0; `Inf` (hard cap) allowed;
  `NA` allowed only when `allowance` is `NA`.

- T:

  `NULL` or a numeric vector of usage levels (tokens per period).

- name:

  Optional plan name.

- period:

  Label of the period (does not enter any formula).

## Value

An object of class `tok_threepart`: a list with `fee`, `allowance`,
`overage`, `name`, `period`, `note` and, if `T` is given, `bill` (a data
frame with `T`, `bill`, `feasible`, `marginal`, `average`).

## See also

Other tok:
[`tok-methods`](https://brassbe1982.github.io/AInferEcon/reference/tok-methods.md),
[`tok_batch_saving()`](https://brassbe1982.github.io/AInferEcon/reference/tok_batch_saving.md),
[`tok_bill()`](https://brassbe1982.github.io/AInferEcon/reference/tok_bill.md),
[`tok_cache_breakeven()`](https://brassbe1982.github.io/AInferEcon/reference/tok_cache_breakeven.md),
[`tok_drift()`](https://brassbe1982.github.io/AInferEcon/reference/tok_drift.md),
[`tok_effective_price()`](https://brassbe1982.github.io/AInferEcon/reference/tok_effective_price.md),
[`tok_menu()`](https://brassbe1982.github.io/AInferEcon/reference/tok_menu.md),
[`tok_price()`](https://brassbe1982.github.io/AInferEcon/reference/tok_price.md),
[`tok_sim()`](https://brassbe1982.github.io/AInferEcon/reference/tok_sim.md),
[`tok_subscription_breakeven()`](https://brassbe1982.github.io/AInferEcon/reference/tok_subscription_breakeven.md),
[`tok_truth()`](https://brassbe1982.github.io/AInferEcon/reference/tok_truth.md)

## Examples

``` r
# Synthetic plan (calibration, not data).
tok_threepart(100, 2e7, 8, T = c(1e7, 2e7, 2.5e7))
#> <tok_threepart>  
#>   fee: 100 USD per month | allowance: 2e+07 tokens | overage: 8 USD per 10^6
#>     tokens
#>        T bill feasible marginal average
#>  1.0e+07  100     TRUE        0    10.0
#>  2.0e+07  100     TRUE        8     5.0
#>  2.5e+07  140     TRUE        8     5.6
tok_threepart(100, 2e7, Inf, T = c(2e7, 2.5e7))
#> <tok_threepart>  
#>   fee: 100 USD per month | allowance: 2e+07 tokens | overage: Inf USD per 10^6
#>     tokens
#>        T bill feasible marginal average
#>  2.0e+07  100     TRUE      Inf       5
#>  2.5e+07  Inf    FALSE      Inf     Inf
```

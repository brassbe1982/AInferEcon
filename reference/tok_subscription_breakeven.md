# Break-even of a subscription against pay-per-token

Compares a three-part tariff with pay-per-token at effective price `P`
(USD per 10^6 tokens, at the buyer's own mix). With
`A = allowance / 10^6`, the subscription is strictly cheaper on the
interval `(T_lo, T_hi)` (tokens). Cases: "interval" (`fee < P * A`, `A`
finite, `overage > P`; with `overage = Inf` the upper end is the
allowance and is included, `hi_inclusive = TRUE`); "above"
(`fee < P * A` and `overage <= P` or `A = Inf`); "above_allowance"
(`fee >= P * A`, `overage < P`); "never" (`fee >= P * A`,
`overage >= P`); "allowance_unknown" (`allowance` is `NA`:
`T_lo = 10^6 * fee / P`, `T_hi = NA`).

## Usage

``` r
tok_subscription_breakeven(plan, P, T = NULL)
```

## Arguments

- plan:

  A `tok_threepart` object.

- P:

  Effective pay-per-token price, USD per 10^6 tokens, \> 0.

- T:

  `NULL` or a numeric vector of usage levels (tokens) at which to
  compare the two bills.

## Value

An object of class `tok_breakeven`: a list with `case`, `T_lo`, `T_hi`,
`hi_inclusive`, `within_allowance`, `plan`, `P` and, if `T` is given,
`T`, `cheaper` (plan bill strictly below the metered bill) and `saving`
(metered bill minus plan bill, USD).

## Details

`within_allowance` is `T_lo < allowance` (strict): `TRUE` in the cases
"interval" and "above", `FALSE` in "above_allowance", `NA` in "never"
and "allowance_unknown". Real plans publish no token allowance: for them
only the fee and `T_lo` (case "allowance_unknown") may be shown, and the
result holds only if `T_lo` does not exceed the true allowance.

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
[`tok_threepart()`](https://brassbe1982.github.io/AInferEcon/reference/tok_threepart.md),
[`tok_truth()`](https://brassbe1982.github.io/AInferEcon/reference/tok_truth.md)

## Examples

``` r
# Synthetic plans and price (calibration, not data).
tok_subscription_breakeven(tok_threepart(20, 1e7, 6), P = 4)
#> <tok_breakeven> case: interval | P: 4 USD per 10^6 tokens
#>   subscription strictly cheaper for T in (5e+06, 2e+07) tokens
#>   within_allowance: TRUE 
tok_subscription_breakeven(tok_threepart(20, allowance = NA), P = 4)
#> <tok_breakeven> case: allowance_unknown | P: 4 USD per 10^6 tokens
#>   subscription strictly cheaper for T > 5e+06 tokens (upper end unknown)
#>   within_allowance: NA 
#>   The allowance is unknown: T_lo holds only if it does not exceed the true
#>     allowance; show the fee and T_lo only.
```

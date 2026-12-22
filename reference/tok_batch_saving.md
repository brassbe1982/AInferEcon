# Saving from the batch tier

`saving = Bill_standard - Bill_batch` for the requests marked
`batchable` or, for aggregated usage, for the share `share` of the token
cost. With a numeric `batch`, `saving = (1 - batch) * c_b`, where `c_b`
is the standard-tier token cost of the batchable requests (or `share`
times the total token cost). With a posted batch row (a `tok_price` of
tier "batch" or "flex"), the batch bill is computed with that row, so
non-uniform batch pricing needs no assumption. Fees are excluded (an
assumption); the value of the delay is not modelled.

## Usage

``` r
tok_batch_saving(T, price, batch, batchable = NULL, share = 1)
```

## Arguments

- T:

  Requests, as in
  [`tok_bill()`](https://brassbe1982.github.io/AInferEcon/reference/tok_bill.md).

- price:

  A standard-tier `tok_price` object or a named price vector.

- batch:

  Required (no default): the batch multiplier in (0, 1\], or a
  `tok_price` object of tier "batch" or "flex".

- batchable:

  `NULL` (all requests) or a logical vector, or a vector of row indices,
  marking the batchable requests.

- share:

  Share of the token cost that is batchable (between 0 and 1), for
  aggregated usage; not used together with `batchable`.

## Value

An object of class `tok_batch`: a list with `saving` (USD),
`share_of_cost` (`saving / c_total`), `bill_standard` (= `c_total`),
`bill_batch`, `c_b`, `c_total`, `batch` (the multiplier or "posted
row"), `batchable` and `share`.

## See also

Other tok:
[`tok-methods`](https://brassbe1982.github.io/AInferEcon/reference/tok-methods.md),
[`tok_bill()`](https://brassbe1982.github.io/AInferEcon/reference/tok_bill.md),
[`tok_cache_breakeven()`](https://brassbe1982.github.io/AInferEcon/reference/tok_cache_breakeven.md),
[`tok_drift()`](https://brassbe1982.github.io/AInferEcon/reference/tok_drift.md),
[`tok_effective_price()`](https://brassbe1982.github.io/AInferEcon/reference/tok_effective_price.md),
[`tok_menu()`](https://brassbe1982.github.io/AInferEcon/reference/tok_menu.md),
[`tok_price()`](https://brassbe1982.github.io/AInferEcon/reference/tok_price.md),
[`tok_sim()`](https://brassbe1982.github.io/AInferEcon/reference/tok_sim.md),
[`tok_subscription_breakeven()`](https://brassbe1982.github.io/AInferEcon/reference/tok_subscription_breakeven.md),
[`tok_threepart()`](https://brassbe1982.github.io/AInferEcon/reference/tok_threepart.md),
[`tok_truth()`](https://brassbe1982.github.io/AInferEcon/reference/tok_truth.md)

## Examples

``` r
# Illustrative prices, quantities and multiplier (calibration, not data).
pr <- tok_price(p = c(`in` = 3, out = 15))
tok_batch_saving(c(`in` = 1e6, out = 2e5), pr, batch = 0.5)
#> <tok_batch> batch: 0.5 
#>   standard bill: 6 | batch bill: 3 | saving: 3 USD ( 0.5 of the token cost; fees
#>     excluded)
tok_batch_saving(c(`in` = 1e6, out = 2e5), pr, batch = 0.5, share = 0.3)
#> <tok_batch> batch: 0.5 
#>   standard bill: 6 | batch bill: 5.1 | saving: 0.9 USD ( 0.15 of the token cost;
#>     fees excluded)
```

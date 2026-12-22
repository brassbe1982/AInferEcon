# Bill of a set of requests

Computes the bill identity
`Bill = m * sum_i sum_k p(i)_k * T_ki / 10^6 + sum(fees)`, with
`m = batch * region * fast * drift`, and the effective prices
`P = 10^6 * Bill / T` (fees included) and `P_tok` (fees excluded), where
`T` is the total number of tokens. Each row of `T` is one request (one
API call); a request whose prompt size `T_in + T_cw + T_cr` exceeds
`price$long$threshold` is charged at the upper-band prices (request
rule, an assumption), so aggregated quantities must not be passed with a
`long` rule unless the aggregate is one request.

## Usage

``` r
tok_bill(
  T,
  price,
  batch = 1,
  region = 1,
  fast = 1,
  drift = 1,
  fees = 0,
  by_request = FALSE
)
```

## Arguments

- T:

  Named numeric vector (one request) or matrix or data frame with
  columns among `in`, `out`, `cw`, `cr` (one row per request); missing
  columns are 0 and other columns are ignored. Tokens, finite, \>= 0.

- price:

  A `tok_price` object or a named numeric price vector.

- batch:

  Batch-tier multiplier in (0, 1\].

- region:

  Regional multiplier, \> 0.

- fast:

  Fast- or priority-tier multiplier, \>= 1.

- drift:

  Tokenizer drift factor `m_tok`, \> 0.

- fees:

  Numeric vector of fees in USD, \>= 0; all elements are summed and the
  names are kept for printing.

- by_request:

  Logical: return a data frame with one row per request.

## Value

An object of class `tok_bill`: a list with `bill`, `token_cost`, `fees`
(sum), `fee_items` (the fees as given), `by_type` (USD by token type,
multipliers included), `tokens` (by type), `T` (total tokens), `P`,
`P_tok` (`NA` when `T = 0`), `m` (named: `batch`, `region`, `fast`,
`drift`, `total`), `n_requests`, `n_long`, `by_request` (data frame or
`NULL`), `price` and `call`.

## Details

A positive quantity of a type whose price is `NA` is an error; a zero
quantity costs zero. Applying `batch` or `fast` to a price that is
already of a non-standard tier, or `region` to a regional price, is an
error (double counting), as is `batch < 1` with `fast > 1` (the batch
and fast tiers are taken to be mutually exclusive). Fees are added and
not scaled by `m` (an assumption). Use `drift != 1` only when `T` is
counted with the reference tokenizer.

## See also

Other tok:
[`tok-methods`](https://brassbe1982.github.io/AInferEcon/reference/tok-methods.md),
[`tok_batch_saving()`](https://brassbe1982.github.io/AInferEcon/reference/tok_batch_saving.md),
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
# Illustrative prices and quantities (calibration, not data).
pr <- tok_price(p = c(`in` = 3, out = 15, cw = 3.75, cr = 0.3))
b <- tok_bill(c(`in` = 2e5, out = 5e4, cw = 1e5, cr = 9e5), pr)
b
#> <tok_bill> 1 request(s), 1,250,000 tokens
#>   cost by type (USD): in 0.6 | out 0.75 | cw 0.375 | cr 0.27 
#>   token cost: 1.995 | fees: 0 | bill: 1.995 USD
#>   P: 1.596 | P_tok: 1.596 USD per 10^6 tokens | m: 1 
summary(b)
#> Bill by token type (USD; multipliers included, fees excluded)
#>  type tokens share  cost cost_share
#>    in  2e+05  0.16 0.600   0.300752
#>   out  5e+04  0.04 0.750   0.375940
#>    cw  1e+05  0.08 0.375   0.187970
#>    cr  9e+05  0.72 0.270   0.135338
#> fees: 0 | bill: 1.995 | P: 1.596 | P_tok: 1.596 
tok_bill(c(`in` = 2e5, out = 5e4), pr, batch = 0.5, fees = c(search = 0.1))
#> <tok_bill> 1 request(s), 250,000 tokens
#>   cost by type (USD): in 0.3 | out 0.375 | cw 0 | cr 0 
#>   token cost: 0.675 | fees: 0.1 | bill: 0.775 USD
#>   P: 3.1 | P_tok: 2.7 USD per 10^6 tokens | m: 0.5 
```

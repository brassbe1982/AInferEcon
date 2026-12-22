# Effective price at a usage mix

Computes `P = m * sum_k p_k * (T_k / T) + fee_per_M`, in USD per 10^6
tokens, at the shares of `mix`. An effective price exists only for a
stated mix, so `mix` has no default. A share \> 0 on a type with an `NA`
price gives `NA` with a warning. When `price` is a schedule data frame
(columns `p_in`, `p_out`, `p_cw`, `p_cr`), one value is returned per row
and the band structure is ignored. A subscription (`tok_threepart`) is
refused: its average price is not a marginal price. For one band,
`tok_effective_price(price, mix = T)` equals `tok_bill(T, price)$P_tok`.

## Usage

``` r
tok_effective_price(
  price,
  mix,
  batch = 1,
  region = 1,
  fast = 1,
  drift = 1,
  fee_per_M = 0,
  prompt_size = NULL
)
```

## Arguments

- price:

  A `tok_price` object, a named numeric price vector, or a data frame
  with the price columns of `token_prices`.

- mix:

  Named numeric vector over `in`, `out`, `cw`, `cr`, \>= 0, with a
  positive sum; normalised to shares.

- batch, region, fast, drift:

  Multipliers, as in
  [`tok_bill()`](https://brassbe1982.github.io/AInferEcon/reference/tok_bill.md).

- fee_per_M:

  Fees per 10^6 tokens (USD), \>= 0.

- prompt_size:

  `NULL` or the prompt size of a request (tokens); if it exceeds
  `price$long$threshold` the upper-band prices are used.

## Value

A numeric scalar, or a numeric vector with one value per row when
`price` is a data frame.

## Details

A "blend" here means only a reference input:output mix for the price of
one model; the result is never a unit value across models.

## See also

Other tok:
[`tok-methods`](https://brassbe1982.github.io/AInferEcon/reference/tok-methods.md),
[`tok_batch_saving()`](https://brassbe1982.github.io/AInferEcon/reference/tok_batch_saving.md),
[`tok_bill()`](https://brassbe1982.github.io/AInferEcon/reference/tok_bill.md),
[`tok_cache_breakeven()`](https://brassbe1982.github.io/AInferEcon/reference/tok_cache_breakeven.md),
[`tok_drift()`](https://brassbe1982.github.io/AInferEcon/reference/tok_drift.md),
[`tok_menu()`](https://brassbe1982.github.io/AInferEcon/reference/tok_menu.md),
[`tok_price()`](https://brassbe1982.github.io/AInferEcon/reference/tok_price.md),
[`tok_sim()`](https://brassbe1982.github.io/AInferEcon/reference/tok_sim.md),
[`tok_subscription_breakeven()`](https://brassbe1982.github.io/AInferEcon/reference/tok_subscription_breakeven.md),
[`tok_threepart()`](https://brassbe1982.github.io/AInferEcon/reference/tok_threepart.md),
[`tok_truth()`](https://brassbe1982.github.io/AInferEcon/reference/tok_truth.md)

## Examples

``` r
# Illustrative prices and mixes (calibration, not data).
pr <- tok_price(p = c(`in` = 3, out = 15, cw = 3.75, cr = 0.3))
tok_effective_price(pr, mix = c(`in` = 0.75, out = 0.25))
#> [1] 6
tok_effective_price(pr, mix = c(`in` = 0.1, out = 0.1, cw = 0.1, cr = 0.7))
#> [1] 2.385
```

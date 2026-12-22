# Token price vector

Builds a validated price vector `p = (p_in, p_out, p_cw, p_cr)` in USD
per 10^6 tokens, in one of three ways; exactly one must be used: a named
vector (`p`), a list price with cache multipliers (`p_in`, `p_out`,
`cw_mult`, `cr_mult`), or a lookup in a schedule with the 26-column
`token_prices` schema (`schedule`). A model's price is a vector of four
numbers: a scalar or unnamed price is refused. The package contains no
provider price; real prices enter through `schedule` or the arguments.

## Usage

``` r
tok_price(
  p = NULL,
  p_in = NULL,
  p_out = NULL,
  cw_mult = NULL,
  cr_mult = NULL,
  long = NULL,
  tier = "standard",
  region = "global",
  cache_ttl = NULL,
  label = NULL,
  schedule = NULL,
  provider = NULL,
  model = NULL,
  date = NULL
)
```

## Arguments

- p:

  Named numeric vector with names among `in`, `out`, `cw`, `cr`,
  including `in` and `out`; missing `cw`, `cr` become `NA`. `p_in` and
  `p_out` must be finite and \> 0; `p_cw` and `p_cr` `NA` or \>= 0.

- p_in, p_out:

  List prices of input and output tokens (USD per 10^6 tokens), used
  with `cw_mult` and `cr_mult`.

- cw_mult, cr_mult:

  Cache-write and cache-read multipliers of `p_in`; `NULL` gives an `NA`
  price.

- long:

  `NULL` or `list(threshold = , factor = )`: `threshold` is the largest
  prompt size (tokens) charged at base prices; `factor` is a positive
  number or a named vector over the four types. Sets
  `long$p = factor * p`. Not used with `schedule`.

- tier:

  Service tier: one of "standard", "batch", "flex", "priority", "fast".
  In the first two modes it records what the prices already include; in
  a lookup it filters rows.

- region:

  Data region ("global" or a region code), with the same two roles as
  `tier`.

- cache_ttl:

  `NULL` (not chosen: in a lookup the shortest lifetime is used, with a
  message) or a cache lifetime in minutes.

- label:

  Optional character label.

- schedule:

  A data frame with the `token_prices` schema.

- provider, model:

  Provider and model name (or `model_id`) to look up; in the first two
  modes they are stored as labels.

- date:

  Date of the lookup; default the latest `snapshot_date` of `schedule`.

## Value

An object of class `tok_price`: a list with `p` (named numeric of length
4, order `in`, `out`, `cw`, `cr`), `long` (`NULL` or
`list(threshold, p)`), `tier`, `region`, `cache_ttl`, `provider`,
`model`, `model_id`, `date`, `grade`, `basis`, `source_url`,
`access_date`, `snapshot_date`, `tok_factor` and `label`.

## Details

In a lookup, rows are filtered by provider and model (or by `model_id`
given as `model`), tier, region, cache lifetime and the in-force rule at
`date`: a row is in force from `valid_from` (or, if it is `NA`, from the
earlier of `access_date` and the end) to the earlier of `valid_to` and
`snapshot_date` (or `snapshot_date` if `valid_to` is `NA`). A row is
never extended beyond its snapshot date. Rows whose `cache_ttl_min` is
`NA` match any `cache_ttl`. Exactly one base-band row (`prompt_min = 0`)
must remain. If an upper prompt-size band exists, it becomes `long`,
with `threshold` equal to the `prompt_max` of the base band; a band rule
`NA` is read as the "request" rule with a warning (an assumption), and
the rule "marginal" is not implemented. A row of grade S is returned
with a warning.

## See also

Other tok:
[`tok-methods`](https://brassbe1982.github.io/AInferEcon/reference/tok-methods.md),
[`tok_batch_saving()`](https://brassbe1982.github.io/AInferEcon/reference/tok_batch_saving.md),
[`tok_bill()`](https://brassbe1982.github.io/AInferEcon/reference/tok_bill.md),
[`tok_cache_breakeven()`](https://brassbe1982.github.io/AInferEcon/reference/tok_cache_breakeven.md),
[`tok_drift()`](https://brassbe1982.github.io/AInferEcon/reference/tok_drift.md),
[`tok_effective_price()`](https://brassbe1982.github.io/AInferEcon/reference/tok_effective_price.md),
[`tok_menu()`](https://brassbe1982.github.io/AInferEcon/reference/tok_menu.md),
[`tok_sim()`](https://brassbe1982.github.io/AInferEcon/reference/tok_sim.md),
[`tok_subscription_breakeven()`](https://brassbe1982.github.io/AInferEcon/reference/tok_subscription_breakeven.md),
[`tok_threepart()`](https://brassbe1982.github.io/AInferEcon/reference/tok_threepart.md),
[`tok_truth()`](https://brassbe1982.github.io/AInferEcon/reference/tok_truth.md)

## Examples

``` r
# Illustrative prices (calibration, not data), USD per 10^6 tokens.
tok_price(p = c(`in` = 3, out = 15, cw = 3.75, cr = 0.3))
#> <tok_price> USD per 10^6 tokens
#>    in   out    cw    cr 
#>  3.00 15.00  3.75  0.30 
#>   tier: standard | region: global | cache lifetime: not stated 
tok_price(p_in = 3, p_out = 15, cw_mult = 1.25, cr_mult = 0.1,
          long = list(threshold = 2e5, factor = 2))
#> <tok_price> USD per 10^6 tokens
#>    in   out    cw    cr 
#>  3.00 15.00  3.75  0.30 
#>   tier: standard | region: global | cache lifetime: not stated 
#>   prompts above 200000 tokens (request rule: the prompt size of the request sets
#>     the band):
#>   in  out   cw   cr 
#>  6.0 30.0  7.5  0.6 
```

# Tokenizer drift and the price of a text unit

With `m_tok` tokens per reference token for the same text, the price of
a text unit changes by the factor `m_tok * p_new / p_ref`:
`list_change = p_new / p_ref - 1`,
`text_change = m_tok * p_new / p_ref - 1`,
`dlog_list = log(p_new / p_ref)`, `dlog_text = dlog_list + log(m_tok)`.
A lower list price per token can be a higher price per text unit.
`m_tok` is either supplied or estimated from paired token counts on the
same documents by the ratio of totals,
`sum(tokens_new) / sum(tokens_ref)`, with the delta-method standard
error
`sqrt(sum((tokens_new - m_tok * tokens_ref)^2) / (n_doc - 1) / n_doc) / mean(tokens_ref)`
under independent documents and a normal interval.

## Usage

``` r
tok_drift(
  m_tok = NULL,
  tokens_new = NULL,
  tokens_ref = NULL,
  p_new = NULL,
  p_ref = NULL,
  level = 0.95
)
```

## Arguments

- m_tok:

  `NULL` or a supplied drift factor (\> 0); then `se` and the interval
  are `NA`.

- tokens_new, tokens_ref:

  Paired token counts (\> 0) on `n_doc >= 2` documents under the new and
  the reference tokenizer.

- p_new, p_ref:

  `NULL` or prices per 10^6 tokens under the new and the reference
  tokenizer: scalars, equal-length vectors (changes returned by type),
  or `tok_price` objects (their `p` is used).

- level:

  Confidence level of the interval.

## Value

An object of class `tok_drift`: a list with `m_tok`, `se`, `lo`, `hi`,
`n_doc`, `method` and, if prices are given, `list_change`,
`text_change`, `dlog_list`, `dlog_text`, `dlog_text_lo`, `dlog_text_hi`.

## See also

Other tok:
[`tok-methods`](https://brassbe1982.github.io/AInferEcon/reference/tok-methods.md),
[`tok_batch_saving()`](https://brassbe1982.github.io/AInferEcon/reference/tok_batch_saving.md),
[`tok_bill()`](https://brassbe1982.github.io/AInferEcon/reference/tok_bill.md),
[`tok_cache_breakeven()`](https://brassbe1982.github.io/AInferEcon/reference/tok_cache_breakeven.md),
[`tok_effective_price()`](https://brassbe1982.github.io/AInferEcon/reference/tok_effective_price.md),
[`tok_menu()`](https://brassbe1982.github.io/AInferEcon/reference/tok_menu.md),
[`tok_price()`](https://brassbe1982.github.io/AInferEcon/reference/tok_price.md),
[`tok_sim()`](https://brassbe1982.github.io/AInferEcon/reference/tok_sim.md),
[`tok_subscription_breakeven()`](https://brassbe1982.github.io/AInferEcon/reference/tok_subscription_breakeven.md),
[`tok_threepart()`](https://brassbe1982.github.io/AInferEcon/reference/tok_threepart.md),
[`tok_truth()`](https://brassbe1982.github.io/AInferEcon/reference/tok_truth.md)

## Examples

``` r
# Illustrative factor and prices (calibration, not data).
tok_drift(m_tok = 1.2, p_new = 4, p_ref = 5)
#> <tok_drift> m_tok: 1.2 ( supplied )
#>   list change: -0.2 | text change: -0.04 
#>   dlog list: -0.223144 | dlog text: -0.040822 
tok_drift(tokens_new = c(120, 250, 61), tokens_ref = c(100, 210, 50))
#> <tok_drift> m_tok: 1.19722 ( ratio_of_totals ) se: 0.00625571 | interval:
#>   1.18496, 1.20948 | n_doc: 3
```

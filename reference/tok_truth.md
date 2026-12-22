# True values of a tok_sim design

Returns in closed form the values that
[`tok_sim()`](https://brassbe1982.github.io/AInferEcon/reference/tok_sim.md)
data recover. `x` is a `tok_sim` object, a design name (default
parameters), or a list with elements `design` and `par`.

## Usage

``` r
tok_truth(x, price = NULL, plan = NULL, P = NULL, m = 1)
```

## Arguments

- x:

  A `tok_sim` object, a design name, or `list(design = , par = )`.

- price:

  `tok_price` or named price vector ("sessions").

- plan:

  `tok_threepart` object ("subscribers").

- P:

  Pay-per-token price, USD per 10^6 tokens ("subscribers").

- m:

  Uniform bill multiplier ("sessions"), \> 0.

## Value

A named list. "sessions": `design`, `ET` (named, length 4), `Ebill`,
`P`, `hit`, `mean_uses`, `Esaving`, `n_star`, `pays`. "corpus":
`design`, `m_tok`. "subscribers": `design`, `share_cheaper`, `case`,
`T_lo`, `T_hi`.

## Details

- "sessions" (needs `price` with posted cache prices): with
  `EA = exp(meanlog_pre + sdlog_pre^2 / 2)`, `EU`, `EO` alike and
  `nu = mean_reuse`: `E[T_in] = (1 + nu) * EU`,
  `E[T_out] = (1 + nu) * EO`, `E[T_cw] = EA`, `E[T_cr] = EA * nu`;
  `Ebill = m * sum_k p_k * E[T_k] / 10^6`;
  `P = 10^6 * Ebill / sum_k E[T_k]` (ratio of expectations);
  `hit = nu / (1 + nu)`;
  `Esaving = m * EA * ((1 + nu) * p_in - p_cw - nu * p_cr) / 10^6`;
  `pays = (1 + nu) > n_star`. The long-prompt rule of `price` is not
  used.

- "corpus": the drift factor `m_tok`.

- "subscribers" (needs `plan` and `P`): the share of buyers for whom the
  plan is strictly cheaper, `plnorm(T_hi) - plnorm(T_lo)` (0 in case
  "never", `NA` when the allowance is unknown), with the case and bounds
  of
  [`tok_subscription_breakeven()`](https://brassbe1982.github.io/AInferEcon/reference/tok_subscription_breakeven.md).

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
[`tok_threepart()`](https://brassbe1982.github.io/AInferEcon/reference/tok_threepart.md)

## Examples

``` r
# Illustrative prices and plan (calibration, not data).
pr <- tok_price(p_in = 3, p_out = 15, cw_mult = 1.25, cr_mult = 0.1)
tok_truth("sessions", price = pr)
#> $design
#> [1] "sessions"
#> 
#> $ET
#>         in        out         cw         cr 
#>   9582.160   4497.908  55085.111 220340.442 
#> 
#> $Ebill
#> [1] 0.3688864
#> 
#> $P
#> [1] 1.274194
#> 
#> $hit
#> [1] 0.8
#> 
#> $mean_uses
#> [1] 5
#> 
#> $Esaving
#> [1] 0.5536054
#> 
#> $n_star
#> [1] 1.277778
#> 
#> $pays
#> [1] TRUE
#> 
tok_truth("subscribers", plan = tok_threepart(20, 1e7, 6), P = 4)
#> $design
#> [1] "subscribers"
#> 
#> $share_cheaper
#> [1] 0.4629861
#> 
#> $case
#> [1] "interval"
#> 
#> $T_lo
#> [1] 5e+06
#> 
#> $T_hi
#> [1] 2e+07
#> 
```

# Simulate token usage with known truth

Generates data whose true values
[`tok_truth()`](https://brassbe1982.github.io/AInferEcon/reference/tok_truth.md)
returns in closed form. All parameter values are simulation inputs, not
estimates. The order of the draws is fixed, so results are reproducible.
Designs:

## Usage

``` r
tok_sim(
  n,
  design = c("sessions", "corpus", "subscribers"),
  par = list(),
  seed = NULL
)
```

## Arguments

- n:

  Number of sessions, documents or subscribers.

- design:

  One of "sessions", "corpus", "subscribers".

- par:

  Named list of overrides of the default simulation inputs.

- seed:

  `NULL` (use and advance the caller's random-number stream) or a seed;
  with a seed the caller's random-number state is restored on exit.

## Value

An object of class `tok_sim`: a list with `data` (a data frame),
`design`, `par` (all parameters) and `seed`.

## Details

- "sessions": agent sessions with a cached prefix. Draws, in order:
  prefix size `A = rlnorm(n, meanlog_pre, sdlog_pre)`; reads `r` drawn
  as `rpois(n, mean_reuse)` (uses `1 + r`); fresh input per use,
  `rlnorm(sum(r + 1), meanlog_in, sdlog_in)`, summed within session;
  output per use, `rlnorm(sum(r + 1), meanlog_out, sdlog_out)`, summed
  within session. Columns `session`, `uses`, `in`, `out`, `cw = A`,
  `cr = A * r`. All uses of a session fall within the cache lifetime.
  Defaults: `meanlog_pre = log(40000)`, `sdlog_pre = 0.8`,
  `mean_reuse = 4`, `meanlog_in = log(1500)`, `sdlog_in = 0.7`,
  `meanlog_out = log(600)`, `sdlog_out = 0.9`.

- "corpus": tokenizer drift.
  `tokens_ref = rlnorm(n, meanlog_ref, sdlog_ref)`, then
  `tokens_new = tokens_ref * m_tok * exp(sd_noise * rnorm(n) - sd_noise^2 / 2)`.
  Columns `doc`, `tokens_ref`, `tokens_new`. Defaults: `m_tok = 1.3`,
  `meanlog_ref = log(800)`, `sdlog_ref = 1`, `sd_noise = 0.08`.

- "subscribers": monthly usage `T = rlnorm(n, meanlog_T, sdlog_T)`.
  Columns `subscriber`, `T`. Defaults: `meanlog_T = log(8e6)`,
  `sdlog_T = 1.1`.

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
[`tok_subscription_breakeven()`](https://brassbe1982.github.io/AInferEcon/reference/tok_subscription_breakeven.md),
[`tok_threepart()`](https://brassbe1982.github.io/AInferEcon/reference/tok_threepart.md),
[`tok_truth()`](https://brassbe1982.github.io/AInferEcon/reference/tok_truth.md)

## Examples

``` r
s <- tok_sim(200, "sessions", seed = 1)
s
#> <tok_sim> design: sessions | 200 rows | seed: 1 
#>   simulation inputs: meanlog_pre = 10.5966, sdlog_pre = 0.8, mean_reuse = 4,
#>     meanlog_in = 7.31322, sdlog_in = 0.7, meanlog_out = 6.39693, sdlog_out = 0.9
#>  session uses        in      out        cw         cr
#>        1    6 19731.451 2700.104  24233.03  121165.13
#>        2    3  4553.037 1998.419  46330.20   92660.41
#>        3    9 15722.243 7211.801  20499.01  163992.08
#>        4    8 17975.770 4475.287 143323.47 1003264.28
#>        5    8 12845.160 2390.718  52064.62  364452.35
#>        6    6 10314.135 4447.436  20749.14  103745.69
tok_sim(100, "corpus", par = list(m_tok = 1.1), seed = 2)
#> <tok_sim> design: corpus | 100 rows | seed: 2 
#>   simulation inputs: m_tok = 1.1, meanlog_ref = 6.68461, sdlog_ref = 1, sd_noise
#>     = 0.08
#>  doc tokens_ref tokens_new
#>    1   326.2608   389.8508
#>    2   962.4296  1077.5217
#>    3  3914.5555  4185.6843
#>    4   258.3295   266.7671
#>    5   738.3072   755.5865
#>    6   913.2704  1179.6646
```

# Break-even of prompt caching

Count form: a prefix is used `n_r` times within one cache lifetime, one
write and `n_r - 1` reads. Caching strictly pays if and only if
`n_r > n_star = (p_cw - p_cr) / (p_in - p_cr)`;
`reads_star = n_star - 1` is the break-even number of reads, and `n_min`
the smallest whole number of uses at which caching strictly pays. Cases:
"standard" (`p_cr < p_in`, `p_cw > p_cr`), with
`hit_star = (p_cw - p_in) / (p_cw - p_cr)`; "always"
(`p_cw <= p_cr < p_in`), where caching pays at every number of uses and
hit rate (`hit_star = NA`); "never" (`p_cr >= p_in` and `p_cw >= p_in`),
with `n_star = Inf`. The configuration `p_cw < p_in <= p_cr` and an `NA`
cache price are errors.

## Usage

``` r
tok_cache_breakeven(
  price,
  n = NULL,
  hit = NULL,
  ttl = NULL,
  mean_gap = NULL,
  prefix = 1e+06,
  m = 1,
  lifetime = c("sliding", "fixed")
)
```

## Arguments

- price:

  A `tok_price` object or a named numeric price vector (with `in` and
  `out`; output prices do not enter).

- n:

  `NULL` or a numeric vector of numbers of uses (\>= 1).

- hit:

  `NULL` or a numeric vector of hit rates in the unit interval.

- ttl:

  `NULL` or the cache lifetime in minutes.

- mean_gap:

  `NULL` or a numeric vector of mean gaps between uses (minutes);
  requires `ttl`, and excludes `hit`.

- prefix:

  Prefix size in tokens (default 10^6).

- m:

  Uniform bill multiplier, \> 0; it scales the money amounts and leaves
  `n_star` unchanged.

- lifetime:

  "sliding" (default; an assumption: a read renews the lifetime) or
  "fixed".

## Value

An object of class `tok_cache`: a list with `case`, `n_star`,
`reads_star`, `n_min`, `hit_star`, `lifetime`, `prefix`, `m`, `p`; with
`n`: `n`, `saving` (USD for a prefix of `prefix` tokens, scaled by `m`)
and `pays_n` (`saving > 0`); with `hit`, or `ttl` and `mean_gap`: `hit`,
`cost_cached` and `cost_uncached` (USD per use for a prefix of `prefix`
tokens, scaled by `m`) and `pays_hit`; with `ttl`: `ttl`, `gap_star`
(minutes) and, if given, `mean_gap`.

## Details

Hit-rate form: with a share `hit` of uses that find a live entry, the
cost per use is `hit * p_cr + (1 - hit) * p_cw` per prefix token,
against `p_in` without caching. With `ttl` and `mean_gap` instead, the
gaps between uses are taken to be exponential (an assumption), and
`hit = 1 - exp(-ttl / mean_gap)` under a sliding lifetime (a read renews
the lifetime; an assumption) or
`hit = (ttl / mean_gap) / (1 + ttl / mean_gap)` under a fixed lifetime.
`gap_star` is the mean gap below which caching pays:
`-ttl / log(1 - hit_star)` (sliding) or
`ttl * (1 - hit_star) / hit_star` (fixed); it is `Inf` in case "always"
and when `hit_star <= 0`, and 0 in case "never". The count form assumes
that all `n_r` uses fall within one lifetime; this is not checked.

## See also

Other tok:
[`tok-methods`](https://brassbe1982.github.io/AInferEcon/reference/tok-methods.md),
[`tok_batch_saving()`](https://brassbe1982.github.io/AInferEcon/reference/tok_batch_saving.md),
[`tok_bill()`](https://brassbe1982.github.io/AInferEcon/reference/tok_bill.md),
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
# Illustrative prices (calibration, not data).
pr <- tok_price(p_in = 3, p_out = 15, cw_mult = 1.25, cr_mult = 0.1)
tok_cache_breakeven(pr, n = 1:4, prefix = 1e5)
#> <tok_cache> case: standard 
#>   break-even uses n_star: 1.27778 | reads: 0.277778 | n_min: 2 | hit_star:
#>     0.217391
#>   saving (USD, prefix of 100000 tokens) at n = 1, 2, 3, 4 : -0.075, 0.195,
#>     0.465, 0.735
tok_cache_breakeven(pr, ttl = 5, mean_gap = c(2, 10, 30))
#> <tok_cache> case: standard 
#>   break-even uses n_star: 1.27778 | reads: 0.277778 | n_min: 2 | hit_star:
#>     0.217391
#>   hit: 0.9179, 0.3935, 0.1535 | cost per use cached: 0.583193, 2.392531,
#>     3.220362 | uncached: 3 USD
#>   gap_star: 20.398 minutes (ttl 5 min; sliding lifetime and exponential gaps are
#>     assumptions)
tok_cache_breakeven(pr, ttl = 5, mean_gap = 10, lifetime = "fixed")
#> <tok_cache> case: standard 
#>   break-even uses n_star: 1.27778 | reads: 0.277778 | n_min: 2 | hit_star:
#>     0.217391
#>   hit: 0.3333 | cost per use cached: 2.6 | uncached: 3 USD
#>   gap_star: 18 minutes (ttl 5 min; fixed lifetime and exponential gaps are
#>     assumptions)
```

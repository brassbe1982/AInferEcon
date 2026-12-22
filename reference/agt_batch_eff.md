# Batching efficiency: one call for D subtasks against D separate calls

Token and cost accounting of a batch. A stand-alone call has
`T0 = T_com + T_sub` tokens, of which the share `o = T_com / T0` is
context common to all subtasks. Output tokens are specific to their
subtask, so `o <= 1 - T_sub_out / T0`.

## Usage

``` r
agt_batch_eff(
  D,
  o,
  T0 = NULL,
  T_com = NULL,
  T_sub_in = NULL,
  T_sub_out = NULL,
  price = NULL
)
```

## Arguments

- D:

  Batch widths (\>= 1).

- o:

  Common share of a stand-alone call's tokens, in `[0, 1]`. May be
  omitted when the token split is given.

- T0:

  Optional tokens of a stand-alone call.

- T_com, T_sub_in, T_sub_out:

  Optional token split of a stand-alone call: common prompt,
  subtask-specific prompt and subtask output.

- price:

  Optional price vector with elements `in`, `out`, `cw`, `cr` in USD per
  10^6 tokens, or a `tok_price` object. Needs the token split.

## Value

An object of class `agt_batch` (a data frame over `D`): `D`, `Pi`,
`bound`, `vartheta`, `vartheta_secant`, `T_raw`, `T_eff`; with prices
also `cost_separate`, `cost_cached`, `cost_batched`, `Pi_cost`, `o_c`,
`Pi_cache`, `Pi_cache_limit`, `saving_cached`, `saving_write`,
`saving_reads`. Attributes `o`, `T0` and, with prices, `cache_direction`
("increasing" or "decreasing") and `cache_condition` (the two sides of
the condition above).

## Details

Tokens: `T_raw = D T0`; `T_eff = T0 (1 + (D - 1)(1 - o))`;
`Pi = D / (1 + (D - 1)(1 - o))` with bound `1/(1 - o)`; the local
exponent `vartheta = d ln Pi / d ln D = o / (1 + (D - 1)(1 - o))` falls
from `o` to 0, so a constant exponent is only a local approximation;
`vartheta_secant = ln Pi / ln D`.

Money (with `T_com`, `T_sub_in`, `T_sub_out` and `price`): with
`c_s = (p_in T_sub_in + p_out T_sub_out) / 10^6` and
`c_c = p_in T_com / 10^6`: `cost_separate = D (c_c + c_s)` (no caching);
`cost_cached = (p_cw T_com + (D - 1) p_cr T_com) / 10^6 + D c_s` (one
cache write, `D - 1` reads, all within the cache lifetime);
`cost_batched = c_c + D c_s`; `Pi_cost = cost_separate / cost_batched`;
`Pi_cache = cost_cached / cost_batched`, which tends to
`Pi_cache_limit = 1 + p_cr T_com / (10^6 c_s)`. Against cached separate
calls the batch saves the cache-write premium plus the `D - 1` cache
reads of the prefix (`saving_cached = saving_write + saving_reads`).
`Pi_cache` is monotone in `D`: it rises towards its limit iff
`p_cr p_in T_com > (p_cw - p_in - p_cr)(p_in T_sub_in + p_out T_sub_out)`,
and falls towards it otherwise. The limit is therefore not a bound in
general, and the batch's advantage over cached calls is a calibration of
the token split.

Prompt-size price steps (the `long` element of a `tok_price`) are not
applied: the function stops when `T_eff` or `T0` exceeds the long-prompt
threshold; price such calls with
[`tok_bill()`](https://brassbe1982.github.io/AInferEcon/reference/tok_bill.md).

## See also

Other agt:
[`agt_batch_threshold()`](https://brassbe1982.github.io/AInferEcon/reference/agt_batch_threshold.md),
[`agt_context_limit()`](https://brassbe1982.github.io/AInferEcon/reference/agt_context_limit.md),
[`agt_cost()`](https://brassbe1982.github.io/AInferEcon/reference/agt_cost.md),
[`agt_frontier()`](https://brassbe1982.github.io/AInferEcon/reference/agt_frontier.md),
[`agt_horizon_fit()`](https://brassbe1982.github.io/AInferEcon/reference/agt_horizon_fit.md),
[`agt_log_summary()`](https://brassbe1982.github.io/AInferEcon/reference/agt_log_summary.md),
[`agt_multiplier()`](https://brassbe1982.github.io/AInferEcon/reference/agt_multiplier.md),
[`agt_sim()`](https://brassbe1982.github.io/AInferEcon/reference/agt_sim.md),
[`agt_success()`](https://brassbe1982.github.io/AInferEcon/reference/agt_success.md),
[`agt_truth()`](https://brassbe1982.github.io/AInferEcon/reference/agt_truth.md),
[`print.agt_multiplier()`](https://brassbe1982.github.io/AInferEcon/reference/agt-methods.md)

## Examples

``` r
# o and the token split are calibration values; Opus 5.5 list prices
# (data, grade P).
agt_batch_eff(c(1, 2, 10, 52), o = 0.8, T0 = 1e4)
#> <agt_batch> o = 0.8 ; T0 = 10000 tokens
#>   D       Pi bound   vartheta vartheta_secant  T_raw  T_eff
#>   1 1.000000     5 0.80000000              NA  10000  10000
#>   2 1.666667     5 0.66666667       0.7369656  20000  12000
#>  10 3.571429     5 0.28571429       0.5528420 100000  28000
#>  52 4.642857     5 0.07142857       0.3885688 520000 112000
agt_batch_eff(c(2, 10, 52), T_com = 8000, T_sub_in = 500, T_sub_out = 1500,
              price = c(`in` = 4, out = 20, cw = 5, cr = 0.2))
#> <agt_batch> o = 0.8 ; T0 = 10000 tokens
#>   D       Pi bound   vartheta vartheta_secant  T_raw  T_eff cost_separate
#>   2 1.666667     5 0.66666667       0.7369656  20000  12000         0.128
#>  10 3.571429     5 0.28571429       0.5528420 100000  28000         0.640
#>  52 4.642857     5 0.07142857       0.3885688 520000 112000         3.328
#>  cost_cached cost_batched  Pi_cost o_c Pi_cache Pi_cache_limit saving_write
#>       0.1056        0.096 1.333333 0.5 1.100000           1.05        0.008
#>       0.3744        0.352 1.818182 0.5 1.063636           1.05        0.008
#>       1.7856        1.696 1.962264 0.5 1.052830           1.05        0.008
#>  saving_reads saving_cached
#>        0.0016        0.0096
#>        0.0144        0.0224
#>        0.0816        0.0896
#>   Pi_cache is decreasing in D towards its limit; the batch's advantage over
#>     cached separate calls is a calibration of the token split.
```

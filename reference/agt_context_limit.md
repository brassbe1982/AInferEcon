# Context limits: widest batch and longest chain on one context

The widest batch, or the longest chain of calls, that fits one context
window.

## Usage

``` r
agt_context_limit(
  T_win,
  T0,
  mode = c("batch", "chain"),
  o = NULL,
  T_out0 = NULL,
  T_win_out = NULL,
  carry = 0
)
```

## Arguments

- T_win:

  Context window, tokens.

- T0:

  Tokens of one stand-alone call (batch) or of the context one call adds
  (chain).

- mode:

  "batch" or "chain".

- o:

  Common share (batch), in `[0, 1]`.

- T_out0:

  Optional output tokens per subtask (batch).

- T_win_out:

  Optional output limit of one call, tokens (batch).

- carry:

  Carry-forward rate of the chain's context (\>= 0).

## Value

An object of class `agt_context`: batch `D_ctx`, `D_out`, `D_max`; chain
`n_max`, `C_n`, `processed`, `fresh`, `reread`, `reread_share`.

## Details

**Batch** (`mode = "batch"`):
`D_ctx = floor(1 + (T_win / T0 - 1) / (1 - o))` (`Inf` at `o = 1`) is
the widest batch whose `T_eff` fits the context window;
`D_out = floor(T_win_out / T_out0)` the widest whose output fits the
output limit (`Inf` if not given); `D_max = min(D_ctx, D_out)`.

**Chain** (`mode = "chain"`): call `k` processes the shared context
`C_k = k T0` (`carry = 0`) or `C_k = T0 ((1 + carry)^k - 1) / carry`
(carry-forward rate `carry > 0`). `n_max` is the largest `n` with
`C_n <= T_win`; `processed = sum C_k`; `reread = sum C_(k-1)` (the
re-read prefix, cacheable at the cache-read price); `fresh = C_n`;
`reread_share = reread / processed`, which is `(n - 1)/(n + 1)` with
`carry = 0`. The tokens by kind can be priced with
[`tok_bill()`](https://brassbe1982.github.io/AInferEcon/reference/tok_bill.md)
(cache write `fresh`, cache read `reread`).

## See also

Other agt:
[`agt_batch_eff()`](https://brassbe1982.github.io/AInferEcon/reference/agt_batch_eff.md),
[`agt_batch_threshold()`](https://brassbe1982.github.io/AInferEcon/reference/agt_batch_threshold.md),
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
# A 10^6-token window (data, grade P); other inputs are calibration.
agt_context_limit(1e6, 1e4, o = 0.8, T_out0 = 1500, T_win_out = 128000)
#> <agt_context> batch: D_ctx = 496 ; D_out = 85 ; D_max = 85 
agt_context_limit(1e6, 1e4, mode = "chain", carry = 0.05)
#> <agt_context> chain (carry 0.05): n_max = 36; processed 12925628 tokens, of
#>   which 11967265 re-read (share 0.9258556)
```

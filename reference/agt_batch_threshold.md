# Batch widths: target efficiency, cost-minimising width and break-even

Three batch widths: a target width, the cost-minimising width under a
constant hazard, and the break-even width.

## Usage

``` r
agt_batch_threshold(
  o,
  target = NULL,
  share = NULL,
  t1 = NULL,
  h = NULL,
  retry = c("all", "failed")
)
```

## Arguments

- o:

  Common share of a stand-alone call's tokens, in `[0, 1]`.

- target:

  Optional target efficiency `Pbar >= 1`.

- share:

  Optional share of the bound, in `(0, 1)`.

- t1:

  Optional human duration of one subtask (hours).

- h:

  Optional 50% horizon (hours) of the constant hazard.

- retry:

  "all" or "failed".

## Value

An object of class `agt_threshold`: a list with `D_target` (or `NULL`)
and, with `t1` and `h`, `retry`, `lam`, `pays`, `pays_cont`, `f2`
(`f(2)`, "all"), `D_opt_cont`, `D_opt`, `ratio_at_opt`, `D_be_cont`,
`D_be`.

## Details

**Target width** (`target` = `Pbar >= 1`, or `share` in `(0, 1)` meaning
`Pbar = share / (1 - o)`): the smallest integer `D` with
`Pi(D) >= Pbar`, from `x0 = Pbar o / (1 - Pbar (1 - o))` (or
`share o / ((1 - o)(1 - share))`); `Inf` if `Pbar` is at or above the
bound `1/(1 - o)`.

**Hazard width** (`t1`, `h`; constant hazard). With `lam = t1 ln 2 / h`:

- `retry = "all"`: the batch is one task of duration `D t1`, redone
  until all subtasks succeed. The log cost ratio to separate calls is
  `f(D) = ln(1 + (D - 1)(1 - o)) + (D - 1) lam - ln D`, convex with
  `f(1) = 0` and `f'(1) = lam - o`. Batching pays at some real `D > 1`
  iff `o > lam` (`pays_cont`) and at some integer `D >= 2` iff
  `f(2) < 0` (`pays`). If it pays: `D_opt_cont` solves
  `lam (1 - o) D^2 + lam o D - o = 0`; `D_opt` is the better of its
  floor and ceiling; `D_be_cont` is the root of `f` above `D_opt_cont`
  and `D_be` the largest paying integer. Otherwise `D_opt = D_be = 1`.

- `retry = "failed"`: subtasks succeed independently with
  `S_1 = 2^(-t1/h)` and failed ones are re-batched; the ratio to
  separate calls is below 1 at every `D >= 2` when `o > 0`, so
  `D_opt = D_be = Inf`; the binding limit is
  [`agt_context_limit()`](https://brassbe1982.github.io/AInferEcon/reference/agt_context_limit.md).
  The ratio at a given width is in
  [`agt_truth()`](https://brassbe1982.github.io/AInferEcon/reference/agt_truth.md)
  (design "batch").

The threshold is in tokens; a cost comparison with caching uses
[`agt_batch_eff()`](https://brassbe1982.github.io/AInferEcon/reference/agt_batch_eff.md).
Beyond the constant hazard it is not defined.

## See also

Other agt:
[`agt_batch_eff()`](https://brassbe1982.github.io/AInferEcon/reference/agt_batch_eff.md),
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
# o, t1 are calibration values; h = 40 rounds METR's horizon (data).
agt_batch_threshold(0.8, share = 0.9)
#> <agt_threshold> o = 0.8 
#>   smallest width reaching the target: 36 
agt_batch_threshold(0.8, t1 = 0.25, h = 40)
#> <agt_threshold> o = 0.8 
#>   constant hazard, retry "all": lam = 0.00433217; pays (integer D >= 2) TRUE;
#>     pays (real D) TRUE
#>   D_opt = 28 (continuous 28.45201 ); D_be = 370 
agt_batch_threshold(0.8, t1 = 0.25, h = 40, retry = "failed")
#> <agt_threshold> o = 0.8 
#>   constant hazard, retry "failed": lam = 0.00433217; pays (integer D >= 2) TRUE;
#>     pays (real D) TRUE
#>   D_opt = Inf (continuous Inf ); D_be = Inf 
```

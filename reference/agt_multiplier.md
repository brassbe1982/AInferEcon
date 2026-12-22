# Agentic multiplier of a branching call tree

Expected number of model calls per user request (root) when each call
spawns follow-on calls with mean `b` and variance `var_off`, as a
Galton-Watson tree.

## Usage

``` r
agt_multiplier(b, var_off = NULL, depth = Inf, T0 = NULL)
```

## Arguments

- b:

  Branching ratio: mean follow-on calls per call (\>= 0).

- var_off:

  Variance of follow-on calls per call; `NULL` means Poisson offspring
  (`var_off = b`).

- depth:

  Depth cap of the tree: a non-negative whole number or `Inf`.

- T0:

  Optional mean tokens of one call.

## Value

An object of class `agt_multiplier`: a list with `M`, `var`,
`elasticity`, `tokens` (`M * T0` or `NULL`), `b`, `var_off`, `depth`.

## Details

- `depth = Inf` (needs `b < 1`): `M = 1/(1 - b)`,
  `var = var_off / (1 - b)^3`, elasticity `d ln M / d ln b = b/(1 - b)`.

- `depth = d` (any `b >= 0`): with `m_0 = 1`, `var_0 = 0` and, for
  `k = 1..d`, `var_k = b var_(k-1) + var_off m_(k-1)^2`,
  `m_k = 1 + b m_(k-1)`: `M = m_d`, `var = var_d`, elasticity
  `sum k b^k / sum b^k` (`k = 0..d`).

- `tokens = M * T0`, expected tokens per root (Wald's identity; calls
  have independent token counts with common mean).

`b >= 1` with `depth = Inf` is an error (infinite expected calls).

## See also

Other agt:
[`agt_batch_eff()`](https://brassbe1982.github.io/AInferEcon/reference/agt_batch_eff.md),
[`agt_batch_threshold()`](https://brassbe1982.github.io/AInferEcon/reference/agt_batch_threshold.md),
[`agt_context_limit()`](https://brassbe1982.github.io/AInferEcon/reference/agt_context_limit.md),
[`agt_cost()`](https://brassbe1982.github.io/AInferEcon/reference/agt_cost.md),
[`agt_frontier()`](https://brassbe1982.github.io/AInferEcon/reference/agt_frontier.md),
[`agt_horizon_fit()`](https://brassbe1982.github.io/AInferEcon/reference/agt_horizon_fit.md),
[`agt_log_summary()`](https://brassbe1982.github.io/AInferEcon/reference/agt_log_summary.md),
[`agt_sim()`](https://brassbe1982.github.io/AInferEcon/reference/agt_sim.md),
[`agt_success()`](https://brassbe1982.github.io/AInferEcon/reference/agt_success.md),
[`agt_truth()`](https://brassbe1982.github.io/AInferEcon/reference/agt_truth.md),
[`print.agt_multiplier()`](https://brassbe1982.github.io/AInferEcon/reference/agt-methods.md)

## Examples

``` r
agt_multiplier(0.6, T0 = 5000)      # b and T0 are calibration values
#> <agt_multiplier> b = 0.6 ; offspring variance 0.6 ; depth Inf 
#>   M = 2.5 calls per root; variance 9.375 ; elasticity d ln M / d ln b = 1.5 
#>   tokens per root: 12500 
agt_multiplier(1.2, depth = 5)
#> <agt_multiplier> b = 1.2 ; offspring variance 1.2 ; depth 5 
#>   M = 9.92992 calls per root; variance 143.367 ; elasticity d ln M / d ln b =
#>     3.021172
```

# Simulate one path of the token economy

One stochastic path of quarters `0..n_quarters` (quarter 0 is 2026Q4) of
the general equilibrium engine: developer demand with agentic adoption
(Bass diffusion) and branching, serving efficiency, demand shocks, the
within-period equilibrium
[`ge_solve()`](https://brassbe1982.github.io/AInferEcon/reference/ge_solve.md)
with capacity and its unconstrained benchmark, welfare and its
decomposition, and investment with a build lag. All output is
*simulation* output of a calibrated model, not an estimate.

## Usage

``` r
ge_path(
  par = ge_params(),
  prov = ge_providers(),
  seed = 1,
  run = 1,
  fallback = c("roots", "none")
)

# S3 method for class 'ge_path'
print(x, ...)
```

## Arguments

- par:

  Parameter list, see
  [`ge_params()`](https://brassbe1982.github.io/AInferEcon/reference/ge_params.md).

- prov:

  Provider table, see
  [`ge_providers()`](https://brassbe1982.github.io/AInferEcon/reference/ge_providers.md).

- seed:

  Seed for [`set.seed()`](https://rdrr.io/r/base/Random.html), or
  `NULL`. Default 1, as in the engine.

- run:

  Run identifier stored in column `run`.

- fallback:

  Solver fallback, `"roots"` (default) or `"none"`; see
  [`ge_solve()`](https://brassbe1982.github.io/AInferEcon/reference/ge_solve.md).

- x:

  An object of class `ge_path`.

- ...:

  Ignored.

## Value

An object of class `c("ge_path", "list")` with data frames `firm` (one
row per provider and quarter, 19 columns: `run`, `quarter`, `provider`,
`active`, `price`, `price_unconstrained`, `mc`, `tokens` (supplied),
`demand`, `capacity`, `utilisation`, `scarcity_premium`, `share_spend`,
`share_tokens`, `lerner`, `revenue`, `profit`, `investment_rate`,
`compute_stock`) and `macro` (one row per quarter, 37 columns: `run`,
`quarter`, `year`, `tokens`, `price_index` (spend per token, not the CES
index), `ces_price`, `spend`, `market_value_annual`, `software` (index,
quarter 0 = 100), `W`, `CS`, `PS`, `W_FB`, `DWL_cournot`, `DWL_compute`,
`HHI` and `lerner_avg` (demand-based revenue shares of the solver),
`agentic_share`, `agentic_multiplier` (mean over all developers, 1 for
non-adopters), `token_gini`, `tokens_per_dev`, `compute_use`, `chi`,
`B`, `capex_annual`, `rationed`, `utilisation_avg`; then `iter`,
`converged`, `method`, `iter_U`, `converged_U`, `method_U`,
`converged_FBK`, `W_FBK`, `loss_capacity`, `loss_power`). Attributes
`solver`, `n_failed`, `strategic` (by row of `firm` within a quarter),
`seed`, `run`.

## Details

**Draws.** The draws start from `set.seed(seed)`, and the caller's
random-number state is restored on exit (`seed = NULL` uses and advances
the caller's stream instead); every draw is made once, in a fixed order,
so that baseline and policy runs share random numbers. No aggregate
shock enters at quarter 0: every market and welfare column of quarter 0
is the same on every seed (except `agentic_share`, `agentic_multiplier`,
`token_gini`).

**Kept engine behaviour.** The order rate responds to the current
quarter's scarcity signal; `investment_rate` and `capex_annual` at row
`tau` hold the rate decided in `tau - 1`; orders reach usable capacity
`L_b + 1` quarters after they are placed, five quarters at `L_b = 4`:
`K_c[tau+1] = min((1 - delta/4) K_c[tau] + orders[tau - L_b], max(K_c[tau] e^g_pow, 1e-12))`.
With a binding price cap demand for the other providers is computed at
posted prices.

**Welfare.** `DWL_cournot = W_FB - W^U` and `DWL_compute = W^U - W` (the
original engine's ordering, which reproduces the manifest). `W_FB`
assumes capacity that is free and unlimited. The capacity-first ordering
uses `W_FBK`, marginal-cost pricing subject to the installed capacity:
`loss_capacity = W_FB - W_FBK`, `loss_power = W_FBK - W` (an addition of
this package). Both orderings must be reported, each with its benchmark
named. Welfare is gross of the cost of capacity.

**Entry.** With `entry = TRUE` an inactive strategic row "Entrant" is
added and activated at `tau_policy` with weight `entry_quality` times
the median weight of the strategic rows of `prov`. The engine's value,
which recycles a logical index and is five times smaller with the
default providers, is used when
`options(AInferEcon.ge_entrant_weight = "engine")`.

**Solver failure.** Every quarter has three solves: `eq` (capacity and
caps), `eqU` (no capacity, no caps) and the `W_FBK` solve. The attribute
`solver` records `quarter`, `solve`, `iter`, `converged`, `L_capped`
(any row) and `method` of each; `n_failed` counts the solves that did
not converge (after the fallback, if any). A path with failures gives
one warning; a message reports solves resolved by the fallback.

## See also

Other ge:
[`ge_band()`](https://brassbe1982.github.io/AInferEcon/reference/ge_band.md),
[`ge_calibrate()`](https://brassbe1982.github.io/AInferEcon/reference/ge_calibrate.md),
[`ge_cycle()`](https://brassbe1982.github.io/AInferEcon/reference/ge_cycle.md),
[`ge_mc()`](https://brassbe1982.github.io/AInferEcon/reference/ge_mc.md),
[`ge_params()`](https://brassbe1982.github.io/AInferEcon/reference/ge_params.md),
[`ge_providers()`](https://brassbe1982.github.io/AInferEcon/reference/ge_providers.md),
[`ge_solve()`](https://brassbe1982.github.io/AInferEcon/reference/ge_solve.md),
[`ge_sources()`](https://brassbe1982.github.io/AInferEcon/reference/ge_sources.md),
[`ge_truth()`](https://brassbe1982.github.io/AInferEcon/reference/ge_truth.md),
[`ge_welfare()`](https://brassbe1982.github.io/AInferEcon/reference/ge_welfare.md),
[`summary.ge_mc()`](https://brassbe1982.github.io/AInferEcon/reference/summary.ge_mc.md)

## Examples

``` r
# \donttest{
p <- ge_path(seed = 2027)
p$macro[1, c("HHI", "lerner_avg", "W", "W_FB", "DWL_cournot")]
#>      HHI lerner_avg        W     W_FB DWL_cournot
#> 1 0.3198  0.3764173 43.93424 50.04203     6.10779
# }
```

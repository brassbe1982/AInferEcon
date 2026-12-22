# Delegation frontier: the longest task an agent does more cheaply than a human

The task duration `t_star` up to which the expected cost per success of
an agent (see
[`agt_cost()`](https://brassbe1982.github.io/AInferEcon/reference/agt_cost.md))
is at most the human cost `w * t`.

## Usage

``` r
agt_frontier(
  w,
  P,
  omega_a,
  mu_v = 0,
  detection = c("end", "immediate"),
  verify = NULL,
  h = NULL,
  model = NULL,
  shape = NULL,
  curve = NULL
)
```

## Arguments

- w:

  Wage, USD per human hour (\> 0).

- P:

  Effective token price at the agent's usage mix, USD per 10^6 tokens
  (for example from
  [`tok_effective_price()`](https://brassbe1982.github.io/AInferEcon/reference/tok_effective_price.md)).

- omega_a:

  Token burn, 10^6 tokens per human-equivalent task-hour.

- mu_v:

  Human verification time per attempt as a share of `t`, in `[0, 1)`.

- detection:

  "end" (failure detected at the end of an attempt) or "immediate"
  (detected when it occurs; model "hazard" only).

- verify:

  `NULL`, "every" or "success" (see Details).

- h:

  50% horizon in hours (\> 0).

- model:

  One of "hazard", "weibull", "logistic", "hazard_ceiling". Required
  unless `curve` is given.

- shape:

  The Weibull shape `nu_W` or the logistic shape `nu_L` (\> 0), or the
  ceiling `Sbar` in `(1/2, 1]` for "hazard_ceiling". `NULL` (or 1) for
  "hazard".

- curve:

  Optional fitted curve, an `agt_horizon` object from
  [`agt_horizon_fit()`](https://brassbe1982.github.io/AInferEcon/reference/agt_horizon_fit.md)
  with `what = "horizon"`; it supplies `h`, `model` and `shape`.

## Value

An object of class `agt_frontier`: a list with `t_star` (hours), `case`
("interval" or "never"), `ratio` (the cost ratio for the chosen rules),
`bound` (limit of `t_star` as `P -> 0`), `elasticity_P`
(`d ln t_star / d ln P`; "end" only), `extrapolated` (`TRUE` if a
`curve` was given and `t_star` exceeds its longest task; `FALSE`
otherwise), `model`, `h`, `shape`, `detection`, `verify`, `longest`
(longest task of the curve's data, or `NA`).

## Details

Detection "end", `verify = "every"` (the baseline setting): with the
cost ratio `R = w / (P omega_a + mu_v w)` the agent is weakly cheaper
iff `S(t) >= 1/R`, so `t_star = S^{-1}(1/R)`: `h log2 R` (hazard),
`h (log2 R)^(1/nu_W)` (Weibull), `h (R - 1)^(1/nu_L)` (logistic),
`hc log2(Sbar R)` with `hc = h / log2(2 Sbar)` (ceiling). If
`S(0) R <= 1` the case is "never" and `t_star = 0`. As `P -> 0`,
`t_star` tends to `bound = S^{-1}(mu_v)` (for example `h log2(1/mu_v)`
under the hazard): the bound needs every attempt to be verified. The
price elasticity is `-[P omega_a / (P omega_a + mu_v w)] * kappa(R)`
with `kappa` equal to `1/ln R`, `1/(nu_W ln R)`, `R/(nu_L (R - 1))` or
`1/ln(Sbar R)`.

Detection "end", `verify = "success"`:
`R_s = (1 - mu_v) w / (P omega_a)` replaces `R`, the leading factor of
the elasticity is 1 and `bound = Inf`.

Detection "immediate" (hazard only): `t_star = h * xh` where `xh` solves
`(2^xh - 1)/(xh ln 2) = R'`, with `R' = (1 - mu_v) w / (P omega_a)`
("success") or `R' = w / (P omega_a + mu_v w)` ("every", verification
pro rata to hours run; then `bound = h * xb` with
`(2^xb - 1)/(xb ln 2) = 1/mu_v`). The elasticity is `NA`.

**Reading.** `t_star` from a fitted curve is a calibration: the curve
beyond the longest task in the data (200 hours in METR's files) is not
identified by the tasks, and curves that fit equally well give frontiers
that differ by orders of magnitude. With a `curve`,
`extrapolated = TRUE` flags a `t_star` beyond the longest task. The
frontier with a fee per attempt is not computed;
[`agt_cost()`](https://brassbe1982.github.io/AInferEcon/reference/agt_cost.md)
accepts the fee.

## See also

Other agt:
[`agt_batch_eff()`](https://brassbe1982.github.io/AInferEcon/reference/agt_batch_eff.md),
[`agt_batch_threshold()`](https://brassbe1982.github.io/AInferEcon/reference/agt_batch_threshold.md),
[`agt_context_limit()`](https://brassbe1982.github.io/AInferEcon/reference/agt_context_limit.md),
[`agt_cost()`](https://brassbe1982.github.io/AInferEcon/reference/agt_cost.md),
[`agt_horizon_fit()`](https://brassbe1982.github.io/AInferEcon/reference/agt_horizon_fit.md),
[`agt_log_summary()`](https://brassbe1982.github.io/AInferEcon/reference/agt_log_summary.md),
[`agt_multiplier()`](https://brassbe1982.github.io/AInferEcon/reference/agt_multiplier.md),
[`agt_sim()`](https://brassbe1982.github.io/AInferEcon/reference/agt_sim.md),
[`agt_success()`](https://brassbe1982.github.io/AInferEcon/reference/agt_success.md),
[`agt_truth()`](https://brassbe1982.github.io/AInferEcon/reference/agt_truth.md),
[`print.agt_multiplier()`](https://brassbe1982.github.io/AInferEcon/reference/agt-methods.md)

## Examples

``` r
# Check inputs (calibration).
agt_frontier(w = 100, P = 20, omega_a = 0.5, h = 40, model = "hazard")
#> <agt_frontier> model "hazard", h = 40 hours; detection "end", verify "every"
#>   t* = 132.8771 hours (case "interval"); cost ratio 10; bound as P -> 0: Inf;
#>     price elasticity: -0.4342945
#>   Assumes independent attempts with the same success probability, repeated until
#>     success; failures detected at the end of an attempt; tokens in proportion to
#>     the hours worked; a human who always succeeds; every attempt verified.
agt_frontier(w = 100, P = 20, omega_a = 0.5, mu_v = 0.05, h = 40,
             model = "logistic", shape = 0.61888)
#> <agt_frontier> model "logistic", h = 40 hours, shape = 0.61888; detection "end",
#>   verify "every"
#>   t* = 659.6347 hours (case "interval"); cost ratio 6.666667; bound as P -> 0:
#>     4659.061; price elasticity: -1.267311
#>   Assumes independent attempts with the same success probability, repeated until
#>     success; failures detected at the end of an attempt; tokens in proportion to
#>     the hours worked; a human who always succeeds; every attempt verified.
agt_frontier(w = 100, P = 20, omega_a = 0.5, h = 40, model = "hazard",
             detection = "immediate")
#> <agt_frontier> model "hazard", h = 40 hours; detection "immediate", verify
#>   "success"
#>   t* = 208.6108 hours (case "interval"); cost ratio 10; bound as P -> 0: Inf;
#>     price elasticity: NA
#>   Assumes independent attempts with the same success probability, repeated until
#>     success; failures detected when they occur; tokens in proportion to the
#>     hours worked; a human who always succeeds; only the successful attempt
#>     verified.
```

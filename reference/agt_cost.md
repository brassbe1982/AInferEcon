# Expected cost per success of delegating a task to an AI agent

Expected tokens and cost per successful completion of a task of human
duration `t` when failed attempts are repeated until success.
Assumptions: attempts are independent with success probability `S(t)`;
failures are detected at the end of an attempt (`detection = "end"`) or,
under the constant hazard only, when they occur ("immediate"); attempts
are repeated until success; an attempt burns `omega_a` 10^6 tokens per
task-hour worked at price `P`; a human does the task for sure at
`w * t`.

## Usage

``` r
agt_cost(
  t,
  P,
  omega_a,
  w = NULL,
  mu_v = 0,
  fee = 0,
  detection = c("end", "immediate"),
  verify = NULL,
  h = NULL,
  model = NULL,
  shape = NULL,
  curve = NULL
)
```

## Arguments

- t:

  Task durations in human hours (\>= 0).

- P:

  Effective token price at the agent's usage mix, USD per 10^6 tokens
  (for example from
  [`tok_effective_price()`](https://brassbe1982.github.io/AInferEcon/reference/tok_effective_price.md)).

- omega_a:

  Token burn, 10^6 tokens per human-equivalent task-hour.

- w:

  Wage, USD per human hour. Needed when `mu_v > 0`; without it `human`
  and `ratio` are `NA`.

- mu_v:

  Human verification time per attempt as a share of `t`, in `[0, 1)`.

- fee:

  USD per attempt (\>= 0), for example a session fee computed by the
  user.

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

An object of class `agt_cost`: a list with `S`, `attempts`,
`hours_per_attempt`, `tokens` (10^6 tokens per success), `cost` (USD per
success), `human` (USD), `ratio`, `t`, `detection`, `verify`, `model`,
`h`, `shape`.

## Details

Verification: with `verify = "every"` every attempt is verified, at
`mu_v * t` hours per attempt under "end" and at `mu_v` hours per
task-hour the attempt ran under "immediate"; with `verify = "success"`
only the successful attempt is verified, at `mu_v * t` hours.
`verify = NULL` gives "every" under "end" and "success" under
"immediate".

Formulas: `attempts = 1/S(t)`; `hours_per_attempt = t` ("end") or
`h (1 - S(t)) / ln 2` ("immediate");
`tokens = omega_a * hours_per_attempt * attempts`;
`cost = P * tokens + verification + fee * attempts`; `human = w * t`;
`ratio = cost / human`.

`omega_a` is in 10^6 tokens per human-equivalent task-hour, so that
`P * omega_a` is USD per task-hour. Wall-clock agent hours never enter.

## See also

Other agt:
[`agt_batch_eff()`](https://brassbe1982.github.io/AInferEcon/reference/agt_batch_eff.md),
[`agt_batch_threshold()`](https://brassbe1982.github.io/AInferEcon/reference/agt_batch_threshold.md),
[`agt_context_limit()`](https://brassbe1982.github.io/AInferEcon/reference/agt_context_limit.md),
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
# Check inputs (calibration): h = 40, P = 20, omega_a = 0.5, w = 100.
agt_cost(60, P = 20, omega_a = 0.5, w = 100, h = 40, model = "hazard")
#> <agt_cost> model "hazard", h = 40 hours; detection "end", verify "every"
#>   P = 20 USD per 10^6 tokens; omega_a = 0.5 (10^6 tokens per task-hour); fee = 0
#>     USD per attempt
#>   t         S attempts hours_per_attempt   tokens     cost human     ratio
#>  60 0.3535534 2.828427                60 84.85281 1697.056  6000 0.2828427
#>   Assumes independent attempts with the same success probability, repeated until
#>     success; failures detected at the end of an attempt; tokens in proportion to
#>     the hours worked; a human who always succeeds; every attempt verified.
agt_cost(60, P = 20, omega_a = 0.5, w = 100, h = 40, model = "hazard",
         detection = "immediate")
#> <agt_cost> model "hazard", h = 40 hours; detection "immediate", verify "success"
#>   P = 20 USD per 10^6 tokens; omega_a = 0.5 (10^6 tokens per task-hour); fee = 0
#>     USD per attempt
#>   t         S attempts hours_per_attempt   tokens     cost human     ratio
#>  60 0.3535534 2.828427          37.30501 52.75725 1055.145  6000 0.1758575
#>   Assumes independent attempts with the same success probability, repeated until
#>     success; failures detected when they occur; tokens in proportion to the
#>     hours worked; a human who always succeeds; only the successful attempt
#>     verified.
```

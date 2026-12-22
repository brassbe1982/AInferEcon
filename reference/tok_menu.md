# Menu of three-part tariffs: a calculator

Given a menu of three-part tariffs, returns each buyer's choice, bill
and (with linear demand) surplus. It is a calculator, not an optimiser:
no optimal menu is computed and the model of Bergemann, Bonatti and
Smolin is not implemented. If `P` is given, the option "metered"
`(0, 0, P)` is added at the head of the menu.

## Usage

``` r
tok_menu(
  plans,
  T = NULL,
  types = NULL,
  P = NULL,
  cost = NULL,
  demand = c("fixed", "linear")
)
```

## Arguments

- plans:

  A list of `tok_threepart` objects, or a data frame with columns
  `plan`, `fee`, `allowance`, `overage` (allowances must be known).

- T:

  Usage levels in tokens (`demand = "fixed"`).

- types:

  Data frame with columns `T_sat` (tokens, \> 0), `p_max` (USD per 10^6
  tokens, \> 0) and optionally `n` (mass, default 1)
  (`demand = "linear"`).

- P:

  `NULL` or a pay-per-token price added as the plan "metered".

- cost:

  `NULL` or the seller's marginal cost, USD per 10^6 tokens.

- demand:

  "fixed" (default) or "linear".

## Value

An object of class `tok_menu`: a list with `choice` (a data frame with
one row per usage level or type: `plan`, `T`, `bill`, and in linear mode
`T_sat`, `p_max`, `n`, `surplus`, `profit`), `totals` (named numeric;
weighted by `n` in linear mode), `plans` (the menu as a data frame) and
`demand`.

## Details

`demand = "fixed"`: each buyer has a given usage `T`; the cheapest
feasible plan is chosen (ties: lowest fee first, then menu order); if no
plan is feasible, `plan = NA` and `bill = Inf`.

`demand = "linear"`: a buyer of type (`T_sat`, `p_max`) has gross value
`V(T) = p_max * (T - T^2 / (2 * T_sat)) / 10^6` USD for `T <= T_sat`
(constant beyond), an assumption made so that demand is finite at a zero
marginal price. Under each plan the buyer uses `T* = T_sat` if
`T_sat <= allowance`; else the allowance if
`overage >= p_max * (1 - allowance / T_sat)`; else
`T_sat * (1 - overage / p_max)`. The buyer takes the plan with the
largest surplus `V(T*) - Bill(T*)`, or "none" (`T = 0`) if every surplus
is negative. With `cost` (seller's marginal cost, USD per 10^6 tokens),
`profit = bill - cost * T / 10^6`. Nothing here is an estimate.

## See also

Other tok:
[`tok-methods`](https://brassbe1982.github.io/AInferEcon/reference/tok-methods.md),
[`tok_batch_saving()`](https://brassbe1982.github.io/AInferEcon/reference/tok_batch_saving.md),
[`tok_bill()`](https://brassbe1982.github.io/AInferEcon/reference/tok_bill.md),
[`tok_cache_breakeven()`](https://brassbe1982.github.io/AInferEcon/reference/tok_cache_breakeven.md),
[`tok_drift()`](https://brassbe1982.github.io/AInferEcon/reference/tok_drift.md),
[`tok_effective_price()`](https://brassbe1982.github.io/AInferEcon/reference/tok_effective_price.md),
[`tok_price()`](https://brassbe1982.github.io/AInferEcon/reference/tok_price.md),
[`tok_sim()`](https://brassbe1982.github.io/AInferEcon/reference/tok_sim.md),
[`tok_subscription_breakeven()`](https://brassbe1982.github.io/AInferEcon/reference/tok_subscription_breakeven.md),
[`tok_threepart()`](https://brassbe1982.github.io/AInferEcon/reference/tok_threepart.md),
[`tok_truth()`](https://brassbe1982.github.io/AInferEcon/reference/tok_truth.md)

## Examples

``` r
# Synthetic menu (calibration, not data).
menu <- list(tok_threepart(20, 1e7, Inf, name = "small"),
             tok_threepart(100, 5e7, Inf, name = "large"))
tok_menu(menu, T = c(3e6, 8e6, 3e7), P = 4)
#> <tok_menu> demand: fixed (a calculator, not an optimiser)
#>     plan     T bill
#>  metered 3e+06   12
#>    small 8e+06   20
#>    large 3e+07  100
#>   totals: bill 132 
tok_menu(menu, types = data.frame(T_sat = c(5e6, 6e7), p_max = 10),
         P = 4, cost = 1, demand = "linear")
#> <tok_menu> demand: linear (a calculator, not an optimiser)
#>  T_sat p_max n    plan     T bill  surplus profit
#>  5e+06    10 1 metered 3e+06   12   9.0000      9
#>  6e+07    10 1   large 5e+07  100 191.6667     50
#>   totals: bill 112 | surplus 200.667 | profit 59 
```

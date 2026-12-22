# Own-price, scope and efficiency elasticities of token demand

Estimates the log-token equation of the token-rebound model,
`ln T = mu_i + mu_tau + beta_P ln P + beta_E ln E + x'beta_x + e`, by
least squares or two-stage least squares after a within transform, and
maps the coefficients to the own-price elasticity `epsilon`, the scope
elasticity `xi` and the efficiency elasticity
`eta_E = epsilon + xi - 1`, with exact delta-method variances.

## Usage

``` r
reb_elasticities(
  data,
  tokens,
  price,
  efficiency = NULL,
  shifters = NULL,
  spend = NULL,
  id = NULL,
  time = NULL,
  fe = c("none", "unit", "time", "twoway"),
  price_index = c("matched", "task", "hedonic", "frontier", "unit_value"),
  method = c("ols", "iv"),
  instruments = NULL,
  endog = "price",
  vcov = NULL,
  cluster = NULL,
  nw_lag = NULL,
  level = 0.95
)
```

## Arguments

- data:

  A data frame in long format.

- tokens, price:

  Column names: billable tokens and the price in USD per 10^6 tokens.

- efficiency:

  Optional column name: E, successful tasks per 10^6 tokens, or a proxy.

- shifters:

  Optional column names: proxies for the demand shifter ln B, used as
  given.

- spend:

  Optional column name: spend of the unit in the period; used only for
  the check that raises the message `reb_unit_value_suspect`.

- id, time:

  Column names of the panel keys; `id = NULL` for one time series.

- fe:

  Effects: `"none"`, `"unit"`, `"time"` or `"twoway"`.

- price_index:

  What the `price` column is (see Details).

- method:

  `"ols"` or `"iv"`.

- instruments:

  Column names of the excluded instruments (with `method = "iv"`).

- endog:

  Which regressors are instrumented: `"price"`, `"efficiency"` or both.

- vcov:

  `NULL`, `"cluster"`, `"HC1"`, `"HC3"`, `"NW"` or `"classical"`.

- cluster:

  Optional column naming the clusters (default: the units).

- nw_lag:

  Newey-West lag; default `floor(4 * (n/100)^(2/9))`.

- level:

  Confidence level of the intervals in `table`.

## Value

An object of class `c("reb_fit", "ie_fit")`: a list with `call`,
`coefficients`, `vcov`, `vcov_type`, `df`, `theta` (`epsilon`, `xi`,
`eta_E`), `theta_vcov`, `table` (`parameter`, `estimate`, `se`, `lower`,
`upper`), `price_index`, `estimand`, `identified`, `method`, `fe`,
`nobs`, `n_units`, `n_periods`, `n_clusters`, `balanced`, `residuals`
(after the within transform), `r2_within`, `iv` (see
[`reb_iv()`](https://brassbe1982.github.io/AInferEcon/reference/reb_iv.md))
and `notes` (the condition classes raised).

## Details

**The price variable.** `price_index` declares which token price index
the `price` column holds; the declaration is the user's and cannot be
checked from a numeric column (the `idx_` labels MM, S, H, F and UV are
`"matched"`, `"task"`, `"hedonic"`, `"frontier"` and `"unit_value"`). As
in the `idx_` layer, a hedonic (H) or frontier (F) price is refused
(`reb_error_index`), with or without `efficiency`; a per-task price P^S
= P/E (USD per successful task, E in successful tasks per 10^6 tokens on
the same task set) is combined with E only through the per-task mapping
`ln T = ln B - epsilon ln P^S + (xi - 1) ln E`; a matched-model price is
combined with E through the matched-model mapping (`epsilon = -beta_P`,
`eta_E = beta_E`); a unit value (spend divided by tokens over several
models) is not a price index: it gives the warning `reb_unit_value`, its
slope is returned as `coefficients["ln_P"]` and `theta` is `NA`.

**Data rules.** One row per unit and period (or per period,
`id = NULL`); the pair (`id`, `time`) is unique; rows with a missing
value in a column used are left out of the estimation sample; results do
not depend on the row order. `tokens`, `price`, `efficiency` and `spend`
must be finite and strictly positive (a zero token count points to
[`dem_twopart()`](https://brassbe1982.github.io/AInferEcon/reference/dem_twopart.md)).
Tokens must be counted with one tokenizer (or divided by the drift
factor of
[`tok_drift()`](https://brassbe1982.github.io/AInferEcon/reference/tok_drift.md)).
An average subscription price (fee divided by tokens) is not a marginal
price and must not be supplied as `price`; the code cannot check this.

**What the estimate is an elasticity with respect to.** A posted price
under latency rationing gives an attenuated elasticity: the test of
`epsilon > 1` is then conservative and the test of `epsilon < 1` rejects
too often. With user-level rows that all have positive tokens, the slope
is the participants' (intensive-margin) slope (use
[`dem_elasticity()`](https://brassbe1982.github.io/AInferEcon/reference/dem_elasticity.md)
for the two margins). A constant-elasticity fit is a sample average of a
local elasticity.

**Without E.** `xi` and `eta_E` are `NA` (message `reb_no_efficiency`),
and the estimate of `-beta_P` converges to
`epsilon - eta_E * delta_aux`, with `delta_aux` the coefficient on
`ln P` in the regression of `ln E` on the other regressors with the same
effects. A power proxy const \* E^pow leaves the sign test of `eta_E`
unchanged but changes `xi` and `eta_E`; magnitudes need E in its natural
unit up to a constant factor.

**Variance.** `vcov = NULL` gives the cluster-robust variance when `id`
(or `cluster`) is given, Newey-West for one time series (`time` only),
and HC1 otherwise. HC1, HC3 and NW need `fe = "none"`. The reference
distribution is t with `n_clu - 1` degrees of freedom for the cluster
variance and `n_obs - k_reg - k_abs` otherwise. The cluster factor does
not count the absorbed effects (as `plm`; the `idx_` layer counts its
explicit period dummies).

## See also

Other reb:
[`reb_backfire()`](https://brassbe1982.github.io/AInferEcon/reference/reb_backfire.md),
[`reb_decompose()`](https://brassbe1982.github.io/AInferEcon/reference/reb_decompose.md),
[`reb_iv()`](https://brassbe1982.github.io/AInferEcon/reference/reb_iv.md),
[`reb_methods`](https://brassbe1982.github.io/AInferEcon/reference/reb_methods.md),
[`reb_sim()`](https://brassbe1982.github.io/AInferEcon/reference/reb_sim.md),
[`reb_twolines()`](https://brassbe1982.github.io/AInferEcon/reference/reb_twolines.md),
[`reb_utest()`](https://brassbe1982.github.io/AInferEcon/reference/reb_utest.md)

## Examples

``` r
## Simulated panel (simulation inputs, not estimates): 60 units x 10 periods.
s <- reb_sim("tokens_not_dollars", n_units = 60, n_periods = 10, seed = 1)
s$ln_Plist <- log(s$price_list)
f <- reb_elasticities(s, tokens = "tokens", price = "price", efficiency = "efficiency",
  shifters = "shifter", id = "id", time = "time", fe = "twoway",
  method = "iv", instruments = "ln_Plist")
#> reb_elasticities(): instrument(s) ln_Plist take fewer distinct values (40) than there are clusters (60). Unit clustering is valid only if demand shocks are independent within a cell of the instrument: fit again with 'cluster' naming the instrument cells.
f
#> <reb_fit> reb_elasticities: IV, fe = twoway, vcov = cluster (60 clusters), df =
#>   59, n = 600
#> Price index: matched
#> Estimand: Elasticities of token demand with respect to the matched-model
#>   transaction price in column 'price'. A posted price under latency rationing
#>   gives an attenuated elasticity; with user rows that all have T > 0 it is the
#>   participants' slope of the two-part model (dem_twopart()); a
#>   constant-elasticity fit averages a local elasticity.
#>  parameter estimate       se     lower    upper
#>    epsilon 0.942778 0.147549  0.647533 1.238020
#>         xi 0.221093 0.250607 -0.280370 0.722557
#>      eta_E 0.163871 0.210154 -0.256645 0.584387
#> First stage: F_robust = 1487.31; F_eff = 1487.31
#> Anderson-Rubin 95% set (bounded): [-1.24267, -0.651325]
#> Instruments: relevance and the level of variation are checked; exclusion, not
#>   being built from the unit's own tokens, and a matched-model or per-task price
#>   are assumptions of the user.
#> Notes: reb_instrument_level
reb_backfire(f, type = "tokens_not_dollars")
#> <reb_backfire> one-sided t tests at level 0.05; threshold for eta_E = 0
#>                test                       null estimate se statistic df p_value
#>  tokens_not_dollars eta_E <= 0 or epsilon >= 1       NA NA   0.38782 59 0.34977
#>      decision
#>  not rejected
#> A null that is not rejected is not shown to hold.
```

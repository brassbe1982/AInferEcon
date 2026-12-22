# Two-stage least squares with weak-instrument and rank diagnostics

2SLS of `y` on `endog` and `exog`, with `instruments` excluded, after
the within transform chosen by `fe`. Residuals use the actual
regressors; the variance is computed on the projected regressors. One or
two endogenous regressors are accepted; with three or more the function
stops (`reb_error_input`), because the rank statistic is specified for
at most two.

## Usage

``` r
reb_iv(
  data,
  y,
  endog,
  exog = NULL,
  instruments,
  id = NULL,
  time = NULL,
  fe = c("none", "unit", "time", "twoway"),
  vcov = NULL,
  cluster = NULL,
  nw_lag = NULL,
  level = 0.95
)
```

## Arguments

- data:

  A data frame in long format.

- y:

  Column name of the response (used as given).

- endog:

  Column names of the one or two endogenous regressors.

- exog:

  Optional column names of the exogenous regressors.

- instruments:

  Column names of the excluded instruments.

- id, time:

  Column names of the panel keys; `id = NULL` for one time series.

- fe:

  Effects: `"none"`, `"unit"`, `"time"` or `"twoway"`.

- vcov:

  `NULL`, `"cluster"`, `"HC1"`, `"HC3"`, `"NW"` or `"classical"`.

- cluster:

  Optional column naming the clusters (default: the units).

- nw_lag:

  Newey-West lag; default `floor(4 * (n/100)^(2/9))`.

- level:

  Confidence level of the intervals in `table`.

## Value

An object of class `c("reb_fit", "ie_fit")` as in
[`reb_elasticities()`](https://brassbe1982.github.io/AInferEcon/reference/reb_elasticities.md),
with `theta = NULL`, `table` holding the coefficients and `iv` the
diagnostics above.

## Details

**Diagnostics** (field `iv`): first-stage coefficients on the excluded
instruments and their standard errors (`first_stage`, `first_stage_se`,
one column per endogenous regressor); the robust F statistic
`F_robust = fs' V_fs^-1 fs / n_excl`; the effective F statistic
`F_eff = fs' Qzz fs / trace(V_fs Qzz)`; the partial R-squared; the
number of clusters and of distinct values of each instrument; with one
endogenous regressor and one instrument, the Anderson-Rubin confidence
set `AR` (a Fieller set for the ratio of the reduced-form to the
first-stage coefficient: `"bounded"`, `"two_rays"` or `"whole_line"`);
and the minimum-distance rank statistic of the first stage `rank`
(`rank_W`, `rank_F = rank_W/n_excl`, `rank_df = n_excl - k_end + 1`,
`rank_p`, `direction`). With one endogenous regressor `rank_F` equals
`F_robust`. The joint first-stage variance uses the variance type of the
main equation.

**Warnings and messages.** `reb_weak_instrument` when `F_eff < 10` (one
endogenous regressor) or `rank_F < 10` (two): 10 is the usual rule of
thumb. With two endogenous regressors, large per-regressor F statistics
do not show that the first stage has full rank; with `rank_F < 10` no
interval of this layer is reliable. `reb_instrument_level` when an
instrument takes fewer distinct values than there are clusters: unit
clustering is then valid only if demand shocks are independent within a
cell of the instrument, and a very large first-stage F obtained with
unit clusters is not evidence of a strong design. Report a second fit
with `cluster` naming the instrument cells.

**Instrument requirements.** Relevance after the within transform (and,
with two endogenous regressors, a first stage of full rank) and
variation at the right level are checked by the rank rules and the
diagnostics. Exclusion (the instrument shifts supply or posted prices,
not demand), independence from own tokens (an instrument is never built
from the unit's own tokens; a unit value or an average subscription
price is never an instrument) and the price concept (the instrumented
price is a matched-model or per-task price; an instrument does not
repair a unit value) are assumptions stated by the user.

## See also

Other reb:
[`reb_backfire()`](https://brassbe1982.github.io/AInferEcon/reference/reb_backfire.md),
[`reb_decompose()`](https://brassbe1982.github.io/AInferEcon/reference/reb_decompose.md),
[`reb_elasticities()`](https://brassbe1982.github.io/AInferEcon/reference/reb_elasticities.md),
[`reb_methods`](https://brassbe1982.github.io/AInferEcon/reference/reb_methods.md),
[`reb_sim()`](https://brassbe1982.github.io/AInferEcon/reference/reb_sim.md),
[`reb_twolines()`](https://brassbe1982.github.io/AInferEcon/reference/reb_twolines.md),
[`reb_utest()`](https://brassbe1982.github.io/AInferEcon/reference/reb_utest.md)

## Examples

``` r
## Simulated panel (simulation inputs, not estimates).
s <- reb_sim("tokens_not_dollars", n_units = 60, n_periods = 10, seed = 2)
s$ln_T <- log(s$tokens); s$ln_P <- log(s$price); s$ln_E <- log(s$efficiency)
s$ln_Plist <- log(s$price_list)
f <- reb_iv(s, y = "ln_T", endog = "ln_P", exog = c("ln_E", "shifter"),
  instruments = "ln_Plist", id = "id", time = "time", fe = "twoway")
#> reb_iv(): instrument(s) ln_Plist take fewer distinct values (40) than there are clusters (60). Unit clustering is valid only if demand shocks are independent within a cell of the instrument: fit again with 'cluster' naming the instrument cells.
f$iv$F_eff
#>     ln_P 
#> 937.7215 
f$iv$AR
#> $type
#> [1] "bounded"
#> 
#> $lo
#> [1] -0.8762048
#> 
#> $hi
#> [1] -0.2664333
#> 
#> $conf
#> [1] 0.95
#> 
#> $crit
#> [1] 2.000995
#> 
#> $reduced_form
#> [1] -0.5724649
#> 
#> $first_stage
#> [1] 1.01626
#> 
#> $Vrr
#> [1] 0.02188872
#> 
#> $Vrp
#> [1] 0.001437697
#> 
#> $Vpp
#> [1] 0.001101376
#> 
```

# Lind-Mehlum test of an inverted U (or U) with a Fieller interval for the extremum

The Sasabuchi likelihood-ratio test as proposed by Lind and Mehlum
(2010) for the quadratic regression
`y = mu_i + mu_tau + beta_1 x + beta_2 x^2 + controls'beta + e`. With
`shape = "inverted"`, H0: the slope at `x_l` is at most 0 or the slope
at `x_h` is at least 0; H1: positive at `x_l` and negative at `x_h`. The
statistic is `t_slm = min(t_lo, -t_hi)` and `p_value = max(p_lo, p_hi)`
with a t reference; the test rejects when `p_value < alpha`. Fieller
sets for the extremum `-beta_1/(2 beta_2)` are given at confidence
`1 - 2 alpha` (`fieller_test`; the test rejects if and only if this set
is bounded and lies inside the range) and `1 - alpha` (`fieller`).

## Usage

``` r
reb_utest(
  data,
  y,
  x,
  controls = NULL,
  id = NULL,
  time = NULL,
  fe = c("none", "unit", "time", "twoway"),
  shape = c("inverted", "u"),
  range = NULL,
  alpha = 0.05,
  endog = NULL,
  instruments = NULL,
  vcov = NULL,
  cluster = NULL,
  df = NULL
)
```

## Arguments

- data:

  A data frame in long format.

- y, x:

  Column names of the response and of the test variable (used as given;
  x^2 is formed by the function).

- controls:

  Optional column names of the controls.

- id, time:

  Column names of the panel keys; `id = NULL` for one time series.

- fe:

  Effects: `"none"`, `"unit"`, `"time"` or `"twoway"`.

- shape:

  `"inverted"` or `"u"`.

- range:

  Optional `c(x_l, x_h)`; default the range of x in the estimation
  sample.

- alpha:

  Level of each one-sided test.

- endog, instruments:

  Optional endogenous regressors (added to the equation) and their
  excluded instruments (2SLS, see
  [`reb_iv()`](https://brassbe1982.github.io/AInferEcon/reference/reb_iv.md)).

- vcov:

  `NULL`, `"cluster"`, `"HC1"`, `"HC3"`, `"NW"` or `"classical"`.

- cluster:

  Optional column naming the clusters (default: the units).

- df:

  Degrees of freedom of the t reference; default the fit's (`Inf` gives
  the normal).

## Value

A list of class `reb_utest` with `shape`, `range`, `slope_lo`, `se_lo`,
`t_lo`, `p_lo`, `slope_hi`, `se_hi`, `t_hi`, `p_hi`, `t_slm`, `p_value`,
`reject`, `alpha`, `df`, `extremum`, `fieller_test`, `fieller` (each a
list `type`, `lo`, `hi`, `conf`) and `fit`.

## Details

**What the test does not show.** It assumes the quadratic: a monotone
concave profile can have a quadratic approximation with an interior
peak, and the test then rejects with probability tending to one. The
extremum is that of the quadratic approximation. A significant `beta_2`
alone, or this test alone, is not evidence of an inverted U: an inverted
U (the tokens Kuznets-curve hypothesis) is supported only if both this
test and
[`reb_twolines()`](https://brassbe1982.github.io/AInferEcon/reference/reb_twolines.md)
reject with the same effects, controls and level. Unit and period
effects together do not identify the slope in time since adoption: with
`x = tau - tau_i^0` and `fe = "twoway"` the function stops at step 0
(`reb_not_identified`, naming x). Use `fe = "unit"` with calendar
controls (restriction: no residual calendar trend) or `fe = "time"` with
cohort controls (restriction: no cohort effect); a control linear in
calendar time or in the cohort is itself collinear with x. A control
that is a function of x removes the mechanism being tested.

## See also

Other reb:
[`reb_backfire()`](https://brassbe1982.github.io/AInferEcon/reference/reb_backfire.md),
[`reb_decompose()`](https://brassbe1982.github.io/AInferEcon/reference/reb_decompose.md),
[`reb_elasticities()`](https://brassbe1982.github.io/AInferEcon/reference/reb_elasticities.md),
[`reb_iv()`](https://brassbe1982.github.io/AInferEcon/reference/reb_iv.md),
[`reb_methods`](https://brassbe1982.github.io/AInferEcon/reference/reb_methods.md),
[`reb_sim()`](https://brassbe1982.github.io/AInferEcon/reference/reb_sim.md),
[`reb_twolines()`](https://brassbe1982.github.io/AInferEcon/reference/reb_twolines.md)

## Examples

``` r
## Simulated TKC panel (simulation inputs, not estimates).
k <- reb_sim("tkc_inverted_u", n_units = 80, seed = 1)
k$ln_T <- log(k$tokens); k$ln_P <- log(k$price)
reb_utest(k, y = "ln_T", x = "age", controls = "ln_P", id = "id", time = "time", fe = "unit")
#> <reb_utest> Lind-Mehlum test of an inverted U in 'age' on [0, 11], fe = unit, df
#>   = 79
#> Slope at x_l: 0.175383 (t = 14.6139); slope at x_h: -0.134903 (t = -12.4076)
#> t_slm = 12.4076, p = 1.54e-20: rejected at 0.05
#> Extremum of the quadratic: 6.21754; Fieller 90%: bounded [6.04383, 6.40346];
#>   95%: bounded [6.01056, 6.44209]
#> This test alone is not evidence of an inverted U; report it with reb_twolines():
#>   an inverted U is supported only if both tests reject.
```

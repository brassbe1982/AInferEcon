# Two-lines test of an inverted U (or U) with a split-sample break point

The two-lines test of Simonsohn (2018), with the Robin Hood break point,
cell means instead of a spline, and a split sample. The break point is
chosen on one half of the split units and the two slopes are tested on
the other half, so that the break is independent of the outcomes it is
tested on.

## Usage

``` r
reb_twolines(
  data,
  y,
  x,
  controls = NULL,
  id = NULL,
  time = NULL,
  fe = c("none", "unit", "time", "twoway"),
  shape = c("inverted", "u"),
  alpha = 0.05,
  max_cells = 20L,
  vcov = NULL,
  cluster = NULL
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

- alpha:

  Level of each one-sided test.

- max_cells:

  Largest number of cells of x.

- vcov:

  `NULL`, `"cluster"`, `"HC1"`, `"HC3"` or `"classical"` (`"NW"` is
  refused).

- cluster:

  Optional column naming the clusters (default: the units).

## Value

A list of class `reb_twolines` with `status` (`"ok"` or
`"not_testable"`), `stage`, `reason`, `shape`, `alpha`, `split` (`unit`,
`n_select`, `n_test`, `rows_select`, `rows_test`), `selection`
(`status`, `profile`, `cell_max`, `flat_cells`, `n_flat`, `xc_first`,
`z1_first`, `z2_first`, `robin_hood_prob`, `xc`) and, from the test
half, `xc`, `b1`, `se1`, `t1`, `p1`, `b2`, `se2`, `t2`, `p2`, `df`,
`p_value`, `reject`.

## Details

**Algorithm.** Step 0: x and each control are transformed with the
chosen effects on the whole estimation sample; a column absorbed by the
effects, or a rank-deficient set (x, controls), stops with
`reb_not_identified` naming x first. Step S: the split units are the
clusters with `vcov = "cluster"`, otherwise the values of `id`,
otherwise the rows; keys are ordered by
`sort(unique(key), method = "radix")` and rows by
`order(x, method = "radix")` (rows with tied x keep their input order:
on a cross-section without `id` the result can depend on the input order
of tied rows; supplying `id` removes this); odd positions form the
selection half, even positions the test half. Steps 1 to 7 (selection
half): cells of x (at most `max_cells`, by quantiles), the profile of
cell coefficients, the maximum (minimum for `shape = "u"`), the
contiguous flat region of cells within one standard error of the
difference from the maximum, the first break at the lower median of the
flat region, and the Robin Hood break at the quantile `z2/(z1 + z2)` of
the flat region. Step 8 (test half): the interrupted regressions at the
chosen break, with one-sided tests of the two slopes;
`p_value = max(p1, p2)` and the test rejects when `p_value < alpha`.

A regression at a break is `"not_testable"` when a line has fewer than
two distinct x values, a regression fails the rank rules, a leverage is
at least `1 - 1e-8` under HC3, or a standard error is not finite and
positive. A `"not_testable"` result does not reject. `vcov = "NW"` is
refused: rows of one time series are not independent split units.

**Status of the claim.** In the reference simulation (4,000 replications
per design, 14 null designs) the split-sample test rejects at most
0.0475 at a nominal 0.05, within Monte Carlo error of `alpha` in the
profiles that rise and then stay flat and below `alpha` in the others;
these are simulation outputs, limited to those designs. With controls or
effects in a panel that is not balanced in x the level is an assumption.
The split halves the sample: a late, weak downturn will usually go
undetected. An inverted U (the tokens Kuznets-curve hypothesis) is
supported only if both this test and
[`reb_utest()`](https://brassbe1982.github.io/AInferEcon/reference/reb_utest.md)
reject with the same effects, controls and level.

## See also

Other reb:
[`reb_backfire()`](https://brassbe1982.github.io/AInferEcon/reference/reb_backfire.md),
[`reb_decompose()`](https://brassbe1982.github.io/AInferEcon/reference/reb_decompose.md),
[`reb_elasticities()`](https://brassbe1982.github.io/AInferEcon/reference/reb_elasticities.md),
[`reb_iv()`](https://brassbe1982.github.io/AInferEcon/reference/reb_iv.md),
[`reb_methods`](https://brassbe1982.github.io/AInferEcon/reference/reb_methods.md),
[`reb_sim()`](https://brassbe1982.github.io/AInferEcon/reference/reb_sim.md),
[`reb_utest()`](https://brassbe1982.github.io/AInferEcon/reference/reb_utest.md)

## Examples

``` r
## Simulated TKC panel (simulation inputs, not estimates).
k <- reb_sim("tkc_inverted_u", n_units = 80, seed = 1)
k$ln_T <- log(k$tokens); k$ln_P <- log(k$price)
reb_twolines(k, y = "ln_T", x = "age", controls = "ln_P", id = "id", time = "time",
  fe = "unit")
#> <reb_twolines> split-sample two-lines test of an inverted U in 'age', fe = unit,
#>   vcov = cluster
#> Split by cluster: 40 + 40 units (480 + 480 rows)
#> Selection half: flat cells 5-6 (maximum at cell 5); first break 4; break 4
#> Test half: b1 = 0.159379 (t = 9.0648), b2 = -0.0334313 (t = -4.5565), df = 39
#> p = 2.51e-05: rejected at 0.05
#> An inverted U is supported only if this test and reb_utest() both reject with
#>   the same effects, controls and level.
```

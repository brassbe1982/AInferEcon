# Compare copula families by information criteria, LR and Vuong tests

Fits
[`dem_twopart()`](https://brassbe1982.github.io/AInferEcon/reference/dem_twopart.md)
for each family (and each margin combination) with the same formulas,
ranks the regular, non-boundary fits by AIC or BIC, tests each family
against independence by a likelihood ratio (chi-square with 1 df for
two-sided families, the 50:50 mixture of chi-square 0 and 1 for
one-signed families), and computes Vuong statistics of the best family
against every other regular, non-boundary fit.

## Usage

``` r
dem_select(
  formula,
  participation,
  data,
  families = NULL,
  part_link = "probit",
  int_margin = "lognormal",
  criterion = c("AIC", "BIC"),
  vuong = TRUE,
  ...
)
```

## Arguments

- formula, participation, data:

  As in
  [`dem_twopart()`](https://brassbe1982.github.io/AInferEcon/reference/dem_twopart.md).

- families:

  `NULL` (every registered family with at most one parameter,
  independence included) or a character vector of names.

- part_link, int_margin:

  Margins; vectors compare margins too, since log-likelihoods are on the
  scale of y = ln T.

- criterion:

  `"AIC"` or `"BIC"`.

- vuong:

  Compute Vuong statistics?

- ...:

  Passed to
  [`dem_twopart()`](https://brassbe1982.github.io/AInferEcon/reference/dem_twopart.md)
  (for example `cluster`, `random`, `n_starts`, `control`).

## Value

An object of class `"dem_select"`: a list with `table` (family,
rotation, margins, logLik, npar, AIC, BIC, tau_K, regular, boundary, LR
and its p-value against independence, and dAIC or dBIC), `fits`, `best`
(row of the best fit), `vuong` (data frame: sum of `dll`, `sdl`, the
statistic, its BIC-corrected version, the p-value or `NA` and the
reason) and `lr_indep`.

## Details

Every built-in dependent family contains the independence copula, so
every pair of families is overlapping in Vuong's (1989) sense, and the
N(0, 1) reference holds only when the two pseudo-true distributions
differ. The two-sided p-value is therefore printed only when **both**
families reject independence at 5% by their own LR test; otherwise the
statistic is given without a p-value. This pretest is not exact: the
size of the combined procedure is not controlled.

In BIC, n is the number of units, or of clusters with the random
intercept (the same n as [`nobs()`](https://rdrr.io/r/stats/nobs.html)).

## See also

Other dem:
[`dem-methods`](https://brassbe1982.github.io/AInferEcon/reference/dem-methods.md),
[`dem_copula()`](https://brassbe1982.github.io/AInferEcon/reference/dem_copula.md),
[`dem_elasticity()`](https://brassbe1982.github.io/AInferEcon/reference/dem_elasticity.md),
[`dem_icc()`](https://brassbe1982.github.io/AInferEcon/reference/dem_icc.md),
[`dem_mean()`](https://brassbe1982.github.io/AInferEcon/reference/dem_mean.md),
[`dem_sim()`](https://brassbe1982.github.io/AInferEcon/reference/dem_sim.md),
[`dem_truth()`](https://brassbe1982.github.io/AInferEcon/reference/dem_truth.md),
[`dem_twopart()`](https://brassbe1982.github.io/AInferEcon/reference/dem_twopart.md),
[`ie_register_copula()`](https://brassbe1982.github.io/AInferEcon/reference/ie_register_copula.md)

## Examples

``` r
# \donttest{
sim <- dem_sim(500, family = "clayton", tau = 0.4, seed = 2)
sel <- dem_select(T ~ ln_P + x1, ~ ln_P + x1 + z1, data = sim,
                  families = c("independence", "gaussian", "clayton"),
                  n_starts = 1L, control = list(allow_few_starts = TRUE))
sel
#> dem_select: ranking by AIC among regular, non-boundary fits; best:
#>   clayton/probit/lognormal
#>        family rotation part_link int_margin    logLik npar      AIC      BIC
#>       clayton        0    probit  lognormal -685.4009    9 1388.802 1426.733
#>      gaussian        0    probit  lognormal -690.9477    9 1399.895 1437.827
#>  independence        0    probit  lognormal -694.7874    8 1405.575 1439.292
#>      tau_K regular boundary LR_indep      p_indep     dAIC
#>  0.4851584    TRUE    FALSE 18.77307 7.361577e-06  0.00000
#>  0.3831565    TRUE    FALSE  7.67946 5.585288e-03 11.09361
#>  0.0000000    TRUE    FALSE       NA           NA 16.77307
#> 
#> Vuong statistics (p-value only when both families reject independence at 5%):
#>                   model_A                       model_B sum_dll      sdl
#>  clayton/probit/lognormal independence/probit/lognormal 9.38653 0.195585
#>  clayton/probit/lognormal     gaussian/probit/lognormal 5.54680 0.104287
#>  statistic statistic_bic   p_value
#>    2.14627       1.43577        NA
#>    2.37864       2.37864 0.0173767
#>                                               note
#>  no p-value: a family does not reject independence
#>                                                   
# }
```

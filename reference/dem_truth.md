# Design truths of the copula two-part simulator

Returns the quantities that a fit of
[`dem_twopart()`](https://brassbe1982.github.io/AInferEcon/reference/dem_twopart.md)
should recover on data from
[`dem_sim()`](https://brassbe1982.github.io/AInferEcon/reference/dem_sim.md):
the natural parameters, the mean participation probability, the mean
expected demand, the aggregate price elasticity of expected demand (with
ln P as the price) and, with clusters, the intraclass correlations. All
are simulation truths (labelled simulation, not data).

## Usage

``` r
dem_truth(x = NULL, family = NULL, par = list(), newdata = NULL)
```

## Arguments

- x:

  A `dem_sim` object, or `NULL` with `family`, `par` and `newdata`.

- family:

  Family name (rotation in the name, e.g. `"clayton90"`), used when `x`
  is `NULL`.

- par:

  List of parameters when `x` is `NULL`: as in
  [`dem_sim()`](https://brassbe1982.github.io/AInferEcon/reference/dem_sim.md),
  plus `tau` or `theta`, `part_link`, `int_margin` and `exclusion`.
  Supplying `sigma_mu` or `gamma_mu` adds the random intercept.

- newdata:

  Rows (columns `x1`, `ln_P` and, with the exclusion, `z1`) at which the
  truths are evaluated; with a `dem_sim` object, its data by default.

## Value

A list with `par` (natural coefficients including `theta` and `tau_K`),
`participation` (mean over rows of the participation probability;
marginal with the random intercept), `ET` (mean of `E[T_i | x_i, z_i]`),
`elasticity` (the aggregate elasticity), `rows` (per-row intensive,
extensive and total elasticities, participants' slope and `E[T]`), `icc`
(with clusters), `family` and `rotation`.

## See also

Other dem:
[`dem-methods`](https://brassbe1982.github.io/AInferEcon/reference/dem-methods.md),
[`dem_copula()`](https://brassbe1982.github.io/AInferEcon/reference/dem_copula.md),
[`dem_elasticity()`](https://brassbe1982.github.io/AInferEcon/reference/dem_elasticity.md),
[`dem_icc()`](https://brassbe1982.github.io/AInferEcon/reference/dem_icc.md),
[`dem_mean()`](https://brassbe1982.github.io/AInferEcon/reference/dem_mean.md),
[`dem_select()`](https://brassbe1982.github.io/AInferEcon/reference/dem_select.md),
[`dem_sim()`](https://brassbe1982.github.io/AInferEcon/reference/dem_sim.md),
[`dem_twopart()`](https://brassbe1982.github.io/AInferEcon/reference/dem_twopart.md),
[`ie_register_copula()`](https://brassbe1982.github.io/AInferEcon/reference/ie_register_copula.md)

## Examples

``` r
sim <- dem_sim(200, family = "gaussian", tau = 0.3, seed = 1)
tr <- dem_truth(sim)
tr$par
#>  beta:(Intercept)         beta:ln_P           beta:x1           sigma_u 
#>        13.0000000        -0.8000000         0.5000000         1.2000000 
#> gamma:(Intercept)        gamma:ln_P          gamma:x1          gamma:z1 
#>         0.3000000        -0.6000000         0.4000000         0.8000000 
#>             theta             tau_K 
#>         0.4539905         0.3000000 
tr$elasticity
#> [1] 0.9570807
dem_truth(family = "clayton", par = list(tau = 0.4),
          newdata = data.frame(x1 = 0, ln_P = 0, z1 = 0))$elasticity
#> [1] 1.034904
```

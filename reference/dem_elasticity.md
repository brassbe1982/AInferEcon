# Price elasticity of expected token demand and its two margins

For each row, the own-price elasticity of `E[T | x, z]` (a positive
number when demand falls with price), split into an intensive margin
`-beta_P` and an extensive margin `-gamma_P d ln SBP / d(z'gamma)`, the
slope of the participants' mean log tokens in ln P
(`slope_participants`), and the expected demand `ET`. The aggregate
elasticity is the `E[T]`-weighted mean of the unit elasticities, equal
to `-d ln sum E[T_i] / d ln P` for a common shift of ln P. With a random
intercept the elasticity is the derivative of the marginal mean, by
central differences in ln P.

## Usage

``` r
dem_elasticity(object, price, newdata = NULL, aggregate = TRUE, se = TRUE)
```

## Arguments

- object:

  A
  [`dem_twopart()`](https://brassbe1982.github.io/AInferEcon/reference/dem_twopart.md)
  fit.

- price:

  Name of the ln P column; it must be a column of the intensity or the
  participation model matrix (or both). A missing coefficient is 0.

- newdata:

  Optional data frame of rows.

- aggregate:

  Compute the aggregate elasticity?

- se:

  Delta-method standard error of the aggregate elasticity
  ([`numDeriv::jacobian`](https://rdrr.io/pkg/numDeriv/man/jacobian.html)
  on the internal scale, with the fit's variance). For copulas without
  closed forms, the jacobian evaluates the participation term through a
  Chebyshev interpolant of its logarithm in the participation index,
  checked against the exact integrals (absolute error at most 1e-10) and
  replaced by them where the check fails. The point estimates are always
  computed with the exact integrals.

## Value

A data frame of class `c("dem_elasticity", "data.frame")` with columns
`intensive`, `extensive`, `total`, `slope_participants` and `ET`, and
attributes `aggregate` (estimate and, with `se = TRUE`, standard error)
and `price`.

## Details

The participants' slope differs from `beta_P` under selection: with
`rho > 0`, `gamma_P < 0` and `beta_P < 0` it exceeds `beta_P`, it turns
positive once the selection term exceeds `|beta_P|`, and it is farther
from zero than `beta_P` only when that term exceeds `2 |beta_P|`.

## See also

Other dem:
[`dem-methods`](https://brassbe1982.github.io/AInferEcon/reference/dem-methods.md),
[`dem_copula()`](https://brassbe1982.github.io/AInferEcon/reference/dem_copula.md),
[`dem_icc()`](https://brassbe1982.github.io/AInferEcon/reference/dem_icc.md),
[`dem_mean()`](https://brassbe1982.github.io/AInferEcon/reference/dem_mean.md),
[`dem_select()`](https://brassbe1982.github.io/AInferEcon/reference/dem_select.md),
[`dem_sim()`](https://brassbe1982.github.io/AInferEcon/reference/dem_sim.md),
[`dem_truth()`](https://brassbe1982.github.io/AInferEcon/reference/dem_truth.md),
[`dem_twopart()`](https://brassbe1982.github.io/AInferEcon/reference/dem_twopart.md),
[`ie_register_copula()`](https://brassbe1982.github.io/AInferEcon/reference/ie_register_copula.md)

## Examples

``` r
sim <- dem_sim(400, family = "gaussian", tau = 0.3, seed = 1)
fit <- dem_twopart(T ~ ln_P + x1, ~ ln_P + x1 + z1, data = sim, n_starts = 1L,
                   control = list(allow_few_starts = TRUE))
el <- dem_elasticity(fit, "ln_P", newdata = sim$data[1:5, ])
el
#>   intensive extensive     total slope_participants         ET
#> 1 0.6908718 0.8884753 1.5793471         -0.5611225  104212.62
#> 2 0.6908718 1.1540892 1.8449610         -0.5535916   44342.75
#> 3 0.6908718 0.1389765 0.8298483         -0.6289529  790424.54
#> 4 0.6908718 0.1237865 0.8146583         -0.6327333 1713049.23
#> 5 0.6908718 0.3714461 1.0623178         -0.5926051  792107.97
attr(el, "aggregate")
#>  estimate        se 
#> 0.9115059 0.1485278 
```

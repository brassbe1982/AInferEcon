# Simulate token demand from the copula two-part model

Draws a data set from the copula two-part model with a known truth. The
order of the draws is fixed, so results are reproducible:
`x1 = rnorm(n)`; `ln_P = sd_lnP * rnorm(n)`; `z1 = rnorm(n)` (drawn even
when `exclusion = FALSE`); `u2 = runif(n)`; `u3 = runif(n)` and
`u1 = hinv(u3 | u2)`; with `n_clusters`,
`cluster = sort(rep(1:n_clusters, length.out = n))` and
`mu_g = sigma_mu * rnorm(n_clusters)`. Then
`d = 1{z'gamma + gamma_mu mu_g + F_1^{-1}(u1) > 0}`, the latent log
intensity `y_lat = x'beta + mu_g + sigma_u qnorm(u2)` (lognormal) or
`x'beta + mu_g + log(qgamma(u2, nu, rate = nu))` (gamma), and
`T = d exp(y_lat)`.

## Usage

``` r
dem_sim(
  n,
  family = "gaussian",
  rotation = 0,
  tau = 0.3,
  theta = NULL,
  part_link = "probit",
  int_margin = "lognormal",
  n_clusters = NULL,
  exclusion = TRUE,
  par = list(),
  seed = NULL
)
```

## Arguments

- n:

  Number of buyer-periods.

- family, rotation:

  Copula family and rotation (see
  [`dem_copula()`](https://brassbe1982.github.io/AInferEcon/reference/dem_copula.md)).

- tau:

  Kendall's tau of the copula (ignored when `theta` is given or for
  independence). When `tau` is not supplied, 0.3 takes the sign the
  family requires.

- theta:

  Copula parameter on the natural scale (overrides `tau`).

- part_link:

  `"probit"` or `"logit"`.

- int_margin:

  `"lognormal"` or `"gamma"`.

- n_clusters:

  `NULL` or the number of clusters of the random intercept.

- exclusion:

  Include the excluded participation shifter z1 in the participation
  index?

- par:

  Named list of overrides: `beta`, `gamma`, `sigma_u`, `shape`,
  `sigma_mu`, `gamma_mu`, `sd_lnP`.

- seed:

  `NULL` (use and advance the caller's stream) or a seed; the caller's
  random-number state is restored on exit.

## Value

An object of class `"dem_sim"`: a list with `data` (columns `id`,
`cluster`, `x1`, `ln_P`, `z1`, `d`, `T`, `y_lat`; `y_lat` is for tests
only), `family`, `rotation`, `theta`, `tau_K`, `par` and `seed`.

## Details

Defaults (all simulation inputs, none calibrated to data):
`beta = (13, -0.8, 0.5)` on (1, ln_P, x1),
`gamma = (0.3, -0.6, 0.4, 0.8)` on (1, ln_P, x1, z1), `sigma_u = 1.2`,
`shape = 1.5`, `tau_K = 0.3` with the sign the rotation requires,
`sigma_mu = 0.5`, `gamma_mu = 0.6`, `sd_lnP = 0.5`. The median latent
intensity is then e^13, about 442,000 tokens per buyer-period, and the
population participation rate is `Phi(0.3 / sqrt(1.89)) = 0.586`.

## See also

Other dem:
[`dem-methods`](https://brassbe1982.github.io/AInferEcon/reference/dem-methods.md),
[`dem_copula()`](https://brassbe1982.github.io/AInferEcon/reference/dem_copula.md),
[`dem_elasticity()`](https://brassbe1982.github.io/AInferEcon/reference/dem_elasticity.md),
[`dem_icc()`](https://brassbe1982.github.io/AInferEcon/reference/dem_icc.md),
[`dem_mean()`](https://brassbe1982.github.io/AInferEcon/reference/dem_mean.md),
[`dem_select()`](https://brassbe1982.github.io/AInferEcon/reference/dem_select.md),
[`dem_truth()`](https://brassbe1982.github.io/AInferEcon/reference/dem_truth.md),
[`dem_twopart()`](https://brassbe1982.github.io/AInferEcon/reference/dem_twopart.md),
[`ie_register_copula()`](https://brassbe1982.github.io/AInferEcon/reference/ie_register_copula.md)

## Examples

``` r
sim <- dem_sim(1000, family = "clayton", tau = 0.4, seed = 20261203)
head(sim$data)
#>   id cluster         x1       ln_P         z1 d         T    y_lat
#> 1  1       1  0.4358953 -1.0383722 -1.7309802 1  855990.8 13.66001
#> 2  2       1 -2.9042446  0.2108459 -0.2836475 0       0.0 12.57991
#> 3  3       1  0.1296193 -0.6062123  0.7364381 1  931329.1 13.74437
#> 4  4       1 -1.1570746 -0.1954635  0.7299051 1  214821.7 12.27756
#> 5  5       1  0.4825716 -0.6337522 -0.4431928 1 1045665.5 13.86016
#> 6  6       1  1.0197476 -0.9037882 -0.3254935 1 2911634.1 14.88423
mean(sim$data$d)
#> [1] 0.58
```

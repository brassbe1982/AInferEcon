# Expected token demand implied by a copula two-part fit

Model-implied means, for each row of the estimation sample or of
`newdata`: the participation probability, the latent mean
`E[T_lat | x]`, the unconditional mean
`E[T | x, z] = E[T_lat | x] SBP(x, z)`, the conditional mean among
participants and the mean log tokens of participants. For the Gaussian
copula with probit and lognormal margins closed forms are used;
otherwise `SBP` (participation probability under the size-biased
intensity law) and the participants' mean log tokens are computed by
[`stats::integrate()`](https://rdrr.io/r/stats/integrate.html).

## Usage

``` r
dem_mean(
  object,
  newdata = NULL,
  type = c("unconditional", "participation", "conditional", "latent", "log_participants"),
  re = c("marginal", "zero")
)
```

## Arguments

- object:

  A
  [`dem_twopart()`](https://brassbe1982.github.io/AInferEcon/reference/dem_twopart.md)
  fit.

- newdata:

  Optional data frame with the covariates of both equations.

- type:

  `"unconditional"`, `"participation"`, `"conditional"`, `"latent"` or
  `"log_participants"`.

- re:

  `"marginal"` or `"zero"` (random-intercept fits only).

## Value

A numeric vector of class `"dem_mean"` with attributes `type` and `re`.

## Details

With a random intercept, `re = "marginal"` integrates the cluster effect
out (40-node Gauss-Hermite, or closed forms in the Gaussian / probit /
lognormal case). The conditional quantities are ratios of two marginal
integrals, `E[T 1{d = 1}] / Pr(d = 1)`, never the average over clusters
of the cluster-conditional ratio. `re = "zero"` sets the cluster effect
to 0.

## See also

Other dem:
[`dem-methods`](https://brassbe1982.github.io/AInferEcon/reference/dem-methods.md),
[`dem_copula()`](https://brassbe1982.github.io/AInferEcon/reference/dem_copula.md),
[`dem_elasticity()`](https://brassbe1982.github.io/AInferEcon/reference/dem_elasticity.md),
[`dem_icc()`](https://brassbe1982.github.io/AInferEcon/reference/dem_icc.md),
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
nd <- data.frame(x1 = 0, ln_P = 0, z1 = 0)
dem_mean(fit, nd, type = "participation")
#> dem_mean (type participation, re marginal)
#> [1] 0.6169138
dem_mean(fit, nd, type = "conditional")
#> dem_mean (type conditional, re marginal)
#> [1] 1111184
```

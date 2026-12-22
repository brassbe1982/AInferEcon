# Intraclass correlations of token demand

For a
[`dem_twopart()`](https://brassbe1982.github.io/AInferEcon/reference/dem_twopart.md)
fit with the random intercept, the model-based latent-scale intraclass
correlations: `ICC_y = sigma_mu^2 / (sigma_mu^2 + sigma_u^2)` (log
intensity),
`ICC_d = gamma_mu^2 sigma_mu^2 / (gamma_mu^2 sigma_mu^2 + Var(e_1))`
(participation index; Var(e_1) = 1 for probit, pi^2/3 for logit) and
`ICC_dy`, the correlation of one buyer's participation index with
another buyer's log intensity, with delta-method standard errors. The
copula parameter does not enter: it acts within a buyer.

## Usage

``` r
dem_icc(object, ...)

# S3 method for class 'dem_twopart'
dem_icc(object, ...)

# S3 method for class 'data.frame'
dem_icc(object, tokens, cluster, formula = NULL, beta = NULL, ...)
```

## Arguments

- object:

  A `dem_twopart` fit with `random = TRUE`, or a data frame.

- ...:

  Unused.

- tokens:

  Name of the token column (data-frame method).

- cluster:

  Name of the cluster column (data-frame method).

- formula:

  Optional one-sided formula of covariates; the residual of ln T is
  taken from it (data-frame method). Without it, the residual is ln T
  minus its mean among participants.

- beta:

  Optional coefficients for `formula` (one per column of its model
  matrix); without them, OLS among participants.

## Value

Model method: a data frame with columns `icc`, `estimate` and `se`.
Data-frame method: a data frame with columns `quantity`, `icc`, `n0` and
`type` (`"descriptive; ignores selection"`).

## Details

For a data frame, the descriptive one-way ANOVA intraclass correlation
(the unbalanced-groups estimator, Donner 1986 / Searle, Casella and
McCulloch 1992 \[to be verified\]) of the residual of ln T among
participants and of the participation indicator. It is labelled
"descriptive; ignores selection": under selection the participants-only
ICC of ln T is biased.

## See also

Other dem:
[`dem-methods`](https://brassbe1982.github.io/AInferEcon/reference/dem-methods.md),
[`dem_copula()`](https://brassbe1982.github.io/AInferEcon/reference/dem_copula.md),
[`dem_elasticity()`](https://brassbe1982.github.io/AInferEcon/reference/dem_elasticity.md),
[`dem_mean()`](https://brassbe1982.github.io/AInferEcon/reference/dem_mean.md),
[`dem_select()`](https://brassbe1982.github.io/AInferEcon/reference/dem_select.md),
[`dem_sim()`](https://brassbe1982.github.io/AInferEcon/reference/dem_sim.md),
[`dem_truth()`](https://brassbe1982.github.io/AInferEcon/reference/dem_truth.md),
[`dem_twopart()`](https://brassbe1982.github.io/AInferEcon/reference/dem_twopart.md),
[`ie_register_copula()`](https://brassbe1982.github.io/AInferEcon/reference/ie_register_copula.md)

## Examples

``` r
sim <- dem_sim(1000, family = "gaussian", tau = 0.3, n_clusters = 100, seed = 3)
dem_icc(sim$data, tokens = "T", cluster = "cluster", formula = ~ ln_P + x1)
#>                      quantity        icc        n0
#> 1 ln T residual, participants 0.11896119  5.834509
#> 2   participation indicator d 0.03534414 10.000000
#>                             type
#> 1 descriptive; ignores selection
#> 2 descriptive; ignores selection
```

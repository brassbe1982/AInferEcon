# Methods for dem_twopart fits

[`print()`](https://rdrr.io/r/base/print.html),
[`summary()`](https://rdrr.io/r/base/summary.html),
[`coef()`](https://rdrr.io/r/stats/coef.html),
[`vcov()`](https://rdrr.io/r/stats/vcov.html),
[`logLik()`](https://rdrr.io/r/stats/logLik.html),
[`nobs()`](https://rdrr.io/r/stats/nobs.html) and
[`predict()`](https://rdrr.io/r/stats/predict.html) for objects returned
by
[`dem_twopart()`](https://brassbe1982.github.io/AInferEcon/reference/dem_twopart.md).
[`summary()`](https://rdrr.io/r/base/summary.html) reports Wald z tests,
or t tests with `n_clu - 1` degrees of freedom when the variance is
`"cluster"`. `vcov(object, type =)` returns the natural-scale variance
of any computed type. [`logLik()`](https://rdrr.io/r/stats/logLik.html)
has `df` equal to the number of internal parameters, so that
[`AIC()`](https://rdrr.io/r/stats/AIC.html) and
[`BIC()`](https://rdrr.io/r/stats/AIC.html) work;
[`nobs()`](https://rdrr.io/r/stats/nobs.html) is the number of units, or
of clusters with the random intercept.
[`predict()`](https://rdrr.io/r/stats/predict.html) calls
[`dem_mean()`](https://brassbe1982.github.io/AInferEcon/reference/dem_mean.md).

## Usage

``` r
# S3 method for class 'dem_twopart'
coef(object, ...)

# S3 method for class 'dem_twopart'
vcov(object, type = NULL, ...)

# S3 method for class 'dem_twopart'
logLik(object, ...)

# S3 method for class 'dem_twopart'
nobs(object, ...)

# S3 method for class 'dem_twopart'
summary(object, ...)

# S3 method for class 'summary.dem_twopart'
print(x, digits = 5, ...)

# S3 method for class 'dem_twopart'
print(x, digits = 5, ...)

# S3 method for class 'dem_twopart'
predict(object, newdata = NULL, type = "unconditional", re = "marginal", ...)
```

## Arguments

- object, x:

  A `dem_twopart` fit.

- ...:

  Unused.

- type:

  For [`vcov()`](https://rdrr.io/r/stats/vcov.html): `"hessian"`,
  `"opg"`, `"sandwich"` or `"cluster"` (default: the type chosen at fit
  time). For [`predict()`](https://rdrr.io/r/stats/predict.html): the
  `type` of
  [`dem_mean()`](https://brassbe1982.github.io/AInferEcon/reference/dem_mean.md).

- digits:

  Number of significant digits printed.

- newdata:

  Optional data frame for
  [`predict()`](https://rdrr.io/r/stats/predict.html).

- re:

  `"marginal"` or `"zero"`, as in
  [`dem_mean()`](https://brassbe1982.github.io/AInferEcon/reference/dem_mean.md).

## Value

[`coef()`](https://rdrr.io/r/stats/coef.html) a named numeric vector;
[`vcov()`](https://rdrr.io/r/stats/vcov.html) a matrix;
[`logLik()`](https://rdrr.io/r/stats/logLik.html) an object of class
`"logLik"`; [`nobs()`](https://rdrr.io/r/stats/nobs.html) an integer;
[`summary()`](https://rdrr.io/r/base/summary.html) an object of class
`"summary.dem_twopart"` with the coefficient table;
[`predict()`](https://rdrr.io/r/stats/predict.html) a
[`dem_mean()`](https://brassbe1982.github.io/AInferEcon/reference/dem_mean.md)
vector; [`print()`](https://rdrr.io/r/base/print.html) returns its
argument invisibly.

## See also

Other dem:
[`dem_copula()`](https://brassbe1982.github.io/AInferEcon/reference/dem_copula.md),
[`dem_elasticity()`](https://brassbe1982.github.io/AInferEcon/reference/dem_elasticity.md),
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
summary(fit)
#> Copula two-part model (dem_twopart): family gaussian, probit / lognormal
#> n = 400, participants = 235; logLik = -571.724876; variance: sandwich
#> identification: exclusion restriction ; regular maximum: TRUE  
#>                    Estimate Std. Error z value  Pr(>|.|)    
#> beta:(Intercept)  13.096474   0.159483 82.1183 < 2.2e-16 ***
#> beta:ln_P         -0.690872   0.147900 -4.6712 2.995e-06 ***
#> beta:x1            0.341404   0.082500  4.1382 3.500e-05 ***
#> sigma_u            1.170256   0.057522 20.3445 < 2.2e-16 ***
#> gamma:(Intercept)  0.297385   0.074119  4.0123 6.014e-05 ***
#> gamma:ln_P        -0.626609   0.142990 -4.3822 1.175e-05 ***
#> gamma:x1           0.380978   0.076959  4.9504 7.405e-07 ***
#> gamma:z1           0.773872   0.086194  8.9783 < 2.2e-16 ***
#> theta              0.217298   0.203866  1.0659    0.2865    
#> tau_K              0.139449   0.132962  1.0488    0.2943    
#> derived: tau_K 
vcov(fit, type = "hessian")[1:2, 1:2]
#>                  beta:(Intercept)  beta:ln_P
#> beta:(Intercept)       0.02501303 0.01050348
#> beta:ln_P              0.01050348 0.02326453
AIC(fit)
#> [1] 1161.45
head(predict(fit, type = "participation"))
#> [1] 0.13156235 0.05053134 0.82592196 0.84576403 0.53557385 0.48595648
```

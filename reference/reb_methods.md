# Methods for reb\_ objects

Print, summary and accessor methods for the objects of the `reb_` layer.
The print methods say "not rejected", never that a condition is absent.

## Usage

``` r
# S3 method for class 'reb_fit'
print(x, ...)

# S3 method for class 'reb_fit'
summary(object, ...)

# S3 method for class 'summary.reb_fit'
print(x, ...)

# S3 method for class 'reb_fit'
coef(object, ...)

# S3 method for class 'reb_fit'
vcov(object, ...)

# S3 method for class 'reb_fit'
nobs(object, ...)

# S3 method for class 'reb_backfire'
print(x, ...)

# S3 method for class 'reb_decomposition'
print(x, ...)

# S3 method for class 'reb_utest'
print(x, ...)

# S3 method for class 'reb_twolines'
print(x, ...)

# S3 method for class 'reb_sim'
print(x, ...)

# S3 method for class 'reb_truth'
print(x, ...)
```

## Arguments

- x, object:

  An object of the class named in the method.

- ...:

  Unused.

## Value

`print` methods return `x` invisibly; `summary.reb_fit()` an object of
class `summary.reb_fit`; [`coef()`](https://rdrr.io/r/stats/coef.html),
[`vcov()`](https://rdrr.io/r/stats/vcov.html) and
[`nobs()`](https://rdrr.io/r/stats/nobs.html) the coefficients, their
variance and the number of observations.

## See also

Other reb:
[`reb_backfire()`](https://brassbe1982.github.io/AInferEcon/reference/reb_backfire.md),
[`reb_decompose()`](https://brassbe1982.github.io/AInferEcon/reference/reb_decompose.md),
[`reb_elasticities()`](https://brassbe1982.github.io/AInferEcon/reference/reb_elasticities.md),
[`reb_iv()`](https://brassbe1982.github.io/AInferEcon/reference/reb_iv.md),
[`reb_sim()`](https://brassbe1982.github.io/AInferEcon/reference/reb_sim.md),
[`reb_twolines()`](https://brassbe1982.github.io/AInferEcon/reference/reb_twolines.md),
[`reb_utest()`](https://brassbe1982.github.io/AInferEcon/reference/reb_utest.md)

## Examples

``` r
s <- reb_sim("tokens_not_dollars", n_units = 40, n_periods = 6, seed = 4)
f <- reb_elasticities(s, tokens = "tokens", price = "price", efficiency = "efficiency",
  id = "id", time = "time", fe = "unit")
summary(f)
#> <reb_fit> reb_elasticities: OLS, fe = unit, vcov = cluster (40 clusters), df =
#>   39, n = 240
#> Price index: matched
#> Estimand: Elasticities of token demand with respect to the matched-model
#>   transaction price in column 'price'. A posted price under latency rationing
#>   gives an attenuated elasticity; with user rows that all have T > 0 it is the
#>   participants' slope of the two-part model (dem_twopart()); a
#>   constant-elasticity fit averages a local elasticity.
#>  parameter estimate       se       lower   upper
#>    epsilon  0.65460 0.335988 -0.02499930 1.33420
#>         xi  1.39232 0.692624 -0.00864801 2.79328
#>      eta_E  1.04692 0.471903  0.09240410 2.00143
#> 
#> Regression coefficients (after the within transform; t reference with df = 39):
#>      estimate       se        t   p_value
#> ln_P -0.65460 0.335988 -1.94829 0.0586028
#> ln_E  1.04692 0.471903  2.21850 0.0324110
coef(f)
#>       ln_P       ln_E 
#> -0.6546002  1.0469174 
nobs(f)
#> [1] 240
```

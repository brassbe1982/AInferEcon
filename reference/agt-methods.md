# Methods for agt\_ objects

Print methods for the classes of the `agt_` layer, and `summary`, `coef`
and `vcov` methods for `agt_horizon`. The print methods state the
assumptions that a number rests on; a frontier beyond the longest task
in the data is flagged as a calibration.

## Usage

``` r
# S3 method for class 'agt_multiplier'
print(x, ...)

# S3 method for class 'agt_batch'
print(x, ...)

# S3 method for class 'agt_threshold'
print(x, ...)

# S3 method for class 'agt_context'
print(x, ...)

# S3 method for class 'agt_log'
print(x, ...)

# S3 method for class 'agt_success'
print(x, ...)

# S3 method for class 'agt_cost'
print(x, ...)

# S3 method for class 'agt_frontier'
print(x, ...)

# S3 method for class 'agt_horizon'
print(x, ...)

# S3 method for class 'agt_horizon'
summary(object, ...)

# S3 method for class 'summary.agt_horizon'
print(x, ...)

# S3 method for class 'agt_horizon'
coef(object, ...)

# S3 method for class 'agt_horizon'
vcov(object, ...)

# S3 method for class 'agt_sim'
print(x, ...)
```

## Arguments

- x, object:

  An object of the class named in the method.

- ...:

  Ignored.

## Value

Print methods return `x` invisibly. `coef` and `vcov` return the
coefficient vector and its variance matrix. `summary.agt_horizon`
returns an object of class `summary.agt_horizon` (a list with a
coefficient table `table` and the fitted object `fit`).

## See also

Other agt:
[`agt_batch_eff()`](https://brassbe1982.github.io/AInferEcon/reference/agt_batch_eff.md),
[`agt_batch_threshold()`](https://brassbe1982.github.io/AInferEcon/reference/agt_batch_threshold.md),
[`agt_context_limit()`](https://brassbe1982.github.io/AInferEcon/reference/agt_context_limit.md),
[`agt_cost()`](https://brassbe1982.github.io/AInferEcon/reference/agt_cost.md),
[`agt_frontier()`](https://brassbe1982.github.io/AInferEcon/reference/agt_frontier.md),
[`agt_horizon_fit()`](https://brassbe1982.github.io/AInferEcon/reference/agt_horizon_fit.md),
[`agt_log_summary()`](https://brassbe1982.github.io/AInferEcon/reference/agt_log_summary.md),
[`agt_multiplier()`](https://brassbe1982.github.io/AInferEcon/reference/agt_multiplier.md),
[`agt_sim()`](https://brassbe1982.github.io/AInferEcon/reference/agt_sim.md),
[`agt_success()`](https://brassbe1982.github.io/AInferEcon/reference/agt_success.md),
[`agt_truth()`](https://brassbe1982.github.io/AInferEcon/reference/agt_truth.md)

## Examples

``` r
f <- agt_frontier(w = 100, P = 20, omega_a = 0.5, h = 40, model = "hazard")
print(f)
#> <agt_frontier> model "hazard", h = 40 hours; detection "end", verify "every"
#>   t* = 132.8771 hours (case "interval"); cost ratio 10; bound as P -> 0: Inf;
#>     price elasticity: -0.4342945
#>   Assumes independent attempts with the same success probability, repeated until
#>     success; failures detected at the end of an attempt; tokens in proportion to
#>     the hours worked; a human who always succeeds; every attempt verified.
s <- agt_sim(200, "horizon", seed = 1)
fit <- agt_horizon_fit(s$data, weight = "n_runs", weight_type = "frequency")
coef(fit)
#>       icpt     lslope 
#>  0.6053164 -0.8748565 
summary(fit)
#> <agt_horizon> model "logistic", n = 200; vcov "HC1", weights "frequency"
#>   h = 1.997514 hours ( 119.8509 min ),  95 pct CI 1.723963 to 2.31241 (fieller) 
#>   shape 0.8748565 ; h80 0.4095515 hours; wll -722.9725818 (descriptive fit, not
#>     a test)
#>   time range 0.01839867 to 30.27816 hours; converged TRUE 
#> Coefficients (vcov "HC1"):
#>          estimate  std_error      lower      upper
#> icpt    0.6053164 0.07238133  0.4625791  0.7480536
#> lslope -0.8748565 0.04376491 -0.9611616 -0.7885513
```

# Methods for objects of the idx\_ layer

Print, summary and `as.data.frame` methods for `idx_index`, `idx_rate`,
`idx_compare` and `idx_sim` objects, and the methods that refuse to mix
index concepts: arithmetic, comparisons and
[`c()`](https://rdrr.io/r/base/c.html) on `idx_index` or `idx_rate`
objects are errors; use
[`idx_compare()`](https://brassbe1982.github.io/AInferEcon/reference/idx_compare.md).

## Usage

``` r
# S3 method for class 'idx_index'
print(x, digits = 6, ...)

# S3 method for class 'idx_index'
summary(object, ...)

# S3 method for class 'summary.idx_index'
print(x, digits = 6, ...)

# S3 method for class 'idx_index'
as.data.frame(x, row.names = NULL, optional = FALSE, ...)

# S3 method for class 'idx_rate'
print(x, digits = 6, ...)

# S3 method for class 'idx_rate'
as.data.frame(x, row.names = NULL, optional = FALSE, ...)

# S3 method for class 'idx_compare'
print(x, digits = 6, ...)

# S3 method for class 'idx_compare'
as.data.frame(x, row.names = NULL, optional = FALSE, ...)

# S3 method for class 'idx_sim'
print(x, ...)

# S3 method for class 'idx_sim'
as.data.frame(x, row.names = NULL, optional = FALSE, ...)

# S3 method for class 'idx_index'
Ops(e1, e2)

# S3 method for class 'idx_rate'
Ops(e1, e2)

# S3 method for class 'idx_index'
c(...)

# S3 method for class 'idx_rate'
c(...)
```

## Arguments

- x, object:

  An object of the layer.

- digits:

  Number of significant digits printed.

- ...:

  Further arguments (ignored, or objects for
  [`c()`](https://rdrr.io/r/base/c.html)).

- row.names, optional:

  Passed to the data frame constructor.

- e1, e2:

  Operands.

## Value

`print` methods return `x` invisibly; `as.data.frame` methods a data
frame; `summary.idx_index` an object of class `summary.idx_index`. `Ops`
and `c` methods signal an error.

## Details

[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) of an
index writes the columns `concept` and `variant` on every row, so that
the label travels with the numbers.

## See also

Other idx:
[`idx_capability_map()`](https://brassbe1982.github.io/AInferEcon/reference/idx_capability_map.md),
[`idx_compare()`](https://brassbe1982.github.io/AInferEcon/reference/idx_compare.md),
[`idx_decline_rate()`](https://brassbe1982.github.io/AInferEcon/reference/idx_decline_rate.md),
[`idx_frontier()`](https://brassbe1982.github.io/AInferEcon/reference/idx_frontier.md),
[`idx_hedonic()`](https://brassbe1982.github.io/AInferEcon/reference/idx_hedonic.md),
[`idx_matched()`](https://brassbe1982.github.io/AInferEcon/reference/idx_matched.md),
[`idx_panel()`](https://brassbe1982.github.io/AInferEcon/reference/idx_panel.md),
[`idx_sim()`](https://brassbe1982.github.io/AInferEcon/reference/idx_sim.md),
[`idx_task()`](https://brassbe1982.github.io/AInferEcon/reference/idx_task.md),
[`idx_truth()`](https://brassbe1982.github.io/AInferEcon/reference/idx_truth.md)

## Examples

``` r
sim <- idx_sim(list(life = 8, n_pos = 4, n_periods = 12))   # noise-free (simulation)
mm <- idx_matched(sim)
head(as.data.frame(mm))
#>   period         yr    log_index     index           se           lo
#> 1      0 0.00000000  0.000000000 1.0000000 0.000000e+00  0.000000000
#> 2      1 0.08333333 -0.005833333 0.9941836 1.669238e-19 -0.005833333
#> 3      2 0.16666667 -0.011666667 0.9884011 3.217037e-19 -0.011666667
#> 4      3 0.25000000 -0.017500000 0.9826522 4.678975e-19 -0.017500000
#> 5      4 0.33333333 -0.023333333 0.9769368 6.051503e-19 -0.023333333
#> 6      5 0.41666667 -0.029166667 0.9712546 7.330545e-19 -0.029166667
#>             hi n_models n_matched concept      variant
#> 1  0.000000000       32        NA      MM Jevons chain
#> 2 -0.005833333       32        28      MM Jevons chain
#> 3 -0.011666667       32        28      MM Jevons chain
#> 4 -0.017500000       32        28      MM Jevons chain
#> 5 -0.023333333       32        28      MM Jevons chain
#> 6 -0.029166667       32        28      MM Jevons chain
summary(mm)
#> Price index, concept MM (matched-model): Jevons chain
#> Periods: 12 (0 to 11); models per period: 32 to 32
#> Trend decline rate: 0.07 log points per year (1.07251x; 6.76062% per year)
#> Data: simulation.
try(mm + mm)
#> Error : Arithmetic, comparisons and c() on idx_index objects are not defined: index concepts are never mixed. Use idx_compare() to put indices or rates side by side.
```

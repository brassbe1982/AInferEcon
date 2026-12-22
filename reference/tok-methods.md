# Print and summary methods for the tok\_ layer

Print methods for the classes `tok_price`, `tok_bill`, `tok_cache`,
`tok_batch`, `tok_threepart`, `tok_breakeven`, `tok_menu`, `tok_drift`
and `tok_sim`, and a summary method for `tok_bill` (a table by token
type). The printed assumptions are these: the request rule of the
long-prompt step, the sliding cache lifetime and the exponential gaps of
the hit-rate form are assumptions, not data.

## Usage

``` r
# S3 method for class 'tok_price'
print(x, ...)

# S3 method for class 'tok_bill'
print(x, ...)

# S3 method for class 'tok_bill'
summary(object, ...)

# S3 method for class 'summary.tok_bill'
print(x, ...)

# S3 method for class 'tok_cache'
print(x, ...)

# S3 method for class 'tok_batch'
print(x, ...)

# S3 method for class 'tok_threepart'
print(x, ...)

# S3 method for class 'tok_breakeven'
print(x, ...)

# S3 method for class 'tok_menu'
print(x, ...)

# S3 method for class 'tok_drift'
print(x, ...)

# S3 method for class 'tok_sim'
print(x, ...)
```

## Arguments

- x:

  An object of one of the classes above.

- ...:

  Ignored.

- object:

  A `tok_bill` object.

## Value

The print methods return `x` invisibly. `summary.tok_bill` returns an
object of class `summary.tok_bill`: a data frame with one row per token
type (`tokens`, `share`, `cost`, `cost_share`) and attributes `bill`,
`fees`, `P` and `P_tok`.

## See also

Other tok:
[`tok_batch_saving()`](https://brassbe1982.github.io/AInferEcon/reference/tok_batch_saving.md),
[`tok_bill()`](https://brassbe1982.github.io/AInferEcon/reference/tok_bill.md),
[`tok_cache_breakeven()`](https://brassbe1982.github.io/AInferEcon/reference/tok_cache_breakeven.md),
[`tok_drift()`](https://brassbe1982.github.io/AInferEcon/reference/tok_drift.md),
[`tok_effective_price()`](https://brassbe1982.github.io/AInferEcon/reference/tok_effective_price.md),
[`tok_menu()`](https://brassbe1982.github.io/AInferEcon/reference/tok_menu.md),
[`tok_price()`](https://brassbe1982.github.io/AInferEcon/reference/tok_price.md),
[`tok_sim()`](https://brassbe1982.github.io/AInferEcon/reference/tok_sim.md),
[`tok_subscription_breakeven()`](https://brassbe1982.github.io/AInferEcon/reference/tok_subscription_breakeven.md),
[`tok_threepart()`](https://brassbe1982.github.io/AInferEcon/reference/tok_threepart.md),
[`tok_truth()`](https://brassbe1982.github.io/AInferEcon/reference/tok_truth.md)

## Examples

``` r
# Illustrative prices and quantities (calibration, not data).
pr <- tok_price(p = c(`in` = 3, out = 15, cw = 3.75, cr = 0.3))
print(pr)
#> <tok_price> USD per 10^6 tokens
#>    in   out    cw    cr 
#>  3.00 15.00  3.75  0.30 
#>   tier: standard | region: global | cache lifetime: not stated 
summary(tok_bill(c(`in` = 1e5, out = 2e4, cw = 5e4, cr = 4e5), pr))
#> Bill by token type (USD; multipliers included, fees excluded)
#>  type tokens     share   cost cost_share
#>    in  1e+05 0.1754386 0.3000   0.330579
#>   out  2e+04 0.0350877 0.3000   0.330579
#>    cw  5e+04 0.0877193 0.1875   0.206612
#>    cr  4e+05 0.7017544 0.1200   0.132231
#> fees: 0 | bill: 0.9075 | P: 1.59211 | P_tok: 1.59211 
```

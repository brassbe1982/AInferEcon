# One-sided tests of the backfire conditions of token demand

One-sided t tests on the structural parameters of a
[`reb_elasticities()`](https://brassbe1982.github.io/AInferEcon/reference/reb_elasticities.md)
fit. In the token-rebound model a price cut raises spend if and only if
`epsilon > 1`; an efficiency gain at a given price raises tokens, and
spend, if and only if `epsilon + xi > 1`, that is `eta_E > 0`.

## Usage

``` r
reb_backfire(
  object,
  type = c("all", "token", "spend_price", "spend_efficiency", "tokens_not_dollars"),
  alpha = 0.05,
  threshold = 0,
  df = NULL
)
```

## Arguments

- object:

  A `reb_fit` from
  [`reb_elasticities()`](https://brassbe1982.github.io/AInferEcon/reference/reb_elasticities.md).

- type:

  Which test(s).

- alpha:

  Level of each one-sided test.

- threshold:

  Value of `eta_E` under the null of the token test.

- df:

  Degrees of freedom of the t reference; default the fit's (`Inf` gives
  the normal).

## Value

A data frame of class `c("reb_backfire", "data.frame")` with columns
`test`, `null`, `estimate`, `se`, `statistic`, `df`, `p_value`,
`reject`; attributes `alpha` and `threshold`.

## Details

Tests (`type`): `"token"`, H0 `eta_E <= threshold` against
`eta_E > threshold`; `"spend_efficiency"`, the same test (at a given
price spend moves with tokens); `"spend_price"`, H0 `epsilon <= 1`
against `epsilon > 1`, with the reverse row H0 `epsilon >= 1` against
`epsilon < 1`; `"tokens_not_dollars"`, H0 `eta_E <= 0` or `epsilon >= 1`
against `eta_E > 0` and `epsilon < 1`, an intersection-union test that
rejects when both one-sided tests reject at `alpha`; its level is at
most `alpha` with no multiplicity correction. This is the "tokens, not
dollars" hypothesis; it needs scope, `xi > 1 - epsilon > 0`. Token
backfire together with a fall of spend after a price cut occurs exactly
on `epsilon < 1 < epsilon + xi`; at `epsilon = 1` a price cut leaves
spend unchanged, and the strict alternative `epsilon < 1` excludes that
boundary. `"all"` returns every row.

`threshold = 0` is the backfire condition; any other value is reported
as `eta_E > threshold`, never as backfire. Not rejecting is not evidence
of the null: the print method says "not rejected". A fit with a unit
value is refused (`reb_error_index`); a fit without efficiency allows
`"spend_price"` only.

## See also

Other reb:
[`reb_decompose()`](https://brassbe1982.github.io/AInferEcon/reference/reb_decompose.md),
[`reb_elasticities()`](https://brassbe1982.github.io/AInferEcon/reference/reb_elasticities.md),
[`reb_iv()`](https://brassbe1982.github.io/AInferEcon/reference/reb_iv.md),
[`reb_methods`](https://brassbe1982.github.io/AInferEcon/reference/reb_methods.md),
[`reb_sim()`](https://brassbe1982.github.io/AInferEcon/reference/reb_sim.md),
[`reb_twolines()`](https://brassbe1982.github.io/AInferEcon/reference/reb_twolines.md),
[`reb_utest()`](https://brassbe1982.github.io/AInferEcon/reference/reb_utest.md)

## Examples

``` r
## Simulated panel (simulation inputs, not estimates).
s <- reb_sim("knife_edge", n_units = 60, n_periods = 10, seed = 3)
f <- reb_elasticities(s, tokens = "tokens", price = "price", efficiency = "efficiency",
  shifters = "shifter", id = "id", time = "time", fe = "twoway")
reb_backfire(f)
#> <reb_backfire> one-sided t tests at level 0.05; threshold for eta_E = 0
#>                 test                           null estimate      se statistic
#>                token eta_E <= 0 (epsilon + xi <= 1) -0.23392 0.19915  -1.17460
#>     spend_efficiency eta_E <= 0 (epsilon + xi <= 1) -0.23392 0.19915  -1.17460
#>          spend_price                   epsilon <= 1  0.93213 0.11227  -0.60458
#>  spend_price_reverse                   epsilon >= 1  0.93213 0.11227   0.60458
#>   tokens_not_dollars     eta_E <= 0 or epsilon >= 1       NA      NA  -1.17460
#>  df p_value     decision
#>  59 0.87757 not rejected
#>  59 0.87757 not rejected
#>  59 0.72611 not rejected
#>  59 0.27389 not rejected
#>  59 0.87757 not rejected
#> A null that is not rejected is not shown to hold.
```

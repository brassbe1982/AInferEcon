# Register a copula family for the dem\_ layer

Adds a dependence family to the copula registry used by
[`dem_twopart()`](https://brassbe1982.github.io/AInferEcon/reference/dem_twopart.md),
[`dem_select()`](https://brassbe1982.github.io/AInferEcon/reference/dem_select.md)
and
[`dem_copula()`](https://brassbe1982.github.io/AInferEcon/reference/dem_copula.md).
The contract of a family is exactly the field list of RoyAI's
`roy_dependence` objects, so a RoyAI family registers unchanged;
optional AInferEcon fields add a tail-safe log-scale h-function and
other conveniences.

## Usage

``` r
ie_register_copula(family, overwrite = FALSE)

ie_copulas()
```

## Arguments

- family:

  A list of class `"ie_copula"` or `"roy_dependence"` (RoyAI).

- overwrite:

  Replace a registered family of the same name?

## Value

`ie_register_copula()` returns the completed family invisibly.
`ie_copulas()` returns a data frame with one row per registered family
and columns `name`, `npar`, `sign`, `tail_safe` (whether a tail-safe
`log_h` is present) and `origin` (`"AInferEcon"`, `"RoyAI"` or
`"user"`).

## Details

A family is a list with the required fields `name`, `h(v, u, theta)`
(the conditional distribution Pr(V \<= v \| U = u) on uniforms, `v` the
participation uniform and `u` the intensity uniform), `npar`, `linkinv`,
`link`, `start` and `par_names`, optionally `tau(theta)` and
`cond_mean(c, theta, select)`, plus the optional AInferEcon fields
`hinv(w, u, theta)`, `log_h(a1, a2, theta)` (returning `list(lh, lhc)` =
log h and log(1 - h) on two-tailed uniforms `list(lu, ls, z)`),
`tau_inv(tau)`, `sign`, `indep`, `lower`, `upper` and `exchangeable`.
Missing optional fields take these defaults: `hinv` by bisection (60
halvings), `log_h` from the plain `h` (with a one-time message that the
family is not tail-safe), `tau_inv` by
[`uniroot()`](https://rdrr.io/r/stats/uniroot.html) on the link scale.

On registration the family is validated: required fields and their
types, `link(linkinv(eta)) = eta`, `h` in \[0, 1\] and non-decreasing in
`v` on a 9 x 9 grid, the normalisation `int h(v, u, theta) du = v`
(which catches a swapped argument order), and the optional `hinv` and
`log_h` against `h`.

The registry functions belong to the package core (`ie_`); in version
0.0.0.9003 they are defined in the file of the `dem_` layer.

## See also

Other dem:
[`dem-methods`](https://brassbe1982.github.io/AInferEcon/reference/dem-methods.md),
[`dem_copula()`](https://brassbe1982.github.io/AInferEcon/reference/dem_copula.md),
[`dem_elasticity()`](https://brassbe1982.github.io/AInferEcon/reference/dem_elasticity.md),
[`dem_icc()`](https://brassbe1982.github.io/AInferEcon/reference/dem_icc.md),
[`dem_mean()`](https://brassbe1982.github.io/AInferEcon/reference/dem_mean.md),
[`dem_select()`](https://brassbe1982.github.io/AInferEcon/reference/dem_select.md),
[`dem_sim()`](https://brassbe1982.github.io/AInferEcon/reference/dem_sim.md),
[`dem_truth()`](https://brassbe1982.github.io/AInferEcon/reference/dem_truth.md),
[`dem_twopart()`](https://brassbe1982.github.io/AInferEcon/reference/dem_twopart.md)

## Examples

``` r
ie_copulas()
#>            name npar sign tail_safe     origin
#> 1  independence    0    0      TRUE AInferEcon
#> 2      gaussian    1    0      TRUE AInferEcon
#> 3         frank    1    0      TRUE AInferEcon
#> 4       clayton    1    1      TRUE AInferEcon
#> 5     clayton90    1   -1      TRUE AInferEcon
#> 6    clayton180    1    1      TRUE AInferEcon
#> 7    clayton270    1   -1      TRUE AInferEcon
#> 8        gumbel    1    1      TRUE AInferEcon
#> 9      gumbel90    1   -1      TRUE AInferEcon
#> 10    gumbel180    1    1      TRUE AInferEcon
#> 11    gumbel270    1   -1      TRUE AInferEcon
#> 12          joe    1    1      TRUE AInferEcon
#> 13        joe90    1   -1      TRUE AInferEcon
#> 14       joe180    1    1      TRUE AInferEcon
#> 15       joe270    1   -1      TRUE AInferEcon
## a RoyAI-style Gaussian family (tau-free, correlation parameter) under a new name
g <- structure(list(name = "my_gaussian", npar = 1L, par_names = "rho",
  h = function(v, u, theta) pnorm((qnorm(v) - theta * qnorm(u)) / sqrt(1 - theta^2)),
  linkinv = tanh, link = atanh, start = 0,
  tau = function(theta) 2 / pi * asin(theta)), class = "roy_dependence")
ie_register_copula(g, overwrite = TRUE)
ie_copulas()[ie_copulas()$name == "my_gaussian", ]
#>           name npar sign tail_safe origin
#> 16 my_gaussian    1    0     FALSE  RoyAI
```

# True values of the gro_sim designs

Returns the closed-form truths of a
[`gro_sim()`](https://brassbe1982.github.io/AInferEcon/reference/gro_sim.md)
design, from a `gro_sim` object or from a design and its overrides.

## Usage

``` r
gro_truth(x = NULL, design = NULL, par = NULL)
```

## Arguments

- x:

  `NULL`, a `gro_sim` object, or a design name.

- design:

  `"convergence"` or `"divide"` when `x` is `NULL`.

- par:

  Overrides of the design's defaults when `x` is not a `gro_sim` object.

## Value

A named list (see Details). Values are truths computed from simulation
inputs.

## Details

`"convergence"`: `design`, `g_YH`, `conv`, `hl`, `KY` (from
[`gro_bgp()`](https://brassbe1982.github.io/AInferEcon/reference/gro_bgp.md)),
`slope_lin = -(1 - exp(-conv span))/span` (the linearised
beta-convergence coefficient) and `slope_pop`, the population OLS slope
of `growth` on `lnYH0` (`Cov/Var` over `nrm ~ N(0, 1)` by
[`stats::integrate()`](https://rdrr.io/r/stats/integrate.html), relative
tolerance 1e-12). `"divide"`: `design`, `slope_pop` (the population OLS
slope of `lnYH` on the gap over the uniform gap distribution; `-a` under
Cobb-Douglas, `-a/(1 - a)` in the capital regime) and `a`.

## See also

Other gro:
[`gro_bgp()`](https://brassbe1982.github.io/AInferEcon/reference/gro_bgp.md),
[`gro_compute_threshold()`](https://brassbe1982.github.io/AInferEcon/reference/gro_compute_threshold.md),
[`gro_divide()`](https://brassbe1982.github.io/AInferEcon/reference/gro_divide.md),
[`gro_ideas()`](https://brassbe1982.github.io/AInferEcon/reference/gro_ideas.md),
[`gro_labour_share()`](https://brassbe1982.github.io/AInferEcon/reference/gro_labour_share.md),
[`gro_output()`](https://brassbe1982.github.io/AInferEcon/reference/gro_output.md),
[`gro_sim()`](https://brassbe1982.github.io/AInferEcon/reference/gro_sim.md),
[`gro_transition()`](https://brassbe1982.github.io/AInferEcon/reference/gro_transition.md)

## Examples

``` r
gro_truth("convergence")   # slope_pop -0.0420336202813 (simulation)
#> $design
#> [1] "convergence"
#> 
#> $g_YH
#> [1] 0.07792537
#> 
#> $conv
#> [1] 0.09241
#> 
#> $hl
#> [1] 7.500781
#> 
#> $KY
#> [1] 1.45006
#> 
#> $slope_lin
#> [1] -0.04212398
#> 
#> $slope_pop
#> [1] -0.04203362
#> 
gro_truth("divide", par = list(sigma_HT = 0.5))$slope_pop
#> [1] -0.4150631
```

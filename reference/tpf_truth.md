# True values of a tpf_sim design

The truths of the
[`tpf_sim()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_sim.md)
designs (simulation inputs and their implications). `"cost_min"`:
`design`, `a`, `sigma`, `r`, `alpha_T_med` (= plogis(sigma logit a), the
token share at relative price 1) and `plim_noE` (= sigma - (sigma - 1)
sdlog_E^2/(sd_rel^2 + sdlog_E^2), the probability limit of the
relative-demand slope when E is omitted). `"hours_fixed"`: `design`,
`a`, `sigma`, `r`. `"ttc"`: `design`, `psi0`, `psi`.

## Usage

``` r
tpf_truth(x = NULL, design = NULL, par = list())
```

## Arguments

- x:

  Optional
  [`tpf_sim()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_sim.md)
  object; its design and parameters are used.

- design:

  Design name, when `x` is not given.

- par:

  Named list overriding the parameters.

## Value

A named list.

## See also

Other tpf:
[`tpf_ces()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_ces.md),
[`tpf_elasticity()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_elasticity.md),
[`tpf_fit()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_fit.md),
[`tpf_sim()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_sim.md),
[`tpf_ttc()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_ttc.md),
[`tpf_ttc_optimum()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_ttc_optimum.md)

## Examples

``` r
tpf_truth(design = "cost_min")
#> $design
#> [1] "cost_min"
#> 
#> $a
#> [1] 0.3
#> 
#> $sigma
#> [1] 0.6
#> 
#> $r
#> [1] -0.6666667
#> 
#> $alpha_T_med
#> [1] 0.3755737
#> 
#> $plim_noE
#> [1] 0.6493151
#> 
tpf_truth(design = "ttc", par = list(psi = 1))
#> $design
#> [1] "ttc"
#> 
#> $psi0
#> [1] -6
#> 
#> $psi
#> [1] 1
#> 
```

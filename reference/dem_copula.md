# A copula family bound to a parameter value

Returns a registered copula family
([`ie_copulas()`](https://brassbe1982.github.io/AInferEcon/reference/ie_register_copula.md))
bound to a value of its parameter, given either on the natural scale
(`theta`) or as Kendall's tau (`tau`). The object carries the
h-function, its inverse and a simulator in DEM argument order: the first
argument is the participation uniform, the second (conditioning)
argument the intensity uniform.

## Usage

``` r
dem_copula(family, rotation = 0, theta = NULL, tau = NULL)
```

## Arguments

- family:

  A registered family name (see
  [`ie_copulas()`](https://brassbe1982.github.io/AInferEcon/reference/ie_register_copula.md)),
  or an `ie_copula` / `roy_dependence` object.

- rotation:

  0, 90, 180 or 270; allowed for `clayton`, `gumbel` and `joe` only.
  `family = "clayton90"` is the same as
  `family = "clayton", rotation = 90`.

- theta:

  Copula parameter on the natural scale.

- tau:

  Kendall's tau. Exactly one of `theta` and `tau` is given (none for the
  independence family).

## Value

An object of class `"dem_copula"`: a list with `family` (the registry
entry), `rotation`, `theta`, `tau_K` and the functions `h(v, u)`,
`hinv(w, u)` and `sim(n)`. `sim(n)` draws u2 and u3 from U(0, 1), in
that order, and returns `u1 = hinv(u3, u2)` and `u2` (a two-column
matrix); it uses the caller's random-number stream.

## Details

Rotations by 90, 180 and 270 degrees are defined in DEM order and
coincide with VineCopula's rotated families. RoyAI writes its copula
with the outcome first, so RoyAI's "90-degree" Clayton and Gumbel are
DEM's 270-degree families.

## See also

Other dem:
[`dem-methods`](https://brassbe1982.github.io/AInferEcon/reference/dem-methods.md),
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
cop <- dem_copula("clayton", tau = 0.4)
cop$theta
#> [1] 1.333333
cop$h(c(0.2, 0.9), c(0.7, 0.1))
#> [1] 0.04766724 0.98786557
set.seed(1); head(cop$sim(5))
#>              u1        u2
#> [1,] 0.78968923 0.2655087
#> [2,] 0.91636645 0.3721239
#> [3,] 0.71590037 0.5728534
#> [4,] 0.80079709 0.9082078
#> [5,] 0.07095392 0.2016819
dem_copula("gumbel", rotation = 270, tau = -0.4)$theta
#> [1] 1.666667
```

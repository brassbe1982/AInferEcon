# Idea production with research hours and agent compute

Static evaluation of the ideas equation of the tokens-as-technology
growth model with a research-productivity constant:
`Zdot = A_Z Z^varsigma R_Z^nu_A`, `R_Z = H_Z + zeta K_cZ`, where
research hours and agent compute are perfect substitutes (an assumption)
and `zeta` converts agent compute into hour equivalents. Returns the
flow `Zdot`, the growth rate `g_Z = Zdot/Z`, the agent share
`s_A = zeta K_cZ/R_Z` and the elasticities of `Zdot`:
`e_H = nu_A (1 - s_A)` with respect to research hours, `e_K = nu_A s_A`
with respect to agent compute and `e_Z = varsigma` with respect to
knowledge. Since `e_H > 0` at every finite `K_cZ`, idea production never
stops depending on researchers at finite compute.

## Usage

``` r
gro_ideas(Z, H_Z, K_cZ, par, growth = NULL)

# S3 method for class 'gro_ideas'
print(x, ...)
```

## Arguments

- Z:

  Knowledge, `> 0`.

- H_Z:

  Research hours, `>= 0`.

- K_cZ:

  Compute capital used by research agents, `>= 0`. `Z`, `H_Z` and `K_cZ`
  are recycled to a common length; `R_Z` must be `> 0`.

- par:

  Named list with `zeta` (`>= 0`), `varsigma` (`< 1`), `nu_A` (`> 0`)
  and `A_Z` (default 1); other `gro_` parameters are allowed and
  ignored.

- growth:

  `NULL` or a list with `g_H`, `g_KcZ` and `g_zeta` (growth rates per
  year; a missing entry is 0).

- x:

  An object of class `gro_ideas`.

- ...:

  Ignored.

## Value

An object of class `gro_ideas`: a list with `Zdot`, `g_Z`, `R_Z`, `s_A`,
`e_H`, `e_K`, `e_Z` and, with `growth`, `g_R_inf` and `g_Z_inf`.

## Details

With `growth`, the asymptotic growth of the research input is
`g_R_inf = max(g_H if H_Z > 0, g_zeta + g_KcZ if zeta K_cZ > 0)`, and
`g_Z_inf = nu_tilde max(g_R_inf, 0)` with
`nu_tilde = nu_A/(1 - varsigma)`. When `g_R_inf <= 0`, `g_Z` tends to 0
(`Zdot > 0` always).

Units: `Zdot` and `g_Z` depend on the units of `H_Z` and `zeta K_cZ`
through `A_Z` (measuring the research input in units u times smaller is
the same economy only with `A_Z` multiplied by `u^(-nu_A)`); rescaling
`Z` by c is equivalent, in this equation, to multiplying `A_Z` by
`c^(1 - varsigma)`. Shares, elasticities and `g_Z_inf` are unit-free.
Report `Zdot` and `g_Z` with the normalisation and the value of `A_Z`.

## See also

Other gro:
[`gro_bgp()`](https://brassbe1982.github.io/AInferEcon/reference/gro_bgp.md),
[`gro_compute_threshold()`](https://brassbe1982.github.io/AInferEcon/reference/gro_compute_threshold.md),
[`gro_divide()`](https://brassbe1982.github.io/AInferEcon/reference/gro_divide.md),
[`gro_labour_share()`](https://brassbe1982.github.io/AInferEcon/reference/gro_labour_share.md),
[`gro_output()`](https://brassbe1982.github.io/AInferEcon/reference/gro_output.md),
[`gro_sim()`](https://brassbe1982.github.io/AInferEcon/reference/gro_sim.md),
[`gro_transition()`](https://brassbe1982.github.io/AInferEcon/reference/gro_transition.md),
[`gro_truth()`](https://brassbe1982.github.io/AInferEcon/reference/gro_truth.md)

## Examples

``` r
## Test values (calibration): Zdot 0.933032991537, s_A 0.2, g_Z_inf 0.04
gro_ideas(Z = 2, H_Z = 0.1, K_cZ = 0.05,
          par = list(zeta = 0.5, varsigma = 0.5, nu_A = 0.2),
          growth = list(g_H = 0.01, g_KcZ = 0.10, g_zeta = 0))
#> Idea production (gro_ideas), A_Z = 1 
#>   Zdot: 0.933033   g_Z: 0.466516   R_Z: 0.125 
#>   agent share s_A: 0.2 
#>   elasticities of Zdot: hours 0.16 , agent compute 0.04 , knowledge 0.5 
#>   asymptotic: g_R_inf 0.1 , g_Z_inf 0.04 
#>   Zdot and g_Z depend on the units of the research input through A_Z.
```

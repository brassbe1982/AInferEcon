# Compute thresholds supported by the corrected ideas equation

Replaces "the compute level at which ideas stop depending on
researchers", which does not exist when hours and agent compute are
perfect substitutes, by the thresholds that the model supports, all in
closed form:

## Usage

``` r
gro_compute_threshold(
  par,
  H_Z,
  K_cZ = NULL,
  share = 0.5,
  tol_elast = NULL,
  growth = NULL,
  tokens = c("capital", "exogenous"),
  w = NULL,
  uc_c = NULL
)

# S3 method for class 'gro_threshold'
print(x, ...)
```

## Arguments

- par:

  Named list of `gro_` parameters (see
  [`gro_bgp()`](https://brassbe1982.github.io/AInferEcon/reference/gro_bgp.md));
  needs `zeta`, `varsigma` and `nu_A`, and `alpha_K` and `a` for the
  threshold.

- H_Z:

  Research hours, `> 0`.

- K_cZ:

  `NULL` or agent compute, `>= 0`.

- share:

  Target agent share, in (0, 1). Default 0.5.

- tol_elast:

  `NULL` or a target elasticity in (0, `nu_A`).

- growth:

  `NULL` or a list with `g_H`, `g_KcZ` and `g_zeta` (needs `K_cZ`).

- tokens:

  `"capital"` (default) or `"exogenous"`.

- w, uc_c:

  `NULL`, or the wage and the user cost of compute capital per unit per
  year in output units (`> 0`). Both or neither.

- x:

  An object of class `gro_threshold`.

- ...:

  Ignored.

## Value

An object of class `gro_threshold`: a list with `K_cZ_share`, `s_A`,
`elast_H`, `K_cZ_elast`, `tau_cross`, `LS_inf`, `nu_A_star`, `Theta`,
`status`, `cost_ratio` and `priced_out` (`NA` where an input is
missing).

## Details

- `K_cZ_share = share/(1 - share) H_Z/zeta`: agent compute at which
  agents supply the fraction `share` of the effective research input;

- `s_A` and `elast_H = nu_A (1 - s_A)` at the given `K_cZ`: the agent
  share and the elasticity of `Zdot` with respect to research hours
  (`> 0` at every finite `K_cZ`);

- `K_cZ_elast = H_Z (nu_A/tol_elast - 1)/zeta`: agent compute at which
  that elasticity falls to `tol_elast`;

- `tau_cross = (log(share/(1 - share)) - log(zeta K_cZ/H_Z))/(g_zeta + g_KcZ - g_H)`:
  the date at which the agent share reaches `share` (`Inf` if the
  denominator is `<= 0`; negative if already passed). It is a date
  computed from levels: it depends on the calibrated `zeta` and is
  reported with the normalisation of the research inputs;

- `nu_A_star = (1 - varsigma)(1 - abar_K_inf)`, `Theta` and `LS_inf`:
  the explosion threshold on `nu_A` in the capital regime; in the
  exogenous regime, which has no feedback from output to research, they
  are `Inf`, `NA` and `NA`. `nu_A > 1` is neither necessary nor
  sufficient for explosive growth;

- `cost_ratio = zeta w/uc_c` and `priced_out = uc_c/zeta < w`: the cost
  corner, a static diagnostic (a cost-minimising lab hires no
  researchers when an effective research hour from compute costs less
  than the wage); the dynamics keep fixed research shares (assumption);

- `status`: the
  [`gro_bgp()`](https://brassbe1982.github.io/AInferEcon/reference/gro_bgp.md)
  status when `par` is complete, else `NA`.

The default `tokens = "capital"` differs from the other `gro_` functions
on purpose: `nu_A_star`, `Theta` and `LS_inf` exist only when tokens
come from accumulated compute.

## See also

Other gro:
[`gro_bgp()`](https://brassbe1982.github.io/AInferEcon/reference/gro_bgp.md),
[`gro_divide()`](https://brassbe1982.github.io/AInferEcon/reference/gro_divide.md),
[`gro_ideas()`](https://brassbe1982.github.io/AInferEcon/reference/gro_ideas.md),
[`gro_labour_share()`](https://brassbe1982.github.io/AInferEcon/reference/gro_labour_share.md),
[`gro_output()`](https://brassbe1982.github.io/AInferEcon/reference/gro_output.md),
[`gro_sim()`](https://brassbe1982.github.io/AInferEcon/reference/gro_sim.md),
[`gro_transition()`](https://brassbe1982.github.io/AInferEcon/reference/gro_transition.md),
[`gro_truth()`](https://brassbe1982.github.io/AInferEcon/reference/gro_truth.md)

## Examples

``` r
BC <- list(alpha_K = 0.33, a = 0.30, s_K = 0.20, delta_K = 0.05, g_H = 0.01,
           g_E = 0.02, g_chi = 0.05, s_c = 0.10, s_Z = 0.20, chi_u = 1,
           zeta = 0.5, varsigma = 0.5, nu_A = 0.1)
## Test values (calibration): nu_A_star 0.2345, tau_cross 23.1049060187
gro_compute_threshold(BC, H_Z = 0.1, K_cZ = 0.05, tol_elast = 0.01,
                      growth = list(g_H = 0.01, g_KcZ = 0.07, g_zeta = 0),
                      w = 2, uc_c = 0.8)
#> Compute thresholds (gro_compute_threshold)
#>   agent compute for the target share: 0.2 
#>   at K_cZ: s_A 0.2 , elasticity w.r.t. research hours 0.08 
#>   K_cZ_elast: 1.8 
#>   tau_cross: 23.104906 years (a date: it depends on the levels and their units)
#>   explosion threshold nu_A_star: 0.2345  Theta: 0.42643923  LS_inf: 0.469 
#>   gro_bgp status: finite 
#>   cost corner: cost_ratio 1.25 , priced_out TRUE (static diagnostic)
```

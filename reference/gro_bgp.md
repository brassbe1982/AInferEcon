# Asymptotic balanced growth path and the explosion index Theta

Classifies the long run of the token-augmented growth model and returns
its asymptotic balanced growth path (ABGP) analytically. The model is
`Y = Z K_Y^alpha_K X^(1 - alpha_K)` (CES composite of hours and
effective tokens), `dK/dtau = s_K Y - delta_K K`, and, with
`ideas = TRUE`, the semi-endogenous ideas equation
`dZ/dtau = A_Z Z^varsigma R_Z^nu_A` with `R_Z = H_Z + zeta K_cZ` and
`varsigma < 1`. Time is in years and every growth rate is a continuous
rate per year.

## Usage

``` r
gro_bgp(par, tokens = c("exogenous", "capital"), ideas = TRUE, init = NULL)

# S3 method for class 'gro_bgp'
print(x, ...)
```

## Arguments

- par:

  Named list of parameters. Always `alpha_K` (`0 <= alpha_K < 1`), `a`
  (in (0, 1)), `s_K` (in (0, 1)) and `delta_K` (`>= 0`); `sigma_HT`
  (default 1). Capital regime: `s_c` (in (0, 1)), `chi_u` (`> 0`), `s_Z`
  (`0 <= s_Z < 1`; required with ideas, default 0 otherwise). Ideas:
  `varsigma` (`< 1`), `nu_A` (`> 0`), `zeta` (`>= 0`), `A_Z` (default
  1). Growth rates per year (default 0): `g_H`, `g_E`, `g_T`, `g_chi`,
  `g_zeta`, `g_KcZ` and `g_Z` (used only when `ideas = FALSE`). No
  default is an economic value.

- tokens:

  `"exogenous"` (default) or `"capital"`.

- ideas:

  `TRUE` (default): knowledge follows the ideas equation; `FALSE`: `Z`
  grows at the exogenous rate `g_Z`.

- init:

  `NULL` or a named list of levels at tau = 0 (`K`, `H`, `E`, `T`, `Z`,
  `H_Z`, `K_cZ`); used for the presence rule and for `A_K`.

- x:

  An object of class `gro_bgp`.

- ...:

  Ignored.

## Value

An object of class `gro_bgp`: a list with `status`, `g_Y`, `g_K`, `g_YH`
(= g_Y - g_H), `g_Z`, `g_R`, `g_X`, `g_T`, `KY`, `research` ("agents",
"hours", "none", "exogenous"), `has_hours`, `has_agents`, `Theta`,
`abar_K_inf`, `LS_inf`, `drv`, `slope_inf`, `c_inf`, `roots`,
`root_slopes`, `root_stable`, `continuum`, `Z_unbounded`, `ev`, `Jac`,
`conv_ev`, `rmix`, `conv`, `conv_mode`, `conv_K`, `hl`, `A_K`, `g_AK`,
`g_hours`, `ld_limit`, `message`, `tokens`, `ideas` and `par`.
Quantities that do not exist for the status are `NA` (`Jac` is `NULL`
outside the agents case).

## Details

**Growth map.** A candidate common growth rate `g` of Y and K is mapped
to `gmap(g) = g_Z(g) + alpha_K g + (1 - alpha_K) g_X(g)`; an ABGP rate
is a fixed point. The map is piecewise linear; its roots, their slopes
and their stability (`root_stable`: TRUE stable, FALSE unstable, `NA`
neutral, that is at the end of a continuum with the map below the
identity on the other side) and its slope `slope_inf` and intercept
`c_inf` on the last interval give the status.

**Theta trichotomy.** In the capital regime with agent compute in
research, `Theta = nu_tilde/(1 - abar_K_inf)` with
`nu_tilde = nu_A/(1 - varsigma)`. Under non-negative drivers:
`Theta < 1` gives a unique ABGP, globally asymptotically stable without
research hours; `Theta > 1` a finite-time singularity (Type II);
`Theta = 1` a knife-edge (Type I with positive drivers; level-dependent
growth without them). The `Theta > 1` and `Theta = 1` results are
supported numerically, not proved.

**Statuses.** `"finite"` (unique ABGP), `"level_dependent"` (the
long-run rate depends on levels), `"explosive_I"` (growth rates rise
without bound, no finite-time blow-up), `"explosive_II"` (finite-time
singularity), `"conditional"` (a stable ABGP next to an unstable root:
starts beyond the stable manifold of the saddle explode),
`"undetermined"` (the growth map does not decide: some starts may
converge toward a neutral root and others explode; run
[`gro_transition()`](https://brassbe1982.github.io/AInferEcon/reference/gro_transition.md)
from stated levels), `"none"` and `"multiple"` (not expected with
non-negative drivers; returned with a warning). `delta_K + g_Y* < 0` at
a finite ABGP gives `"none"`; `|delta_K + g_Y*| <= 1e-14` keeps the
status with `KY = Inf` and a message.

**Knife-edge row.** With `slope_inf = 1`, `c_inf < 0` and a continuum
that ends at a root (the knife-edge `Theta = 1` under `sigma_HT < 1`
with a neutral root), the status is `"level_dependent"`, which the
transition paths of
[`gro_transition()`](https://brassbe1982.github.io/AInferEcon/reference/gro_transition.md)
confirm.

**Presence of the research inputs.** With `init = NULL` research hours
are present, and agent compute is present iff `zeta > 0` (and
`s_Z s_c > 0` in the capital regime). With `init`, hours are present iff
`init$H_Z > 0`, and agent compute iff `init$K_cZ > 0` (exogenous regime)
or `zeta s_Z s_c > 0` (capital regime).

**Convergence** (`sigma_HT = 1` only). `ev` are the eigenvalues of the
linearised (ln KY, ln g_Z) system, `conv_ev = -max(ev)`, and with both
research inputs present `conv = min(conv_ev, rmix)`, where the minority
input's share decays at `rmix = |g_A* - g_H|`; `hl = log(2)/conv`.
`conv_mode` names the binding mode ("K/Y", "ideas", "K/Y-ideas" or
"research mix"); a reported half-life should name it.

**Level-dependent AK cases** (capital regime, `ideas = FALSE`,
`sigma_HT != 1`): with `init`, `A_K` (productivity of capital in the AK
limit, at tau = 0), `g_AK = s_K A_K - delta_K`, the rate of the hours
branch `g_hours = g_H - g_E - g_chi` (the kink of the growth map; with
`A_K` constant, `g_Z = -(1 - alpha_K)(g_E + g_chi)`), the long-run `g_Y`
(`max(g_AK, g_hours)` for `sigma_HT > 1`, `min(g_AK, g_hours)` for
`sigma_HT < 1`) and `ld_limit`. With `g_E + g_chi = 0`, `g_hours = g_H`.
For `sigma_HT < 1` the hours limit needs `delta_K + g_hours > 0`;
otherwise `K/Y` rises without bound, `g_K` tends to `-delta_K` and `g_Y`
to `(1 - alpha_K) g_hours - alpha_K delta_K`; `KY` is then `Inf` and a
message says so.

**Units.** Every output of `gro_bgp` is asymptotic, and `A_Z` does not
enter its computations. Its outputs are unit-free, except the long-run
growth rates of the level-dependent cases: the AK `g_Y` needs `init`
(the levels of `Z` and `E`) and depends on them and on `chi_u`, and at
the knife-edge `Theta = 1` without drivers the long-run rate depends on
`A_Z`, `zeta`, `H`, `E` and `chi_u`; `gro_bgp` returns `g_Y` as `NA`
there. A long-run rate of a level-dependent case is reported together
with the levels it depends on. The print method states which case
applies.

The outputs are analytic results computed from the inputs; with
calibrated inputs they are calibration results, never estimates or
forecasts. Only `status` is a classification; `"undetermined"` is not a
classification of the economy.

## See also

Other gro:
[`gro_compute_threshold()`](https://brassbe1982.github.io/AInferEcon/reference/gro_compute_threshold.md),
[`gro_divide()`](https://brassbe1982.github.io/AInferEcon/reference/gro_divide.md),
[`gro_ideas()`](https://brassbe1982.github.io/AInferEcon/reference/gro_ideas.md),
[`gro_labour_share()`](https://brassbe1982.github.io/AInferEcon/reference/gro_labour_share.md),
[`gro_output()`](https://brassbe1982.github.io/AInferEcon/reference/gro_output.md),
[`gro_sim()`](https://brassbe1982.github.io/AInferEcon/reference/gro_sim.md),
[`gro_transition()`](https://brassbe1982.github.io/AInferEcon/reference/gro_transition.md),
[`gro_truth()`](https://brassbe1982.github.io/AInferEcon/reference/gro_truth.md)

## Examples

``` r
B  <- list(alpha_K = 0.33, a = 0.30, s_K = 0.20, delta_K = 0.05)
BC <- c(B, list(g_H = 0.01, g_E = 0.02, g_chi = 0.05, s_c = 0.10, s_Z = 0.20,
                chi_u = 1, zeta = 0.5, varsigma = 0.5, nu_A = 0.1))
## Test values (calibration): Theta 0.426439232409, g_Y 0.0697397769517
gro_bgp(BC, "capital")
#> Asymptotic balanced growth (gro_bgp), tokens: capital  ideas: TRUE 
#>   status: finite - unique asymptotic balanced growth path 
#>   Theta: 0.42643923 
#>   g_Y: 0.069739777  g_YH: 0.059739777  g_Z: 0.013947955  KY: 1.6702887 
#>   research: agents 
#>   conv: 0.0037850662  half-life: 183.12683 years, mode: K/Y-ideas 
#>   growth map: slope_inf 0.731 , c_inf 0.01876 , roots 0.069739777 
#>   Asymptotic, unit-free results computed from the inputs; not estimates.
## Theta = 1 with positive drivers: "explosive_I"
gro_bgp(utils::modifyList(BC, list(nu_A = 0.2345)), "capital")$status
#> [1] "explosive_I"
```

# Transition path of the growth model by RK4 with an error check

Solves the model of
[`gro_bgp()`](https://brassbe1982.github.io/AInferEcon/reference/gro_bgp.md)
from the levels `init` on the interval from 0 to `horizon` years. The
state is `(ln K, ln Z)` (`ln K` alone when `ideas = FALSE`), and the
right-hand side is evaluated in logs only, so levels can exceed the
double range while growth rates stay finite.

## Usage

``` r
gro_transition(
  par,
  init,
  tokens = c("exogenous", "capital"),
  ideas = TRUE,
  horizon = 100,
  step = 0.05,
  tol = 1e-08,
  max_halvings = 8,
  out_step = 1,
  g_max = 5
)

# S3 method for class 'gro_path'
print(x, ...)

# S3 method for class 'gro_path'
summary(object, ...)

# S3 method for class 'summary.gro_path'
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

- init:

  Named list of levels at tau = 0: `K`, `H` (`> 0`) and `E` (default 1).
  Exogenous regime: `T` (`> 0`), and with ideas `K_cZ` (`>= 0`, default
  0). Ideas: `Z` (`> 0`) and `H_Z` (`>= 0`), with `R_Z(0) > 0`. Without
  ideas: `Z` (default 1). In the capital regime `T` and `K_cZ` are
  computed from `K` and must not be given.

- tokens:

  `"exogenous"` (default) or `"capital"`.

- ideas:

  `TRUE` (default): knowledge follows the ideas equation; `FALSE`: `Z`
  grows at the exogenous rate `g_Z`.

- horizon:

  Length of the run in years, `> 0`. Default 100.

- step:

  Initial RK4 step in years, `> 0`. Default 0.05. (Not called h: h is
  the agent 50% time horizon.)

- tol:

  Tolerance on `err`, in log units, `> 0`. Default 1e-8.

- max_halvings:

  Maximum number of step halvings, a whole number `>= 0`. Default 8.

- out_step:

  Spacing of the output rows in years, `> 0`. Default 1.

- g_max:

  Stop when a growth rate exceeds this value per year in absolute value,
  `> 0`. Default 5.

- x:

  An object of class `gro_path`.

- ...:

  Ignored.

- object:

  An object of class `gro_path`.

## Value

An object of class `gro_path`: a list with `path` (data frame: `tau`,
`K`, `Z`, `Y`, `H`, `E`, `T`, `KY`, `g_Y`, `g_K`, `g_Z`, `g_R`, `s_A`,
`alpha_T`, `LS`, `w`, `lnY_per_H`), `status` ("ok", "tolerance_not_met",
"g_max_exceeded"), `tol_met`, `err`, `step`, `halvings`, `tau_stop`,
`tau_star_est`, `bgp` (the
[`gro_bgp()`](https://brassbe1982.github.io/AInferEcon/reference/gro_bgp.md)
object, the classification), `message` and `settings`.

## Details

**Solver.** Classical fixed-step RK4 written in base R (no ODE package).
A run with step `s` takes `n = round(horizon/s)` steps, so its last time
is `n s` (reported in `settings`). Error check by step doubling: the
problem is integrated with `step` and `step/2`, and `err` is the largest
absolute difference of the log state at the common grid points, divided
by 15 (Richardson's estimate for the `step/2` run). If `err > tol`, the
step is halved, up to `max_halvings` times; the returned path is the
`step/2` run of the last pass, and `step` reports its step. If the
tolerance is still not met, `status` is `"tolerance_not_met"` with a
warning; `tol_met` is returned in every case.

**Stop at `g_max`.** After each step the right-hand side is evaluated at
the new state; if a growth rate is not finite or exceeds `g_max` in
absolute value the step is rejected and integration stops with status
`"g_max_exceeded"` and `tau_stop`, the last accepted time (0 if the
start already exceeds `g_max`). This status is **not** a classification:
it says only that a growth rate passed `g_max`. The classification is
`bgp$status` (from
[`gro_bgp()`](https://brassbe1982.github.io/AInferEcon/reference/gro_bgp.md)
with the same `init`). A convergent economy started far from its ABGP
can exceed `g_max`; the message then says to raise `g_max`.
`tau_star_est`, the zero of the line through `1/g` at the last two
accepted points (`g` the larger of the two state growth rates), is exact
for the self-similar Type II path and indicative otherwise.
`gro_transition()` does not decide between Type I and Type II;
[`gro_bgp()`](https://brassbe1982.github.io/AInferEcon/reference/gro_bgp.md)
does. Numerically, raising `g_max` moves `tau_stop` out by about
`log(10)/rate` per factor 10 under Type I and leaves `tau_star_est`
nearly unchanged under Type II.

**Output.** Rows at the fine-grid points 1, 1 + k, 1 + 2k, ..., with
`k = max(1, round(out_step/step))`, plus the last point. Growth columns
are the exact instantaneous rates, not differences.

**Units.** Every column, half-lives measured from given levels, and the
dates `tau_stop` and `tau_star_est` depend on the units of `H_Z`,
`zeta K_cZ`, `H` and `E T` and on `A_Z`: measuring the research input in
units u times smaller is the same economy only with `A_Z` multiplied by
`u^(-nu_A)`. In the ideas equation alone, rescaling `Z` by c is
equivalent to multiplying `A_Z` by `c^(1 - varsigma)` (the same `g_Z`
path), but `Z` also multiplies output, so `Y` differs. Report a
transition output with the unit normalisation and the value of `A_Z`.
Outputs are simulation results, never estimates.

**Changing `sigma_HT`.** `sigma_HT` is constant (an assumption). A
piecewise constant `sigma_HT` can be studied by chaining runs: the
levels of the last row of one run (`K`, `Z`, `H`, `E`, `T`, and `H_Z`
grown at `g_H`) are the `init` of the next, with time restarted at 0.

## See also

Other gro:
[`gro_bgp()`](https://brassbe1982.github.io/AInferEcon/reference/gro_bgp.md),
[`gro_compute_threshold()`](https://brassbe1982.github.io/AInferEcon/reference/gro_compute_threshold.md),
[`gro_divide()`](https://brassbe1982.github.io/AInferEcon/reference/gro_divide.md),
[`gro_ideas()`](https://brassbe1982.github.io/AInferEcon/reference/gro_ideas.md),
[`gro_labour_share()`](https://brassbe1982.github.io/AInferEcon/reference/gro_labour_share.md),
[`gro_output()`](https://brassbe1982.github.io/AInferEcon/reference/gro_output.md),
[`gro_sim()`](https://brassbe1982.github.io/AInferEcon/reference/gro_sim.md),
[`gro_truth()`](https://brassbe1982.github.io/AInferEcon/reference/gro_truth.md)

## Examples

``` r
## Test values (calibration); the path is a simulation output
BX <- list(alpha_K = 0.33, a = 0.30, s_K = 0.20, delta_K = 0.05,
           g_H = 0.01, g_E = 0.02, g_T = 0.20, g_Z = 0.01)
tr <- gro_transition(BX, init = list(K = 1, Z = 1, H = 1, E = 1, T = 1),
                     ideas = FALSE, horizon = 20, step = 0.1, out_step = 5)
tr$path[, c("tau", "KY", "g_Y")]
#>   tau       KY        g_Y
#> 1   0 1.000000 0.10841000
#> 2   5 1.166526 0.09898824
#> 3  10 1.271436 0.09431981
#> 4  15 1.337528 0.09175475
#> 5  20 1.379166 0.09026501
```

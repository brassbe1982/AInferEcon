# The Token Divide: output and wage gaps between two economies

Two economies, A (the reference) and B, are identical except for token
access; they share parameters, hours, `s_K`, `delta_K` and the knowledge
path `Z` (an assumption). Gaps are A minus B in logs.

## Usage

``` r
gro_divide(
  par,
  init = NULL,
  tokens = c("exogenous", "capital"),
  tgap = NULL,
  cgap = NULL,
  lag = NULL,
  lag_on = c("intensity", "level"),
  tau = 0,
  method = c("analytic", "path"),
  horizon = 100
)

# S3 method for class 'gro_divide'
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

  `NULL` or a named list of levels at tau = 0 (`K`, `H`, `E`, `T`, `Z`);
  required for `method = "path"`.

- tokens:

  `"exogenous"` (default) or `"capital"`.

- tgap, cgap, lag:

  Exactly one is given: `tgap`, log gap in `E T/H` (exogenous regime);
  `cgap`, log gap in `E chi_u` (capital regime); `lag`, in years. Gaps
  may be negative (B ahead of A).

- lag_on:

  `"intensity"` (default) or `"level"`.

- tau:

  Date at which A's intensity is evaluated (analytic, exogenous regime).
  Default 0.

- method:

  `"analytic"` (default) or `"path"`.

- horizon:

  Length of the path runs in years. Default 100.

- x:

  An object of class `gro_divide`.

- ...:

  Ignored.

## Value

An object of class `gro_divide`. Analytic: `tgap` or `cgap`,
`tgap_endog` (capital), `ygap_long`, `ygap_impact`, `wgap_long`,
`LS_gap`, `tph_A`, `tph_direction`, `ygap_limit`, `ggap` (= 0), `conv`,
`hl`. Path: `gaps` (data frame `tau`, `ygap`, `wgap`, `LS_A`, `LS_B`),
`path_A`, `path_B`. Both carry `method` and `tokens`.

## Details

`method = "analytic"`, exogenous regime (any `sigma_HT`): with `tgap`
(log gap in `E T/H`) or `lag` (`tgap = (g_E + g_T - g_H) lag` with
`lag_on = "intensity"`, or `(g_E + g_T) lag` with `lag_on = "level"`,
the definition of an earlier draft model), returns `ygap_long`, the gap
in log output per hour at equal K/Y;
`ygap_impact = (1 - alpha_K) ygap_long` at equal K; the wage gap
`wgap_long`; `LS_gap`; `tph_direction` (sign of `g_E + g_T - g_H`); and
`ygap_limit`, the limit of the gap at equal K/Y as tau grows, in that
direction: `a tgap` under Cobb-Douglas; with rising intensity `tgap` for
`sigma_HT > 1` and 0 for `sigma_HT < 1`; with falling intensity the
reverse; with constant intensity `ygap_long`. The gap is constant only
under Cobb-Douglas, but it is also permanent under `sigma_HT > 1` with
rising intensity and under `sigma_HT < 1` with falling intensity. Under
Cobb-Douglas, `conv = (1 - alpha_K)(delta_K + g_Y*)` and `hl` describe
the move from impact to the long run (exact for K/Y, approximately
exponential for the log gap). A's intensity at date `tau` is
`E(0) T(0)/H(0) exp((g_E + g_T - g_H) tau)` from `init`, with base 1
when `init` is `NULL`.

`method = "analytic"`, capital regime (`sigma_HT = 1` only): with `cgap`
(log gap in `E chi_u`, tokens per unit of compute capital) or `lag`
(`cgap = (g_E + g_chi) lag`), returns `tgap_endog = cgap/(1 - a)`,
`ygap_long = a cgap/(1 - a)` (accumulation amplifies the gap by
`1/(1 - a)`), `ygap_impact = (1 - alpha_K) a cgap`, `ggap = 0` and
`conv = (1 - a)(1 - alpha_K)(delta_K + g_Y*)`.

`method = "path"`: runs
[`gro_transition()`](https://brassbe1982.github.io/AInferEcon/reference/gro_transition.md)
with `ideas = FALSE` for A from `init` and for B from the same initial
`K`, with B's `T(0)` scaled by `exp(-tgap)` (exogenous regime) or its
`chi_u` by `exp(-cgap)` (capital regime), and returns the gap series on
the common output rows. It is the only method for the capital regime
with `sigma_HT != 1`. Knowledge must be common and exogenous: an `init`
with research inputs (`H_Z` or `K_cZ`) is an error. The path gaps are
simulation outputs; the analytic gaps are arithmetic on the inputs; none
is an estimate.

## See also

Other gro:
[`gro_bgp()`](https://brassbe1982.github.io/AInferEcon/reference/gro_bgp.md),
[`gro_compute_threshold()`](https://brassbe1982.github.io/AInferEcon/reference/gro_compute_threshold.md),
[`gro_ideas()`](https://brassbe1982.github.io/AInferEcon/reference/gro_ideas.md),
[`gro_labour_share()`](https://brassbe1982.github.io/AInferEcon/reference/gro_labour_share.md),
[`gro_output()`](https://brassbe1982.github.io/AInferEcon/reference/gro_output.md),
[`gro_sim()`](https://brassbe1982.github.io/AInferEcon/reference/gro_sim.md),
[`gro_transition()`](https://brassbe1982.github.io/AInferEcon/reference/gro_transition.md),
[`gro_truth()`](https://brassbe1982.github.io/AInferEcon/reference/gro_truth.md)

## Examples

``` r
BX <- list(alpha_K = 0.33, a = 0.30, s_K = 0.20, delta_K = 0.05,
           g_H = 0.01, g_E = 0.02, g_T = 0.20, g_Z = 0.01)
## Test value (calibration): Cobb-Douglas gap a tgap = 0.15
gro_divide(BX, tgap = 0.5)
#> Token Divide (gro_divide), method: analytic  tokens: exogenous 
#>   tgap 0.5  tph_A 1  intensity rising 
#>   ygap_long 0.15  ygap_impact 0.1005 
#>   wgap_long 0.15  LS_gap 0  ygap_limit 0.15 
#>   conv 0.09241  half-life 7.5007811 years
#>   Analytic result computed from the inputs; not an estimate.
gro_divide(utils::modifyList(BX, list(sigma_HT = 2)), tgap = 0.5)$ygap_limit
#> [1] 0.5
```

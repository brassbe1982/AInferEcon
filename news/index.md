# Changelog

## AInferEcon 0.1.0

First release. Compared with the development versions, no estimator,
simulator or truth function returns different numbers, except the
standard error of
[`dem_elasticity()`](https://brassbe1982.github.io/AInferEcon/reference/dem_elasticity.md)
for copulas without closed forms, which changes within numerical
tolerance (see below), and the long-run rate of
[`gro_bgp()`](https://brassbe1982.github.io/AInferEcon/reference/gro_bgp.md)
in the level-dependent AK cases when `g_E + g_chi` is not zero (bug fix
below).

### Bug fix

- [`gro_bgp()`](https://brassbe1982.github.io/AInferEcon/reference/gro_bgp.md),
  level-dependent AK cases (capital regime, no ideas, `sigma_HT != 1`):
  the long-run growth rate is `max(g_AK, g_H - g_E - g_chi)` for
  `sigma_HT > 1` and `min(g_AK, g_H - g_E - g_chi)` for `sigma_HT < 1`.
  The hours branch of the growth map has its kink at
  `g_H - g_E - g_chi`; earlier versions compared `g_AK` with `g_H`,
  which is right only when `g_E + g_chi = 0`. The new element `g_hours`
  holds `g_H - g_E - g_chi`, and `ld_limit` uses it. Results with
  `g_E + g_chi = 0` are unchanged;
  [`gro_transition()`](https://brassbe1982.github.io/AInferEcon/reference/gro_transition.md)
  was not affected and agrees with the corrected rate.
- [`gro_bgp()`](https://brassbe1982.github.io/AInferEcon/reference/gro_bgp.md),
  same cases with `sigma_HT < 1` and the hours limit: when
  `delta_K + g_hours < 0` there is no steady token intensity; `K/Y`
  rises without bound, `g_K` tends to `-delta_K` and `g_Y` to
  `(1 - alpha_K) g_hours - alpha_K delta_K`.
  [`gro_bgp()`](https://brassbe1982.github.io/AInferEcon/reference/gro_bgp.md)
  now returns these limits with `KY = Inf` and a message (earlier
  versions returned `g_hours`, or `g_H` when `g_H < -delta_K`).

### Data

- `token_prices` and `model_capability`: the read dates are corrected to
  2026-12-02 (`access_date`, and `snapshot_date` of `token_prices`). The
  pages and files were read on 2 Dec 2026; earlier versions gave
  2026-12-03, written by a machine clock that ran one day ahead. No
  price or capability value changes. The default lookup date of the
  `tok_` and `idx_` functions on `token_prices` (its latest snapshot
  date) is therefore 2026-12-02: code that asks for 2026-12-03
  explicitly now finds no row in force. Six `note` texts of
  `token_prices` are reworded (no value changes).
- `metr_tasks` gains `model_key`, the agent’s key in `metr_horizon`, as
  an 11th column (the link is not in METR’s files; it was matched by
  hand and is checked by release date and by the 50% horizon implied by
  the published coefficients). The other columns are unchanged. The METR
  datasets keep their recorded `access_date` (2026-12-03); the help
  pages say they were read on 2 Dec 2026.

### New

- [`idx_capability_map()`](https://brassbe1982.github.io/AInferEcon/reference/idx_capability_map.md)
  and
  [`idx_capability_table()`](https://brassbe1982.github.io/AInferEcon/reference/idx_capability_map.md):
  the explicit map of the eight posted model ids whose record in
  `model_capability` has another id, and the capability table with those
  ids added, for the `capability` argument of
  [`idx_panel()`](https://brassbe1982.github.io/AInferEcon/reference/idx_panel.md).
- [`idx_panel()`](https://brassbe1982.github.io/AInferEcon/reference/idx_panel.md)
  returns class `c("idx_panel", "data.frame")`, and a `[` method keeps
  the `idx_meta` settings when the panel is subset.

### Changes

- [`ge_path()`](https://brassbe1982.github.io/AInferEcon/reference/ge_path.md)
  and
  [`ge_mc()`](https://brassbe1982.github.io/AInferEcon/reference/ge_mc.md)
  restore the caller’s random-number state on exit, as the other
  simulators do. The paths for a given seed are unchanged (the draws
  still start from `set.seed(seed)`); `seed = NULL` still uses and
  advances the caller’s stream.
- `ge_truth()$note` is reworded (no value changes).

### Faster

- [`dem_elasticity()`](https://brassbe1982.github.io/AInferEcon/reference/dem_elasticity.md):
  the delta-method standard error for copulas without closed forms
  evaluates the participation term through a Chebyshev interpolant of
  its logarithm, checked against the exact integrals, inside the
  jacobian only. 3.4x faster at 20 rows, 22-26x at 400 rows and 31-40x
  with a random intercept; point estimates and per-row columns are
  bitwise unchanged. The standard error changes by at most about 1e-7
  relative in the cases checked (about 6e-8 without a random intercept);
  the tests allow 1e-6. The Gaussian closed form is unchanged.

### Printed output, messages and help pages

- Every print method wraps its output at `getOption("width")`.
- Printed output, messages, warnings, errors and help pages no longer
  cite internal project codes (decision numbers, unpublished
  specification sections, test-point labels); plain wording replaces
  them. Object fields that held such text (`gro_bgp()$message`,
  `tpf_fit()$assumption`, the estimand text of
  [`reb_elasticities()`](https://brassbe1982.github.io/AInferEcon/reference/reb_elasticities.md))
  change wording only.
- A hedonic regression whose `G` contains a cohort (vintage) term is
  printed as “hedonic regression with cohort effects”: it follows price
  changes within cohorts, close to the matched-model concept, not the
  quality-adjusted hedonic concept. Its `concept` stays `"H"`.
- [`gro_bgp()`](https://brassbe1982.github.io/AInferEcon/reference/gro_bgp.md)
  states which outputs are unit-free (all except the long-run rates of
  the level-dependent cases), and its print method says so; the
  [`dem_twopart()`](https://brassbe1982.github.io/AInferEcon/reference/dem_twopart.md)
  flag `distinct_maxima` is described as the code applies it (no
  condition on the sign of the dependence);
  [`reb_backfire()`](https://brassbe1982.github.io/AInferEcon/reference/reb_backfire.md)
  states the boundary at `epsilon = 1`.
- The Monte Carlo scripts in `inst/montecarlo` describe their designs
  and expected results in plain words; their code is unchanged.

### Known issue

- [`dem_elasticity()`](https://brassbe1982.github.io/AInferEcon/reference/dem_elasticity.md)
  can stop with “maximum number of subdivisions reached” from
  [`stats::integrate()`](https://rdrr.io/r/stats/integrate.html) for a
  Frank copula with a random intercept and weak dependence (seen in one
  of four simulated designs, theta about 1.1). The error comes from the
  exact integrals of the point estimates, not from the standard error.
  It fails loudly; no wrong number is returned. Clayton, Gaussian and
  the other Frank designs checked work.

### Package

- `DESCRIPTION`: a shorter title; Epoch AI and METR are listed as
  copyright holders (`cph`) of the data they provide, with details in
  `inst/COPYRIGHTS`; `knitr` and `rmarkdown`, which were not used, are
  no longer suggested; the maintainer’s ORCID is given in `Authors@R`;
  `URL` and `BugReports` point to the public repository
  <https://github.com/brassbe1982/AInferEcon>.
- The scripts that build the companion papers’ results are not shipped;
  the independent Python log-likelihood used by the tests stays in
  `inst/scripts/crosscheck_python`.
- `inst/CITATION` identifies the GCET 2025 paper by its DOI only. The
  link to the Epoch Capabilities Index page follows its move to
  <https://epoch.ai/eci>.

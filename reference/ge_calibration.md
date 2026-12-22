# Calibration inputs of the CompEcon general equilibrium engine (scenario)

One row per calibrated number of the general equilibrium engine of the
CompEcon replication code: the provider values (revenue share, blended
price, initial utilisation and the strategic flag) and the 48 scalar
parameters of
[`ge_params()`](https://brassbe1982.github.io/AInferEcon/reference/ge_params.md),
each with its anchor, status, graded source and verification.
[`ge_providers()`](https://brassbe1982.github.io/AInferEcon/reference/ge_providers.md)
and
[`ge_params()`](https://brassbe1982.github.io/AInferEcon/reference/ge_params.md)
are built from this data set.

## Usage

``` r
ge_calibration
```

## Format

A data frame with 68 rows and 12 columns:

- id:

  character. Row identifier "GC01" to "GC68".

- anchor:

  character. Anchor of
  [`ge_sources()`](https://brassbe1982.github.io/AInferEcon/reference/ge_sources.md)
  ("A01" to "A11"), or `NA` for a value without an anchor.

- parameter:

  character. Package name of the parameter: "s", "P", "u0", "strategic"
  for provider rows; the names of
  [`ge_params()`](https://brassbe1982.github.io/AInferEcon/reference/ge_params.md)
  for scalar rows.

- provider:

  character. Provider row of the scenario ("Anthropic", "OpenAI",
  "Google", "xAI", "Open-weight fringe"); `NA` for scalars.

- value:

  numeric. The value used by the engine. Logical values are stored as
  0/1; `subsidy` and `P_cap` (zero for every provider) as one scalar;
  `sigma_M_policy` and `kappa_policy` as `NA` (no policy).

- unit:

  character. Unit or meaning.

- status:

  character. "calibration" (a value chosen in the earlier CompEcon
  implementation with an anchor), "assumed" (no anchor) or "simulation
  input" (`alpha_T`, `rho_I`, `iota_pi`: inputs of that implementation's
  own simulated data set).

- fact_id:

  character. Row of the project's facts-verification table that bears on
  the anchor, or `NA`.

- grade:

  character. Grade of that row: "A", "P", "S" or "none".

- verified:

  logical. `TRUE` if an A- or P-graded row confirms the source figure
  that the engine quotes (only `g_Kc`, anchor A07). It does not mean
  that the model value follows from the source.

- as_of:

  Date. 2026-12-02.

- scenario:

  character. "CompEcon calibration scenario, November 2026".

## Source

The CompEcon replication engine (`ge_engine.R`, `default_providers()`
and `default_params()`, by the package author) and the anchor table of
[`ge_sources()`](https://brassbe1982.github.io/AInferEcon/reference/ge_sources.md).
Build script: `data-raw/ge_calibration.R`.

## Details

**These are scenario values, not a description of the market.** Every
row carries `scenario = "CompEcon calibration scenario, November 2026"`.
The provider names are kept because they are needed to read the original
calibration table; no code path depends on a name.

Rows: 20 provider rows (`s`, `P`, `u0` for the five provider rows, which
are the 15 calibrated provider values, plus the five `strategic` flags,
status "assumed") and 48 scalar rows in the order of
[`ge_params()`](https://brassbe1982.github.io/AInferEcon/reference/ge_params.md).

Anchors and grades (from
[`ge_sources()`](https://brassbe1982.github.io/AInferEcon/reference/ge_sources.md)):
spend shares A01 (no graded source; the quoted Menlo shares do not
rescale to the values used); blended prices A03 (grade P for current
list prices of later models; the values are not derivable from the
stated source); utilisation A08 (grade S; the quoted GPU price disagrees
with the verified one); `spend0_annual` A09 (S); `capex0_annual` A06
(S); `g_chi` A04 (P; a price decline is not throughput growth); `g_Kc`
A07 (P, verified, but the parameter is not derived from the figure);
`alpha_T` A10 and `rho_I`, `iota_pi` A11 (no graded source; simulation
inputs). Every other parameter is "assumed" with grade "none".

Labels: the numbers are *calibration* values or *assumed* values; none
is an estimate from data. Model outputs built on them
([`ge_path()`](https://brassbe1982.github.io/AInferEcon/reference/ge_path.md),
[`ge_mc()`](https://brassbe1982.github.io/AInferEcon/reference/ge_mc.md),
[`ge_truth()`](https://brassbe1982.github.io/AInferEcon/reference/ge_truth.md))
are calibration or simulation output.

## See also

[`ge_providers()`](https://brassbe1982.github.io/AInferEcon/reference/ge_providers.md),
[`ge_params()`](https://brassbe1982.github.io/AInferEcon/reference/ge_params.md),
[`ge_sources()`](https://brassbe1982.github.io/AInferEcon/reference/ge_sources.md)

## Examples

``` r
head(ge_calibration[, c("parameter", "provider", "value", "status",
                        "grade", "verified")])
#>   parameter  provider value      status grade verified
#> 1         s Anthropic  0.47 calibration  none    FALSE
#> 2         P Anthropic  6.00 calibration     P    FALSE
#> 3        u0 Anthropic  0.93 calibration     S    FALSE
#> 4 strategic Anthropic  1.00     assumed  none    FALSE
#> 5         s    OpenAI  0.27 calibration  none    FALSE
#> 6         P    OpenAI  5.00 calibration     P    FALSE
table(ge_calibration$status)
#> 
#>          assumed      calibration simulation input 
#>               46               19                3 
```

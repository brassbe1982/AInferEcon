# Provider table of the original engine's calibration scenario

The five provider rows of the original engine (its
`default_providers()`), read from the dataset
[ge_calibration](https://brassbe1982.github.io/AInferEcon/reference/ge_calibration.md).
The four company names and "Open-weight fringe" are kept because they
are needed to read the engine's provider table. **The rows are scenario
values, not a description of the market**: the revenue shares have no
graded source (anchor A01) and the blended prices cannot be derived from
the sources the engine quotes (A03). No code path depends on a provider
name.

## Usage

``` r
ge_providers(version = "compecon")
```

## Arguments

- version:

  Calibration version; only `"compecon"`.

## Value

A data frame with columns `provider`, `strategic` (Cournot player), `s`
(revenue share), `P` (blended price, USD per million tokens) and `u0`
(initial utilisation), and the attribute `scenario`. All values are
*calibration* values.

## See also

[`ge_params()`](https://brassbe1982.github.io/AInferEcon/reference/ge_params.md),
[`ge_sources()`](https://brassbe1982.github.io/AInferEcon/reference/ge_sources.md),
[ge_calibration](https://brassbe1982.github.io/AInferEcon/reference/ge_calibration.md)

Other ge:
[`ge_band()`](https://brassbe1982.github.io/AInferEcon/reference/ge_band.md),
[`ge_calibrate()`](https://brassbe1982.github.io/AInferEcon/reference/ge_calibrate.md),
[`ge_cycle()`](https://brassbe1982.github.io/AInferEcon/reference/ge_cycle.md),
[`ge_mc()`](https://brassbe1982.github.io/AInferEcon/reference/ge_mc.md),
[`ge_params()`](https://brassbe1982.github.io/AInferEcon/reference/ge_params.md),
[`ge_path()`](https://brassbe1982.github.io/AInferEcon/reference/ge_path.md),
[`ge_solve()`](https://brassbe1982.github.io/AInferEcon/reference/ge_solve.md),
[`ge_sources()`](https://brassbe1982.github.io/AInferEcon/reference/ge_sources.md),
[`ge_truth()`](https://brassbe1982.github.io/AInferEcon/reference/ge_truth.md),
[`ge_welfare()`](https://brassbe1982.github.io/AInferEcon/reference/ge_welfare.md),
[`summary.ge_mc()`](https://brassbe1982.github.io/AInferEcon/reference/summary.ge_mc.md)

## Examples

``` r
ge_providers()
#>             provider strategic    s   P   u0
#> 1          Anthropic      TRUE 0.47 6.0 0.93
#> 2             OpenAI      TRUE 0.27 5.0 0.92
#> 3             Google      TRUE 0.12 2.5 0.85
#> 4                xAI      TRUE 0.04 2.5 0.88
#> 5 Open-weight fringe     FALSE 0.10 0.6 0.80
attr(ge_providers(), "scenario")
#> [1] "CompEcon calibration scenario, November 2026"
```

# Calibration anchors of the original engine, with their grades

The eleven anchors of the engine's `calibration_sources()` (which the
engine itself calls stylised anchors, not checked statistics), with the
engine's text unchanged in `Item`, `Value_used` and `Source`, and their
verification: the identifier of the graded fact (`fact_id`), its grade,
whether an A- or P-graded row confirms the figure the engine quotes
(`verified`), the verified figure and a note. `verified = TRUE` does not
mean that the model value follows from the source. A graded source
exists for 8 of the 11 anchors; two are verified (A05, A07).

## Usage

``` r
ge_sources(version = "compecon")
```

## Arguments

- version:

  Calibration version; only `"compecon"`.

## Value

A data frame with 11 rows and columns `anchor`, `Item`, `Value_used`,
`Source`, `fact_id`, `grade`, `verified`, `verified_value`, `note` and
`scenario`.

## See also

Other ge:
[`ge_band()`](https://brassbe1982.github.io/AInferEcon/reference/ge_band.md),
[`ge_calibrate()`](https://brassbe1982.github.io/AInferEcon/reference/ge_calibrate.md),
[`ge_cycle()`](https://brassbe1982.github.io/AInferEcon/reference/ge_cycle.md),
[`ge_mc()`](https://brassbe1982.github.io/AInferEcon/reference/ge_mc.md),
[`ge_params()`](https://brassbe1982.github.io/AInferEcon/reference/ge_params.md),
[`ge_path()`](https://brassbe1982.github.io/AInferEcon/reference/ge_path.md),
[`ge_providers()`](https://brassbe1982.github.io/AInferEcon/reference/ge_providers.md),
[`ge_solve()`](https://brassbe1982.github.io/AInferEcon/reference/ge_solve.md),
[`ge_truth()`](https://brassbe1982.github.io/AInferEcon/reference/ge_truth.md),
[`ge_welfare()`](https://brassbe1982.github.io/AInferEcon/reference/ge_welfare.md),
[`summary.ge_mc()`](https://brassbe1982.github.io/AInferEcon/reference/summary.ge_mc.md)

## Examples

``` r
ge_sources()[, c("anchor", "Item", "grade", "verified")]
#>    anchor                              Item grade verified
#> 1     A01     API spend shares (enterprise)  none    FALSE
#> 2     A02           Open-weight token share   A/P    FALSE
#> 3     A03              Frontier list prices     P    FALSE
#> 4     A04 Price decline at fixed capability     P    FALSE
#> 5     A05                     Token volumes     P     TRUE
#> 6     A06                     AI capex 2026     S    FALSE
#> 7     A07        Nvidia data-centre revenue     P     TRUE
#> 8     A08                 GPU rental prices     S    FALSE
#> 9     A09        Provider revenue run-rates     S    FALSE
#> 10    A10     Token output elasticity alpha  none    FALSE
#> 11    A11    Investment persistence/margins  none    FALSE
```

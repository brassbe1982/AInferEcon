# Notation used across AInferEcon

Returns the single notation table shared by the package, the monograph
and the papers. It replaces the symbols that earlier versions used with
different meanings (for example `kappa`, `lambda`, `theta` and `phi`).

## Usage

``` r
ie_notation(layer = NULL)
```

## Arguments

- layer:

  Optional character vector of layer prefixes (for example `"tok"` or
  `c("dem", "reb")`) to keep. `NULL` returns every row.

## Value

A data frame with columns `symbol` (ASCII name used in code), `latex`
(symbol used in manuscripts), `meaning`, `layer` and `replaces` (symbols
in earlier versions that this entry supersedes).

## Examples

``` r
head(ie_notation())
#>   symbol       latex                                           meaning layer
#> 1      T           T                                   Billable tokens   tok
#> 2   T_in      T_{in}                                Fresh input tokens   tok
#> 3  T_out     T_{out}        Output tokens (including reasoning tokens)   tok
#> 4   T_cw      T_{cw}                                Cache-write tokens   tok
#> 5   T_cr      T_{cr}                           Cache-read (hit) tokens   tok
#> 6      p \\mathbf{p} Price vector per million tokens (in, out, cw, cr)   tok
#>   replaces
#> 1     T, Q
#> 2         
#> 3         
#> 4         
#> 5         
#> 6 scalar P
ie_notation("dem")
#>    symbol     latex                                           meaning layer
#> 1 sigma_u \\sigma_u         Standard deviation of the intensity error   dem
#> 2   gamma   \\gamma                        Participation coefficients   dem
#> 3    beta    \\beta                            Intensity coefficients   dem
#> 4   theta   \\theta                                  Copula parameter   dem
#> 5   tau_K   \\tau_K               Kendall's tau implied by the copula   dem
#> 6     rho     \\rho                       Gaussian copula correlation   dem
#> 7 gamma_P \\gamma_P Coefficient on ln P in the participation equation   dem
#>   replaces
#> 1    sigma
#> 2    alpha
#> 3     beta
#> 4      rho
#> 5         
#> 6      rho
#> 7         
```

# Locate local data that the package does not ship

Some inputs cannot be redistributed with the package (see
`inst/COPYRIGHTS`): third-party files kept as fetch-only and the
replication data of Demirer, Fradkin and Tadelis (2026), which is read
from a folder the user downloads with their own openICPSR account.
`ie_data_path()` returns the folder set in the environment variable
`AINFERECON_DATA_DIR`, and `ie_demirer_path()` the folder set in
`AINFERECON_DEMIRER_DIR`.

## Usage

``` r
ie_data_path(..., must_exist = TRUE)

ie_demirer_path(..., must_exist = TRUE)
```

## Arguments

- ...:

  Optional path components appended to the folder with
  [`file.path()`](https://rdrr.io/r/base/file.path.html).

- must_exist:

  If `TRUE` (the default), stop with an informative message when the
  variable is unset or the path does not exist.

## Value

A character string: the path. With `must_exist = FALSE` and the variable
unset, `NA_character_`.

## Examples

``` r
ie_data_path(must_exist = FALSE)
#> [1] NA
ie_demirer_path(must_exist = FALSE)
#> [1] NA
```

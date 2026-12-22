# Monte Carlo over paths of the token economy

Calls `ge_path(par, prov, seed = seed + r, run = r)` for each `r` in
`1:R` (an integer `run`) and binds the rows. The paths are independent
given their seeds. The manifest's GE entries use `R = 200`,
`seed = 2026`, that is path seeds 2027 to 2226; they do not depend on
the replication script's master seed. Path-level solver warnings are
replaced by one warning with the totals.

## Usage

``` r
ge_mc(
  par = ge_params(),
  prov = ge_providers(),
  R = 50,
  seed = 2026,
  progress = NULL,
  fallback = c("roots", "none")
)

# S3 method for class 'ge_mc'
print(x, ...)
```

## Arguments

- par:

  Parameter list, see
  [`ge_params()`](https://brassbe1982.github.io/AInferEcon/reference/ge_params.md).

- prov:

  Provider table, see
  [`ge_providers()`](https://brassbe1982.github.io/AInferEcon/reference/ge_providers.md).

- R:

  Number of paths, `>= 1`.

- seed:

  Base seed; path `r` uses `seed + r`. Default 2026.

- progress:

  `NULL` or a function of `(r, R)` called after each path.

- fallback:

  Solver fallback, `"roots"` (default) or `"none"`; see
  [`ge_solve()`](https://brassbe1982.github.io/AInferEcon/reference/ge_solve.md).

- x:

  An object of class `ge_mc`.

- ...:

  Ignored.

## Value

An object of class `c("ge_mc", "list")` with data frames `firm` and
`macro` (rows of all paths in order of `run`) and attributes `R`,
`seed`, `solver` (the paths' solver logs stacked, with `run`),
`n_solves`, `n_failed`, `failed_runs` (sorted integer vector),
`strategic`. All values are *simulation* output.

## See also

Other ge:
[`ge_band()`](https://brassbe1982.github.io/AInferEcon/reference/ge_band.md),
[`ge_calibrate()`](https://brassbe1982.github.io/AInferEcon/reference/ge_calibrate.md),
[`ge_cycle()`](https://brassbe1982.github.io/AInferEcon/reference/ge_cycle.md),
[`ge_params()`](https://brassbe1982.github.io/AInferEcon/reference/ge_params.md),
[`ge_path()`](https://brassbe1982.github.io/AInferEcon/reference/ge_path.md),
[`ge_providers()`](https://brassbe1982.github.io/AInferEcon/reference/ge_providers.md),
[`ge_solve()`](https://brassbe1982.github.io/AInferEcon/reference/ge_solve.md),
[`ge_sources()`](https://brassbe1982.github.io/AInferEcon/reference/ge_sources.md),
[`ge_truth()`](https://brassbe1982.github.io/AInferEcon/reference/ge_truth.md),
[`ge_welfare()`](https://brassbe1982.github.io/AInferEcon/reference/ge_welfare.md),
[`summary.ge_mc()`](https://brassbe1982.github.io/AInferEcon/reference/summary.ge_mc.md)

## Examples

``` r
# \donttest{
m <- ge_mc(R = 2)
head(m$macro[, c("run", "quarter", "tokens", "W")])
#>   run quarter   tokens        W
#> 1   1       0  9.07500 43.93424
#> 2   1       1 12.31730 56.16340
#> 3   1       2 14.52935 66.24179
#> 4   1       3 16.64712 73.00847
#> 5   1       4 19.09505 86.16469
#> 6   1       5 22.36802 95.38366
# }
```

# Herfindahl-Hirschman index with an explicit share basis

`HHI = sum(s_i^2)` with `s_i = shares_i/sum(shares)` after the fringe
treatment. `basis` is required: revenue shares and token shares differ
whenever prices differ, and the function cannot tell which was passed.
The basis and the fringe treatment are stored and printed with the
value.

## Usage

``` r
mkt_hhi(
  shares,
  basis,
  fringe = NULL,
  fringe_as = c("one", "atomistic", "drop"),
  scale = c("unit", "points")
)
```

## Arguments

- shares:

  Non-negative shares (or quantities) with a positive sum; normalised to
  sum to one.

- basis:

  `"revenue"` or `"tokens"`. No default.

- fringe:

  `NULL` or a logical vector marking fringe rows.

- fringe_as:

  `"one"`, `"atomistic"` or `"drop"`.

- scale:

  `"unit"` (0 to 1) or `"points"` (0 to 10,000).

## Value

A number of class `c("mkt_hhi", "numeric")` with attributes `basis`,
`fringe_as`, `scale` and `n_eff = 1/HHI` (unit scale).

## Details

Fringe treatment: `"one"` counts every row as one seller (the engine's
`sum(eq$s[act]^2)`); `"atomistic"` keeps fringe rows in the denominator
with zero contribution (many small sellers); `"drop"` removes fringe
rows and renormalises the rest.

The two indices are related by
`HHI_rev = HHI_tok * sum_i wt_i (P_i/P_avg)^2`, with token shares `t_i`,
`wt_i = t_i^2/sum(t^2)` and `P_avg = sum(t_i P_i)`. Equal prices imply
equal indices, but not conversely: token shares (0.4, 0.6) at prices
(2.25, 1) give revenue shares (0.6, 0.4) and both indices equal 0.52
(test point). At the illustrative calibration the revenue index is
0.3198 and the token index 0.2989 (fringe as one seller; calibration,
not data).

## See also

Other mkt:
[`mkt_conduct()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_conduct.md),
[`mkt_cournot()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_cournot.md),
[`mkt_dominant_fringe()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_dominant_fringe.md),
[`mkt_lerner_ab()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_lerner_ab.md),
[`mkt_passthrough()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_passthrough.md),
[`mkt_sim()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_sim.md),
[`mkt_truth()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_truth.md)

## Examples

``` r
# Illustrative calibration spend shares (calibration)
s0 <- c(0.47, 0.27, 0.12, 0.04, 0.10)
mkt_hhi(s0, "revenue")
#> HHI = 0.3198 (basis: revenue shares; fringe rows counted as sellers; scale:
#>   unit; n_eff = 3.12695)
mkt_hhi(s0, "revenue", fringe = c(FALSE, FALSE, FALSE, FALSE, TRUE),
        fringe_as = "atomistic")
#> HHI = 0.3098 (basis: revenue shares; fringe atomistic (kept in the denominator,
#>   zero contribution); scale: unit; n_eff = 3.22789)
```

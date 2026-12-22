# Hedonic (time-dummy) price index

Estimates `ln P_jt = ln P^H_t + G(q_j) + e_jt` by unweighted least
squares (time-dummy hedonic model). `window = "pooled"` runs one
regression on all rows with an indicator for every period but the first;
`window = "adjacent"` runs one regression per pair of consecutive
periods and chains the links, re-estimating `G` in every pair.
`time = "trend"` (pooled only) replaces the indicators by `yr`; the
stored log index is `slope * (yr - yr_base)`, so that
[`idx_decline_rate()`](https://brassbe1982.github.io/AInferEcon/reference/idx_decline_rate.md)
returns `-slope` and its cluster-robust standard error for either rate
method.

## Usage

``` r
idx_hedonic(
  panel,
  G = ~q,
  window = c("pooled", "adjacent"),
  time = c("dummy", "trend"),
  decompose = TRUE,
  base = NULL
)
```

## Arguments

- panel:

  Data frame with `model`, `period`, `P`, the columns used in `G`
  (constant within a model), and optionally `yr`. An `idx_sim` object is
  accepted.

- G:

  One-sided formula of the hedonic function, e.g. `~ q` (default) or
  `~ q + I(q^2)`.

- window:

  `"pooled"` (default) or `"adjacent"`.

- time:

  `"dummy"` (default) or `"trend"` (pooled only).

- decompose:

  Logical; compute the entry and exit decomposition (dummy variants
  only).

- base:

  Base period; `NULL` uses the first.

## Value

An object of class `idx_index` with `concept = "H"`. Besides the
elements described in
[`idx_matched()`](https://brassbe1982.github.io/AInferEcon/reference/idx_matched.md),
`coef` holds the estimated coefficients of `G` (pooled: a named vector;
adjacent: a matrix, one row per link; trend: the vector, and `slope`,
`infl_slope` are added), and `links` the decomposition (`from`, `to`,
`dH`, `MM`, `entry`, `exit`, `sh_N`, `gap_N`, `sh_X`, `gap_X`).

## Details

With `decompose = TRUE` (dummy variants) the change of the index in
every link is split into the matched-model term, the entry term and the
exit term (`dH = MM + entry + exit`, an exact identity), computed on the
estimation sample with the estimated `G`. A rank-deficient design is an
error that names the columns; `q` (every term of `G`) must be constant
within a model.

Standard errors are cluster-robust by model (CR1): the influence values
of the least-squares coefficients, with the factor
`M/(M-1) * (n-1)/(n-ncol(X))`, reproduce
`sandwich::vcovCL(type = "HC1")`; intervals use t with (number of
models - 1) degrees of freedom.

**Cohort effects.** When `G` contains a cohort (vintage) term, for
example `~ q + cohort`, the cohort effects absorb the launch-price
differences between cohorts. The index then follows price changes within
cohorts, close to the matched-model concept, and not the
quality-adjusted hedonic concept; the print methods label it "hedonic
regression with cohort effects" (detected from a variable of `G` whose
name contains "cohort" or "vintage"). The object's `concept` stays
`"H"`.

## See also

Other idx:
[`idx_capability_map()`](https://brassbe1982.github.io/AInferEcon/reference/idx_capability_map.md),
[`idx_compare()`](https://brassbe1982.github.io/AInferEcon/reference/idx_compare.md),
[`idx_decline_rate()`](https://brassbe1982.github.io/AInferEcon/reference/idx_decline_rate.md),
[`idx_frontier()`](https://brassbe1982.github.io/AInferEcon/reference/idx_frontier.md),
[`idx_matched()`](https://brassbe1982.github.io/AInferEcon/reference/idx_matched.md),
[`idx_methods`](https://brassbe1982.github.io/AInferEcon/reference/idx_methods.md),
[`idx_panel()`](https://brassbe1982.github.io/AInferEcon/reference/idx_panel.md),
[`idx_sim()`](https://brassbe1982.github.io/AInferEcon/reference/idx_sim.md),
[`idx_task()`](https://brassbe1982.github.io/AInferEcon/reference/idx_task.md),
[`idx_truth()`](https://brassbe1982.github.io/AInferEcon/reference/idx_truth.md)

## Examples

``` r
sim <- idx_sim(list(life = 8, n_pos = 4, n_periods = 12, sd_e = 0.3, sd_v = 0.05),
               seed = 1)
h <- idx_hedonic(sim)
h$coef
#>       q 
#> 2.23381 
head(h$links)
#>   from to          dH          MM        entry         exit  sh_N       gap_N
#> 1    0  1 -0.05762400 -0.00894724 -0.034441735 -0.014235022 0.125 -0.27553388
#> 2    1  2 -0.04068551 -0.01359800 -0.007064632 -0.020022880 0.125 -0.05651706
#> 3    2  3 -0.03539834  0.01178856 -0.011606796 -0.035580113 0.125 -0.09285437
#> 4    3  4 -0.04871091 -0.03200788 -0.020647311  0.003944282 0.125 -0.16517849
#> 5    4  5 -0.01619332  0.03938827 -0.017022307 -0.038559283 0.125 -0.13617846
#> 6    5  6 -0.04078735 -0.02826749  0.001318870 -0.013838729 0.125  0.01055096
#>    sh_X       gap_X
#> 1 0.125  0.11388018
#> 2 0.125  0.16018304
#> 3 0.125  0.28464091
#> 4 0.125 -0.03155426
#> 5 0.125  0.30847427
#> 6 0.125  0.11070983
idx_decline_rate(h)
#> Decline rate, concept H (hedonic): pooled time dummy, G: ~q
#> rate 0.435725 log points per year (positive = decline); 1.54608-fold per year;
#>   35.3204% per year
#> 95% interval 0.26231 to 0.609139 (1.29993x to 1.83885x); cluster-robust by model
#>   (CR1), se 0.0870509, t(75), 76 clusters
#> Method: trend; window  0 to 11; 12 periods
#> Data: simulation.
```

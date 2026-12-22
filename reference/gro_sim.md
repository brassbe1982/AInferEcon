# Simulate data with known truth from the growth model

Two designs with closed-form truths.

## Usage

``` r
gro_sim(n, design = c("convergence", "divide"), par = list(), seed = NULL)

# S3 method for class 'gro_sim'
print(x, ...)
```

## Arguments

- n:

  Number of economies, a whole number `>= 2`.

- design:

  `"convergence"` (default) or `"divide"`.

- par:

  Named list of overrides of the design's defaults.

- seed:

  `NULL` (use and advance the caller's random stream) or a seed; with a
  seed the caller's random-number state is restored on exit.

- x:

  An object of class `gro_sim`.

- ...:

  Ignored.

## Value

An object of class `gro_sim`: a list with `data`, `design`, `par` (the
full list of settings) and `seed`.

## Details

`"convergence"`: beta-convergence across economies that share the BGP of
[`gro_bgp()`](https://brassbe1982.github.io/AInferEcon/reference/gro_bgp.md)
(exogenous regime, Cobb-Douglas, `Z` exogenous) and differ only in their
initial capital-output ratio, `KY0_i = KY* exp(sd_KY nrm_i)`. Columns
`economy`, `lnKY0`, `lnYH0` (= `(alpha_K/(1 - alpha_K)) ln KY0`),
`lnYHS` (log output per hour at tau = `span`, from the exact K/Y path,
plus classical noise `e_i`) and `growth = (lnYHS - lnYH0)/span`; terms
common to all economies are dropped. Defaults (simulation inputs):
`alpha_K` 0.33, `a` 0.30, `sigma_HT` 1, `s_K` 0.20, `delta_K` 0.05,
`g_H` 0.01, `g_E` 0.02, `g_T` 0.20, `g_Z` 0.01, `span` 20, `sd_KY` 0.2,
`sd_noise` 0.02. Draws, in this order: `nrm = rnorm(n)`, then
`e = rnorm(n, 0, sd_noise)`.

`"divide"`: the Token Divide across economies B_i against a reference A
at equal K/Y and common Z. Draws, in this order: gaps
`runif(n, 0, gap_max)`, then `e = rnorm(n, 0, sd_noise)`. Exogenous
regime: columns `economy`, `tgap`,
`lnYH = ln (X/H)(tph_A exp(-tgap)) - ln (X/H)(tph_A) + e`; capital
regime (Cobb-Douglas only): `economy`, `cgap`,
`lnYH = -a/(1 - a) cgap + e`. Defaults (simulation inputs): `alpha_K`
0.33, `a` 0.30, `sigma_HT` 1, `tokens` "exogenous", `gap_max` 1, `tph_A`
1, `sd_noise` 0.05.

Every default is a simulation input, not data or an estimate.

## See also

Other gro:
[`gro_bgp()`](https://brassbe1982.github.io/AInferEcon/reference/gro_bgp.md),
[`gro_compute_threshold()`](https://brassbe1982.github.io/AInferEcon/reference/gro_compute_threshold.md),
[`gro_divide()`](https://brassbe1982.github.io/AInferEcon/reference/gro_divide.md),
[`gro_ideas()`](https://brassbe1982.github.io/AInferEcon/reference/gro_ideas.md),
[`gro_labour_share()`](https://brassbe1982.github.io/AInferEcon/reference/gro_labour_share.md),
[`gro_output()`](https://brassbe1982.github.io/AInferEcon/reference/gro_output.md),
[`gro_transition()`](https://brassbe1982.github.io/AInferEcon/reference/gro_transition.md),
[`gro_truth()`](https://brassbe1982.github.io/AInferEcon/reference/gro_truth.md)

## Examples

``` r
s <- gro_sim(200, "convergence", seed = 1)
stats::coef(stats::lm(growth ~ lnYH0, data = s$data))
#> (Intercept)       lnYH0 
#>  0.08573165 -0.04211690 
gro_truth(s)$slope_pop
#> [1] -0.04203362
```

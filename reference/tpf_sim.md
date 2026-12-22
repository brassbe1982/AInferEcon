# Simulate token-production or thinking-budget data with known truth

Three designs. Every value is a simulation input or output, not data.
With `seed`, the draws start from `set.seed(seed)` and the caller's
random-number state is restored on exit; the draw order below is fixed.

## Usage

``` r
tpf_sim(
  n,
  design = c("cost_min", "hours_fixed", "ttc"),
  par = list(),
  seed = NULL
)
```

## Arguments

- n:

  Number of firms or attempts.

- design:

  "cost_min", "hours_fixed" or "ttc".

- par:

  Named list overriding the defaults of the design.

- seed:

  Optional seed.

## Value

A list of class `tpf_sim` with `data`, `design`, `par` (all parameters)
and `seed`.

## Details

- `"cost_min"` (CES technology, cost minimisation at exogenous relative
  prices). Draws, each `rnorm(n, ., .)`: ln w; rel = ln(w/P_S); ln E; ln
  H; ln A (mean 0, s.d. `sd_A`); allocative error `e_alloc` (s.d.
  `sd_u`); output error `e_out` (s.d. `sd_v`). Then T_S = H exp(sigma
  logit a + sigma rel + e_alloc), P_S = w exp(-rel), P = P_S E, T = 10^6
  T_S/E and Y = exp(ln A + ln H + L(ln(T_S/H); a, r) + e_out). Columns
  `firm`, `Y`, `H`, `T`, `E`, `T_S`, `w`, `P`, `P_S`. Defaults
  `a = 0.3`, `sigma = 0.6`, `mean_rel = 0`, `sd_rel = 0.8`,
  `meanlog_w = log(50)`, `sdlog_w = 0.2`, `meanlog_E = log(2)`,
  `sdlog_E = 0.3`, `meanlog_H = log(160)`, `sdlog_H = 0.3`,
  `sd_A = 0.2`, `sd_u = 0.1`, `sd_v = 0.05`.

- `"hours_fixed"` (a price-taking firm with product price 1 chooses T_S
  at fixed H). Draws: ln P_S, ln E, ln H, ln A (mean 0), `e_out`. The
  input ratio `ratio` = T_S/H solves the first-order condition in closed
  form (an error if a draw has no interior solution). `Y` is revenue, so
  this is the setting of the share equation; ln `ratio` moves with ln A,
  so NLS is inconsistent here. Columns `firm`, `Y`, `H`, `T`, `E`,
  `T_S`, `P`, `P_S`. Defaults `a = 0.3`, `sigma = 0.6`,
  `meanlog_PS = log(0.2)`, `sdlog_PS = 0.5`, `meanlog_E = log(2)`,
  `sdlog_E = 0.3`, `meanlog_H = log(160)`, `sdlog_H = 0.3`,
  `sd_A = 0.4`, `sd_v = 0.05`.

- `"ttc"` (randomised thinking budgets). Draws: ln T_th =
  `runif(n, log(T_min), log(T_max))`; success = `rbinom(n, 1, S(T_th))`.
  Columns `attempt`, `T_th`, `success`. Defaults `psi0 = -6`,
  `psi = 0.8`, `T_min = 1e3`, `T_max = 1e5`.

## See also

Other tpf:
[`tpf_ces()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_ces.md),
[`tpf_elasticity()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_elasticity.md),
[`tpf_fit()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_fit.md),
[`tpf_truth()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_truth.md),
[`tpf_ttc()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_ttc.md),
[`tpf_ttc_optimum()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_ttc_optimum.md)

## Examples

``` r
x <- tpf_sim(200, "cost_min", seed = 1)
x
#> tpf_sim: design "cost_min", 200 rows (simulation), seed 1
#> par: a = 0.3, sigma = 0.6, mean_rel = 0, sd_rel = 0.8, meanlog_w = 3.91202,
#>   sdlog_w = 0.2, meanlog_E = 0.693147, sdlog_E = 0.3, meanlog_H = 5.07517,
#>   sdlog_H = 0.3, sd_A = 0.2, sd_u = 0.1, sd_v = 0.05
#>  firm         Y        H         T        E       T_S        w         P
#>     1 101.01888 144.4385  42905711 2.760687 118.44923 44.11202  87.76741
#>     2 214.72854 251.1125 107504339 3.531927 379.69748 51.87057  47.44147
#>     3 218.72395 187.4789 132624803 1.669039 221.35596 42.30466  19.84346
#>     4 135.03689 188.2614  55467823 1.778707  98.66102 68.79143 159.44392
#>     5  71.65066 153.5724  17593667 1.765229  31.05686 53.40608 586.62957
#>     6 132.01401 113.7671 107548044 1.786842 192.17139 42.43313  10.28051
#>         P_S
#>   31.791876
#>   13.432176
#>   11.889154
#>   89.640337
#>  332.324861
#>    5.753452
tpf_truth(x)
#> $design
#> [1] "cost_min"
#> 
#> $a
#> [1] 0.3
#> 
#> $sigma
#> [1] 0.6
#> 
#> $r
#> [1] -0.6666667
#> 
#> $alpha_T_med
#> [1] 0.3755737
#> 
#> $plim_noE
#> [1] 0.6493151
#> 
```

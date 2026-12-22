# Estimate the CES token technology or the thinking logit

Four estimators. They are tested on simulation only: no firm data on
token spend, hours, output and prices exist, so sigma_HT has no
estimate.

## Usage

``` r
tpf_fit(
  data,
  method = c("nls", "relative_demand", "share", "ttc"),
  Y = "Y",
  H = "H",
  T = "T",
  E = "E",
  w = "w",
  P = "P",
  P_Y = NULL,
  price_index = NULL,
  T_th = "T_th",
  success = "success",
  cluster = NULL,
  vcov = NULL,
  bounds = c(0.01, 100),
  level = 0.95,
  ...
)
```

## Arguments

- data:

  A data frame.

- method:

  One of "nls", "relative_demand", "share", "ttc".

- Y, H, T, E, w, P:

  Column names: output (or revenue in USD for "share"), hours, tokens,
  successful tasks per 10^6 tokens, wage (USD per hour) and token price
  (see `price_index`).

- P_Y:

  "share" only: name of a product-price column; `NULL` means `Y` is
  revenue in USD.

- price_index:

  "matched", "task", "hedonic", "frontier" or "unit_value" (see above).
  Required for "relative_demand" and "share".

- T_th, success:

  Column names of thinking tokens and the 0/1 outcome ("ttc").

- cluster:

  Optional column name of a cluster identifier.

- vcov:

  `NULL` (default: "cluster" if `cluster` is given, else "HC1" for
  "nls", "relative_demand" and "share" and "model" for "ttc"), "HC1",
  "cluster" or "model" ("ttc" only).

- bounds:

  Search interval for sigma_HT in "nls" (calibration default 0.01 to
  100). An estimate at a bound has no standard error.

- level:

  Confidence level of the intervals.

- ...:

  Not used; an argument named `price_concept` (an earlier name) is an
  error that names `price_index`.

## Value

A list of class `tpf_fit` with `method`, `coef` (matrix with columns
estimate, se, lower, upper), `vcov` (of the parameters actually
estimated: (cn, logit alpha0, ln sigma_HT) for "nls", (intercept, slope)
for "relative_demand", (logit alpha0, r) for "share", (psi0, psi) for
"ttc"), `vcov_type`, `df`, `n`, `n_dropped`, `n_clusters`, `level` and
`call`, plus: "nls": `sigma_HT`, `r`, `alpha0`, `a`, `lnA`,
`normalisation` (`H0`, `T_S0`, `k0`), `sd_dr`, `weak`, `n_distinct`,
`rcond`, `at_bound`, `ssr`, `iterations`; "relative_demand": `sigma_HT`,
`a`, `price_index`; "share": `r`, `sigma_HT`, `ci_sigma_HT`, `alpha0`,
`a`, `k0`, `price_index`, `resid_sd`; "ttc": `psi0`, `psi`,
`assumption`. Methods: `print`, `summary`, `coef`, `vcov`.

## Details

**`method = "nls"`: the normalised CES in intensive form.** With k0 =
mean(ln(T_S/H)) and dr = ln(T_S/H) - k0, the regression is ln(Y/H) =
cn + L(dr; alpha0, r) + e, with alpha0 the token share at the
normalisation point (unit-free) and th = (cn, logit alpha0, ln
sigma_HT). Least squares (Gaussian quasi-ML) from five starts (sigma_HT
= 0.25, 0.5, 1, 2, 4) by L-BFGS-B with the analytic gradient and ln
sigma_HT bounded by `log(bounds)`, then Gauss-Newton steps until the
largest step is below 1e-13. Sandwich variance with bread (J'J)^-1; the
interval for sigma_HT is exp(ln sigma_HT -/+ crit se), always positive.
Structural values: logit a = logit alpha0 - r k0 and ln A = cn - L(k0;
a, r); a and ln A depend on the units of H and T_S, sigma_HT and alpha0
do not. Diagnostics: fewer than 3 distinct dr is an error ("sigma_HT not
identified"); sd(dr) \< 0.25 (calibration threshold) gives the warning
"weakly identified" and `weak = TRUE`; an estimate at a bound or
rcond(J'J) \< 1e-12 gives `NA` standard errors and a warning.
Identification needs dispersion of the input ratio unrelated to
productivity, which cost minimisation at exogenous relative prices
delivers. **With hours fixed in the short run and heterogeneous
productivity NLS is inconsistent** (probability limit about 0.80 for
sigma_HT = 0.6 in the `hours_fixed` design of
[`tpf_sim()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_sim.md),
simulation); use `method = "share"` there.

**`method = "relative_demand"`.** OLS of ln(T_S/H) on (1, ln(w/P_S)):
the slope is sigma_HT and logit a = intercept/slope (delta method).
Needs cost minimisation over both inputs at exogenous relative prices
(an assumption).

**`method = "share"`: the token-share equation.** Under the token
first-order condition at the observed hours (an assumption), the token
share of revenue s = (token spend)/(revenue) equals alpha_T, so logit(s)
= logit alpha0 + r dr + e_sh; OLS of logit(s) on (1, dr) gives r,
sigma_HT = 1/(1 - r) (`NA` with a warning if r \>= 1) and logit a =
logit alpha0 - r k0. The interval for sigma_HT is the image of the
interval for r, from 1/(1 - r_lo) to 1/(1 - r_hi) (upper end `Inf` if
r_hi \>= 1). A cancels from the share, so the estimator is consistent
with hours fixed and heterogeneous productivity, up to a bias of order
Var(e_out) from an output error realised after the input choice. Not
valid when firms have market power in the product market (the revenue
share is alpha_T over the markup), when token prices are not the
marginal cost of tokens (flat-rate subscriptions), or when the token
choice deviates from its first-order condition (allocative error). Token
spend must lie strictly between 0 and revenue (error otherwise).

**`price_index` (required, no default, for "relative_demand" and
"share").** "matched": the `P` column is a matched-model price per 10^6
tokens and P_S = P/E is formed (token spend P T/10^6). "task": the `P`
column is already a price per successful task, used as P_S (token spend
P_S T_S). "hedonic" and "frontier" are errors (quality would be counted
twice); "unit_value" gives a warning and no estimate. With a noisy E the
"matched" route moves the relative-demand slope towards 1; prefer
"task". T_S = E T/10^6 is always formed from `T` and `E`; the regression
never uses T in place of T_S.

**`method = "ttc"`: the thinking logit.** Logit of `success` on (1, ln
T_th) by [`stats::glm.fit()`](https://rdrr.io/r/stats/glm.html)
(`epsilon = 1e-14`). Variance "model" (inverse information, normal
quantile) or "cluster" (attempts grouped by task). **Identification
assumes randomised thinking budgets.** On observational budgets, which
respond to task difficulty, the slope is not psi and is reported as a
descriptive slope.

**Variance.** HC1: n/(n - k), t with n - k df. Cluster:
n_clu/(n_clu - 1) (n - 1)/(n - k), t with n_clu - 1 df. Rows with `NA`
in a used column are dropped and counted (`n_dropped`).

## See also

Other tpf:
[`tpf_ces()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_ces.md),
[`tpf_elasticity()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_elasticity.md),
[`tpf_sim()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_sim.md),
[`tpf_truth()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_truth.md),
[`tpf_ttc()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_ttc.md),
[`tpf_ttc_optimum()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_ttc_optimum.md)

## Examples

``` r
# Simulated data with known truth sigma_HT = 0.6, a = 0.3 (simulation)
d <- tpf_sim(500, "cost_min", seed = 1)$data
tpf_fit(d, "nls")
#> tpf_fit: normalised CES in intensive form, NLS
#> n = 500 (0 dropped for NA); variance HC1
#>            estimate        se    lower    upper
#> sigma_HT 0.63617400 0.0905851 0.480925 0.841540
#> alpha0   0.37944600 0.0190157 0.342862 0.417454
#> a        0.31130600 0.0338420 0.248962 0.381335
#> lnA      0.00664514        NA       NA       NA
#> sd(dr) = 0.5239; at bound: FALSE; rcond = 0.00331
#> Needs input ratios unrelated to productivity (hours chosen at exogenous relative
#>   prices). With hours fixed and heterogeneous productivity NLS is inconsistent:
#>   use method = "share". a and lnA depend on the units of H and T_S.
tpf_fit(d, "relative_demand", price_index = "matched")
#> tpf_fit: relative input demand, OLS
#> n = 500 (0 dropped for NA); variance HC1
#> price_index: matched
#>          estimate         se    lower    upper
#> sigma_HT 0.607390 0.00536835 0.596842 0.617937
#> a        0.303011 0.00232180 0.298469 0.307592
#> Assumes cost minimisation over both inputs at exogenous relative prices.
h <- tpf_sim(500, "hours_fixed", seed = 1)$data
tpf_fit(h, "share", price_index = "matched")
#> tpf_fit: token-share equation, OLS
#> n = 500 (0 dropped for NA); variance HC1
#> price_index: matched
#>           estimate          se     lower     upper
#> r        -0.663707 0.006509300 -0.676496 -0.650918
#> sigma_HT  0.601067 0.002351690  0.596482  0.605724
#> alpha0    0.260643 0.000620397  0.259426  0.261864
#> a         0.299810 0.000853756  0.298135  0.301490
#> Assumes the token first-order condition at the observed hours, with price-taking
#>   in the product market. a depends on the units of H and T_S.
```

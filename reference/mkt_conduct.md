# Estimate conduct and the fringe elasticity from observed margins

Non-linear least squares of observed Lerner indices on the regression
function below, with `st = (1 - kappa) s + kappa s_D`:

## Usage

``` r
mkt_conduct(
  L,
  s,
  s_D,
  epsilon,
  sigma_M = Inf,
  kappa = NULL,
  epsilon_F = NULL,
  cluster = NULL,
  method = c("nls", "linear"),
  start = NULL
)
```

## Arguments

- L:

  Observed Lerner indices (margins).

- s:

  Shares of the providers (`0 < s <= s_D`).

- s_D:

  Share of the strategic group in the observation's period (`s_D <= 1`).

- epsilon:

  Known own-price elasticity of market demand (positive).

- sigma_M:

  Known elasticity of substitution: `Inf` (homogeneous good) or a number
  above `max(epsilon, 1)`.

- kappa:

  Fixed conduct parameter, or `NULL` to estimate it.

- epsilon_F:

  Fixed fringe supply elasticity, or `NULL` to estimate it.

- cluster:

  Optional cluster identifier (for example the period).

- method:

  `"nls"` (default) or `"linear"`.

- start:

  Optional start values (used only when no linear form exists).

## Value

A list of class `c("mkt_conduct", "ie_fit")` with `coefficients`,
`vcov`, `vcov_type` (`"HC1"` or `"cluster"`), `residuals`, `fitted`,
`nobs`, `df.residual`, `ssr`, `converged`, `iterations`, `method`,
`model` (`"homogeneous"` or `"ab"`), `fixed`, `start`, `in_bounds`,
`rcond` and `call`.

## Details

- `sigma_M = Inf` (homogeneous good): `f = st/eps_D`,
  `eps_D = epsilon + (1 - s_D) epsilon_F`;

- `sigma_M < Inf`:
  `f = 1/sigma_M + (1/epsilon - 1/sigma_M) st epsilon/eps_D`,
  `eps_D = epsilon + (1 - s_D) epsilon_F (sigma_M - epsilon)/(sigma_M + epsilon_F)`.

A parameter given as a number is held fixed; `NULL` means estimated.

**Estimator.** Start values come from the linear form when one exists
(table below), else from `start`, else `kappa = 0.5`, `epsilon_F = 1`.
The sum of squares is minimised with `stats::optim(method = "BFGS")`
(`reltol = 1e-15`, `maxit = 1000`) and polished with at most 50
Gauss-Newton steps using the **analytic** Jacobian; `converged` is
`TRUE` when the largest step falls below 1e-12. The variance is HC1, or
clustered when `cluster` is given (factor `G/(G - 1) (n - 1)/(n - k)`).
The estimator is unconstrained; `in_bounds` reports `0 <= kappa <= 1`
and `epsilon_F >= 0` and an estimate outside is returned with a warning.
A Wald test of `kappa = 0` (Cournot) is at the boundary of the parameter
space, so the test is one-sided.

**`method = "linear"`.** OLS without intercept of `y` on `X`:
`sigma_M = Inf`, both estimated: `y = epsilon L - s`,
`X = [s_D - s, -(1 - s_D) L]`; `kappa` only: `y = L eps_D - s`,
`X = s_D - s`; `epsilon_F` only: `y = epsilon L - s - kappa (s_D - s)`,
`X = -(1 - s_D) L`; finite `sigma_M`, `kappa` only:
`y = (L - 1/sigma_M) eps_D/(1 - epsilon/sigma_M) - s`, `X = s_D - s`;
finite `sigma_M` with `epsilon_F` estimated has no linear form (error).
`vcov` is the HC1 or cluster variance of this regression on its
transformed scale; `residuals`, `fitted` and `ssr` are on the margin
scale for both methods. The linear form is exact without noise; when `L`
is a regressor (both estimated, or `epsilon_F` only) it is inconsistent
with noisy margins (errors in variables).

**Identification requirements.**

1.  Margins must be observed: marginal cost must be known from outside.
    Identification from prices and quantities alone needs demand
    rotation (Bresnahan 1982; Lau 1982) and is not in this version.

2.  `epsilon` must be known; changing it changes the estimates.

3.  Variation: with `epsilon` known, `(kappa, epsilon_F)` are identified
    by either variation of `s/s_D` (in a sample with some `s_D < 1`) or
    variation of `s_D` across periods (with some `s < s_D`); one is
    enough. Identification fails without either, and in a knife-edge
    case where the two offset exactly.

4.  A fringe and a group: `epsilon_F` is not identified when `s_D = 1`
    in every observation, `kappa` not when `s = s_D` in every
    observation (both are errors). In the differentiated model the
    fringe response is scaled by
    `(sigma_M - epsilon)/(sigma_M + epsilon_F)`, so `epsilon_F` is
    weakly identified near `sigma_M = epsilon`: at `sigma_M = 3` its
    standard error is about 4 times its homogeneous value in the
    package's simulation designs (simulation). The function warns when
    the reciprocal condition number of the column-scaled Jacobian at the
    estimate (`rcond`) is below 1e-8.

5.  The error must be measurement error of the margin, independent of
    the shares; then NLS is consistent. If cost is mismeasured by a
    shock that providers observe, shares are endogenous and instruments
    are needed.

The rank check is applied, before estimation, to the column-scaled
regressor matrix `X` of the linear form when one exists, and otherwise
to the column-scaled Jacobian at the start values.

A conduct parameter measures the marginal response of rivals that
rationalises the observed margins; it is not a test of collusion (Corts
1999). Margins by provider are not observed for the token market, so the
function is tested on simulated data only and no estimate of conduct is
reported from data.

## References

Bresnahan, T. F. (1982). The oligopoly solution concept is identified.
Economics Letters 10, 87-92. Corts, K. S. (1999). Conduct parameters and
the measurement of market power. Journal of Econometrics 88, 227-250.
Lau, L. J. (1982). On identifying the degree of competitiveness from
industry price and output data. Economics Letters 10, 93-99.

## See also

Other mkt:
[`mkt_cournot()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_cournot.md),
[`mkt_dominant_fringe()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_dominant_fringe.md),
[`mkt_hhi()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_hhi.md),
[`mkt_lerner_ab()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_lerner_ab.md),
[`mkt_passthrough()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_passthrough.md),
[`mkt_sim()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_sim.md),
[`mkt_truth()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_truth.md)

## Examples

``` r
# Simulated data with known truth kappa = 0.3, epsilon_F = 2 (simulation)
d <- mkt_sim(n_periods = 50, seed = 1)
fit <- mkt_conduct(d$L_obs, d$s, d$s_D, epsilon = 1.2, cluster = d$period)
fit
#> Conduct estimation (nls, homogeneous model; 150 observations)
#>   fixed: epsilon = 1.2, sigma_M = Inf
#>           estimate  std.error
#> kappa     0.312973 0.00785168
#> epsilon_F 2.106502 0.08039213
#>   variance: cluster
#>   ssr (margin scale) = 0.0152491; converged = TRUE; in_bounds = TRUE; rcond =
#>     0.148
#>   A Wald test of kappa = 0 is one-sided (boundary). Not a test of collusion.
```

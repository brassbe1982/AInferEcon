# Copula two-part model of token demand

Joint maximum-likelihood estimation of a copula two-part model: a
participation equation `d = 1{z'gamma + e_1 > 0}` and a latent
log-intensity equation `y = ln T_lat` with density `f(y | x)`, linked by
a copula of `(F_1(e_1), F(y | x))`. A participant contributes
`ln f(y) + ln[1 - h(F_1(-z'gamma) | F(y); theta)]`, a non-participant
`ln F_1(-z'gamma)`. With the Gaussian copula and probit / lognormal
margins this is Heckman's (1979) likelihood. An optional random
intercept shared by the buyers of a cluster enters both equations and is
integrated out by adaptive Gauss-Hermite quadrature.

## Usage

``` r
dem_twopart(
  formula,
  participation,
  data,
  family = "gaussian",
  rotation = 0,
  part_link = c("probit", "logit"),
  int_margin = c("lognormal", "gamma"),
  cluster = NULL,
  random = FALSE,
  nq = 7L,
  vcov = c("sandwich", "hessian", "opg", "cluster"),
  vcov_cluster = NULL,
  n_starts = 8L,
  start = NULL,
  seed = 20261203L,
  control = list()
)
```

## Arguments

- formula:

  Intensity equation with the token count on the left, e.g.
  `T ~ ln_P + x1`. Tokens are finite and \>= 0; `d = 1{T > 0}`.

- participation:

  One-sided participation formula, e.g. `~ ln_P + x1 + z1`.

- data:

  A data frame, or a
  [`dem_sim()`](https://brassbe1982.github.io/AInferEcon/reference/dem_sim.md)
  object.

- family:

  Copula family: a registered name (see
  [`ie_copulas()`](https://brassbe1982.github.io/AInferEcon/reference/ie_register_copula.md))
  or an `ie_copula` / `roy_dependence` object. Two-parameter families
  are not supported by the estimator.

- rotation:

  0, 90, 180 or 270 (Clayton, Gumbel and Joe only).

- part_link:

  `"probit"` or `"logit"`.

- int_margin:

  `"lognormal"` or `"gamma"` (log link).

- cluster:

  `NULL` or the name of a cluster column (random intercept, and the
  default clustering of `vcov = "cluster"`).

- random:

  Add the shared random intercept (needs `cluster` with at least two
  clusters of two or more buyers).

- nq:

  Gauss-Hermite order (default 7).

- vcov:

  Variance type: `"sandwich"` (default), `"hessian"`, `"opg"` or
  `"cluster"`; `"cluster"` is the default when `cluster` is given and
  `random = FALSE`.

- vcov_cluster:

  `NULL` (use `cluster`) or a column name; with `random = TRUE` it must
  be constant within each random-intercept cluster.

- n_starts:

  Number of starts, at least 8.

- start:

  `NULL` or an internal-scale start vector (named as `fit$par`); it
  replaces S1.

- seed:

  Seed of the jittered starts; the caller's random-number state is
  restored.

- control:

  List: `thresholds` (of checks `R1` to `R4c`), `optim` (passed to
  `optim`), `quad_check` (default `TRUE`), `force_vcov` (variances even
  without a regular run), and the test-only settings `allow_few_starts`
  and `starts_subset` (names of the starts to run, e.g.
  `c("S1", "S3")`).

## Value

An object of class `"dem_twopart"`: a list with `call`, `family`
(registry entry), `rotation`, `part_link`, `int_margin`, `coefficients`
(natural scale), `derived`, `par` (internal scale), `vcov`,
`vcov_internal`, `vcov_type`, `loglik`, `ll_i` (per unit, or per cluster
with `random = TRUE`, in the sorted estimation order), `scores`,
`hessian`, `n`, `n_part`, `n_clu`, `nq`, `runs`, `regular`, `flags`,
`lr_indep`, `exclusion`, `identification`, `X`, `Z`, `d`, `y`,
`cluster`, `terms`, `xlevels` and `adapt`.

## Details

`f` is the density of the latent intensity of every potential buyer, not
of the intensity of buyers: with dependence the model is a selection
model. Both intensity margins are written as densities of `y = ln T`, so
log-likelihoods are comparable across margins; the log-likelihood of `T`
itself differs by `-sum(ln T)` over participants.

Prices must enter as a column built by the user, normally `ln P` from
[`tok_effective_price()`](https://brassbe1982.github.io/AInferEcon/reference/tok_effective_price.md);
an average subscription price (fee divided by tokens) must not be used.
Tokens must be counted with one tokenizer or divided by the drift factor
of
[`tok_drift()`](https://brassbe1982.github.io/AInferEcon/reference/tok_drift.md).
Survey weights are not supported.

**Numerics.** Eight deterministic and seeded starts (S1 to S8) from the
probit or logit GLM and the Heckman two-step; each start runs BFGS with
central-difference gradients (falling back to `nlminb`), then at most
five Newton steps. Every run is checked for a regular maximum (columns
`R1` to `R4c` of `runs`: convergence, small gradient and Newton
decrement, negative definite Hessian, finite link-scale standard errors,
`|tau_K| <= 0.95`, and parameters away from their bounds; the thresholds
are calibration values, to be recalibrated); the largest regular
log-likelihood is selected. When a one-signed family (Clayton, Gumbel,
Joe or a rotation) ends at independence with no regular run, the
independence model is returned with `flags$boundary = TRUE`; `lr_indep`
is then 0 by construction, and the informative likelihood-ratio test is
the one of
[`dem_select()`](https://brassbe1982.github.io/AInferEcon/reference/dem_select.md).
Two regular runs at different parameters within 1e-4 in log-likelihood
set `flags$several_maxima`. Separately, `flags$distinct_maxima` is set
when a regular run whose parameters differ from those of the selected
run by more than 1e-2 on the internal scale (largest absolute
difference) has a log-likelihood at most 1.92 below the selected run's
(half the 0.95 quantile of chi-squared with 1 df). The sign of the
dependence plays no part in the rule. `flags$distinct_tau_K` lists the
Kendall's tau of the selected run and then of each such run, in
decreasing log-likelihood, keeping one value per 1e-2 of tau. A warning
is given: the likelihood is then multimodal in the dependence, and a
likelihood-ratio interval, not the Wald standard error, is the honest
summary.

**Variances**: `"hessian"`, `"opg"`, `"sandwich"` (default) and
`"cluster"`, with the small-sample factors of
`sandwich::vcovCL(type = "HC0", cadjust = TRUE)`; the bread is the
observed Hessian, computed at the selected run by
[`numDeriv::hessian`](https://rdrr.io/pkg/numDeriv/man/hessian.html)
with initial steps of about 3e-2 max(1, \|x\|) and six Richardson
extrapolations. With `random = TRUE` the unit of the score is the
cluster.

A warning is raised when every variable of the participation formula is
also a variable of the intensity formula: the dependence parameter is
then identified by functional form only. The check is syntactic.

## See also

Other dem:
[`dem-methods`](https://brassbe1982.github.io/AInferEcon/reference/dem-methods.md),
[`dem_copula()`](https://brassbe1982.github.io/AInferEcon/reference/dem_copula.md),
[`dem_elasticity()`](https://brassbe1982.github.io/AInferEcon/reference/dem_elasticity.md),
[`dem_icc()`](https://brassbe1982.github.io/AInferEcon/reference/dem_icc.md),
[`dem_mean()`](https://brassbe1982.github.io/AInferEcon/reference/dem_mean.md),
[`dem_select()`](https://brassbe1982.github.io/AInferEcon/reference/dem_select.md),
[`dem_sim()`](https://brassbe1982.github.io/AInferEcon/reference/dem_sim.md),
[`dem_truth()`](https://brassbe1982.github.io/AInferEcon/reference/dem_truth.md),
[`ie_register_copula()`](https://brassbe1982.github.io/AInferEcon/reference/ie_register_copula.md)

## Examples

``` r
sim <- dem_sim(400, family = "gaussian", tau = 0.3, seed = 1)
fit <- dem_twopart(T ~ ln_P + x1, ~ ln_P + x1 + z1, data = sim, n_starts = 1L,
                   control = list(allow_few_starts = TRUE))
coef(fit)
#>  beta:(Intercept)         beta:ln_P           beta:x1           sigma_u 
#>        13.0964740        -0.6908718         0.3414036         1.1702559 
#> gamma:(Intercept)        gamma:ln_P          gamma:x1          gamma:z1 
#>         0.2973852        -0.6266094         0.3809782         0.7738724 
#>             theta             tau_K 
#>         0.2172984         0.1394489 
logLik(fit)
#> 'log Lik.' -571.7249 (df=9)
```

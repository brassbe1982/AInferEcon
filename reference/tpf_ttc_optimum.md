# Cost-minimising thinking budget

Minimises the cost per success (c0 + p_out T_th / 10^6)/S(T_th) over
T_th \> 0.

## Usage

``` r
tpf_ttc_optimum(c0, p_out, psi0 = NULL, psi = NULL, fit = NULL, level = 0.95)
```

## Arguments

- c0:

  Cost of the other tokens of an attempt, USD (non-negative).

- p_out:

  Output price paid by thinking tokens, USD per 10^6 tokens (positive).

- psi0, psi:

  Logit intercept and slope; omit when `fit` is given.

- fit:

  Optional
  [`tpf_fit()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_fit.md)
  object of method "ttc".

- level:

  Confidence level of `ci_T_star`.

## Value

A list of class `tpf_ttc_optimum` with `case` ("interior" or "corner"),
`T_star` (tokens), `S_star`, `share`, `spend` (USD, p_out T\*/10^6),
`cost_per_success` (USD), `dlnT_dlnp`, `dlnT_dlnc0`, `dlnT_dpsi0`,
`below_one_token`, `psi0`, `psi`, `c0`, `p_out` and, with `fit`,
`se_ln_T_star`, `ci_T_star`, `grad_ln_T_star` and `level`. At a corner
the values other than `T_star` are `NA`.

## Details

- With c0 \> 0 and psi \> 0 the minimiser is unique and interior: the
  thinking share of an attempt's cost equals psi (1 - S). It is found by
  [`stats::uniroot()`](https://rdrr.io/r/stats/uniroot.html) in ln T_th
  with `extendInt = "upX"` and `tol = 1e-14`, so a root is found for
  extreme `psi0`. A root below one token sets `below_one_token = TRUE`
  with a warning: budgets are whole tokens, so T\* \< 1 means "do not
  think".

- With c0 = 0: if psi \> 1, S\* = 1 - 1/psi and the share is 1;
  otherwise the cost per success falls towards T_th -\> 0
  (`case = "corner"`, `T_star = 0`).

- With psi \<= 0: `case = "corner"`, `T_star = 0`.

Comparative statics, with den = share (1 - share) + psi^2 S (1 - S): d
ln T\*/d ln p_out = -share (1 - share)/den, in (-1, 0), so thinking
spend rises with p_out; d ln T\*/d ln c0 = share (1 - share)/den; d ln
T\*/d psi0 = -psi S (1 - S)/den. Only c0/p_out matters.

With `fit` (a
[`tpf_fit()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_fit.md)
object of method "ttc"), (psi0, psi) and their covariance come from the
fit; `se_ln_T_star` is the delta-method standard error with the gradient
of ln T\* in (psi0, psi), (-psi S (1 - S), (1 - S) - psi S (1 - S) ln
T\*)/den (returned as `grad_ln_T_star`), and `ci_T_star` = exp(ln T\*
-/+ crit se), with the normal quantile for "model" variance and t with
n_clu - 1 df for "cluster".

## See also

Other tpf:
[`tpf_ces()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_ces.md),
[`tpf_elasticity()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_elasticity.md),
[`tpf_fit()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_fit.md),
[`tpf_sim()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_sim.md),
[`tpf_truth()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_truth.md),
[`tpf_ttc()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_ttc.md)

## Examples

``` r
# Calibration values (psi0, psi, c0) and a list price (grade P): p_out = 20 USD per 1e6
tpf_ttc_optimum(c0 = 0.05, p_out = 20, psi0 = -6, psi = 0.8)
#> Cost-minimising thinking budget (tpf_ttc_optimum)
#>   psi0 = -6, psi = 0.8, c0 = 0.05 USD, p_out = 20 USD per 10^6 tokens
#>   case: interior
#>   T* = 1721.73 tokens
#>   S* = 0.490218, thinking share of cost = 0.407826
#>   spend = 0.0344346 USD, cost per success = 0.172239 USD
#>   d ln T*/d ln p_out = -0.60159, d ln T*/d ln c0 = 0.60159, d ln T*/d psi0 =
#>     -0.498013
```

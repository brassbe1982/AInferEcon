# Own-price and cross elasticities of token demand (Hicks's general formula)

Elasticities with respect to the price of a successful task P_S = P/E in
an industry with CES technology, product demand of elasticity `eta` and
hours supplied with elasticity `eps_H`. With alpha_H = 1 - alpha_T and
sigma = sigma_HT,

## Usage

``` r
tpf_elasticity(sigma_HT, eta, eps_H, alpha_T = NULL, ces = NULL)
```

## Arguments

- sigma_HT:

  Elasticity of substitution, in (0, Inf). May be omitted when `ces` is
  given (then taken from it).

- eta:

  Elasticity of product demand, between 0 and `Inf` inclusive (`Inf`
  allowed). Required, no default.

- eps_H:

  Supply elasticity of hours, between 0 and `Inf` inclusive (0: hours
  fixed; `Inf`: hours elastic at a given wage). Required, no default.

- alpha_T:

  Output elasticity of tokens at the evaluated point, in (0, 1). Give
  `alpha_T` or `ces`, not both.

- ces:

  A
  [`tpf_ces()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_ces.md)
  object; `alpha_T` is taken from it.

## Value

A list of class `tpf_elasticity` with `epsilon`, `el_wage`, `el_hours`,
`el_eff`, `limits` (list with `hours_fixed` and `hours_elastic`) and
`inputs` (a data frame). Arguments are recycled to a common length.

## Details

epsilon = alpha_T eta + alpha_H sigma - alpha_H alpha_T (sigma - eta)^2
/ (eps_H + alpha_H eta + alpha_T sigma),

which equals Hicks's (1932) general formula and rises with `eps_H`. Its
limits are three special cases: hours fixed (`eps_H = 0`), epsilon =
1/(alpha_H/sigma + alpha_T/eta); hours elastic at a given wage
(`eps_H = Inf`), epsilon = alpha_H sigma + alpha_T eta; and a
price-taking industry (`eta = Inf`), epsilon = (sigma + alpha_T
eps_H)/alpha_H, which is sigma/(1 - alpha_T) at `eps_H = 0`. Both `eta`
and `eps_H` infinite is an error (indeterminate scale).

Cross elasticities: d ln w/d ln P_S = alpha_T (sigma - eta)/(eps_H +
alpha_H eta + alpha_T sigma) (-alpha_T/alpha_H if `eta = Inf`, 0 if
`eps_H = Inf`), and d ln H/d ln P_S = eps_H times that (alpha_T (sigma -
eta) if `eps_H = Inf`). So for `eps_H > 0` a token price cut raises
hours if and only if eta \> sigma_HT, whatever sigma_HT is relative to
1; at `eps_H = 0` hours do not move. For `eps_H < Inf` it raises the
wage if and only if eta \> sigma_HT. sigma_HT = 1 is the threshold only
when product demand is unit-elastic (eta = 1).

At a given E the elasticities with respect to P_S equal those with
respect to P. `el_eff` is d ln T/d ln E at a given P and a fixed weight
a (epsilon - 1).

**alpha_T** is the output elasticity of tokens at the evaluated point. A
token share of cost or of revenue is a valid proxy for it only at the
token first-order condition. The formula is local: along a price path
the share moves.

**No defaults that carry economics.** `eta` and `eps_H` are required:
epsilon is not identified from token data alone.

## References

Hicks, J. R. (1932). The Theory of Wages. Macmillan, London.

## See also

Other tpf:
[`tpf_ces()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_ces.md),
[`tpf_fit()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_fit.md),
[`tpf_sim()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_sim.md),
[`tpf_truth()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_truth.md),
[`tpf_ttc()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_ttc.md),
[`tpf_ttc_optimum()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_ttc_optimum.md)

## Examples

``` r
# Calibration values (not data)
tpf_elasticity(sigma_HT = 2, eta = 0.8, eps_H = 0.5, alpha_T = 0.4)
#> Elasticities with respect to the price of a successful task P_S (tpf_elasticity)
#>  alpha_T sigma_HT eta eps_H epsilon  el_wage el_hours   el_eff eps_hours_fixed
#>      0.4        2 0.8   0.5 1.32584 0.269663 0.134831 0.325843            1.25
#>  eps_hours_elastic
#>               1.52
#> alpha_T is the output elasticity of tokens at the evaluated point; a cost or
#>   revenue share is a valid proxy only at the token first-order condition.
# Le Chatelier: epsilon rises with eps_H
tpf_elasticity(2, 0.8, c(0, 0.5, 2, 10, Inf), alpha_T = 0.4)$epsilon
#> [1] 1.250000 1.325843 1.414634 1.489362 1.520000
```

# Test-time compute: success probability and cost per success

The success probability of an attempt with `T_th` thinking tokens is
logistic in ln T_th (an assumption): S(T_th) = plogis(psi0 + psi ln
T_th), with elasticity d ln S/d ln T_th = psi (1 - S). With `c0` and
`p_out`, the cost of an attempt is c0 + p_out T_th / 10^6 USD, the cost
per success is that cost over S (attempts are independent and repeated
until success, an assumption), and `share` is the thinking share of the
attempt's cost.

## Usage

``` r
tpf_ttc(T_th, psi0, psi, c0 = NULL, p_out = NULL)
```

## Arguments

- T_th:

  Thinking tokens per attempt (positive; vector allowed).

- psi0, psi:

  Logit intercept and slope (per log thinking token).

- c0:

  Cost of the other tokens of an attempt, USD (non-negative), or `NULL`.

- p_out:

  Output price paid by thinking tokens, USD per 10^6 tokens (positive),
  or `NULL`. Give both `c0` and `p_out` or neither.

## Value

A list of class `tpf_ttc` with `T_th`, `S`, `elasticity` and, with `c0`
and `p_out`, `cost_attempt`, `cost_per_success` and `share`.

## See also

Other tpf:
[`tpf_ces()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_ces.md),
[`tpf_elasticity()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_elasticity.md),
[`tpf_fit()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_fit.md),
[`tpf_sim()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_sim.md),
[`tpf_truth()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_truth.md),
[`tpf_ttc_optimum()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_ttc_optimum.md)

## Examples

``` r
# Calibration values (not data); p_out = 20 USD per 1e6 output tokens (price, grade P)
tpf_ttc(T_th = c(1e3, 1e4), psi0 = -6, psi = 0.8, c0 = 0.05, p_out = 20)
#> Test-time compute (tpf_ttc): logit S = -6 + 0.8 ln T_th
#>   T_th        S elasticity cost_attempt cost_per_success    share
#>   1000 0.383718   0.493025         0.07         0.182426 0.285714
#>  10000 0.797101   0.162319         0.25         0.313637 0.800000
```

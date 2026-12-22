# CES token production: output, shares and marginal products

Evaluates the constant-returns CES technology of hours and tokens, Y = A
X with X = ((1 - a) H^r + a (T_S)^r)^(1/r), where the effective tokens
are the successful tasks they deliver, T_S = E T / 10^6, and r = 1 -
1/sigma_HT (Cobb-Douglas at sigma_HT = 1, handled exactly).

## Usage

``` r
tpf_ces(H, T, E, A = 1, a, sigma_HT)
```

## Arguments

- H:

  Human hours per period (positive).

- T:

  Tokens per period (positive).

- E:

  Successful tasks per 10^6 tokens (positive). Required, no default.

- A:

  Hicks-neutral productivity (positive); defaults to 1, a scale.

- a:

  CES weight on T_S, in (0, 1). Depends on the units of H and T_S.

- sigma_HT:

  Elasticity of substitution between hours and effective tokens, in (0,
  Inf).

## Value

A list of class `tpf_ces` with `Y`, `X`, `T_S`, `alpha_T`, `alpha_H`,
`Y_H` (marginal product of an hour), `Y_TS` (of a successful task),
`Y_T_per_M` (of 10^6 tokens, E times `Y_TS`), `MRTS` (`Y_H/Y_TS`),
`sigma_HT`, `r` (the CES exponent), `a` and `A`. `H`, `T`, `E` and `A`
are recycled to a common length.

## Details

The function uses a numerically stable form: with the log input ratio lr
= ln(T_S/H), ln X = ln H + (1/r) log1p(a expm1(r lr)) (or its mirror
image when r lr \> 0), so it never forms H^r or T_S^r. It is finite for
T_S/H between 1e-300 and 1e300 at sigma_HT from 0.2 to 3 and exact at
sigma_HT = 1 (the naive formula at r = 1e-12 is off by 1e-2).

The output elasticity of tokens is alpha_T = plogis(qlogis(a) + r lr),
so the token share rises with T_S/H if and only if sigma_HT \> 1. The
marginal product of an hour, Y_H = alpha_H Y / H, is the wage of a
competitive firm with product price 1 (the wage of
[`gro_output()`](https://brassbe1982.github.io/AInferEcon/reference/gro_output.md)
without capital).

**Units.** `H` in hours, `T` in tokens, `E` in successful tasks per 10^6
tokens (required: it fixes the unit of T_S; `E = 1e6` reproduces T_S =
T). sigma_HT and alpha_T do not depend on units; the weight `a` and the
level `A` do, and so do `Y`, `Y_H`, `Y_TS` and `MRTS`.

## See also

Other tpf:
[`tpf_elasticity()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_elasticity.md),
[`tpf_fit()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_fit.md),
[`tpf_sim()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_sim.md),
[`tpf_truth()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_truth.md),
[`tpf_ttc()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_ttc.md),
[`tpf_ttc_optimum()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_ttc_optimum.md)

## Examples

``` r
# Calibration values (not data): 160 hours, 2e7 tokens, 2 tasks per 1e6 tokens
tpf_ces(H = 160, T = 2e7, E = 2, a = 0.3, sigma_HT = 0.5)
#> CES token production (tpf_ces): sigma_HT = 0.5, r = -1, a = 0.3
#>  T_S       Y  alpha_T      Y_H    Y_TS Y_T_per_M     MRTS
#>   40 84.2105 0.631579 0.193906 1.32964   2.65928 0.145833
#> Units: T_S in successful tasks; Y_TS per task; Y_T_per_M per 10^6 tokens. a, A,
#>   Y and the marginal products depend on the units of H and T_S; sigma_HT and
#>   alpha_T do not.
tpf_ces(H = 160, T = 2e7, E = 2, a = 0.3, sigma_HT = 1)$alpha_T
#> [1] 0.3
```

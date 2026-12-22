# Within-period equilibrium of the token market

Prices and quantities of the capacity-constrained equilibrium of the
token market. Demand is CES over providers (weights `varpi`,
substitution `sigma_M`) with iso-elastic aggregate demand
`Q = B (P_ces)^(-epsilon)`. Strategic providers play Cournot with
conduct `kappa` (markups of
[`mkt_lerner_ab()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_lerner_ab.md),
capped at 0.95), non-strategic providers price at marginal cost, and
every provider has capacity `cap`. The solution satisfies
`P_i >= P_U,i = c_i/(1 - L_i)`, `T_i <= cap_i` and
`(P_i - P_U,i)(cap_i - T_i) = 0`. With price caps `P_cap` the engine
solves the posted-price system: a provider held at its cap is rationed,
`T_s = min(T_d, cap)`, and demand for the others is computed at posted
prices.

## Usage

``` r
ge_solve(
  varpi,
  c,
  cap,
  B,
  epsilon,
  sigma_M,
  strategic,
  kappa = 0,
  P_cap = NULL,
  tol = 1e-09,
  maxit = 2000,
  fallback = c("roots", "none")
)

# S3 method for class 'ge_eq'
print(x, ...)
```

## Arguments

- varpi:

  CES demand weights, `>= 0`, at least one positive.

- c:

  Marginal costs, `> 0`.

- cap:

  Token capacities, `> 0` (`Inf` allowed) for every active row.

- B:

  Demand shifter, `> 0`.

- epsilon:

  Market demand elasticity, `> 0`.

- sigma_M:

  Elasticity of substitution across providers, `> 1`.

- strategic:

  Logical vector: Cournot players.

- kappa:

  Conduct in `[0, 1]`. Default 0.

- P_cap:

  `NULL` or non-negative price caps (0 = no cap), length 1 or
  `length(varpi)`.

- tol, maxit:

  Tolerance and maximum number of iterations. Defaults `1e-9` and
  `2000`, as in the engine.

- fallback:

  `"roots"` (default) or `"none"` (the original engine's behaviour).

- x:

  An object of class `ge_eq`.

- ...:

  Ignored.

## Value

An object of class `c("ge_eq", "list")` with `P`, `T_d` (demanded),
`T_s` (supplied), `P_U`, `s` (demand-based revenue shares), `P_ces`,
`Q`, `L`, `iter`, `rationed`, `converged`, `L_capped` (uncapped Lerner
index of the last iteration above 0.95), `method` (`"iteration"` or
`"roots"`) and `residual` (fixed-point residual when the fallback was
used, else `NA`).

## Details

**Algorithm.** The engine's damped fixed-point iteration (weight 1/2,
stop rule `max|ln P_new/2 - ln P/2| < tol`), ported operation for
operation, so that the manifest is reproduced. `converged` is `TRUE` iff
the stop rule was met (not `iter < maxit`). The iteration can diverge
when the markup block is unstable (four near-symmetric strategic
providers from `sigma_M` of about 19.5). With `fallback = "roots"` (an
addition of this package) a failed iteration is followed by a nested
root finding on the prices; its prices are accepted if the fixed-point
residual is below `tol`, and then `method = "roots"`. When the iteration
converges the fallback is never called and the result is that of the
original iteration.

Existence and uniqueness are proved for `sigma_M >= epsilon`; a warning
is given otherwise. The returned `P_U` is half a step old, so for an
unconstrained provider `ln(P/P_U)` is of order `tol`.

## See also

Other ge:
[`ge_band()`](https://brassbe1982.github.io/AInferEcon/reference/ge_band.md),
[`ge_calibrate()`](https://brassbe1982.github.io/AInferEcon/reference/ge_calibrate.md),
[`ge_cycle()`](https://brassbe1982.github.io/AInferEcon/reference/ge_cycle.md),
[`ge_mc()`](https://brassbe1982.github.io/AInferEcon/reference/ge_mc.md),
[`ge_params()`](https://brassbe1982.github.io/AInferEcon/reference/ge_params.md),
[`ge_path()`](https://brassbe1982.github.io/AInferEcon/reference/ge_path.md),
[`ge_providers()`](https://brassbe1982.github.io/AInferEcon/reference/ge_providers.md),
[`ge_sources()`](https://brassbe1982.github.io/AInferEcon/reference/ge_sources.md),
[`ge_truth()`](https://brassbe1982.github.io/AInferEcon/reference/ge_truth.md),
[`ge_welfare()`](https://brassbe1982.github.io/AInferEcon/reference/ge_welfare.md),
[`summary.ge_mc()`](https://brassbe1982.github.io/AInferEcon/reference/summary.ge_mc.md)

## Examples

``` r
cal <- ge_calibrate()
eq <- ge_solve(cal$varpi0, cal$c0, cal$K_c0, cal$B0, cal$epsilon, 3,
               ge_providers()$strategic, 0)
eq$iter; sum(eq$s^2)   # 23 iterations; HHI 0.3198 (calibration)
#> [1] 23
#> [1] 0.3198
```

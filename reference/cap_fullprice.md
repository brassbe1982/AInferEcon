# Full price and rationing by latency under rigid posted prices

With a posted price `P` that does not move, excess demand is rationed by
delay. The full price is `P_full = P + v ell(u)` and demand is
`T = B P_full^(-epsilon)`. Equilibrium utilisation `u*` solves
`B [P + v ell(u)]^(-epsilon) = u chi K_c` (found by
[`stats::uniroot()`](https://rdrr.io/r/stats/uniroot.html) on
`(1e-12, 1 - 1e-12)`). Then `Psi = v [ell(u*) - ell(0)]`,
`Omega = v u* ell'(u*)/P_full`, `Psi_K = Omega/(1 + epsilon Omega)` and
the elasticity of tokens with respect to the posted price is
`epsilon (P/P_full)/(1 + epsilon Omega)`, below `epsilon`. Also
`dPsi/d ln K_c = -P_full Psi_K`.

## Usage

``` r
cap_fullprice(
  P,
  v,
  B = NULL,
  epsilon = NULL,
  chi = NULL,
  K_c = NULL,
  u = NULL,
  latency = cap_latency,
  ...,
  tol = 1e-12
)

# S3 method for class 'cap_fullprice'
print(x, ...)
```

## Arguments

- P:

  Posted price, `> 0`.

- v:

  Value of time per unit of delay, `>= 0`.

- B, epsilon, chi, K_c:

  Demand shifter, demand elasticity, tokens per accelerator-hour and
  compute stock, all `> 0`. Ignored when `u` is given.

- u:

  Optional utilisation in `[0, 1)`. If given, only the full price at `u`
  is returned.

- latency:

  Delay function of `u`, increasing on `[0, 1)`. Default
  [`cap_latency()`](https://brassbe1982.github.io/AInferEcon/reference/cap_latency.md).
  Its derivative is analytic for `cap_latency` and taken with
  [`numDeriv::grad()`](https://rdrr.io/pkg/numDeriv/man/grad.html)
  otherwise.

- ...:

  Further arguments of `latency` (for example `ell0`).

- tol:

  Tolerance of
  [`stats::uniroot()`](https://rdrr.io/r/stats/uniroot.html). Default
  `1e-12`.

- x:

  An object of class `cap_fullprice`.

## Value

An object of class `c("cap_fullprice", "list")` with `u`, `P_full`,
`Psi`, `Omega`, `Psi_K`, `elasticity_posted` and `T`; with `u` given, a
list of class `cap_fullprice` with `P_full` only.

## Details

The premium `Psi` is paid in delay: `Psi * T` is a resource cost, not
revenue (Barzel 1974). This is the measured regime for closed models,
whose posted prices are largely rigid (data, grade A: Demirer et al.
2026, JEP, pp. 28, 32). The general equilibrium engine
([`ge_solve()`](https://brassbe1982.github.io/AInferEcon/reference/ge_solve.md))
instead clears capacity by price.

## See also

Other cap:
[`cap_capacity()`](https://brassbe1982.github.io/AInferEcon/reference/cap_capacity.md),
[`cap_latency()`](https://brassbe1982.github.io/AInferEcon/reference/cap_latency.md),
[`cap_scarcity()`](https://brassbe1982.github.io/AInferEcon/reference/cap_scarcity.md),
[`cap_serving_cost()`](https://brassbe1982.github.io/AInferEcon/reference/cap_serving_cost.md)

## Examples

``` r
## Test values (arbitrary values, not data)
cap_fullprice(P = 1, v = 2, B = 10, epsilon = 1.4, chi = 5, K_c = 1,
              latency = cap_latency, ell0 = 0.2)
#> Full price under rigid posted prices (cap_fullprice)
#>                 u            P_full               Psi             Omega 
#>         0.6652856         2.1950488         0.7950488         1.0821196 
#>             Psi_K elasticity_posted                 T 
#>         0.4302718         0.2536013         3.3264282 
cap_fullprice(P = 1, v = 2, u = 0.5, ell0 = 0.2)$P_full
#> [1] 1.8
```

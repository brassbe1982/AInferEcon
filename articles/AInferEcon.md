# Get started with AInferEcon

AInferEcon treats metered tokens as the unit of a
quality-differentiated, capacity-constrained service. Its functions are
grouped by prefix, one per layer: tariffs (`tok_`), price indices
(`idx_`), production (`tpf_`), agents (`agt_`), demand (`dem_`), rebound
(`reb_`), markets (`mkt_`), capacity (`cap_`), general equilibrium
(`ge_`) and growth (`gro_`).

This page runs one short example from several layers. Each section says
whether its numbers are data, calibration values or simulation.
Calibrated and simulated numbers illustrate the functions; they are not
estimates.

``` r

library(AInferEcon)
```

## Posted token prices (data)

`token_prices` holds posted list prices in USD per million tokens. Its
help page gives the sources, the read date and the evidence grade.

``` r

## standard global base-band prices with a 5-minute cache (Anthropic)
subset(token_prices, provider == "Anthropic" & tier == "standard" &
         region == "global" & prompt_min == 0 & cache_ttl_min == 5,
       select = c(model, p_in, p_out, p_cw, p_cr))
#>                model p_in p_out   p_cw p_cr
#> 1   Claude Fable 5.2  8.0  40.0 10.000 0.20
#> 3  Claude Mythos 5.2  8.0  40.0 10.000 0.20
#> 5   Claude Fable 5.1 10.0  50.0 12.500 0.25
#> 7  Claude Mythos 5.1 10.0  50.0 12.500 0.25
#> 9     Claude Fable 5 10.0  50.0 12.500 1.00
#> 11   Claude Mythos 5 10.0  50.0 12.500 1.00
#> 13   Claude Opus 5.5  4.0  20.0  5.000 0.20
#> 15     Claude Opus 5  5.0  25.0  6.250 0.50
#> 17   Claude Opus 4.8  5.0  25.0  6.250 0.50
#> 19   Claude Opus 4.7  5.0  25.0  6.250 0.50
#> 21   Claude Opus 4.6  5.0  25.0  6.250 0.50
#> 23   Claude Opus 4.5  5.0  25.0  6.250 0.50
#> 25 Claude Sonnet 5.5  2.0  10.0  2.500 0.10
#> 27   Claude Sonnet 5  2.0  10.0  2.500 0.20
#> 29 Claude Sonnet 4.6  3.0  15.0  3.750 0.30
#> 31  Claude Haiku 5.5  0.1   0.5  0.125 0.01
#> 35  Claude Haiku 4.5  1.0   5.0  1.250 0.10
```

## The bill for a workload (calibration)

The prices and token counts are illustrative. The four token classes are
input, output, cache write and cache read.

``` r

pr <- tok_price(p = c(`in` = 3, out = 15, cw = 3.75, cr = 0.3))
tok_bill(c(`in` = 2e5, out = 5e4, cw = 1e5, cr = 9e5), pr)
#> <tok_bill> 1 request(s), 1,250,000 tokens
#>   cost by type (USD): in 0.6 | out 0.75 | cw 0.375 | cr 0.27 
#>   token cost: 1.995 | fees: 0 | bill: 1.995 USD
#>   P: 1.596 | P_tok: 1.596 USD per 10^6 tokens | m: 1
```

## A quality-adjusted price index (simulation)

The simulator draws a panel of models with a known price trend. The
hedonic index estimates the decline rate, and
[`idx_truth()`](https://brassbe1982.github.io/AInferEcon/reference/idx_truth.md)
returns the value the simulator used, so the two can be compared.

``` r

sim <- idx_sim(list(life = 8, n_pos = 4, n_periods = 12, sd_e = 0.3, sd_v = 0.05),
               seed = 1)
idx_decline_rate(idx_hedonic(sim))
#> Decline rate, concept H (hedonic): pooled time dummy, G: ~q
#> rate 0.435725 log points per year (positive = decline); 1.54608-fold per year;
#>   35.3204% per year
#> 95% interval 0.26231 to 0.609139 (1.29993x to 1.83885x); cluster-robust by model
#>   (CR1), se 0.0870509, t(75), 76 clusters
#> Method: trend; window  0 to 11; 12 periods
#> Data: simulation.
idx_truth(sim)$rate_H   # the value to recover
#> [1] 0.4411538
```

## The cost of an agent task (calibration)

``` r

agt_cost(60, P = 20, omega_a = 0.5, w = 100, h = 40, model = "hazard")
#> <agt_cost> model "hazard", h = 40 hours; detection "end", verify "every"
#>   P = 20 USD per 10^6 tokens; omega_a = 0.5 (10^6 tokens per task-hour); fee = 0
#>     USD per attempt
#>   t         S attempts hours_per_attempt   tokens     cost human     ratio
#>  60 0.3535534 2.828427                60 84.85281 1697.056  6000 0.2828427
#>   Assumes independent attempts with the same success probability, repeated until
#>     success; failures detected at the end of an attempt; tokens in proportion to
#>     the hours worked; a human who always succeeds; every attempt verified.
```

## Token demand with selection (simulation)

[`dem_twopart()`](https://brassbe1982.github.io/AInferEcon/reference/dem_twopart.md)
fits the decision to buy and the quantity bought jointly, linked by a
copula. This small run uses one start to stay fast; use the default
number of starts in real work.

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
```

## An oligopoly benchmark (calibration)

``` r

mkt_cournot(5, 0.4, 0.5, 1:5)
#> Symmetric Cournot benchmark (linear demand): teaching benchmark; its outputs are
#>   calibration outputs, not market prices.
#>   N     P      T    T_i         L   epsilon  profit_i      DWL    W_FB
#> 1 1 2.750 5.6250 5.6250 0.8181818 1.2222222 12.656250 6.328125 25.3125
#> 2 2 2.000 7.5000 3.7500 0.7500000 0.6666667  5.625000 2.812500 25.3125
#> 3 3 1.625 8.4375 2.8125 0.6923077 0.4814815  3.164062 1.582031 25.3125
#> 4 4 1.400 9.0000 2.2500 0.6428571 0.3888889  2.025000 1.012500 25.3125
#> 5 5 1.250 9.3750 1.8750 0.6000000 0.3333333  1.406250 0.703125 25.3125
#>    DWL_share
#> 1 0.25000000
#> 2 0.11111111
#> 3 0.06250000
#> 4 0.04000000
#> 5 0.02777778
```

## Where next

- The [reference
  index](https://brassbe1982.github.io/AInferEcon/reference/) lists
  every function by layer.
- The simulators (`*_sim()`) and truth functions (`*_truth()`) let you
  check a method against known values.
- The course [Economics of AI
  Inference](https://brassbe1982.github.io/ai-inference-course/) teaches
  the package layer by layer, with labs; it is also available [in
  French](https://brassbe1982.github.io/ai-inference-course/fr/).
- [`ie_notation()`](https://brassbe1982.github.io/AInferEcon/reference/ie_notation.md)
  lists the symbols used across the package.
- `citation("AInferEcon")` gives the references to cite.

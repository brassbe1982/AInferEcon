# Map from posted model ids to the ids of the capability table

Eight models in
[token_prices](https://brassbe1982.github.io/AInferEcon/reference/token_prices.md)
are posted under an id that differs from the id of the same model in
[model_capability](https://brassbe1982.github.io/AInferEcon/reference/model_capability.md):
a dated checkpoint (`openai/gpt-4o` is scored as
`openai/gpt-4o-aug-2024`), a preview or beta name, or several posted
variants of one model that Epoch scores once (the three Grok 4.20
variants). `idx_capability_map()` returns this explicit map;
`idx_capability_table()` returns the capability table with the mapped
posted ids added, ready for the `capability` argument of
[`idx_panel()`](https://brassbe1982.github.io/AInferEcon/reference/idx_panel.md).

## Usage

``` r
idx_capability_map()

idx_capability_table()
```

## Value

`idx_capability_map()`: a data frame with columns `model_id` (as in
[token_prices](https://brassbe1982.github.io/AInferEcon/reference/token_prices.md)),
`capability_id` (as in
[model_capability](https://brassbe1982.github.io/AInferEcon/reference/model_capability.md))
and `reason`. `idx_capability_table()`: a data frame with columns
`model_id` and `q`: every row of
[model_capability](https://brassbe1982.github.io/AInferEcon/reference/model_capability.md)
and one row per mapped posted id, with the `q` of its capability record
(Epoch Capabilities Index, grade P).

## Details

The map is a matching decision made by name and release, not data: each
pair was checked by hand, and `reason` says why the ids differ. Without
it, these eight posted models get `q = NA` in
[`idx_panel()`](https://brassbe1982.github.io/AInferEcon/reference/idx_panel.md).
Three posted ids have no record in the capability table at all and stay
unmatched.

## See also

Other idx:
[`idx_compare()`](https://brassbe1982.github.io/AInferEcon/reference/idx_compare.md),
[`idx_decline_rate()`](https://brassbe1982.github.io/AInferEcon/reference/idx_decline_rate.md),
[`idx_frontier()`](https://brassbe1982.github.io/AInferEcon/reference/idx_frontier.md),
[`idx_hedonic()`](https://brassbe1982.github.io/AInferEcon/reference/idx_hedonic.md),
[`idx_matched()`](https://brassbe1982.github.io/AInferEcon/reference/idx_matched.md),
[`idx_methods`](https://brassbe1982.github.io/AInferEcon/reference/idx_methods.md),
[`idx_panel()`](https://brassbe1982.github.io/AInferEcon/reference/idx_panel.md),
[`idx_sim()`](https://brassbe1982.github.io/AInferEcon/reference/idx_sim.md),
[`idx_task()`](https://brassbe1982.github.io/AInferEcon/reference/idx_task.md),
[`idx_truth()`](https://brassbe1982.github.io/AInferEcon/reference/idx_truth.md)

## Examples

``` r
idx_capability_map()
#>                           model_id                         capability_id
#> 1                    openai/gpt-4o                openai/gpt-4o-aug-2024
#> 2     google/gemini-2.5-flash-lite google/gemini-2.5-flash-lite-jun-2025
#> 3    google/gemini-3-flash-preview                 google/gemini-3-flash
#> 4    google/gemini-3.1-pro-preview                 google/gemini-3.1-pro
#> 5     xai/grok-4.20-0309-reasoning                         xai/grok-4.20
#> 6 xai/grok-4.20-0309-non-reasoning                         xai/grok-4.20
#> 7   xai/grok-4.20-multi-agent-0309                         xai/grok-4.20
#> 8                     xai/grok-4.3                     xai/grok-4.3-beta
#>                        reason
#> 1            dated checkpoint
#> 2            dated checkpoint
#> 3                preview name
#> 4                preview name
#> 5 variant of one scored model
#> 6 variant of one scored model
#> 7 variant of one scored model
#> 8                   beta name
cap <- idx_capability_table()
pan <- idx_panel(token_prices, mix = c(`in` = 0.75, out = 0.25, cw = 0, cr = 0),
                 capability = cap)
sum(is.finite(pan$q))
#> [1] 61
```

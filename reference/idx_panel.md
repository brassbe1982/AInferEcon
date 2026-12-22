# Build a model-by-period price panel from a price schedule

Turns a price schedule in the schema of
[token_prices](https://brassbe1982.github.io/AInferEcon/reference/token_prices.md)
into the panel that the index functions of the `idx_` layer take: one
row per model and period, with the token-only effective price `P`
(`P_tok` of the `tok_` layer, fees excluded) at a stated reference mix.
The price of a model in a period is the price in force on the reference
date of the period (in-force rule of
[`tok_price()`](https://brassbe1982.github.io/AInferEcon/reference/tok_price.md)):
a row is never used after its `snapshot_date`, so the panel has no
prices for dates that nobody observed.

## Usage

``` r
idx_panel(
  prices,
  dates = NULL,
  mix,
  capability = NULL,
  tier = "standard",
  region = "global",
  cache_ttl = NULL,
  grades = c("A", "P"),
  text_units = FALSE
)
```

## Arguments

- prices:

  A data frame in the `token_prices` schema. The columns used are
  `provider`, `model_id`, `tier`, `region`, `prompt_min`,
  `cache_ttl_min`, `p_in`, `p_out`, `p_cw`, `p_cr`, `valid_from`,
  `valid_to`, `access_date`, `snapshot_date`, `grade`, and with
  `text_units = TRUE` also `tok_factor` and `tok_ref`.

- dates:

  Increasing vector of reference dates (Date or coercible), one per
  period. `NULL` (default) uses the sorted distinct `snapshot_date`
  values of the selected rows.

- mix:

  Named numeric vector over `in`, `out`, `cw`, `cr`: the reference
  usage mix. No default (a blend exists only for a stated mix).

- capability:

  `NULL` or a data frame with columns `model_id` and `q` (capability on
  one scale over time); joined by `model_id`. Models without a match get
  `q = NA`.

- tier, region:

  Service tier and data region of the rows to use.

- cache_ttl:

  `NULL` (not chosen: the shortest lifetime) or a cache lifetime in
  minutes.

- grades:

  Evidence grades of the rows to use.

- text_units:

  If `TRUE`, `P` is multiplied by `tok_factor`, giving the price per
  10^6 reference tokens; rows with `NA` in `tok_factor` are dropped. The
  selected rows must hold one `tok_ref` only.

## Value

A data frame of class `c("idx_panel", "data.frame")` (subsetting with
`[` keeps its settings) with columns `model`, `provider`, `period` (the
reference date), `yr` (years since the first date), `P` (USD per 10^6
tokens at the mix, fees excluded) and `q`, and the attribute `idx_meta`
(`mix`, `tier`, `region`, `cache_ttl`, `grades`, `text_units`,
`basis = "list prices"`). The attribute `idx_dropped` counts the rows
dropped.

## Details

For each date and each `model_id` the function takes the row with
`prompt_min = 0`, the chosen `tier` and `region`, a grade in `grades`
and the chosen cache lifetime (the shortest if `cache_ttl` is `NULL`).
No row in force: the model is not sold in that period. More than one: an
error. `P` is computed by
[`tok_effective_price()`](https://brassbe1982.github.io/AInferEcon/reference/tok_effective_price.md)
applied to the selected rows; a model whose `P` is `NA` because the mix
needs a price that is not posted is dropped and counted.

## See also

Other idx:
[`idx_capability_map()`](https://brassbe1982.github.io/AInferEcon/reference/idx_capability_map.md),
[`idx_compare()`](https://brassbe1982.github.io/AInferEcon/reference/idx_compare.md),
[`idx_decline_rate()`](https://brassbe1982.github.io/AInferEcon/reference/idx_decline_rate.md),
[`idx_frontier()`](https://brassbe1982.github.io/AInferEcon/reference/idx_frontier.md),
[`idx_hedonic()`](https://brassbe1982.github.io/AInferEcon/reference/idx_hedonic.md),
[`idx_matched()`](https://brassbe1982.github.io/AInferEcon/reference/idx_matched.md),
[`idx_methods`](https://brassbe1982.github.io/AInferEcon/reference/idx_methods.md),
[`idx_sim()`](https://brassbe1982.github.io/AInferEcon/reference/idx_sim.md),
[`idx_task()`](https://brassbe1982.github.io/AInferEcon/reference/idx_task.md),
[`idx_truth()`](https://brassbe1982.github.io/AInferEcon/reference/idx_truth.md)

## Examples

``` r
## Two illustrative schedule rows (calibration): one model, price doubled
## on 1 Dec.
sch <- data.frame(provider = "Prov", model = "M", model_id = "prov/m",
  tier = "standard", region = "global", prompt_min = 0, prompt_max = Inf,
  band_rule = NA_character_, cache_ttl_min = NA_real_, p_in = c(2, 4),
  p_out = c(10, 20), p_cw = NA_real_, p_cr = NA_real_, currency = "USD",
  basis = "posted", rule_note = NA_character_, tok_factor = NA_real_,
  tok_ref = NA_character_,
  valid_from = as.Date(c("2026-10-01", "2026-12-01")),
  valid_to = as.Date(c("2026-11-30", NA)), source_url = "https://example.org",
  access_date = as.Date(c("2026-11-30", "2026-12-02")),
  snapshot_date = as.Date(c("2026-11-30", "2026-12-02")), grade = "P",
  date_grade = "P", note = NA_character_, stringsAsFactors = FALSE)
idx_panel(sch, mix = c(`in` = 0.75, out = 0.25, cw = 0, cr = 0))
#>    model provider     period          yr P  q
#> 1 prov/m     Prov 2026-11-30 0.000000000 4 NA
#> 2 prov/m     Prov 2026-12-02 0.005475702 8 NA
```

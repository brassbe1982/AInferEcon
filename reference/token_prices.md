# Posted token prices of four model providers (snapshot of 2 Dec 2026)

A hand-compiled schedule of API list prices: one row per posted price
vector. A row covers one provider, model, service tier, data region,
prompt-size band and cache lifetime, over one validity interval. The
schema (the columns below) is fixed across package versions. The data
set is the input of the `tok_` and `idx_` layers. The package code
itself holds no provider price.

## Usage

``` r
token_prices
```

## Format

A data frame with 237 rows and 26 columns (Anthropic 92, OpenAI 81,
Google 50, xAI 14). Prices are in US dollars per 10^6 tokens.

- provider:

  character. Company whose page posts the price: "Anthropic", "OpenAI",
  "Google" or "xAI".

- model:

  character. Model name exactly as printed on the page, for example
  "Claude Fable 5.2", "gpt-6.2-astra", "Gemini 4 Argon" or "grok-4.7".

- model_id:

  character. Stable lower-case key `provider/model`, for example
  "anthropic/fable-5.2". It has one value per (provider, model) and
  joins to
  [model_capability](https://brassbe1982.github.io/AInferEcon/reference/model_capability.md).

- tier:

  character. Service tier: "standard", "batch", "flex", "priority" or
  "fast". OpenAI's "Fast" tier was named "Priority" until 30 Jul 2026.

- region:

  character. Data region: "global", or "us" for Anthropic's US-only
  inference (`inference_geo = "us"`).

- prompt_min:

  numeric. Smallest prompt size, in tokens per request, to which the row
  applies. It is 0 for the base band.

- prompt_max:

  numeric. Largest prompt size to which the row applies; `Inf` if
  unbounded. The base-band limits are 100000 (Claude Haiku 5.5), 200000
  (Gemini 3.1 Pro Preview), 272000 (GPT-5.4 and later with a
  long-context price) and 199999 (xAI, "\<200k"). Each upper band starts
  one token above.

- band_rule:

  character. How an upper band is charged. "request" means the whole
  request is charged at the band's prices: the page says so for Claude
  Haiku 5.5 and xAI. `NA` if the model has one band or the page does not
  say (OpenAI, Google).

- cache_ttl_min:

  numeric. Lifetime in minutes (5 or 60) of the cache write priced by
  `p_cw`. `NA` if no cache-write price is posted (OpenAI, Google and
  xAI).

- p_in:

  numeric, \> 0. Fresh input tokens.

- p_out:

  numeric, \> 0. Output tokens, reasoning tokens included.

- p_cw:

  numeric, \>= 0 or `NA`. Cache-write tokens. Posted only by Anthropic;
  `NA` elsewhere.

- p_cr:

  numeric, \>= 0 or `NA`. Cache-read tokens: "cache hits" (Anthropic),
  "cached input" (OpenAI, xAI) or "context caching" (Google). `NA` where
  the page shows no price (for example `gpt-5.5-pro`).

- currency:

  character. Always "USD".

- basis:

  character. "posted" if every non-`NA` price of the row is printed on
  the page as a dollar figure. "rule" if at least one price was computed
  from a printed multiplier.

- rule_note:

  character. For `basis = "rule"`, which prices were computed and from
  which printed rule. Examples: Anthropic cache prices under batch and
  fast mode; US rows at 1.1 times the global price. `NA` otherwise.

- tok_factor:

  numeric. Tokens per reference token for the model's tokenizer. For
  Anthropic it is 1.3 for Claude 4.7 and later models (the page says the
  newer tokenizer produces "approximately 30% more tokens"; the value is
  approximate) and 1 for earlier models. `NA` for the other providers.

- tok_ref:

  character. Reference tokenizer, "anthropic-pre-4.7"; `NA` when
  `tok_factor` is `NA`.

- valid_from:

  Date. First day the row applied; `NA` if not established.

- valid_to:

  Date. Last day the row applied; `NA` if no end date was known at the
  snapshot. The Gemini 3.6 and 3.8 Flash rows carry the posted end date
  2026-12-31. The in-force rule cuts every row at its `snapshot_date`.

- source_url:

  character. Page from which the row was read.

- access_date:

  Date. Day the page was read.

- snapshot_date:

  Date. Closing day of the compilation round, 2026-12-02 (see Dates in
  Details).

- grade:

  character. Evidence grade of the prices: "P" (primary provider page)
  for all rows except the historical Gemini 4 Carbon row ("S", see
  Details).

- date_grade:

  character. Evidence grade of `valid_from` and `valid_to`: "P" if
  stated on a primary page, "S" if from press only. `NA` if both dates
  are `NA`.

- note:

  character. Free-text remarks: qualifiers printed on the page, prices
  announced for 2027, and tiers or fees outside the schema.

## Source

Hand-compiled by the package author (MIT licence) from these pages, all
read on 2 Dec 2026 (grade P):

- Anthropic, <https://platform.claude.com/docs/en/about-claude/pricing>

- OpenAI, <https://developers.openai.com/api/docs/pricing>

- Google, <https://aistudio.google.com/docs/pricing>

- xAI, <https://docs.grok.com/docs/models>

The historical Gemini 4 Argon row uses Google's launch post,
<https://blog.google/intl/ja-jp/company-news/technology/gemini4argon/>,
read on 2 Dec 2026. Product and model names belong to their owners.

## Details

**In-force rule.** Let `end` be the earlier of `valid_to` and
`snapshot_date`, or `snapshot_date` if `valid_to` is `NA`. Let `start`
be `valid_from`, or, if that is `NA`, the earlier of `access_date` and
`end`. A row is in force on day `d` if `start <= d <= end`. A row is
never extended beyond its `snapshot_date`.

**Key.** A row is identified by (`model_id`, `tier`, `region`,
`prompt_min`, `cache_ttl_min`), together with `valid_from` or, if that
is `NA`, `snapshot_date`. No two rows with the same key have overlapping
in-force intervals.

**Historical rows.**

- Gemini 4 Argon at \$2/\$10, introductory, from 2026-10-01 to
  2026-11-30. The price and start date are from Google's launch post
  (grade P). The end date is from press only, so `date_grade` is "S".

- Gemini 4 Carbon at \$2/\$10, ending 2026-11-30. The price is not on
  any primary page that was read, so the row is graded "S".

- The current \$4/\$20 standard rows of both models start on 2026-12-01
  (date grade "S").

- Fable 5.2 standard rows start on its launch date, 2026-11-09 (press,
  date grade "S").

- The predecessors Fable 5 and 5.1 (\$10/\$50) and gpt-6-astra
  (\$10/\$50) are still listed. Their rows are current, with no dates.

**Not included.**

- Retired Anthropic models.

- Tiers outside the schema: OpenAI "Ultrafast" and Google "Contributor".

- OpenAI's 10% regional-processing uplift, because the page ties it to
  release dates it does not print.

- US-region rows for Anthropic models other than the 5.2/5.5 generation;
  use the 1.1 multiplier.

- Cache-storage fees per hour (Google).

- Prices announced for 2027.

- Fees that are not per token, and subscription plans.

**Compilation.** The prices were typed by hand from the four pages,
which were read as HTML on 2 Dec 2026. No scraper was used: the
providers' terms bar programmatic extraction.

- Every price also recorded in a separate fact verification of 2 Dec
  2026 (its list-price and pricing-rule facts) matches it.

- A random 10% of rows (24 of 237) were re-read against the pages; all
  matched (`data-raw/token_prices_RECHECK.md`).

- `data-raw/token_prices.R` checks the schema with base R (contiguous
  prompt-size bands, ordered dates, no overlapping validity intervals, a
  base band for every upper band, and the other schema checks of
  [`tok_price()`](https://brassbe1982.github.io/AInferEcon/reference/tok_price.md)),
  plus checks that each rule-based price reproduces its printed
  multiplier.

Prices change often. The data set is a dated snapshot, not an
equilibrium.

**Dates.** Versions before 0.1.0 gave `access_date` and `snapshot_date`
as 2026-12-03: the machine clock ran one day ahead when the pages were
read. Version 0.1.0 corrects them to 2026-12-02. No price changed.

## See also

[model_capability](https://brassbe1982.github.io/AInferEcon/reference/model_capability.md)

## Examples

``` r
head(token_prices[, c("model", "tier", "region", "p_in", "p_out")])
#>               model     tier region p_in p_out
#> 1  Claude Fable 5.2 standard global    8    40
#> 2  Claude Fable 5.2 standard global    8    40
#> 3 Claude Mythos 5.2 standard global    8    40
#> 4 Claude Mythos 5.2 standard global    8    40
#> 5  Claude Fable 5.1 standard global   10    50
#> 6  Claude Fable 5.1 standard global   10    50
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

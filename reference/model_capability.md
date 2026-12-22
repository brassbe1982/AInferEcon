# Model capability: Epoch Capabilities Index with model metadata

An extract of two Epoch AI data sets, trimmed and joined: the Epoch
Capabilities Index (ECI), with its credible intervals and release dates,
and the AI models database, which supplies parameter counts and training
compute. It has one row per language model with an ECI score. `q` is the
capability index used by the `idx_` layer (hedonic and frontier price
indices); it joins to
[token_prices](https://brassbe1982.github.io/AInferEcon/reference/token_prices.md)
by `model_id`.

## Usage

``` r
model_capability
```

## Format

A data frame with 263 rows and 19 columns:

- model_id:

  character. Lower-case key `provider/model`, for example
  "anthropic/fable-5.2" or "openai/gpt-6.2-astra". It is built from the
  organisation and the ECI model name (rules in Details).

- model:

  character. Model name as in the ECI file.

- organization:

  character. Developer, as in the ECI file; `NA` if blank there.

- country:

  character. Country of the organisation (ECI file).

- release_date:

  Date. Release date (ECI file).

- q:

  numeric. Epoch Capabilities Index, the point estimate.

- q_low, q_high:

  numeric. Lower and upper limits of the ECI credible interval.

- q_scale:

  character. Scale of `q`, always "ECI".

- weights:

  character. "closed", "open" or "other" (ECI file, "Accessibility
  group").

- accessibility:

  character. Finer access category, for example "API access" or "Open
  weights (unrestricted)" (ECI file).

- parameters:

  numeric. Total parameters (AI models file); `NA` if not reported or
  not matched.

- active_parameters:

  numeric. Active parameters for mixture-of-experts models (AI models
  file).

- training_compute_flop:

  numeric. Training compute in FLOP (AI models file).

- d04_model:

  character. Name of the matched record in the AI models file; `NA` if
  unmatched.

- match_rule:

  character. How the record was matched: "exact" (219 rows),
  "normalised" (1), "base_name" (19) or "none" (24).

- source_url:

  character. "https://epoch.ai/data/eci_scores.csv".

- access_date:

  Date. 2026-12-02 (see Source).

- grade:

  character. "P": the producer's own published data.

## Source

Epoch AI, "Epoch Capabilities Index",
<https://epoch.ai/data/eci_scores.csv> (<https://epoch.ai/eci>); and
Epoch AI, "Data on AI models", <https://epoch.ai/data/all_ai_models.csv>
(<https://epoch.ai/data/ai-models>). Both accessed 2 Dec 2026 (versions
before 0.1.0 gave 3 Dec, written by a machine clock that ran one day
ahead). Licensed under CC BY 4.0
(<https://creativecommons.org/licenses/by/4.0/>). Modified: subset and
joined. Attribution: Epoch AI. See `inst/COPYRIGHTS`. Grade P.

## Details

**Join rules** (ECI file to AI models file, on model name). The first
rule that finds a match wins:

1.  "exact": the names are identical.

2.  "normalised": the names are equal after lower-casing and removing
    all characters other than letters, digits and ".".

3.  "base_name": the ECI name with a trailing parenthetical removed (a
    dated checkpoint such as "Gemini 2.5 Flash (Sep 2025)") matches
    exactly one record. The checkpoint then takes that record's
    parameters and compute. Its own ECI and release date are kept.

4.  "none": the AI-models columns are `NA`.

The 24 unmatched models are mostly older open models and dated Qwen
checkpoints, for example "DeepSeek V4.1 Flash 1017", "Mistral Large 4
Preview", "Qwen 3.6 Max (Preview)" and "PaLM 2-L". The build script
prints the full list. No model was dropped by the language-model filter.

**model_id.** The provider slugs are "anthropic", "openai", "google"
(Google DeepMind) and "xai". Other organisations are slugified. The
model slug is the lower-cased ECI name, with runs of other characters
replaced by "-". The prefix "claude-" is dropped for Anthropic.

53 of the 64 `model_id`s in
[token_prices](https://brassbe1982.github.io/AInferEcon/reference/token_prices.md)
have a row here. The other 11 differ in name or are not in the ECI file:

- Mythos 5, 5.1 and 5.2;

- "gemini-3.1-pro-preview", "gemini-3-flash-preview" and
  "gemini-2.5-flash-lite" (the ECI has "Gemini 3.1 Pro", "Gemini 3
  Flash" and a dated checkpoint);

- "gpt-4o" (dated checkpoints);

- "grok-4.3" ("Grok 4.3 Beta");

- the three "grok-4.20-0309" variants ("Grok 4.20").

No crosswalk is imposed.
[`idx_panel()`](https://brassbe1982.github.io/AInferEcon/reference/idx_panel.md)
gives these models `q = NA`.

## See also

[token_prices](https://brassbe1982.github.io/AInferEcon/reference/token_prices.md)

## Examples

``` r
head(model_capability[, c("model_id", "release_date", "q", "weights")])
#>                           model_id release_date      q weights
#> 1 thinking-machines/inkling-2-mini   2026-11-20 153.00    open
#> 2             google/gemini-4-neon   2026-11-18 171.79  closed
#> 3             openai/gpt-6.2-astra   2026-11-17 171.64  closed
#> 4               openai/gpt-6.2-sol   2026-11-17 162.63  closed
#> 5                alibaba/qwen4-max   2026-11-16 159.97  closed
#> 6         google/gemini-4-hydrogen   2026-11-12 166.53  closed
## join capability to standard base-band prices
p <- subset(token_prices, tier == "standard" & region == "global" &
              prompt_min == 0 & (is.na(cache_ttl_min) | cache_ttl_min == 5) &
              (is.na(valid_to) | valid_to >= snapshot_date))
head(merge(p[, c("model_id", "p_in", "p_out")],
           model_capability[, c("model_id", "q")], by = "model_id"))
#>              model_id p_in p_out      q
#> 1   anthropic/fable-5 10.0  50.0 164.12
#> 2 anthropic/fable-5.1 10.0  50.0 166.94
#> 3 anthropic/fable-5.2  8.0  40.0 173.16
#> 4 anthropic/haiku-4.5  1.0   5.0 142.76
#> 5 anthropic/haiku-5.5  0.1   0.5 160.19
#> 6  anthropic/opus-4.5  5.0  25.0 151.84
```

# token_prices: 10% recheck, round of 2 Dec 2026

- **Round.** First compilation round. All four pages were read as HTML pages on 2026-12-02; snapshot date 2026-12-02. (The first build recorded 2026-12-03, written by a machine clock that ran one day ahead; corrected in version 0.1.0. The seed below keeps the value used at the time.)
- **Sample.** 24 of 237 rows. That is 10%, rounded up, with a minimum of 5. The rows were drawn with
  `set.seed(20261203); sort(sample.int(237, 24))` on the saved dataset (row numbers as in `data/token_prices.rda`).
- **Method.**
  - Each provider page was read again later the same day. For each sampled row, the page's figure was asked for **without supplying the compiled value**.
  - The answer was then compared with the row.
  - For `basis = "rule"` rows, the posted inputs were re-read and the rule was re-applied (Anthropic batch, fast and US rows).
  - Nothing was downloaded; no scraper was used.
- **Caveat.** The re-read was on the same day and with the same reading tool as the first read. It tests typing and rule errors. It does not test price changes between days.

| Row | Model | Tier | Region | Band from | TTL | Compiled p_in / p_out / p_cw / p_cr | Re-read from page | Result |
|---|---|---|---|---|---|---|---|---|
| 31 | Claude Haiku 5.5 | standard | global | 0 | 5 | 0.10 / 0.50 / 0.125 / 0.01 | $0.10 / $0.50, 5m write $0.125, hits $0.01 | match |
| 38 | Claude Fable 5.2 | batch | global | 0 | 60 | 4 / 20 / 8 / 0.10 | batch $4 / $20; 1h write 2x; hits 0.025x; "stack with ... the Batch API discount" | match (rule) |
| 44 | Claude Mythos 5.1 | batch | global | 0 | 60 | 5 / 25 / 10 / 0.125 | batch $5 / $25; 2x; 0.025x | match (rule) |
| 52 | Claude Opus 5 | batch | global | 0 | 60 | 2.5 / 12.5 / 5 / 0.25 | batch $2.50 / $12.50; 2x; 0.1x | match (rule) |
| 65 | Claude Sonnet 4.6 | batch | global | 0 | 5 | 1.5 / 7.5 / 1.875 / 0.15 | batch $1.50 / $7.50; 1.25x; 0.1x | match (rule) |
| 69 | Claude Haiku 5.5 | batch | global | 100001 | 5 | 0.25 / 1.25 / 0.3125 / 0.025 | batch over 100k $0.25 / $1.25; 1.25x; 0.1x | match (rule) |
| 85 | Claude Opus 5.5 | standard | us | 0 | 5 | 4.4 / 22 / 5.5 / 0.22 | $4 / $20 / $5 / $0.20; 1.1x "on all token pricing categories" | match (rule) |
| 89 | Claude Haiku 5.5 | standard | us | 0 | 5 | 0.11 / 0.55 / 0.1375 / 0.011 | $0.10 / $0.50 / $0.125 / $0.01; 1.1x | match (rule) |
| 100 | gpt-6.2-sol | standard | global | 272001 | NA | 4 / 15 / NA / 0.20 | $4.00 / cached $0.20 / $15.00 | match |
| 104 | gpt-6.2-sol | fast | global | 272001 | NA | 8 / 30 / NA / 0.40 | $8.00 / $0.40 / $30.00 | match |
| 112 | gpt-6.1-sol | fast | global | 272001 | NA | 8 / 30 / NA / 0.40 | $8.00 / $0.40 / $30.00 | match |
| 118 | gpt-6.1-terra | flex | global | 272001 | NA | 1 / 3.75 / NA / 0.05 | $1.00 / $0.05 / $3.75 | match |
| 121 | gpt-6-astra | standard | global | 0 | NA | 10 / 50 / NA / 1.00 | $10.00 / $1.00 / $50.00 | match |
| 122 | gpt-6-astra | standard | global | 272001 | NA | 20 / 75 / NA / 2.00 | $20.00 / $2.00 / $75.00 | match |
| 136 | gpt-6-sol | fast | global | 272001 | NA | 8 / 30 / NA / 0.80 | $8.00 / $0.80 / $30.00 | match |
| 153 | gpt-5.5-pro | standard | global | 0 | NA | 30 / 180 / NA / NA | $30.00 / - / $180.00 | match |
| 166 | gpt-5-nano | standard | global | 0 | NA | 0.05 / 0.40 / NA / 0.005 | $0.05 / $0.005 / $0.40 | match |
| 173 | o3 | standard | global | 0 | NA | 2 / 8 / NA / 0.50 | $2.00 / $0.50 / $8.00 | match |
| 184 | Gemini 4 Neon | standard | global | 0 | NA | 3 / 15 / NA / 0.15 | $3.00 / $15.00 / caching $0.15 | match |
| 192 | Gemini 3.8 Flash | standard | global | 0 | NA | 0.75 / 3.75 / NA / 0.075 | $0.75 / $3.75 / $0.075 (through 31 Dec 2026) | match |
| 207 | Gemini 3.1 Pro Preview | priority | global | 200001 | NA | 7.2 / 32.4 / NA / 0.72 | $7.20 / $32.40 / $0.72 | match |
| 215 | Gemini 3.1 Flash-Lite | priority | global | 0 | NA | 0.45 / 2.70 / NA / 0.045 | $0.45 / $2.70 / $0.045 | match |
| 219 | Gemini 3 Flash Preview | priority | global | 0 | NA | 0.90 / 5.40 / NA / 0.09 | $0.90 / $5.40 / $0.09 | match |
| 235 | grok-4.20-0309-non-reasoning | standard | global | 200000 | NA | 2.5 / 5 / NA / 0.40 | $2.50 / cached $0.40 / $5.00; "for all tokens in the request" | match |

**Result: 24 of 24 rows match (0 discrepancies).** No row was corrected.

The sample held no historical row. Those rows are the Gemini 4 Carbon and Argon introductory prices. Their sources are not on the four pages, so they could not have been re-read under this round's rule (only the four pricing pages may be read).

## Checks that cover every row (script `data-raw/token_prices.R`)

Besides the spec rules V1 to V14, the script checks that every rule-based row reproduces its printed rule:
- Anthropic cache writes are 1.25x (5 min) or 2x (1 h) input.
- Anthropic cache reads use the model's multiplier: 0.025, 0.05 or 0.1.
- Anthropic batch input and output are 0.5x standard, and fast is 2x standard.
- Anthropic US rows are 1.1x global.
- OpenAI and Google batch and flex input and output are 0.5x standard.
- The band thresholds are 100,001 (Anthropic), 272,001 (OpenAI) and 200,000 (xAI).

A mutation test confirmed that these checks catch an altered cache price, a broken band and a duplicated row.

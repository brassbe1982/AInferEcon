# Summarise agent-session token counts (counts only)

Summarises a table of **session totals** of token counts. The function
takes aggregated counts that the caller supplies. It does not read
files, directories, logs or transcripts, has no path argument, and never
sees message content.

## Usage

``` r
agt_log_summary(x, price = NULL, by = NULL)
```

## Arguments

- x:

  A data frame of session totals with the columns above.

- price:

  Optional price vector with elements `in`, `out`, `cw`, `cr` in USD per
  10^6 tokens, or a `tok_price` object.

- by:

  Optional grouping column: "model", "date" or "session".

## Value

An object of class `agt_log`: a list with `n_sessions`, `totals`, `T`,
`mix`, `read_share`, `tokens_per_session`; with `price`, `P`; with
`n_calls`, `tokens_per_call`, `calls_per_root`, `se_calls_per_root`,
`ci_calls_per_root`, `df`, `b_hat`, `se_b_hat`, `ci_b_hat`; with
`task_hours`, `omega_hat`; with `by`, `table` (one row per group).

## Details

**Allowed columns** (any subset with at least one token type; one row
per session; no per-request rows, no timestamps):

- `session`: an integer, a lower-case hexadecimal hash of 8 to 64
  characters, or a UUID (opaque identifiers only);

- `model`: a model id matching `^[A-Za-z0-9][A-Za-z0-9._:/-]{0,63}$` (no
  spaces, no free text; for example "model-a-1");

- `date`: class Date (never a time of day);

- `in`, `out`, `cw`, `cr`: token counts of the session by type;

- `n_calls`: API requests in the session; `n_roots`: user requests
  (default 1, at most `n_calls`);

- `minutes`: wall-clock duration (reported, never used as task-hours);

- `task_hours`: human-equivalent task-hours supplied by the user (not in
  any log).

Any other column, a list column, or an identifier that breaks its
pattern is an error. Error messages name the column and never echo a
value.

**Output.** Totals by type, `T`, the mix `T_k / T`,
`read_share = T_cr / (T_in + T_cw + T_cr)`, tokens per session; with
`price`, the effective price `P = sum_k p_k T_k / T` (USD per 10^6
tokens; the long-prompt step of a `tok_price` is not applied to session
totals); with `n_calls`, tokens per call and the ratio estimator of
calls per root `Nbar = sum n_calls / sum n_roots` with a cluster
variance over sessions, its 95 percent interval with t on `G - 1` df,
and the moment estimator of the branching ratio `b_hat = 1 - 1/Nbar`
(needs independent trees with `b < 1`). Below 10 sessions the function
warns that the interval is unreliable. With `task_hours`,
`omega_hat = T / 10^6 / sum(task_hours)` (10^6 tokens per task-hour).

**Source of the counts.** No function of this package reads log files,
transcripts or directories. The counts are supplied by the caller.

## See also

Other agt:
[`agt_batch_eff()`](https://brassbe1982.github.io/AInferEcon/reference/agt_batch_eff.md),
[`agt_batch_threshold()`](https://brassbe1982.github.io/AInferEcon/reference/agt_batch_threshold.md),
[`agt_context_limit()`](https://brassbe1982.github.io/AInferEcon/reference/agt_context_limit.md),
[`agt_cost()`](https://brassbe1982.github.io/AInferEcon/reference/agt_cost.md),
[`agt_frontier()`](https://brassbe1982.github.io/AInferEcon/reference/agt_frontier.md),
[`agt_horizon_fit()`](https://brassbe1982.github.io/AInferEcon/reference/agt_horizon_fit.md),
[`agt_multiplier()`](https://brassbe1982.github.io/AInferEcon/reference/agt_multiplier.md),
[`agt_sim()`](https://brassbe1982.github.io/AInferEcon/reference/agt_sim.md),
[`agt_success()`](https://brassbe1982.github.io/AInferEcon/reference/agt_success.md),
[`agt_truth()`](https://brassbe1982.github.io/AInferEcon/reference/agt_truth.md),
[`print.agt_multiplier()`](https://brassbe1982.github.io/AInferEcon/reference/agt-methods.md)

## Examples

``` r
# Synthetic session totals (calibration, not data).
x <- data.frame(session = c("3f9a1c2e", "a07c44e1", "5be2d90f"),
                model = "model-a-1",
                `in` = c(12000, 30000, 8000), out = c(25000, 60000, 15000),
                cw = c(8e4, 1.5e5, 5e4), cr = c(1.2e6, 3.5e6, 6e5),
                n_calls = c(30, 70, 15), n_roots = c(3, 5, 2),
                check.names = FALSE)
suppressWarnings(agt_log_summary(x, price = c(`in` = 4, out = 20, cw = 5,
                                              cr = 0.2)))
#> <agt_log> 3 session(s), T = 5,730,000 tokens (counts only)
#>                  in          out           cw           cr
#> tokens 5.000000e+04 1.000000e+05 2.800000e+05 5.300000e+06
#> share  8.726003e-03 1.745201e-02 4.886562e-02 9.249564e-01
#>   read share 0.9413854 ; tokens per session 1910000 
#>   effective price P = 0.8132635 USD per 10^6 tokens
#>   calls per root 11.5 (95 pct CI 3.327791 to 19.67221 ); b_hat 0.9130435 
```

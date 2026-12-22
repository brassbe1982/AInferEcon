# Subsetting an idx_panel keeps its settings

An
[`idx_panel()`](https://brassbe1982.github.io/AInferEcon/reference/idx_panel.md)
result is a data frame of class `c("idx_panel", "data.frame")` that
carries its settings (usage mix, tier, region, cache lifetime, grades,
units) in the attribute `idx_meta`, which the index functions read and
print. Base `[` on a data frame drops such attributes; this method keeps
`idx_meta` and the class, so that a subset (for example
`pan[pan$provider == "Google", ]` or `subset(pan, ...)`) is still
recognised. The attribute `idx_dropped` (the row counts dropped when the
panel was built) describes the whole panel and is not carried over. A
selection that is not a data frame (for example one column) is returned
as base R returns it.

## Usage

``` r
# S3 method for class 'idx_panel'
x[...]
```

## Arguments

- x:

  An `idx_panel` object.

- ...:

  Arguments of the data-frame method of `[`.

## Value

The subset, with the attribute `idx_meta` of `x`.

## Examples

``` r
sch <- data.frame(provider = c("A", "B"), model = c("M", "N"),
  model_id = c("a/m", "b/n"), tier = "standard", region = "global",
  prompt_min = 0, prompt_max = Inf, band_rule = NA_character_,
  cache_ttl_min = NA_real_, p_in = c(2, 4), p_out = c(10, 20),
  p_cw = NA_real_, p_cr = NA_real_, currency = "USD", basis = "posted",
  rule_note = NA_character_, tok_factor = NA_real_, tok_ref = NA_character_,
  valid_from = as.Date(NA), valid_to = as.Date(NA),
  source_url = "https://example.org", access_date = as.Date("2026-12-02"),
  snapshot_date = as.Date("2026-12-02"), grade = "P", date_grade = NA_character_,
  note = NA_character_, stringsAsFactors = FALSE)
pan <- idx_panel(sch, mix = c(`in` = 0.75, out = 0.25, cw = 0, cr = 0))
attr(pan[pan$provider == "A", ], "idx_meta")$mix
#>   in  out   cw   cr 
#> 0.75 0.25 0.00 0.00 
```

## data-raw/ge_calibration.R
##
## Builds data/ge_calibration.rda: one row per calibrated number of the
## CompEcon general equilibrium engine (GE_v1.0.md, section 6; stage B,
## item 4, E-GE-07). The values are those of the engine's
## default_providers() and default_params() (ge_engine.R, MD5
## 6904db3a000bcf051dc28922386cb7e8), typed here under the package names of
## GE_v1.0.md 1.1. Grades and verification follow the anchor table of
## section 6 (rows of wp1_work/facts_verification.md).
##
## Rows:
##   * 20 provider rows: s (revenue share), P (blended price), u0 (initial
##     utilisation) and strategic (1 = Cournot player) for each of the five
##     provider rows of the scenario. The spec counts 15 provider values;
##     the five `strategic` flags (status "assumed") are added so that
##     ge_providers() can be rebuilt from the dataset (TP-G26).
##   * 48 scalar rows: the parameters of ge_params(), in its order. The
##     vectors `subsidy` and `P_cap` (zero for every provider) are stored as
##     one scalar row each; `entry` as 0/1; `sigma_M_policy` and
##     `kappa_policy` as NA (no policy).
##
## `verified = TRUE` means that an A- or P-graded row of facts_verification.md
## confirms the source figure that the engine quotes. It does not mean that
## the model value follows from the source. Every row carries the scenario
## label: the provider rows are scenario values, not a
## description of the market (E-GE-19).
##
## Run from the package root:
##   "C:\Program Files\R\R-4.6.2\bin\Rscript.exe" --vanilla data-raw/ge_calibration.R
## Base R only.

scenario <- "CompEcon calibration scenario, November 2026"
as_of <- as.Date("2026-12-02")

prov <- c("Anthropic", "OpenAI", "Google", "xAI", "Open-weight fringe")

row <- function(parameter, value, unit, status, anchor = NA_character_,
                provider = NA_character_, fact_id = NA_character_,
                grade = "none", verified = FALSE) {
  data.frame(anchor = anchor, parameter = parameter, provider = provider,
             value = as.numeric(value), unit = unit, status = status,
             fact_id = fact_id, grade = grade, verified = verified,
             stringsAsFactors = FALSE)
}

## ---- provider rows ------------------------------------------------------------
pr <- do.call(rbind, c(
  # A01: spend shares 47/27/12/4/10% "(rescaled)"; no graded source
  Map(function(p, v) row("s", v, "share of API spend (normalised in ge_calibrate)",
                         "calibration", "A01", p), prov,
      c(0.47, 0.27, 0.12, 0.04, 0.10)),
  # A03: blended prices; L1-L16b (P) are current list prices for later models
  Map(function(p, v) row("P", v, "USD per million tokens, blended 3:1 input:output",
                         "calibration", "A03", p, "L1-L16b", "P"), prov,
      c(6.00, 5.00, 2.50, 2.50, 0.60)),
  # A08: initial utilisation 85-93%; C7 (S) quotes a different GPU price
  Map(function(p, v) row("u0", v, "share of token capacity in use, quarter 0",
                         "calibration", "A08", p, "C7", "S"), prov,
      c(0.93, 0.92, 0.85, 0.88, 0.80)),
  # model assumption: four strategic providers and a price-taking fringe
  Map(function(p, v) row("strategic", v, "logical (1 = Cournot player)",
                         "assumed", NA, p), prov, c(1, 1, 1, 1, 0))))
## order by provider, then s, P, u0, strategic
pr <- pr[order(match(pr$provider, prov),
               match(pr$parameter, c("s", "P", "u0", "strategic"))), ]

## ---- scalar rows (ge_params order) ---------------------------------------------
ass <- function(parameter, value, unit) row(parameter, value, unit, "assumed")
sc <- rbind(
  ass("n_quarters", 40, "quarters (horizon; quarter 0 is 2026Q4)"),
  row("alpha_T", 0.42, "output elasticity of tokens", "simulation input", "A10"),
  ass("sigma_M", 3, "elasticity of substitution across providers"),
  ass("kappa", 0, "conduct in [0, 1]"),
  row("spend0_annual", 100, "USD billion per year, quarter 0", "calibration",
      "A09", fact_id = "V5; V6", grade = "S"),
  row("capex0_annual", 600, "USD billion per year", "calibration", "A06",
      fact_id = "C5", grade = "S"),
  ass("g_J", 0.10, "per year"),
  ass("g_scope0", 0.35, "per year"),
  ass("efold_scope", 3, "years"),
  row("g_chi", 0.25, "log points per year", "calibration", "A04",
      fact_id = "P11", grade = "P"),
  ass("sd_chi", 0.02, "per quarter"),
  ass("g_hw_cost", 0.30, "per year"),
  row("g_Kc", 0.45, "per year", "calibration", "A07", fact_id = "C1",
      grade = "P", verified = TRUE),
  ass("g_Kc_floor", 0.20, "per year"),
  ass("efold_mature", 4, "years"),
  ass("delta", 0.20, "per year"),
  ass("L_b", 4, "quarters (orders usable L_b + 1 quarters later)"),
  ass("iota_Psi", 1.00, "response of the order rate to the scarcity signal"),
  row("rho_I", 0.54, "persistence of the order rate", "simulation input", "A11"),
  row("iota_pi", 0.18, "response of the order rate to the margin deviation",
      "simulation input", "A11"),
  ass("sd_I", 0.03, "per quarter"),
  ass("g_power_max", 0.90, "per year"),
  ass("g_power_floor", 0.35, "per year"),
  ass("u_target", 0.85, "share"),
  ass("rho_B", 0.70, "per quarter"),
  ass("sd_B", 0.04, "per quarter"),
  ass("J", 1500, "simulated developers"),
  ass("sd_A", 0.60, "s.d. of log developer productivity"),
  ass("adopt0", 0.25, "share of developers, quarter 0"),
  ass("adopt_max", 0.90, "share of developers"),
  ass("bass_p", 0.015, "per quarter"),
  ass("bass_q", 0.20, "per quarter"),
  ass("adopt_sel", 0.6, "selection exponent"),
  ass("b_bar", 0.35, "branching ratio"),
  ass("b_max", 0.60, "branching ratio"),
  ass("g_b", 0.15, "per year"),
  ass("tau_policy", 4, "quarter"),
  ass("subsidy", 0, "share of investment cost, every provider (policy off)"),
  ass("P_cap", 0, "USD per million tokens, every provider (0 = no cap)"),
  ass("Kc_shock", 0, "one-off relative change of K_c (policy off)"),
  ass("adopt_shock", 0, "share of non-adopters switching (policy off)"),
  ass("export_ctrl", 0, "reduction of fringe order rate (policy off)"),
  ass("openweight_gain", 0, "relative gain of fringe weight (policy off)"),
  ass("entry", 0, "logical (1 = entry of a strategic provider; policy off)"),
  ass("entry_quality", 0.5, "entrant weight relative to the strategic median"),
  ass("entry_cap", 0.08, "entrant capacity, share of strategic capacity"),
  ass("sigma_M_policy", NA, "sigma_M after tau_policy (NA = unchanged)"),
  ass("kappa_policy", NA, "kappa after tau_policy (NA = unchanged)"))

ge_calibration <- rbind(pr, sc)
ge_calibration$id <- sprintf("GC%02d", seq_len(nrow(ge_calibration)))
ge_calibration$as_of <- as_of
ge_calibration$scenario <- scenario
ge_calibration <- ge_calibration[, c("id", "anchor", "parameter", "provider",
                                     "value", "unit", "status", "fact_id",
                                     "grade", "verified", "as_of", "scenario")]
rownames(ge_calibration) <- NULL

stopifnot(nrow(ge_calibration) == 68L,
          !anyDuplicated(paste(ge_calibration$parameter, ge_calibration$provider)),
          all(ge_calibration$grade %in% c("A", "P", "S", "none")),
          all(ge_calibration$status %in% c("calibration", "assumed",
                                           "simulation input")))

save(ge_calibration, file = "data/ge_calibration.rda", compress = "xz")
cat("ge_calibration:", nrow(ge_calibration), "rows written to data/ge_calibration.rda\n")

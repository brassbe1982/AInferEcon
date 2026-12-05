# AInferEcon Monte Carlo lab

Monte Carlo studies of every estimator of AInferEcon that reports a standard error, an interval or a test.
**Every number these scripts produce is a simulation output; none is an estimate from data.**
Truths come from the layers' own `*_sim()` / `*_truth()` functions and are never typed by hand.
Each script's header describes its cells, truths and metrics; `mc_cells.csv` lists the design of every
cell (estimator, DGP, truth source, sample size, expected result).

## Files

| File | Content |
|---|---|
| `mc_common.R` | Command line, seeds, package loading, PSOCK runner with resumable raw files, result rows, metrics (bias, RMSE, coverage with its Monte Carlo SE, SE/SD, size and power) |
| `mc_dem.R` | `dem_twopart()` copula two-part model: Gaussian, Clayton, Frank, Gumbel; wrong family; no exclusion restriction; n = 500; random intercept. Sandwich, Hessian and OPG SEs; elasticity (non-Gaussian cells: at the first 50 rows, Hessian SE in replications 1-250, because `dem_elasticity()` integrates numerically per row) |
| `mc_idx.R` | `idx_hedonic()` (pooled, adjacent, trend) and `idx_matched()`: CR1 intervals of rates and log-index levels |
| `mc_reb.R` | `reb_elasticities()` / `reb_iv()`: coverage of epsilon, xi, eta_E; OLS; backfire tests; clustering level; weak instruments (F_eff, rank_F, AR set). `reb_utest()` and `reb_twolines()`: size and power in the 18 designs of section 9.3 of the REB specification |
| `mc_tpf.R` | `tpf_fit()`: NLS, relative demand, share equation, thinking logit |
| `mc_agt.R` | `agt_horizon_fit()`: 50% horizon with Fieller and delta intervals under HC1, model and cluster variances; task families; Weibull truth; trend |
| `mc_mkt.R` | `mkt_conduct()`: recovery of kappa and epsilon_F on simulation only (margins by provider are not observed); linear form; wrong epsilon; test of kappa = 0 |
| `mc_tok.R` | `tok_drift()`: tokenizer drift factor |
| `mc_summarise.R` | CSVs and `MC_TABLES.md` from the raw files |
| `run_all.R` | Runs every layer (one R process each) and the summary |

The `ge_`, `cap_` and `gro_` layers have no estimators (they solve, calibrate and simulate models), so they have no Monte Carlo here.

## Usage

```
Rscript run_all.R [reps] [cores] [outdir] [layers]
Rscript mc_<layer>.R [reps] [cores] [outdir] [cells]
Rscript mc_summarise.R [outdir] [workers]
```

- `reps`: `rec` (each cell's recommended count; the default) or a whole number used for every cell.
- `cores`: PSOCK workers; leave some cores free for other work.
- `outdir`: the run folder, for example `results/run_1`.
- `layers` / `cells`: optional comma-separated subsets, e.g. `dem,reb` or `dem_gauss_re`.
- Environment: `AINFERECON_MC_LIB` (library holding AInferEcon; default `<outdir>/lib`),
  `AINFERECON_MC_SEED` (master seed; default 20261204), `AINFERECON_MC_TARBALL` (used by `run_all.R` to
  install the package into `<outdir>/lib` when it is missing).

The scripts load AInferEcon from an installed library, never from `R/`. Install the release under test
into a private library inside the run folder, not into the user library:

```
R CMD INSTALL --library=<outdir>/lib AInferEcon_<version>.tar.gz
```

Full run with each cell's recommended number of replications:

```
Rscript run_all.R rec 20 results/run_1
```

## Seeds and reproducibility

The seed of replication `r` of a cell is `master + 100000 * code + r`, where `code` is the fixed code of
the cell (layer digit times 100 plus the cell number: DEM 101-107, IDX 201-204, REB 301-307 and 311-328,
TPF 401-404, AGT 501-505, MKT 601-605, TOK 701-702). The generator is Mersenne-Twister / Inversion /
Rejection, set from that seed at the start of the replication; simulators and `dem_twopart()` (its
jittered starts) receive the same seed. Results therefore do not depend on the number of workers
(checked: identical raw results with 1 and 3 workers).

Raw results are saved per cell in `<outdir>/raw/<cell>.rds` after every chunk. A run that stops resumes
where it stopped; asking for more replications extends a cell (replications 1 to R are always the same).
A raw file made with another master seed is refused.

## Outputs (`<outdir>`)

`mc_cells.csv` (design), `mc_bias.csv`, `mc_rmse.csv`, `mc_se_sd.csv`, `mc_coverage.csv`, `mc_size_power.csv`,
`mc_g4.csv` (the gate: coverage 0.92-0.98 and SE/SD 0.9-1.1 in the gated, correctly specified cells),
`mc_diagnostics.csv`, `mc_errors.csv`, `mc_timing.csv`, `MC_TABLES.md`, `mc_info_<layer>.txt`,
`logs/mc_<layer>.log`. Each CSV has a `basis` column, "simulation [sim]".

Monte Carlo standard errors: bias sd(err)/sqrt(R); RMSE by the delta method; coverage and rejection rates
sqrt(p(1 - p)/R) (the gate verdict uses the nominal sqrt(0.95 x 0.05/R)); SE/SD ratio
q sqrt(1/(2(R - 1)) + var(se)/(R mean(se)^2)). Gate verdicts: `pass` inside the band, `MC-consistent`
outside the band but within two Monte Carlo SEs, `off` farther out.

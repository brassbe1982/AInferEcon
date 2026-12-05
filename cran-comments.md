## Submission

This is a first submission of AInferEcon (version 0.1.0).

AInferEcon provides tools for the economics of AI inference, in which
metered tokens are the unit of a quality-differentiated, capacity-constrained
service: token tariffs and nonlinear pricing, quality-adjusted price indices,
token production with test-time compute, agent task economics, copula
two-part models of token demand, rebound decompositions, oligopoly with a
competitive open-weight fringe, compute capacity, a general equilibrium
engine and token-augmented growth. Each model ships with a simulator with
known truth.

## Test environments

* Windows 11 x64 (build 26200), R 4.6.2 (2026-10-29 ucrt), maintainer's
  machine: `R CMD check --as-cran` (remote and incoming checks, PDF manual)
  of the submitted tarball AInferEcon_0.1.0.tar.gz (SHA-256
  946d6208a81406aa6c8542911bc125ba48e77d9406d983cd54d4bb03d7802110, built
  from a clean clone of https://github.com/brassbe1982/AInferEcon at commit
  ec3da2b), 5 Dec 2026: 0 errors | 0 warnings | 2 notes.
* GitHub Actions on commit ec3da2b, 5 Dec 2026, `R CMD check --as-cran`
  (no manual), all 9 jobs passed with `Status: OK`:
  - windows-latest: R 4.6.2 (release), R-devel (4.7.0), R 4.5.3 (oldrel-1)
  - macos-latest: R 4.6.2 (release), R-devel (4.7.0; hard dependencies only,
    `_R_CHECK_FORCE_SUGGESTS_=false`), R 4.5.3 (oldrel-1)
  - ubuntu-latest: R 4.6.2 (release; complete test suite with
    `NOT_CRAN=true`), R-devel (4.7.0), R 4.5.3 (oldrel-1)
* macOS builder (mac.r-project.org), r-release-macosx-arm64, R 4.6.1
  Patched (2026-07-27 r90311), aarch64-apple-darwin23, macOS Tahoe 26.6:
  the tarball above, 5 Dec 2026: `Status: OK` (no errors, warnings or
  notes).
* win-builder, the tarball above, 5 Dec 2026 (Windows Server 2022 x64):
  - R-release, R 4.6.2 (2026-10-29 ucrt): `Status: 1 NOTE`
  - R-devel, R Under development (unstable) (2026-11-17 r90926 ucrt):
    `Status: 1 NOTE`

  In both, the NOTE is the incoming-feasibility note: New submission, and
  possibly misspelled words in DESCRIPTION (Jevons, Niankara, et, al).
  An earlier upload of the same day (tarball SHA-256 33f123fc..., before a
  correction in `gro_bgp()`) is superseded; its results do not apply.

## R CMD check results

0 errors | 0 warnings | 2 notes (local, Windows 11, R 4.6.2)

* `checking CRAN incoming feasibility ... NOTE`
  `Maintainer: 'Ibrahim Niankara <Ibrahim.niankara@aau.ac.ae>'`
  `New submission`

  This is a first submission.

* `checking for detritus in the temp directory ... NOTE`
  `Found the following files/directories: 'lastMiKTeXException'`

  This file is written by the local MiKTeX installation while the PDF manual
  is built; it is not created by the package. The detritus check was OK
  in all nine GitHub Actions jobs.

The words flagged as possibly misspelled are spelled correctly: Jevons and
Niankara are proper names, and "et al." is part of a citation.

## Timing

The local check takes about 3.5 minutes, of which up to about 105 seconds
is the incoming-feasibility step (network). Examples take about 4 seconds in
total; the slowest, `dem_select()`, takes about 1.2 seconds. Tests take
about 50 to 70 seconds in CRAN mode. Slow test blocks call
`testthat::skip_on_cran()` and run when `NOT_CRAN` is `"true"` (the complete
suite takes about 30 to 40 minutes, mainly the copula two-part model tests).
A few numerical reference comparisons use cross-platform tolerances in CRAN
mode and the strict values only when `NOT_CRAN` is `"true"`.

## Other

* No compiled code. Imports only stats, utils and numDeriv. Packages in
  Suggests (sandwich, jsonlite, sampleSelection, statmod, plm, ivreg,
  fixest) are used only in tests, each behind a check that the package is
  installed.
* No example is wrapped in `\dontrun{}`; four help pages use `\donttest{}`
  for simulations that take longer (`dem_select()`, `ge_mc()`, `ge_path()`,
  `summary.ge_mc()`); they pass with `--run-donttest`.
* No function downloads anything or writes outside `tempdir()` during
  checks. Simulators that take a `seed` restore the caller's random-number
  state on exit.
* Third-party data shipped in `data/` (Epoch AI and METR extracts, CC BY
  4.0) are listed with their licences and attribution in `inst/COPYRIGHTS`;
  Epoch AI and METR are listed as copyright holders (`cph`) in `Authors@R`.
* `URL` and `BugReports` in `DESCRIPTION` point to the public repository
  <https://github.com/brassbe1982/AInferEcon>.

## Downstream dependencies

There are none (first submission).

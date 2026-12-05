## Submission

This is a first submission of AInferEcon (version 0.1.0).

[DRAFT, 5 Dec 2026. NOT SUBMITTED. Every `[...]` placeholder below must be
filled or removed, and the maintainer must approve the submission, before
this file is used. Paste this text into the comments box of the CRAN
submission form; do not put this file into the package.]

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
  machine: `R CMD check --as-cran` on the submitted tarball
  (AInferEcon_0.1.0.tar.gz, SHA-256 07a362da...7e64), PDF manual included:
  0 errors | 0 warnings | 2 notes (log in this folder, 5 Dec 2026).
* Same machine, complete test suite with `NOT_CRAN = "true"`: see
  `tests_summary.txt`.
* **Not yet run** (each needs the maintainer's approval):
  - win-builder R-devel and R-release: [results to be added]
  - macOS builder (mac.r-project.org): [results to be added]
  - GitHub Actions, 9 jobs (Windows, macOS and Ubuntu with R release, devel
    and oldrel-1): the workflow is written but no repository exists yet, so
    it has never run. [results to be added, or remove this line]

## R CMD check results

0 errors | 0 warnings | 2 notes (local, Windows 11, R 4.6.2)

* `checking CRAN incoming feasibility ... NOTE`
  `Maintainer: 'Ibrahim Niankara <Ibrahim.niankara@aau.ac.ae>'`
  `New submission`

  This is a first submission.

* `checking for detritus in the temp directory ... NOTE`
  `Found the following files/directories: 'lastMiKTeXException'`

  This file is written by the local MiKTeX installation while the PDF manual
  is built; it is not created by the package and is not expected on CRAN's
  machines. [Confirm with the win-builder result; remove this item if the
  note does not appear there.]

Words in DESCRIPTION that a spell checker may flag are proper names
(Jevons, Niankara) or terms of the field (copula, oligopoly, open-weight).

## Timing

The local check takes about 3.5 minutes, of which about 75 seconds is the
incoming-feasibility step (network). Examples take about 4 seconds in total;
the slowest, `dem_select()`, takes about 1.2 seconds. Tests take about 65
seconds in CRAN mode. Slow test blocks call `testthat::skip_on_cran()` and
run when `NOT_CRAN` is `"true"` (the complete suite takes about 40 minutes,
mainly the copula two-part model tests).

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

# ge_ layer: general equilibrium engine of the token economy.
# Specification: 02_Monograph/specs/GE_v1.0.md (frozen at G1/G2, 3 Dec 2026).
# Port of the CompEcon engine (ge_engine.R, MD5 6904db3a000bcf051dc28922386cb7e8)
# and of Sections 1, 4 and 7 of the replication script.
#
# Stage A (section 5.2): the engine's arithmetic operation for operation (the
# damped iteration with its start values, weight 1/2, tol = 1e-9,
# maxit = 2000; the draw order of 4.7; R's default RNGkind()), with names of
# section 1.1. Stage B (applied as the spec prescribes, none changes a
# manifest number):
#   item 4 (E-GE-07): ge_providers() and ge_params() read `ge_calibration`;
#   item 5 (E-GE-11): solver fallback by nested root finding, on failure
#           only, behind the argument `fallback` (default "roots");
#   item 6 (E-GE-24): entrant weight = entry_quality * median of the
#           strategic rows of `prov` (stage-A value behind the option
#           AInferEcon.ge_entrant_weight = "engine");
#   item 7 (E-GE-13): capacity-first ordering, macro columns W_FBK,
#           loss_capacity, loss_power and the statistics of summary().
# Every ge_ number is calibration or simulation; none is an estimate.

.ge_scenario <- "CompEcon calibration scenario, November 2026"

# The 48 parameter names of ge_params() (section 1.1), in the engine's order.
.ge_par_names <- c(
  "n_quarters", "alpha_T", "sigma_M", "kappa", "spend0_annual",
  "capex0_annual", "g_J", "g_scope0", "efold_scope", "g_chi", "sd_chi",
  "g_hw_cost", "g_Kc", "g_Kc_floor", "efold_mature", "delta", "L_b",
  "iota_Psi", "rho_I", "iota_pi", "sd_I", "g_power_max", "g_power_floor",
  "u_target", "rho_B", "sd_B", "J", "sd_A", "adopt0", "adopt_max", "bass_p",
  "bass_q", "adopt_sel", "b_bar", "b_max", "g_b", "tau_policy", "subsidy",
  "P_cap", "Kc_shock", "adopt_shock", "export_ctrl", "openweight_gain",
  "entry", "entry_quality", "entry_cap", "sigma_M_policy", "kappa_policy")

.ge_stop <- function(...) stop(paste0(...), call. = FALSE)

## ---- calibration inputs (dataset ge_calibration) ---------------------------

.ge_calibration_data <- function() {
  x <- tryCatch(getExportedValue("AInferEcon", "ge_calibration"),
                error = function(e) NULL)
  if (is.null(x)) {
    e <- new.env()
    utils::data("ge_calibration", package = "AInferEcon", envir = e)
    x <- e$ge_calibration
  }
  if (!is.data.frame(x)) .ge_stop("Dataset 'ge_calibration' not found.")
  x
}

.ge_check_version <- function(version) {
  if (!identical(version, "compecon")) {
    .ge_stop("Only version = \"compecon\" is available in this release.")
  }
}

#' Provider table of the original engine's calibration scenario
#'
#' The five provider rows of the original engine (its
#' `default_providers()`), read from the dataset [ge_calibration]. The four
#' company names and "Open-weight fringe" are kept because they are needed
#' to read the engine's provider table. **The rows are scenario values, not
#' a description of the market**: the revenue shares have no graded
#' source (anchor A01) and the blended prices cannot be derived from the
#' sources the engine quotes (A03). No code path depends on a provider name.
#'
#' @param version Calibration version; only `"compecon"`.
#' @return A data frame with columns `provider`, `strategic` (Cournot
#'   player), `s` (revenue share), `P` (blended price, USD per million
#'   tokens) and `u0` (initial utilisation), and the attribute `scenario`.
#'   All values are *calibration* values.
#' @family ge
#' @seealso [ge_params()], [ge_sources()], [ge_calibration]
#' @examples
#' ge_providers()
#' attr(ge_providers(), "scenario")
#' @export
ge_providers <- function(version = "compecon") {
  .ge_check_version(version)
  .ge_build_providers(.ge_calibration_data())
}

.ge_build_providers <- function(d) {
  pr <- d[d$parameter %in% c("s", "P", "u0", "strategic"), ]
  nm <- unique(pr$provider)
  val <- function(p) vapply(nm, function(k)
    pr$value[pr$parameter == p & pr$provider == k], 0, USE.NAMES = FALSE)
  structure(data.frame(provider = nm, strategic = as.logical(val("strategic")),
                       s = val("s"), P = val("P"), u0 = val("u0"),
                       stringsAsFactors = FALSE),
            scenario = .ge_scenario)
}

#' Model parameters of the general equilibrium engine
#'
#' The 48 parameters of the engine's `default_params()` under the names of
#' the package notation, [ie_notation()] (for example `iota_Psi` for the
#' engine's `phi`,
#' `rho_I` for `lambda_I`, `L_b` for `ttb`), read from the dataset
#' [ge_calibration]. Values are *calibration* values, *assumed* values or
#' *simulation inputs* (column `status` of the dataset); none is an
#' estimate. `alpha_T = 0.42` is the coefficient that the original engine's
#' own simulated data set was built with. `delta` is per **year**;
#' `ge_cycle()` takes the quarterly `delta/4`.
#'
#' @param version Calibration version; only `"compecon"`.
#' @param ... Named values that replace entries of the list. Unknown names
#'   are an error; values are checked when used.
#' @return A named list of 48 entries.
#' @family ge
#' @examples
#' str(ge_params()[1:6])
#' ge_params(sigma_M_policy = 6)$sigma_M_policy
#' @export
ge_params <- function(version = "compecon", ...) {
  .ge_check_version(version)
  par <- .ge_build_params(.ge_calibration_data())
  dots <- list(...)
  if (length(dots)) {
    nms <- names(dots)
    if (is.null(nms) || any(nms == "")) {
      .ge_stop("All arguments in '...' must be named.")
    }
    bad <- setdiff(nms, .ge_par_names)
    if (length(bad)) {
      .ge_stop("Unknown parameter(s): ", paste(bad, collapse = ", "), ".")
    }
    for (k in nms) par[k] <- list(dots[[k]])
  }
  par
}

.ge_build_params <- function(d) {
  np <- length(unique(d$provider[!is.na(d$provider)]))
  sc <- d[is.na(d$provider), ]
  out <- vector("list", length(.ge_par_names))
  names(out) <- .ge_par_names
  for (k in .ge_par_names) {
    v <- sc$value[sc$parameter == k]
    if (length(v) != 1L) .ge_stop("ge_calibration: no single row for '", k, "'.")
    out[[k]] <- if (k == "entry") {
      as.logical(v)
    } else if (k %in% c("subsidy", "P_cap")) {
      rep(v, np)
    } else if (k %in% c("sigma_M_policy", "kappa_policy") && is.na(v)) {
      NA
    } else {
      v
    }
  }
  out
}

#' Calibration anchors of the original engine, with their grades
#'
#' The eleven anchors of the engine's `calibration_sources()` (which the
#' engine itself calls stylised anchors, not checked statistics), with the
#' engine's text unchanged in `Item`, `Value_used` and `Source`, and their
#' verification: the identifier of the graded fact (`fact_id`), its grade,
#' whether an A- or P-graded row confirms the figure the engine quotes
#' (`verified`), the verified figure and a note. `verified = TRUE` does not
#' mean that the model value follows from the source. A graded source
#' exists for 8 of the 11 anchors; two are verified (A05, A07).
#'
#' @param version Calibration version; only `"compecon"`.
#' @return A data frame with 11 rows and columns `anchor`, `Item`,
#'   `Value_used`, `Source`, `fact_id`, `grade`, `verified`,
#'   `verified_value`, `note` and `scenario`.
#' @family ge
#' @examples
#' ge_sources()[, c("anchor", "Item", "grade", "verified")]
#' @export
ge_sources <- function(version = "compecon") {
  .ge_check_version(version)
  data.frame(
    anchor = sprintf("A%02d", 1:11),
    Item = c("API spend shares (enterprise)", "Open-weight token share",
             "Frontier list prices", "Price decline at fixed capability",
             "Token volumes", "AI capex 2026", "Nvidia data-centre revenue",
             "GPU rental prices", "Provider revenue run-rates",
             "Token output elasticity alpha", "Investment persistence/margins"),
    Value_used = c("Anthropic 47%, OpenAI 27%, Google 12%, xAI 4%, fringe 10% (rescaled)",
                   "Fringe = 10% of spend, ~45% of tokens at baseline",
                   "Blended $/M (3:1): 6.0, 5.0, 2.5, 2.5, 0.6",
                   "Cost per token falls with theta: 25 log points/yr throughput growth",
                   "~3 quadrillion tokens/month at baseline",
                   "$600B/yr attributed to token capacity",
                   "Motivates 45%/yr planned compute growth",
                   "Rising in 2026: initial utilisation 85-93%",
                   "Anchor for $100B/yr API spend",
                   "0.42 (manuscript H4); eps = 1/(1-alpha) = 1.72",
                   "lambda = 0.54, psi = 0.18 (manuscript H3)"),
    Source = c("Menlo Ventures, 2026: The State of Enterprise AI (3 Nov 2026): Anthropic 55%, OpenAI 31%, Google 9%",
               "OpenRouter usage data as reported Feb-Jul 2026 (Chinese open-weight models ~60% of tokens)",
               "Provider pricing pages, Nov 2026 (e.g. Claude Opus 5 $5/$25; GPT-5.6 Sol $5/$30; Gemini 3.1 Pro $2/$12; Grok 4.6 $2/$6; DeepSeek V4.1-Flash $0.15/$0.60)",
               "Epoch AI (2025), LLM inference price trends: 9x-900x per year, median ~50x",
               "Google I/O 2026: 3.2 quadrillion tokens/month across surfaces",
               "Company guidance after Q3-2026 earnings: ~$720-740B (Amazon, Alphabet, Meta, Microsoft)",
               "NVIDIA Q3 FY2027 (17 Nov 2026): data-centre revenue $107.6B, +110% y/y",
               "SemiAnalysis/AIMultiple GPU indices 2026: H100 ~$3.9-4.2/GPU-h, rising",
               "Anthropic ~$65B run-rate (Jul 2026, CNBC); OpenAI ~$50B (Sep 2026, FT/CNBC)",
               "Manuscript calibration", "Manuscript calibration"),
    fact_id = c(NA, "L21b; V3", "L1-L16b", "P11", "V1", "C5", "C1", "C7",
                "V5; V6", NA, NA),
    grade = c("none", "A/P", "P", "P", "P", "S", "P", "S", "S", "none",
              "none"),
    verified = c(FALSE, FALSE, FALSE, FALSE, TRUE, FALSE, TRUE, FALSE, FALSE,
                 FALSE, FALSE),
    verified_value = c(
      NA,
      "L21b (A): open models under 30% of tokens, 2023-2025; V3 (P): 120.6T of 189.0T top-10 tokens on one router, late Nov 2026",
      "L1-L16b (P): current list prices, for later models",
      "P11 (P): 40x a year at one milestone, range 9-900x",
      "V1 (P): 3.2 quadrillion tokens a month (one company, all surfaces)",
      "C5 (S): sum of company guidance, about $720-740 billion",
      "C1 (P): data-centre revenue $107.6 billion, +110%",
      "C7 (S): $3.10 per GPU-hour on 1 Dec 2026",
      "V5 (S): about $81 billion at end Oct 2026; V6 (S): $50-70 billion, contested",
      NA, NA),
    note = c(
      "The quoted shares sum to 95 and rescale to 49.8/28.1/8.1 over the 86% of the first three rows, not to 47/27/12. The fourth row and the fringe have no source",
      "The graded sources disagree with each other and with 45.9%, which is implied by the assumed 10% and $0.60. Grade A for L21b rests on the restoring record (CITATION_VERIFICATION.md); row L21b of facts_verification.md still reads S",
      "A 3:1 blend of the prices quoted as the source gives 10.0, 11.25, 4.5, 3.0, 0.26. The values used are not derivable from the stated source",
      "A price decline at fixed capability is not throughput growth. 0.25 is a scenario value. 'Median 50x' is not in the source",
      "The source is one company across all its surfaces. The engine's 3.025 is implied for the whole API market; its third row alone has 0.4",
      "The share attributed to token capacity is assumed",
      "The parameter is not derived from the figure",
      "The quoted price disagrees with the verified one. Utilisation by provider has no source",
      "A run-rate is not revenue, and total revenue is not API spend",
      "0.42 is the coefficient that the draft's own simulated data set was built with (simulation input, E-GE-17)",
      "Inputs of the draft's simulated data set (simulation inputs)"),
    scenario = .ge_scenario,
    stringsAsFactors = FALSE)
}

## ---- static calibration ----------------------------------------------------

#' Static calibration of the general equilibrium engine
#'
#' Inverts the CES share equation and the markup rule so that the
#' equilibrium of [ge_solve()] at the calibrated weights, costs, capacities
#' and demand shifter returns the input prices and shares:
#' `epsilon = 1/(1 - alpha_T)`; normalised shares `s`;
#' Lerner indices `L0 = mkt_lerner_ab(s, strategic, epsilon, sigma_M,
#' kappa)`; costs `c0 = P (1 - L0)`; weights
#' `varpi0 = s P^(sigma_M - 1)/sum(s P^(sigma_M - 1))`; CES price index
#' `P0`; quarterly spend `spend0 = spend0_annual/4`; `Q0 = spend0/P0`;
#' tokens `tokens0 = s spend0/P`; capacity `K_c0 = tokens0/u0`;
#' `B0 = Q0 P0^epsilon`.
#'
#' `epsilon = 1/(1 - alpha_T)` is the demand elasticity of a price-taking
#' developer with Cobb-Douglas technology and fixed hours, a special case and
#' a *calibration* choice. All outputs are *calibration* values.
#'
#' @param prov Provider table with columns `provider`, `strategic`, `s`, `P`,
#'   `u0` (see [ge_providers()]).
#' @param par Parameter list (see [ge_params()]); uses `alpha_T`, `sigma_M`,
#'   `kappa` and `spend0_annual`.
#' @return An object of class `c("ge_calibration_fit", "list")` with `prov`,
#'   `s0`, `L0`, `c0`, `varpi0`, `P0`, `Q0`, `tokens0`, `K_c0`, `B0` and
#'   `epsilon`.
#' @family ge
#' @examples
#' cal <- ge_calibrate()
#' cal$L0[c(1, 3)]   # manifest ge_L_anthropic, ge_L_google (calibration)
#' @export
ge_calibrate <- function(prov = ge_providers(), par = ge_params()) {
  need <- c("provider", "strategic", "s", "P", "u0")
  if (!is.data.frame(prov) || !all(need %in% names(prov))) {
    .ge_stop("'prov' must be a data frame with columns ",
             paste(need, collapse = ", "), ".")
  }
  if (!is.logical(prov$strategic) || anyNA(prov$strategic)) {
    .ge_stop("'prov$strategic' must be logical without NA.")
  }
  .cap_num(prov$s, "prov$s", lo = 0, lo_open = TRUE)
  .cap_num(prov$P, "prov$P", lo = 0, lo_open = TRUE)
  .cap_num(prov$u0, "prov$u0", lo = 0, hi = 1, lo_open = TRUE)
  .cap_num(par$alpha_T, "par$alpha_T", lo = 0, hi = 1, lo_open = TRUE,
           hi_open = TRUE, len = 1L)
  .cap_num(par$sigma_M, "par$sigma_M", lo = 1, lo_open = TRUE, len = 1L)
  .cap_num(par$kappa, "par$kappa", lo = 0, hi = 1, len = 1L)
  .cap_num(par$spend0_annual, "par$spend0_annual", lo = 0, lo_open = TRUE,
           len = 1L)
  eps <- 1 / (1 - par$alpha_T)
  s <- prov$s / sum(prov$s)
  L <- mkt_lerner_ab(s, prov$strategic, eps, par$sigma_M, par$kappa)
  if (any(L >= 1)) .ge_stop("A calibrated Lerner index is >= 1.")
  c0 <- prov$P * (1 - L)
  w <- s * prov$P^(par$sigma_M - 1)
  w <- w / sum(w)
  P0 <- sum(w * prov$P^(1 - par$sigma_M))^(1 / (1 - par$sigma_M))
  Eq <- par$spend0_annual / 4
  Q0 <- Eq / P0
  q0 <- s * Eq / prov$P
  K0 <- q0 / prov$u0
  structure(list(prov = prov, s0 = s, L0 = L, c0 = c0, varpi0 = w, P0 = P0,
                 Q0 = Q0, tokens0 = q0, K_c0 = K0, B0 = Q0 * P0^eps,
                 epsilon = eps),
            class = c("ge_calibration_fit", "list"))
}

#' @rdname ge_calibrate
#' @param x An object of class `ge_calibration_fit`.
#' @param ... Ignored.
#' @export
print.ge_calibration_fit <- function(x, ...) .ie_wrap_print(x, function() {
  cat("Static calibration of the GE engine (calibration values; ",
      "not estimates)\n", sep = "")
  cat("  epsilon =", format(x$epsilon, digits = 10), "; P0 =",
      format(x$P0, digits = 10), "; Q0 =", format(x$Q0, digits = 10),
      "; B0 =", format(x$B0, digits = 10), "\n")
  print(data.frame(provider = x$prov$provider, s = x$s0, L = x$L0, c = x$c0,
                   varpi = x$varpi0, tokens = x$tokens0, K_c = x$K_c0),
        digits = 6, row.names = FALSE)
  invisible(x)
})

## ---- within-period equilibrium -------------------------------------------

# Engine's lerner_ab() without the cap (the cap is applied by the caller as
# pmin(L, 0.95), which reproduces the engine bit for bit). Internal, no
# validation and no warning (MKT v1.0, 3.2; GE v1.0, 4.5).
.ge_lerner_unc <- function(s, strategic, eps, sigma, kappa) {
  SF <- sum(s[strategic])
  st <- ifelse(strategic, s + kappa * (SF - s), 0)
  ifelse(strategic, st / eps + (1 - st) / sigma, 0)
}

# Stage-A solver: the engine's solve_eq() line for line (GE v1.0, 4.5), plus
# `converged` (stop rule met) and `L_capped`. Package names.
.ge_solve_iter <- function(w, c, cap, A, eps, sigma, strategic, kappa = 0,
                           pcap = NULL, tol = 1e-9, maxit = 2000) {
  active <- w > 0
  L <- pmin(.ge_lerner_unc(w / sum(w), strategic, eps, sigma, kappa), 0.95)
  p <- c / (1 - L)
  pU <- p
  conv <- FALSE
  Lunc <- L
  it <- 0L
  for (it in seq_len(maxit)) {
    P <- sum(w[active] * p[active]^(1 - sigma))^(1 / (1 - sigma))
    Q <- A * P^(-eps)
    q <- ifelse(active, Q * w * (p / P)^(-sigma), 0)
    s <- ifelse(active, w * p^(1 - sigma), 0)
    s <- s / sum(s)
    Lunc <- .ge_lerner_unc(s, strategic & active, eps, sigma, kappa)
    L <- pmin(Lunc, 0.95)
    pU <- c / (1 - L)
    eta <- sigma * (1 - s) + eps * s
    pK <- ifelse(is.finite(cap) & active, p * (q / cap)^(1 / eta), 0)
    pn <- pmax(pU, pK)
    if (!is.null(pcap)) pn <- ifelse(pcap > 0, pmin(pn, pmax(pcap, c)), pn)
    pn <- ifelse(active, pn, c)
    lp <- 0.5 * log(p) + 0.5 * log(pn)
    d <- max(abs(lp - log(p)))
    if (is.na(d)) break
    if (d < tol) {
      p <- exp(lp)
      conv <- TRUE
      break
    }
    p <- exp(lp)
  }
  P <- sum(w[active] * p[active]^(1 - sigma))^(1 / (1 - sigma))
  Q <- A * P^(-eps)
  q <- ifelse(active, Q * w * (p / P)^(-sigma), 0)
  qs <- pmin(q, cap)
  s <- ifelse(active, p * q, 0)
  s <- s / sum(s)
  list(P = p, T_d = q, T_s = qs, P_U = pU, s = s, P_ces = P, Q = Q,
       L = ifelse(active, (p - c) / p, 0), iter = it,
       rationed = any(q > cap * (1 + 1e-6)), converged = conv,
       L_capped = Lunc > 0.95, method = "iteration", residual = NA_real_)
}

# Nested root finding of P-G2 (reference code agg_solve(), GE v1.0,
# Appendix C, block V5): outer root ln calP, middle root s_D (kappa > 0),
# inner roots the strategic shares. Returns prices.
.ge_solve_roots <- function(w, c, cap, A, eps, sig, strategic, kappa = 0,
                            pcap = NULL) {
  Lf <- function(stl) pmin(stl / eps + (1 - stl) / sig, 0.95)
  act <- w > 0
  nn <- length(w)
  share <- function(i, calP, SD) {
    if (!act[i]) return(0)
    sK <- if (is.finite(cap[i])) {
      P <- calP^(1 / (1 - sig))
      pK <- (A * w[i] * P^(sig - eps) / cap[i])^(1 / sig)
      w[i] * pK^(1 - sig) / calP
    } else Inf
    sU <- if (!strategic[i]) {
      w[i] * c[i]^(1 - sig) / calP
    } else {
      up <- w[i] * c[i]^(1 - sig) / calP
      stats::uniroot(function(s) s - w[i] * (c[i] / (1 - Lf((1 - kappa) * s +
                       kappa * SD)))^(1 - sig) / calP, c(0, up),
                     tol = 1e-16)$root
    }
    s <- min(sU, sK)
    if (!is.null(pcap) && pcap[i] > 0) {
      s <- max(s, w[i] * max(pcap[i], c[i])^(1 - sig) / calP)
    }
    s
  }
  shares <- function(calP) {
    SD <- if (kappa == 0) 0 else {
      ix <- which(strategic & act)
      upS <- sum(w[ix] * c[ix]^(1 - sig)) / calP
      stats::uniroot(function(S) S - sum(vapply(ix, share, 0, calP = calP,
                                                SD = S)),
                     c(0, upS), tol = 1e-16, extendInt = "upX")$root
    }
    vapply(seq_len(nn), share, 0, calP = calP, SD = SD)
  }
  lcp <- stats::uniroot(function(l) sum(shares(exp(l))) - 1, c(-60, 60),
                        tol = 1e-15)$root
  s <- shares(exp(lcp))
  ifelse(act, (s * exp(lcp) / w)^(1 / (1 - sig)), c)
}

# Fixed-point residual: one undamped step of the map of 4.5.
.ge_fp_resid <- function(p, w, c, cap, A, eps, sigma, strategic, kappa, pcap) {
  active <- w > 0
  P <- sum(w[active] * p[active]^(1 - sigma))^(1 / (1 - sigma))
  Q <- A * P^(-eps)
  q <- ifelse(active, Q * w * (p / P)^(-sigma), 0)
  s <- ifelse(active, w * p^(1 - sigma), 0)
  s <- s / sum(s)
  pU <- c / (1 - pmin(.ge_lerner_unc(s, strategic & active, eps, sigma,
                                     kappa), 0.95))
  eta <- sigma * (1 - s) + eps * s
  pK <- ifelse(is.finite(cap) & active, p * (q / cap)^(1 / eta), 0)
  pn <- pmax(pU, pK)
  if (!is.null(pcap)) pn <- ifelse(pcap > 0, pmin(pn, pmax(pcap, c)), pn)
  pn <- ifelse(active, pn, c)
  list(resid = max(abs(log(pn) - log(p))), pU = pU)
}

# Stage-B solver (GE v1.0, 4.5.1): the stage-A iteration; on failure only,
# and only with fallback = "roots", the nested root finding.
.ge_solve_int <- function(w, c, cap, A, eps, sigma, strategic, kappa = 0,
                          pcap = NULL, tol = 1e-9, maxit = 2000,
                          fallback = "roots") {
  r <- .ge_solve_iter(w, c, cap, A, eps, sigma, strategic, kappa, pcap, tol,
                      maxit)
  if (r$converged || fallback == "none") return(r)
  p <- tryCatch(.ge_solve_roots(w, c, cap, A, eps, sigma, strategic, kappa,
                                pcap), error = function(e) NULL)
  if (is.null(p) || any(!is.finite(p))) return(r)
  fr <- .ge_fp_resid(p, w, c, cap, A, eps, sigma, strategic, kappa, pcap)
  if (!isTRUE(fr$resid < tol)) return(r)
  active <- w > 0
  P <- sum(w[active] * p[active]^(1 - sigma))^(1 / (1 - sigma))
  Q <- A * P^(-eps)
  q <- ifelse(active, Q * w * (p / P)^(-sigma), 0)
  qs <- pmin(q, cap)
  s <- ifelse(active, p * q, 0)
  s <- s / sum(s)
  list(P = p, T_d = q, T_s = qs, P_U = fr$pU, s = s, P_ces = P, Q = Q,
       L = ifelse(active, (p - c) / p, 0), iter = r$iter,
       rationed = any(q > cap * (1 + 1e-6)), converged = TRUE,
       L_capped = r$L_capped, method = "roots", residual = fr$resid)
}

#' Within-period equilibrium of the token market
#'
#' Prices and quantities of the capacity-constrained equilibrium of the
#' token market. Demand is CES over providers (weights `varpi`, substitution
#' `sigma_M`) with iso-elastic aggregate demand `Q = B (P_ces)^(-epsilon)`.
#' Strategic providers play Cournot with conduct `kappa` (markups of
#' `mkt_lerner_ab()`, capped at 0.95), non-strategic providers price at
#' marginal cost, and every provider has capacity `cap`. The solution
#' satisfies `P_i >= P_U,i = c_i/(1 - L_i)`, `T_i <= cap_i` and
#' `(P_i - P_U,i)(cap_i - T_i) = 0`. With price caps `P_cap` the engine
#' solves the posted-price system: a provider held at its cap is rationed,
#' `T_s = min(T_d, cap)`, and demand for the others is computed at posted
#' prices.
#'
#' **Algorithm.** The engine's damped fixed-point iteration (weight 1/2,
#' stop rule `max|ln P_new/2 - ln P/2| < tol`), ported operation for
#' operation, so that the manifest is reproduced. `converged` is
#' `TRUE` iff the stop rule was met (not `iter < maxit`). The iteration can
#' diverge when the markup block is unstable (four near-symmetric strategic
#' providers from `sigma_M` of about 19.5). With
#' `fallback = "roots"` (an addition of this package) a failed iteration is
#' followed by a nested root finding on the prices; its prices are
#' accepted if the fixed-point residual is below `tol`, and then
#' `method = "roots"`. When the iteration converges the fallback is never
#' called and the result is that of the original iteration.
#'
#' Existence and uniqueness are proved for `sigma_M >= epsilon`; a
#' warning is given otherwise. The returned `P_U` is half a step old, so for
#' an unconstrained provider `ln(P/P_U)` is of order `tol`.
#'
#' @param varpi CES demand weights, `>= 0`, at least one positive.
#' @param c Marginal costs, `> 0`.
#' @param cap Token capacities, `> 0` (`Inf` allowed) for every active row.
#' @param B Demand shifter, `> 0`.
#' @param epsilon Market demand elasticity, `> 0`.
#' @param sigma_M Elasticity of substitution across providers, `> 1`.
#' @param strategic Logical vector: Cournot players.
#' @param kappa Conduct in `[0, 1]`. Default 0.
#' @param P_cap `NULL` or non-negative price caps (0 = no cap), length 1 or
#'   `length(varpi)`.
#' @param tol,maxit Tolerance and maximum number of iterations. Defaults
#'   `1e-9` and `2000`, as in the engine.
#' @param fallback `"roots"` (default) or `"none"` (the original engine's
#'   behaviour).
#' @return An object of class `c("ge_eq", "list")` with `P`, `T_d`
#'   (demanded), `T_s` (supplied), `P_U`, `s` (demand-based revenue shares),
#'   `P_ces`, `Q`, `L`, `iter`, `rationed`, `converged`, `L_capped`
#'   (uncapped Lerner index of the last iteration above 0.95), `method`
#'   (`"iteration"` or `"roots"`) and `residual` (fixed-point residual when
#'   the fallback was used, else `NA`).
#' @family ge
#' @examples
#' cal <- ge_calibrate()
#' eq <- ge_solve(cal$varpi0, cal$c0, cal$K_c0, cal$B0, cal$epsilon, 3,
#'                ge_providers()$strategic, 0)
#' eq$iter; sum(eq$s^2)   # 23 iterations; HHI 0.3198 (calibration)
#' @export
ge_solve <- function(varpi, c, cap, B, epsilon, sigma_M, strategic,
                     kappa = 0, P_cap = NULL, tol = 1e-9, maxit = 2000,
                     fallback = c("roots", "none")) {
  fallback <- match.arg(fallback)
  n <- length(varpi)
  .cap_num(varpi, "varpi", lo = 0)
  if (!any(varpi > 0)) .ge_stop("At least one 'varpi' must be positive.")
  if (length(c) != n || length(cap) != n || length(strategic) != n) {
    .ge_stop("'varpi', 'c', 'cap' and 'strategic' must have equal lengths.")
  }
  .cap_num(c, "c", lo = 0, lo_open = TRUE)
  if (!is.numeric(cap) || anyNA(cap)) .ge_stop("'cap' must be numeric.")
  bad <- which(varpi > 0 & !(cap > 0))
  if (length(bad)) {
    .ge_stop("'cap' must be > 0 for every active row; row ",
             paste(bad, collapse = ", "), " has cap <= 0.")
  }
  if (!is.logical(strategic) || anyNA(strategic)) {
    .ge_stop("'strategic' must be logical without NA.")
  }
  .cap_num(B, "B", lo = 0, lo_open = TRUE, len = 1L)
  .cap_num(epsilon, "epsilon", lo = 0, lo_open = TRUE, len = 1L)
  .cap_num(sigma_M, "sigma_M", lo = 1, lo_open = TRUE, len = 1L)
  .cap_num(kappa, "kappa", lo = 0, hi = 1, len = 1L)
  if (!is.null(P_cap)) {
    .cap_num(P_cap, "P_cap", lo = 0)
    if (!length(P_cap) %in% c(1L, n)) {
      .ge_stop("'P_cap' must have length 1 or length(varpi).")
    }
  }
  .cap_num(tol, "tol", lo = 0, lo_open = TRUE, len = 1L)
  .cap_num(maxit, "maxit", lo = 1, len = 1L)
  if (sigma_M <= epsilon) {
    warning("sigma_M <= epsilon: uniqueness of the equilibrium is not ",
            "guaranteed.", call. = FALSE)
  }
  r <- .ge_solve_int(varpi, c, cap, B, epsilon, sigma_M, strategic, kappa,
                     P_cap, tol, maxit, fallback)
  if (any(r$L_capped)) {
    warning("The Lerner index cap 0.95 binds for row(s) ",
            paste(which(r$L_capped), collapse = ", "),
            "; the cap may be the whole 'equilibrium'.",
            call. = FALSE)
  }
  if (!r$converged) {
    warning("ge_solve: the iteration did not meet the stop rule in ",
            r$iter, " iterations",
            if (fallback == "roots") " and the root-finding fallback failed"
            else "", "; the returned prices are not an equilibrium.",
            call. = FALSE)
  }
  structure(r, class = c("ge_eq", "list"))
}

#' @rdname ge_solve
#' @param x An object of class `ge_eq`.
#' @param ... Ignored.
#' @export
print.ge_eq <- function(x, ...) .ie_wrap_print(x, function() {
  cat(sprintf("Token-market equilibrium (ge_solve): %s after %d iterations (%s)\n",
              if (x$converged) "converged" else "NOT converged", x$iter,
              x$method))
  print(data.frame(P = x$P, P_U = x$P_U, T_d = x$T_d, T_s = x$T_s, s = x$s,
                   L = x$L), digits = 7)
  cat("  P_ces =", format(x$P_ces, digits = 10), "; Q =",
      format(x$Q, digits = 10), "; rationed:", x$rationed, "\n")
  invisible(x)
})

## ---- welfare -----------------------------------------------------------------

.ge_welfare_int <- function(qs, p, c, w, A, eps, sigma) {
  act <- w > 0 & qs > 0
  Qc <- sum(w[act]^(1 / sigma) * qs[act]^((sigma - 1) / sigma))^(sigma /
                                                                  (sigma - 1))
  G <- (eps / (eps - 1)) * A^(1 / eps) * Qc^((eps - 1) / eps)
  c(W = G - sum(c * qs), CS = G - sum(p * qs), PS = sum((p - c) * qs), Qc = Qc)
}

#' Welfare of an allocation of tokens
#'
#' Money-metric surplus for quasi-linear utility over the CES aggregate with
#' inverse demand `P_ces = (B/Q)^(1/epsilon)`: gross surplus
#' `GS = [epsilon/(epsilon - 1)] B^(1/epsilon) Qc^((epsilon - 1)/epsilon)`
#' with `Qc` the CES aggregate of supplied tokens; `W = GS - sum(c T_s)`,
#' `CS = GS - sum(P T_s)`, `PS = sum((P - c) T_s)`. Welfare is gross of the
#' cost of compute capacity. Needs `epsilon > 1`.
#'
#' @param T_s Supplied tokens.
#' @param P Prices.
#' @param c Marginal costs.
#' @param varpi CES weights.
#' @param B Demand shifter.
#' @param epsilon Market demand elasticity, `> 1`.
#' @param sigma_M Elasticity of substitution across providers.
#' @return Named numeric vector `c(W =, CS =, PS =, Qc =)`.
#' @family ge
#' @examples
#' cal <- ge_calibrate()
#' eq <- ge_solve(cal$varpi0, cal$c0, cal$K_c0, cal$B0, cal$epsilon, 3,
#'                ge_providers()$strategic)
#' ge_welfare(eq$T_s, eq$P, cal$c0, cal$varpi0, cal$B0, cal$epsilon, 3)
#' @export
ge_welfare <- function(T_s, P, c, varpi, B, epsilon, sigma_M) {
  n <- length(T_s)
  if (length(P) != n || length(c) != n || length(varpi) != n) {
    .ge_stop("'T_s', 'P', 'c' and 'varpi' must have equal lengths.")
  }
  .cap_num(T_s, "T_s", lo = 0)
  .cap_num(P, "P")
  .cap_num(c, "c")
  .cap_num(varpi, "varpi", lo = 0)
  .cap_num(B, "B", lo = 0, lo_open = TRUE, len = 1L)
  .cap_num(epsilon, "epsilon", lo = 1, lo_open = TRUE, len = 1L)
  .cap_num(sigma_M, "sigma_M", lo = 1, lo_open = TRUE, len = 1L)
  .ge_welfare_int(T_s, P, c, varpi, B, epsilon, sigma_M)
}

.ge_gini <- function(x) {
  x <- sort(x)
  n <- length(x)
  if (sum(x) <= 0) return(0)
  2 * sum(x * seq_len(n)) / (n * sum(x)) - (n + 1) / n
}

## ---- one stochastic path -------------------------------------------------------

# Entrant weight at tau_policy (E-GE-24). "engine": the engine's expression
# median(w[prov$strategic]) with the logical index recycled over the n_P + 1
# rows (stage A); "fixed": the median of the strategic rows of prov
# (an addition of this package).
.ge_entrant_weight <- function(w, strategic_prov, entry_quality,
                               rule = c("fixed", "engine")) {
  rule <- match.arg(rule)
  nP <- length(strategic_prov)
  if (rule == "engine") {
    entry_quality * stats::median(w[strategic_prov])
  } else {
    entry_quality * stats::median(w[seq_len(nP)][strategic_prov])
  }
}

.ge_entrant_rule <- function() {
  r <- getOption("AInferEcon.ge_entrant_weight", "fixed")
  if (!identical(r, "engine") && !identical(r, "fixed")) {
    .ge_stop("Option 'AInferEcon.ge_entrant_weight' must be \"fixed\" or ",
             "\"engine\".")
  }
  r
}

.ge_check_par <- function(par, n_prov) {
  if (!is.list(par)) .ge_stop("'par' must be a list (see ge_params()).")
  miss <- setdiff(.ge_par_names, names(par))
  if (length(miss)) {
    .ge_stop("'par' is incomplete; missing: ", paste(miss, collapse = ", "),
             ".")
  }
  .cap_num(par$L_b, "par$L_b", lo = 1, len = 1L)
  if (par$L_b != round(par$L_b)) .ge_stop("'par$L_b' must be a whole number.")
  .cap_num(par$J, "par$J", lo = 2, len = 1L)
  .cap_num(par$n_quarters, "par$n_quarters", lo = 0, len = 1L)
  for (k in c("subsidy", "P_cap")) {
    v <- par[[k]]
    if (!is.numeric(v) || anyNA(v) ||
        !(length(v) == 1L || length(v) >= n_prov)) {
      .ge_stop("'par$", k, "' must be numeric of length 1 or at least the ",
               "number of providers.")
    }
  }
  invisible(par)
}

.ge_stack <- function(L) {
  nm <- names(L[[1]])
  as.data.frame(stats::setNames(lapply(nm, function(k)
    unname(unlist(lapply(L, `[[`, k)))), nm), stringsAsFactors = FALSE)
}

#' Simulate one path of the token economy
#'
#' One stochastic path of quarters `0..n_quarters` (quarter 0 is 2026Q4) of
#' the general equilibrium engine: developer demand with
#' agentic adoption (Bass diffusion) and branching, serving efficiency,
#' demand shocks, the within-period equilibrium [ge_solve()] with capacity
#' and its unconstrained benchmark, welfare and its decomposition, and
#' investment with a build lag. All output is *simulation* output of a
#' calibrated model, not an estimate.
#'
#' **Draws.** The draws start from `set.seed(seed)`, and the caller's
#' random-number state is restored on exit (`seed = NULL` uses and advances
#' the caller's stream instead); every draw is made
#' once, in a fixed order, so that baseline and policy runs share random
#' numbers. No aggregate shock enters at quarter 0: every market and welfare
#' column of quarter 0 is the same on every seed (except `agentic_share`,
#' `agentic_multiplier`, `token_gini`).
#'
#' **Kept engine behaviour.** The order rate responds to the
#' current quarter's scarcity signal; `investment_rate` and
#' `capex_annual` at row `tau` hold the rate decided in `tau - 1`;
#' orders reach usable capacity `L_b + 1` quarters after they
#' are placed, five quarters at `L_b = 4`: `K_c[tau+1] =
#' min((1 - delta/4) K_c[tau] + orders[tau - L_b], max(K_c[tau] e^g_pow,
#' 1e-12))`. With a binding price cap demand for the other providers is
#' computed at posted prices.
#'
#' **Welfare.** `DWL_cournot = W_FB - W^U` and `DWL_compute = W^U - W`
#' (the original engine's ordering, which reproduces the manifest).
#' `W_FB` assumes
#' capacity that is free and unlimited. The capacity-first ordering uses
#' `W_FBK`, marginal-cost pricing subject to the installed capacity:
#' `loss_capacity = W_FB - W_FBK`, `loss_power = W_FBK - W` (an addition
#' of this package). Both orderings must be reported, each with its
#' benchmark named. Welfare is gross of the cost of capacity.
#'
#' **Entry.** With `entry = TRUE` an inactive strategic row "Entrant" is
#' added and activated at `tau_policy` with weight `entry_quality` times the
#' median weight of the strategic rows of `prov`. The
#' engine's value, which recycles a logical index and is five times smaller
#' with the default providers, is used when
#' `options(AInferEcon.ge_entrant_weight = "engine")`.
#'
#' **Solver failure.** Every quarter has three solves: `eq`
#' (capacity and caps), `eqU` (no capacity, no caps) and the `W_FBK` solve.
#' The attribute `solver` records `quarter`, `solve`, `iter`, `converged`,
#' `L_capped` (any row) and `method` of each; `n_failed` counts the solves
#' that did not converge (after the fallback, if any). A path with failures
#' gives one warning; a message reports solves resolved by the fallback.
#'
#' @param par Parameter list, see [ge_params()].
#' @param prov Provider table, see [ge_providers()].
#' @param seed Seed for [set.seed()], or `NULL`. Default 1, as in the
#'   engine.
#' @param run Run identifier stored in column `run`.
#' @param fallback Solver fallback, `"roots"` (default) or `"none"`; see
#'   [ge_solve()].
#' @return An object of class `c("ge_path", "list")` with data frames
#'   `firm` (one row per provider and quarter, 19 columns: `run`, `quarter`,
#'   `provider`, `active`, `price`, `price_unconstrained`, `mc`, `tokens`
#'   (supplied), `demand`, `capacity`, `utilisation`, `scarcity_premium`,
#'   `share_spend`, `share_tokens`, `lerner`, `revenue`, `profit`,
#'   `investment_rate`, `compute_stock`) and `macro` (one row per quarter,
#'   37 columns: `run`, `quarter`, `year`, `tokens`, `price_index` (spend
#'   per token, not the CES index), `ces_price`, `spend`,
#'   `market_value_annual`, `software` (index, quarter 0 = 100), `W`, `CS`,
#'   `PS`, `W_FB`, `DWL_cournot`, `DWL_compute`, `HHI` and `lerner_avg`
#'   (demand-based revenue shares of the solver), `agentic_share`,
#'   `agentic_multiplier` (mean over all developers, 1 for non-adopters),
#'   `token_gini`, `tokens_per_dev`, `compute_use`, `chi`, `B`,
#'   `capex_annual`, `rationed`, `utilisation_avg`; then `iter`,
#'   `converged`, `method`, `iter_U`, `converged_U`, `method_U`,
#'   `converged_FBK`, `W_FBK`, `loss_capacity`, `loss_power`). Attributes
#'   `solver`, `n_failed`, `strategic` (by row of `firm` within a quarter),
#'   `seed`, `run`.
#' @family ge
#' @examples
#' \donttest{
#' p <- ge_path(seed = 2027)
#' p$macro[1, c("HHI", "lerner_avg", "W", "W_FB", "DWL_cournot")]
#' }
#' @export
ge_path <- function(par = ge_params(), prov = ge_providers(), seed = 1,
                    run = 1, fallback = c("roots", "none")) {
  fallback <- match.arg(fallback)
  .ge_check_par(par, nrow(prov))
  if (!is.null(seed) && (!is.numeric(seed) || length(seed) != 1L ||
                         is.na(seed))) {
    .ge_stop("'seed' must be a single number or NULL.")
  }
  rule <- .ge_entrant_rule()
  if (!is.null(seed)) {                 # draw from set.seed(seed); restore the caller's stream on exit
    genv <- globalenv()
    had_seed <- exists(".Random.seed", envir = genv, inherits = FALSE)
    old_seed <- if (had_seed) get(".Random.seed", envir = genv, inherits = FALSE) else NULL
    on.exit({
      if (had_seed) {
        assign(".Random.seed", old_seed, envir = genv)
      } else if (exists(".Random.seed", envir = genv, inherits = FALSE)) {
        rm(".Random.seed", envir = genv)
      }
    }, add = TRUE)
    set.seed(seed)
  }
  cal <- ge_calibrate(prov, par)
  eps <- cal$epsilon
  TT <- par$n_quarters
  nP <- nrow(prov)
  name <- prov$provider
  strat <- prov$strategic
  w <- cal$varpi0
  c0 <- cal$c0
  K <- cal$K_c0
  if (isTRUE(par$entry)) {
    name <- c(name, "Entrant")
    strat <- c(strat, TRUE)
    w <- c(w, 0)
    c0 <- c(c0, mean(c0[prov$strategic]))
    K <- c(K, 0)
  }
  n <- length(name)
  sub <- c(par$subsidy, rep(0, n))[seq_len(n)]
  pcap <- c(par$P_cap, rep(0, n))[seq_len(n)]

  # developers -------------------------------------------------------------
  J <- par$J
  lnA <- stats::rnorm(J, 0, par$sd_A)
  z <- (lnA - mean(lnA)) / stats::sd(lnA)
  wsel <- exp(par$adopt_sel * z)
  wsel <- wsel / mean(wsel)
  eligible <- stats::runif(J) < par$adopt_max
  pr0 <- pmin(1, par$adopt0 / par$adopt_max * wsel)
  adopted <- eligible & (stats::runif(J) < pr0)
  b0 <- pmin(0.9, pmax(0.05, stats::rbeta(J, 4 * par$b_bar,
                                          4 * (1 - par$b_bar))))
  U_adopt <- matrix(stats::runif(J * (TT + 1)), nrow = J)
  U_switch <- stats::runif(J)
  e_chi <- stats::rnorm(TT + 1)
  e_B <- stats::rnorm(TT + 1)
  e_I <- matrix(stats::rnorm((TT + 1) * 8), nrow = TT + 1)
  devw <- function(b_t) {
    mu <- ifelse(adopted, 1 / (1 - b_t), 1)
    (exp(lnA) * mu)^(1 / (1 - par$alpha_T))
  }
  M0 <- mean(devw(b0))

  # state ------------------------------------------------------------------
  chi <- 1
  ln_scope <- 0
  shock_B <- 0
  orate0 <- (par$delta + par$g_Kc) / 4
  x <- rep(log(orate0), n)
  pipe <- matrix(orate0 * K, nrow = par$L_b, ncol = n, byrow = TRUE)
  L_ref <- c(cal$L0, rep(mean(cal$L0[prov$strategic]), n - nP))[seq_len(n)]
  kappa <- par$kappa
  sigma <- par$sigma_M
  capex_unit <- par$capex0_annual / 4 / sum(orate0 * cal$K_c0)

  firm_out <- vector("list", TT + 1)
  macro_out <- vector("list", TT + 1)
  slog <- vector("list", TT + 1)
  S0 <- NULL

  for (t in 0:TT) {
    # policies and shocks at tau_policy
    if (t == par$tau_policy) {
      if (par$Kc_shock != 0) K <- K * (1 + par$Kc_shock)
      if (par$adopt_shock > 0) {
        sw <- eligible & !adopted & (U_switch < par$adopt_shock)
        adopted <- adopted | sw
      }
      if (isTRUE(par$entry)) {
        w[n] <- .ge_entrant_weight(w, prov$strategic, par$entry_quality, rule)
        K[n] <- par$entry_cap * sum(K[seq_len(nP)][prov$strategic])
        pipe[, n] <- orate0 * K[n]
      }
      if (par$openweight_gain != 0) {
        w[!strat] <- w[!strat] * (1 + par$openweight_gain)
      }
      if (!is.na(par$sigma_M_policy)) sigma <- par$sigma_M_policy
      if (!is.na(par$kappa_policy)) kappa <- par$kappa_policy
    }
    # exogenous drivers
    if (t > 0) {
      chi <- chi * exp(par$g_chi / 4 + par$sd_chi * e_chi[t + 1])
      ln_scope <- ln_scope + par$g_scope0 / 4 * exp(-(t / 4) / par$efold_scope)
      shock_B <- par$rho_B * shock_B + par$sd_B * e_B[t + 1]
      a_share <- mean(adopted)
      haz <- (par$bass_p + par$bass_q * a_share / par$adopt_max) * wsel
      adopted <- adopted | (eligible & !adopted & U_adopt[, t + 1] <
                              pmin(1, haz))
    }
    b_t <- par$b_max - (par$b_max - b0) * exp(-par$g_b * t / 4)
    dw <- devw(b_t)
    M_t <- mean(dw)
    B_t <- cal$B0 * exp(par$g_J * t / 4) * exp(ln_scope) * (M_t / M0) *
      exp(shock_B)
    c_t <- c0 / chi
    cap <- chi * K
    cap[w == 0] <- Inf

    pol_on <- t >= par$tau_policy
    eq <- .ge_solve_int(w, c_t, cap, B_t, eps, sigma, strat, kappa,
                        if (pol_on) pcap else NULL, fallback = fallback)
    eqU <- .ge_solve_int(w, c_t, rep(Inf, n), B_t, eps, sigma, strat, kappa,
                         NULL, fallback = fallback)
    eqK <- .ge_solve_int(w, c_t, cap, B_t, eps, sigma, rep(FALSE, n), 0,
                         NULL, fallback = fallback)
    wf <- .ge_welfare_int(eq$T_s, eq$P, c_t, w, B_t, eps, sigma)
    wfU <- .ge_welfare_int(eqU$T_s, eqU$P, c_t, w, B_t, eps, sigma)
    wfK <- .ge_welfare_int(eqK$T_s, eqK$P, c_t, w, B_t, eps, sigma)
    act <- w > 0
    PFB <- sum(w[act] * c_t[act]^(1 - sigma))^(1 / (1 - sigma))
    QFB <- B_t * PFB^(-eps)
    qFB <- ifelse(act, QFB * w * (c_t / PFB)^(-sigma), 0)
    wFB <- .ge_welfare_int(qFB, c_t, c_t, w, B_t, eps, sigma)

    # software output of the developer block
    shr <- dw / sum(dw)
    mu_j <- ifelse(adopted, 1 / (1 - b_t), 1)
    S_t <- sum(exp(lnA) * mu_j * (wf["Qc"] * shr)^par$alpha_T) *
      exp(par$g_J * t / 4)
    if (is.null(S0)) S0 <- S_t
    Tj <- shr * wf["Qc"]

    util <- ifelse(act, eq$T_s / (chi * K), NA)
    prem <- ifelse(act, log(eq$P / eq$P_U), NA)
    capex <- sum(exp(x[act]) * K[act]) * capex_unit * 4 *
      exp(-par$g_hw_cost * t / 4)
    E_t <- sum(eq$P * eq$T_s)

    firm_out[[t + 1]] <- list(
      run = rep(run, n), quarter = rep(t, n), provider = name, active = act,
      price = eq$P, price_unconstrained = eq$P_U, mc = c_t,
      tokens = eq$T_s, demand = eq$T_d, capacity = chi * K,
      utilisation = util, scarcity_premium = prem,
      share_spend = ifelse(act, eq$P * eq$T_s / E_t, NA),
      share_tokens = ifelse(act, eq$T_s / sum(eq$T_s), NA),
      lerner = ifelse(act, (eq$P - c_t) / eq$P, NA),
      revenue = eq$P * eq$T_s, profit = (eq$P - c_t) * eq$T_s,
      investment_rate = exp(x), compute_stock = K)
    macro_out[[t + 1]] <- list(
      run = run, quarter = t, year = 2026.75 + t / 4,
      tokens = sum(eq$T_s), price_index = E_t / sum(eq$T_s),
      ces_price = eq$P_ces, spend = E_t, market_value_annual = 4 * E_t,
      software = 100 * S_t / S0, W = wf["W"], CS = wf["CS"], PS = wf["PS"],
      W_FB = wFB["W"], DWL_cournot = wFB["W"] - wfU["W"],
      DWL_compute = wfU["W"] - wf["W"],
      HHI = sum(eq$s[act]^2), lerner_avg = sum(eq$s * eq$L),
      agentic_share = mean(adopted), agentic_multiplier = mean(mu_j),
      token_gini = .ge_gini(Tj),
      tokens_per_dev = sum(eq$T_s) / exp(par$g_J * t / 4),
      compute_use = sum(eq$T_s) / chi, chi = chi, B = B_t,
      capex_annual = capex, rationed = eq$rationed,
      utilisation_avg = sum(eq$T_s) / sum(cap[is.finite(cap)]),
      iter = eq$iter, converged = eq$converged, method = eq$method,
      iter_U = eqU$iter, converged_U = eqU$converged, method_U = eqU$method,
      converged_FBK = eqK$converged, W_FBK = wfK["W"],
      loss_capacity = wFB["W"] - wfK["W"], loss_power = wfK["W"] - wf["W"])
    slog[[t + 1]] <- data.frame(
      quarter = t, solve = c("eq", "eqU", "FBK"),
      iter = c(eq$iter, eqU$iter, eqK$iter),
      converged = c(eq$converged, eqU$converged, eqK$converged),
      L_capped = c(any(eq$L_capped), any(eqU$L_capped), any(eqK$L_capped)),
      method = c(eq$method, eqU$method, eqK$method),
      stringsAsFactors = FALSE)

    # investment orders and capital accumulation
    sig <- ifelse(act, prem + log(pmin(util, 1.5) / par$u_target), 0)
    Ldev <- ifelse(act, (eq$P - c_t) / eq$P - L_ref, 0)
    mat <- exp(-(t / 4) / par$efold_mature)
    orate_t <- (par$delta + par$g_Kc_floor + (par$g_Kc - par$g_Kc_floor) *
                  mat) / 4
    x <- (1 - par$rho_I) * log(orate_t) + par$rho_I * x +
      par$iota_Psi * sig + par$iota_pi * Ldev + log1p(sub * pol_on) +
      par$sd_I * e_I[t + 1, seq_len(n)]
    if (par$export_ctrl > 0 && t >= par$tau_policy) {
      x[!strat] <- x[!strat] + log(1 - par$export_ctrl)
    }
    g_pow <- (par$g_power_floor + (par$g_power_max - par$g_power_floor) *
                mat) / 4
    x <- pmin(x, log(par$delta / 4 + g_pow) + log(1.5))
    orders <- exp(x) * K
    arrive <- pipe[1, ]
    pipe <- rbind(pipe[-1, , drop = FALSE], orders)
    Knew <- (1 - par$delta / 4) * K + arrive
    Kmax <- K * exp(g_pow)
    K <- pmin(Knew, pmax(Kmax, 1e-12))
  }
  slog <- do.call(rbind, slog)
  n_failed <- sum(!slog$converged)
  n_res <- sum(slog$method == "roots")
  if (n_res > 0) {
    message(sprintf("ge_path(run = %s, seed = %s): the root-finding fallback resolved %d of %d equilibrium solves.",
                    format(run), if (is.null(seed)) "NULL" else format(seed),
                    n_res, nrow(slog)))
  }
  if (n_failed > 0) {
    bad <- slog[!slog$converged, ]
    warning(sprintf(paste0("ge_path(run = %s, seed = %s): %d of %d equilibrium ",
                           "solves did not converge (quarters %d-%d; eq: %d, eqU: %d, ",
                           "FBK: %d); prices, quantities and welfare in those quarters ",
                           "are not equilibrium values, and DWL_cournot and ",
                           "DWL_compute are unreliable"),
                    format(run), if (is.null(seed)) "NULL" else format(seed),
                    n_failed, nrow(slog), min(bad$quarter), max(bad$quarter),
                    sum(bad$solve == "eq"), sum(bad$solve == "eqU"),
                    sum(bad$solve == "FBK")), call. = FALSE)
  }
  structure(list(firm = .ge_stack(firm_out), macro = .ge_stack(macro_out)),
            class = c("ge_path", "list"), solver = slog, n_failed = n_failed,
            strategic = strat, seed = seed, run = run)
}

#' @rdname ge_path
#' @param x An object of class `ge_path`.
#' @param ... Ignored.
#' @export
print.ge_path <- function(x, ...) .ie_wrap_print(x, function() {
  m <- x$macro
  cat(sprintf("GE path (simulation output): run %s, %d quarters, %d provider rows\n",
              format(m$run[1]), nrow(m), nrow(x$firm) / nrow(m)))
  cat(sprintf("  solves: %d, not converged: %d\n", nrow(attr(x, "solver")),
              attr(x, "n_failed")))
  print(m[c(1, nrow(m)), c("quarter", "year", "tokens", "price_index", "W",
                           "W_FB", "DWL_cournot", "DWL_compute")],
        digits = 6, row.names = FALSE)
  invisible(x)
})

## ---- Monte Carlo ---------------------------------------------------------------

#' Monte Carlo over paths of the token economy
#'
#' Calls `ge_path(par, prov, seed = seed + r, run = r)` for each `r` in `1:R` (an
#' integer `run`) and binds the rows. The
#' paths are independent given their seeds. The manifest's GE entries use
#' `R = 200`, `seed = 2026`, that is path seeds 2027 to 2226; they do not
#' depend on the replication script's master seed. Path-level
#' solver warnings are replaced by one warning with the totals.
#'
#' @inheritParams ge_path
#' @param R Number of paths, `>= 1`.
#' @param seed Base seed; path `r` uses `seed + r`. Default 2026.
#' @param progress `NULL` or a function of `(r, R)` called after each path.
#' @return An object of class `c("ge_mc", "list")` with data frames `firm`
#'   and `macro` (rows of all paths in order of `run`) and attributes `R`,
#'   `seed`, `solver` (the paths' solver logs stacked, with `run`),
#'   `n_solves`, `n_failed`, `failed_runs` (sorted integer vector),
#'   `strategic`. All values are *simulation* output.
#' @family ge
#' @examples
#' \donttest{
#' m <- ge_mc(R = 2)
#' head(m$macro[, c("run", "quarter", "tokens", "W")])
#' }
#' @export
ge_mc <- function(par = ge_params(), prov = ge_providers(), R = 50,
                  seed = 2026, progress = NULL,
                  fallback = c("roots", "none")) {
  fallback <- match.arg(fallback)
  .cap_num(R, "R", lo = 1, len = 1L)
  if (!is.null(progress) && !is.function(progress)) {
    .ge_stop("'progress' must be NULL or a function of (r, R).")
  }
  out <- vector("list", R)
  n_res <- 0L
  for (r in seq_len(R)) {
    out[[r]] <- withCallingHandlers(
      ge_path(par, prov, seed = seed + r, run = r, fallback = fallback),
      warning = function(w) {
        if (grepl("^ge_path\\(run = ", conditionMessage(w))) {
          invokeRestart("muffleWarning")
        }
      },
      message = function(m) {
        if (grepl("^ge_path\\(run = ", conditionMessage(m))) {
          invokeRestart("muffleMessage")
        }
      })
    if (is.function(progress)) progress(r, R)
  }
  slog <- do.call(rbind, lapply(seq_len(R), function(r) {
    s <- attr(out[[r]], "solver")
    cbind(run = rep(r, nrow(s)), s)
  }))
  nf <- vapply(out, function(p) attr(p, "n_failed"), 0)
  failed_runs <- sort(which(nf > 0L))
  n_res <- sum(slog$method == "roots")
  if (n_res > 0) {
    message(sprintf("ge_mc: the root-finding fallback resolved %d of %d solves.",
                    n_res, nrow(slog)))
  }
  if (sum(nf) > 0) {
    warning(sprintf("ge_mc: %d of %d solves did not converge in %d of %d paths (runs %s)",
                    sum(nf), nrow(slog), length(failed_runs), R,
                    paste(failed_runs, collapse = ", ")), call. = FALSE)
  }
  structure(list(firm = do.call(rbind, lapply(out, `[[`, "firm")),
                 macro = do.call(rbind, lapply(out, `[[`, "macro"))),
            class = c("ge_mc", "list"), R = R, seed = seed, solver = slog,
            n_solves = nrow(slog), n_failed = as.integer(sum(nf)),
            failed_runs = as.integer(failed_runs),
            strategic = attr(out[[1]], "strategic"))
}

#' @rdname ge_mc
#' @param x An object of class `ge_mc`.
#' @param ... Ignored.
#' @export
print.ge_mc <- function(x, ...) .ie_wrap_print(x, function() {
  cat(sprintf("GE Monte Carlo (simulation output): %d paths, base seed %s\n",
              attr(x, "R"), format(attr(x, "seed"))))
  cat(sprintf("  solves: %d, not converged: %d (paths with failures: %d)\n",
              attr(x, "n_solves"), attr(x, "n_failed"),
              length(attr(x, "failed_runs"))))
  invisible(x)
})

#' Summary statistics of a GE Monte Carlo
#'
#' The statistics of Section 7 of the replication script, in base R, plus
#' the capacity-first ordering (an addition of this package). Quarter 0:
#' `HHI0`, `lerner0`, `dwlc0 = 100 mean(DWL_cournot)/mean(W_FB)`. By
#' quarter: means over runs of `DWL_cournot/W_FB` (`c`),
#' `DWL_compute/W_FB` (`k`), their sum (`tot`) and its 5% and 95%
#' quantiles. `dwlk_peak = 100 max k` and the year of the peak, `tot_peak`.
#' Per run, present values with weights `(1 + discount)^(-quarter/4)`:
#' `cum_c`, `cum_k`, `cum_tot` (means, in percent of `W_FB`) and the 5% and
#' 95% quantiles of the total. Scarcity premium: mean over the active
#' strategic rows by quarter (filter on `strategic`, not on a provider
#' name), its peak and year. `token_growth`: mean tokens in the last
#' quarter over mean tokens in quarter 0. Capacity-first ordering:
#' `power0_K`, `capacity0_K` (quarter 0, percent of `W_FB`), `cum_power_K`,
#' `cum_capacity_K` and their 5% and 95% quantiles.
#'
#' All values are *simulation* output (quarter-0 values: *calibration*
#' output). The original engine's ordering (`cum_c`, `cum_k`) and the
#' capacity-first ordering (`cum_power_K`, `cum_capacity_K`) must be
#' reported together, each with its benchmark named.
#'
#' **Failed solves.** With `failed = "stop"` (default) the function
#' stops if any solve failed. `"exclude"` drops every path with a failed
#' solve; `"include"` keeps them with a warning.
#'
#' @param object An object of class `ge_mc`.
#' @param discount Discount rate per year, `> -1`. Default 0.05.
#' @param failed `"stop"`, `"exclude"` or `"include"`.
#' @param ... Ignored.
#' @return An object of class `c("summary.ge_mc", "list")` with the
#'   statistics, `by_quarter`, `n_solves`, `n_failed`, `failed_runs`,
#'   `failed`, `runs_used` and `includes_failed`.
#' @family ge
#' @examples
#' \donttest{
#' s <- summary(ge_mc(R = 2))
#' s$cum_tot
#' }
#' @export
summary.ge_mc <- function(object, discount = 0.05,
                          failed = c("stop", "exclude", "include"), ...) {
  failed <- match.arg(failed)
  .cap_num(discount, "discount", lo = -1, lo_open = TRUE, len = 1L)
  nf <- attr(object, "n_failed")
  fr <- attr(object, "failed_runs")
  gm <- object$macro
  gf <- object$firm
  runs <- sort(unique(gm$run))
  incl <- FALSE
  if (nf > 0) {
    if (failed == "stop") {
      .ge_stop(nf, " solves failed in ", length(fr), " paths; summary() does ",
               "not average over non-equilibrium values. Use failed = ",
               "'exclude' to drop those paths, or failed = 'include' to keep ",
               "them")
    } else if (failed == "exclude") {
      runs <- setdiff(runs, fr)
      if (!length(runs)) {
        .ge_stop("Every path has a failed solve; no path is left after ",
                 "failed = 'exclude'.")
      }
      message(length(fr), " path(s) with failed solves dropped.")
    } else {
      warning("summary() includes ", nf, " failed solves in ", length(fr),
              " paths.", call. = FALSE)
      incl <- TRUE
    }
  }
  strat <- attr(object, "strategic")
  gf$strategic_ <- rep(strat, nrow(gm))
  gm <- gm[gm$run %in% runs, ]
  gf <- gf[gf$run %in% runs, ]
  g0 <- gm[gm$quarter == 0, ]
  res <- list(paths = length(runs), HHI0 = mean(g0$HHI),
              lerner0 = mean(g0$lerner_avg),
              dwlc0 = 100 * mean(g0$DWL_cournot) / mean(g0$W_FB))
  gm$c <- gm$DWL_cournot / gm$W_FB
  gm$k <- gm$DWL_compute / gm$W_FB
  gm$tot <- gm$c + gm$k
  fq <- gf[gf$active & gf$strategic_, ]
  prem <- tapply(fq$scarcity_premium, fq$quarter, mean)
  ws <- do.call(rbind, lapply(sort(unique(gm$quarter)), function(q) {
    z <- gm[gm$quarter == q, ]
    data.frame(quarter = q, year = z$year[1], c = mean(z$c), k = mean(z$k),
               tot = mean(z$tot),
               tot_lo = unname(stats::quantile(z$tot, 0.05)),
               tot_hi = unname(stats::quantile(z$tot, 0.95)),
               prem = if (as.character(q) %in% names(prem))
                 unname(prem[as.character(q)]) else NA_real_)
  }))
  pk <- ws[which.max(ws$k), ]
  res$dwlk_peak <- 100 * pk$k
  res$dwlk_peak_year <- floor(pk$year)
  res$tot_peak <- 100 * max(ws$tot)
  gm$df <- (1 + discount)^(-gm$quarter / 4)
  cum <- do.call(rbind, lapply(split(gm, gm$run), function(z) data.frame(
    c = sum(z$df * z$DWL_cournot) / sum(z$df * z$W_FB),
    k = sum(z$df * z$DWL_compute) / sum(z$df * z$W_FB),
    cap = sum(z$df * z$loss_capacity) / sum(z$df * z$W_FB),
    pow = sum(z$df * z$loss_power) / sum(z$df * z$W_FB))))
  res$cum_c <- 100 * mean(cum$c)
  res$cum_k <- 100 * mean(cum$k)
  res$cum_tot <- 100 * mean(cum$c + cum$k)
  res$cum_tot_lo <- unname(100 * stats::quantile(cum$c + cum$k, 0.05))
  res$cum_tot_hi <- unname(100 * stats::quantile(cum$c + cum$k, 0.95))
  res$prem_peak <- max(prem)
  res$prem_peak_year <- floor(2026.75 +
                                as.numeric(names(prem)[which.max(prem)]) / 4)
  res$token_growth <- mean(gm$tokens[gm$quarter == max(gm$quarter)]) /
    mean(gm$tokens[gm$quarter == 0])
  # capacity-first ordering (stage B, E-GE-13)
  res$power0_K <- 100 * mean((g0$W_FBK - g0$W) / g0$W_FB)
  res$capacity0_K <- 100 * mean((g0$W_FB - g0$W_FBK) / g0$W_FB)
  res$cum_power_K <- 100 * mean(cum$pow)
  res$cum_capacity_K <- 100 * mean(cum$cap)
  res$cum_power_K_lo <- unname(100 * stats::quantile(cum$pow, 0.05))
  res$cum_power_K_hi <- unname(100 * stats::quantile(cum$pow, 0.95))
  res$cum_capacity_K_lo <- unname(100 * stats::quantile(cum$cap, 0.05))
  res$cum_capacity_K_hi <- unname(100 * stats::quantile(cum$cap, 0.95))
  res$by_quarter <- ws
  res$n_solves <- attr(object, "n_solves")
  res$n_failed <- nf
  res$failed_runs <- fr
  res$failed <- failed
  res$runs_used <- runs
  res$includes_failed <- incl
  structure(res, class = c("summary.ge_mc", "list"))
}

#' @rdname summary.ge_mc
#' @param x An object of class `summary.ge_mc`.
#' @export
print.summary.ge_mc <- function(x, ...) .ie_wrap_print(x, function() {
  cat(sprintf("GE Monte Carlo summary (simulation output; %d paths used)\n",
              x$paths))
  cat(sprintf("  quarter 0: HHI %.4f, mean Lerner %.4f, Cournot loss %.3f%% of W_FB\n",
              x$HHI0, x$lerner0, x$dwlc0))
  cat(sprintf("  present value, %% of W_FB, first-best ordering (W_FB: unlimited free capacity): market power %.3f, capacity %.3f, total %.3f [%.3f, %.3f]\n",
              x$cum_c, x$cum_k, x$cum_tot, x$cum_tot_lo, x$cum_tot_hi))
  cat(sprintf("  present value, %% of W_FB, capacity-first ordering (W_FBK: installed capacity): market power %.3f, capacity %.3f\n",
              x$cum_power_K, x$cum_capacity_K))
  cat(sprintf("  peak capacity loss %.3f%% (%d); peak mean scarcity premium %.4f (%d); token growth %.1f\n",
              x$dwlk_peak, as.integer(x$dwlk_peak_year), x$prem_peak,
              as.integer(x$prem_peak_year), x$token_growth))
  cat(sprintf("  solves: %d, failed: %d (rule \"%s\")\n", x$n_solves,
              x$n_failed, x$failed))
  invisible(x)
})

## ---- bands -------------------------------------------------------------------

#' Mean and 5%/95% bands of a column by group
#'
#' For each group of `by`, the mean and the 0.05 and 0.95 quantiles
#' ([stats::quantile()], type 7, `na.rm = TRUE`) of column `value` (the
#' engine's `band()`). It applies no failure rule: it takes a plain data
#' frame and does not read the `solver` attribute of [ge_mc()], so it
#' averages over whatever rows it is given. Remove failed paths first, for
#' example the runs in `attr(mc, "failed_runs")`.
#'
#' @param df A data frame, for example `ge_mc()$macro`.
#' @param value Name of the column to summarise.
#' @param by Name(s) of the grouping column(s).
#' @return A data frame with the `by` columns, `mean`, `lo` and `hi`.
#' @family ge
#' @examples
#' df <- data.frame(g = rep(1:2, each = 5), v = 1:10)
#' ge_band(df, "v", "g")
#' @export
ge_band <- function(df, value, by) {
  if (!is.data.frame(df)) .ge_stop("'df' must be a data frame.")
  if (!is.character(value) || length(value) != 1L || !value %in% names(df)) {
    .ge_stop("'value' must name a column of 'df'.")
  }
  if (!is.character(by) || !length(by) || !all(by %in% names(df))) {
    .ge_stop("'by' must name columns of 'df'.")
  }
  a <- stats::aggregate(df[[value]], by = df[by], FUN = function(v)
    c(mean = mean(v, na.rm = TRUE),
      lo = unname(stats::quantile(v, 0.05, na.rm = TRUE)),
      hi = unname(stats::quantile(v, 0.95, na.rm = TRUE))))
  cbind(a[by], as.data.frame(a$x))
}

## ---- truth ---------------------------------------------------------------------

#' The 47 manifest entries reproduced by the cap_, ge_ and mkt_ layers
#'
#' The entries of the original engine's replication manifest
#' (`results_manifest.json`, shipped unchanged as
#' `inst/extdata/compecon_results_manifest.json`) that lie in the scope of
#' the three layers, with the stored value, the manifest's text, a group
#' label, and the package call that reproduces it (to within 1e-8 in
#' manifest units).
#' The values are held as literals, so the function does not need
#' `jsonlite`.
#'
#' All values are *calibration* output (groups A to E: deterministic) or
#' *simulation* output (group F: path seeds 2027 to 2226; the two
#' conditional `h3` rows depend on a regression coefficient estimated by the
#' replication script on its simulated data). They are the "calibration
#' scenario of November 2026, simulation", not estimates
#' from data. Group A is the linear Cournot teaching benchmark.
#'
#' The rows `h3_period_fe` and `h3_period_hpj` reproduce a name-shadowing
#' bug of the replication script: its `cyc()` uses the true
#' `phi = 0.31` and `psi = 0.18` with the estimated `lambda`. They are
#' reproduced conditionally on the manifest's `h3_lam` and `h3_lam_hpj`;
#' with all three estimates the periods are 11.5019653325163 and
#' 11.6461758493733.
#'
#' @param which `"all"` (47 rows), `"deterministic"` (35) or `"paths"`
#'   (12).
#' @return A data frame with columns `key`, `value`, `text`, `group`,
#'   `call`, `deterministic`, `label` and `note`.
#' @family ge
#' @examples
#' tr <- ge_truth()
#' table(tr$group)
#' tr[tr$key %in% c("ge_lerner0", "ge_HHI0", "ge_dwlc0", "ge_cum_tot"),
#'    c("key", "value", "label")]
#' @export
ge_truth <- function(which = c("all", "deterministic", "paths")) {
  which <- match.arg(which)
  key <- c("lin_P", "lin_Q", "lin_q", "lin_L4", "lin_L5", "lin_L10",
           "lin_eps", "lin_DWL", "lin_WFB", "lin_DWLshare", "lin_profit",
           "lin_DWLshare_N5", "lin_DWLshare_N10", "eps_T", "recal_a",
           "recal_c", "recal_L", "recal_DWLshare",
           "dw_scar_10pct", "dw_scar_10pct_share", "psi_10pct",
           "prop3_implied_elast",
           "h3_true_mod", "h3_true_re", "h3_true_im", "h3_true_period",
           "h3_mod_true2", "h3_period_true2", "h3_period_fe", "h3_period_hpj",
           "ge_L_anthropic", "ge_L_google",
           "ge_HHI0", "ge_lerner0", "ge_dwlc0",
           "ge_paths", "ge_dwlk_peak", "ge_dwlk_peak_year", "ge_tot_peak",
           "ge_cum_c", "ge_cum_k", "ge_cum_tot", "ge_cum_tot_lo",
           "ge_cum_tot_hi", "ge_prem_peak", "ge_prem_peak_year",
           "ge_token_growth")
  value <- c(1.4, 9, 2.25, 0.642857142857143, 0.6, 0.45, -0.388888888888889,
             1.0125, 25.3125, 4, 2.025, 2.77777777777778, 0.826446280991735,
             1.72413793103448, 2.212, 1.197, 0.145, 4,
             0.972, 3.84, 0.36, 2.57142857142857,
             0.870631954387157, 0.745, 0.450527468640925, 11.5522294650276,
             0.870631954387157, 11.5522294650276, 11.5043372755487,
             11.5748020060301,
             0.449266666666667, 0.362933333333333,
             0.319799999908384, 0.376417333644883, 12.2053201718946,
             200, 9.72612999506215, 2029, 21.9314501669568,
             12.2053201718946, 3.82245904511063, 16.0277792170052,
             14.8185954179584, 17.4269625399141, 0.272336430772219, 2029,
             866.534418149626)
  text <- c("1.40", "9.00", "2.250", "0.643", "0.600", "0.450", "-0.389",
            "1.0125", "25.3125", "4.0", "2.025", "2.78", "0.83", "1.724",
            "2.212", "1.197", "0.145", "4.0",
            "0.9720", "3.84", "0.360", "2.571",
            "0.871", "0.745", "0.451", "11.6", "0.871", "11.6", "11.5", "11.6",
            "0.449", "0.363",
            "0.320", "0.376", "12.2",
            "200", "9.7", "2029", "21.9", "12.2", "3.8", "16.0", "14.8", "17.4",
            "0.272", "2029", "867")
  group <- rep(c("A", "B", "C", "D", "E", "F"), c(18, 4, 8, 2, 3, 12))
  cour <- "mkt_cournot(5, 0.4, 0.5, 1:10)"
  recal <- paste0("eps <- 1/(1 - 0.42); ca <- (4*eps - 1)/(4*(1 + eps)); ",
                  "d0 <- 1.40*5/(1 + 4*ca); mkt_cournot(d0, 0.4, ca*d0, 4)")
  scar <- paste0("cap_scarcity(\"linear\", shortfall = 0.10, d0 = 5, ",
                 "d1 = 0.4, c = 0.5, N = 4)")
  cyc <- "ge_cycle(0.05, 0.54, 0.5*1*(0.31 + 0.18), 1)"
  smc <- "summary(ge_mc(R = 200, seed = 2026))"
  call <- c(
    paste0(cour, "$P[4]"), paste0(cour, "$T[4]"), paste0(cour, "$T_i[4]"),
    paste0(cour, "$L[4]"), paste0(cour, "$L[5]"), paste0(cour, "$L[10]"),
    paste0("-", cour, "$epsilon[4]"), paste0(cour, "$DWL[4]"),
    paste0(cour, "$W_FB[4]"), paste0("100*", cour, "$DWL_share[4]"),
    paste0(cour, "$profit_i[4]"), paste0("100*", cour, "$DWL_share[5]"),
    paste0("100*", cour, "$DWL_share[10]"), "ge_calibrate()$epsilon",
    paste0(recal, "; d0"), paste0(recal, "; ca*d0"), paste0(recal, "$L"),
    paste0("100*{", recal, "}$DWL_share"),
    paste0(scar, "$dW"), paste0("100*", scar, "$dW_share"),
    paste0(scar, "$Psi"), paste0(scar, "$inv_elasticity"),
    paste0(cyc, "$modulus"), paste0("Re(", cyc, "$roots[1])"),
    paste0("abs(Im(", cyc, "$roots[1]))"), paste0(cyc, "$period"),
    paste0(cyc, "$modulus"), paste0(cyc, "$period"),
    "ge_cycle(0.05, h3_lam, 0.245, 1)$period (h3_lam = 0.504027028762188 from the manifest)",
    "ge_cycle(0.05, h3_lam_hpj, 0.245, 1)$period (h3_lam_hpj = 0.553705333272119 from the manifest)",
    "ge_calibrate()$L0[1]", "ge_calibrate()$L0[3]",
    "ge_path(seed = s)$macro$HHI[1]", "ge_path(seed = s)$macro$lerner_avg[1]",
    "with(ge_path(seed = s)$macro[1, ], 100*DWL_cournot/W_FB)",
    paste0(smc, "$", c("paths", "dwlk_peak", "dwlk_peak_year", "tot_peak",
                       "cum_c", "cum_k", "cum_tot", "cum_tot_lo",
                       "cum_tot_hi", "prem_peak", "prem_peak_year",
                       "token_growth")))
  note <- rep(NA_character_, 47)
  h3 <- key %in% c("h3_period_fe", "h3_period_hpj")
  note[h3] <- paste0("reproduces a bug of the original script; with all three ",
                     "estimates the periods are 11.5019653325163 and ",
                     "11.6461758493733")
  note[key == "ge_dwlc0"] <- paste0("contains a solver error of the original script; exact ",
                                    "value 12.2053201469998")
  label <- ifelse(group == "F" | h3, "simulation", "calibration")
  out <- data.frame(key = key, value = value, text = text, group = group,
                    call = call, deterministic = group != "F", label = label,
                    note = note, stringsAsFactors = FALSE)
  if (which == "deterministic") out <- out[out$deterministic, ]
  if (which == "paths") out <- out[!out$deterministic, ]
  rownames(out) <- NULL
  out
}

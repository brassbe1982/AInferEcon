#' AInferEcon: AI Inference Economics
#'
#' Models and estimators for the economics of AI inference tokens. Functions
#' are grouped by layer prefix:
#'
#' * `ie_`  core: notation, registries, data paths.
#' * `tok_` token tariffs and nonlinear pricing.
#' * `idx_` quality-adjusted token price indices.
#' * `tpf_` token production with test-time compute.
#' * `agt_` agent task economics and batching efficiency.
#' * `dem_` copula two-part models of token demand.
#' * `reb_` rebound (Jevons) elasticities and decompositions.
#' * `mkt_` market structure: oligopoly with an open-weight fringe.
#' * `cap_` compute capacity, scarcity and latency.
#' * `ge_`  general equilibrium of the token economy.
#' * `gro_` token-augmented growth.
#'
#' Symbols used across the package, the monograph and the papers are listed
#' by [ie_notation()].
#'
#' @keywords internal
#' @importFrom stats coef logLik nobs predict vcov
"_PACKAGE"

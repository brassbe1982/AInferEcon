# gro_ layer, research agents: the ideas equation and the compute thresholds
# that the corrected model supports (construct C9 "Ideas").
# Specification: 02_Monograph/specs/GRO_v1.0.md, 4.3 and 4.7 (P-R9); test
# points TP-R04 and TP-R16. Internal helpers are in gro_growth.R.
# Every number in the examples is a test value of the spec [cal], not data.

## ---- gro_ideas ------------------------------------------------------------------

#' Idea production with research hours and agent compute
#'
#' Static evaluation of the ideas equation of the tokens-as-technology growth
#' model with a research-productivity constant:
#' `Zdot = A_Z Z^varsigma R_Z^nu_A`, `R_Z = H_Z + zeta K_cZ`, where research
#' hours and agent compute are perfect substitutes (an assumption) and `zeta`
#' converts agent compute into hour equivalents. Returns the flow `Zdot`, the
#' growth rate `g_Z = Zdot/Z`, the agent share `s_A = zeta K_cZ/R_Z` and the
#' elasticities of `Zdot`: `e_H = nu_A (1 - s_A)` with respect to research
#' hours, `e_K = nu_A s_A` with respect to agent compute and `e_Z = varsigma`
#' with respect to knowledge. Since `e_H > 0` at every finite `K_cZ`, idea
#' production never stops depending on researchers at finite compute.
#'
#' With `growth`, the asymptotic growth of the research input is
#' `g_R_inf = max(g_H if H_Z > 0, g_zeta + g_KcZ if zeta K_cZ > 0)`, and
#' `g_Z_inf = nu_tilde max(g_R_inf, 0)` with `nu_tilde = nu_A/(1 - varsigma)`.
#' When `g_R_inf <= 0`, `g_Z` tends to 0 (`Zdot > 0` always).
#'
#' Units: `Zdot` and `g_Z` depend on the units of `H_Z` and
#' `zeta K_cZ` through `A_Z` (measuring the research input in units u times
#' smaller is the same economy only with `A_Z` multiplied by `u^(-nu_A)`);
#' rescaling `Z` by c is equivalent, in this equation, to multiplying `A_Z` by
#' `c^(1 - varsigma)`. Shares, elasticities and `g_Z_inf` are unit-free.
#' Report `Zdot` and `g_Z` with the normalisation and the value of `A_Z`.
#'
#' @param Z Knowledge, `> 0`.
#' @param H_Z Research hours, `>= 0`.
#' @param K_cZ Compute capital used by research agents, `>= 0`. `Z`, `H_Z`
#'   and `K_cZ` are recycled to a common length; `R_Z` must be `> 0`.
#' @param par Named list with `zeta` (`>= 0`), `varsigma` (`< 1`),
#'   `nu_A` (`> 0`) and `A_Z` (default 1); other `gro_` parameters are
#'   allowed and ignored.
#' @param growth `NULL` or a list with `g_H`, `g_KcZ` and `g_zeta` (growth
#'   rates per year; a missing entry is 0).
#' @return An object of class `gro_ideas`: a list with `Zdot`, `g_Z`, `R_Z`,
#'   `s_A`, `e_H`, `e_K`, `e_Z` and, with `growth`, `g_R_inf` and `g_Z_inf`.
#' @family gro
#' @examples
#' ## Test values (calibration): Zdot 0.933032991537, s_A 0.2, g_Z_inf 0.04
#' gro_ideas(Z = 2, H_Z = 0.1, K_cZ = 0.05,
#'           par = list(zeta = 0.5, varsigma = 0.5, nu_A = 0.2),
#'           growth = list(g_H = 0.01, g_KcZ = 0.10, g_zeta = 0))
#' @export
gro_ideas <- function(Z, H_Z, K_cZ, par, growth = NULL) {
  p <- .gro_par(par, need = c("zeta", "varsigma", "nu_A"))
  .gro_level(Z, "Z")
  .gro_level(H_Z, "H_Z", zero_ok = TRUE)
  .gro_level(K_cZ, "K_cZ", zero_ok = TRUE)
  n <- max(length(Z), length(H_Z), length(K_cZ))
  Z <- rep_len(Z, n); H_Z <- rep_len(H_Z, n); K_cZ <- rep_len(K_cZ, n)
  R <- H_Z + p$zeta * K_cZ
  if (any(R <= 0)) .gro_stop("no research input: R_Z = H_Z + zeta K_cZ = 0.")
  sA <- p$zeta * K_cZ / R
  Zdot <- exp(log(p$A_Z) + p$varsigma * log(Z) + p$nu_A * log(R))
  out <- list(Zdot = Zdot, g_Z = Zdot / Z, R_Z = R, s_A = sA,
              e_H = p$nu_A * (1 - sA), e_K = p$nu_A * sA, e_Z = p$varsigma)
  if (!is.null(growth)) {
    g <- .gro_growth_list(growth)
    gR <- rep(-Inf, n)
    gR[H_Z > 0] <- pmax(gR[H_Z > 0], g$g_H)
    ag <- p$zeta * K_cZ > 0
    gR[ag] <- pmax(gR[ag], g$g_zeta + g$g_KcZ)
    out$g_R_inf <- gR
    out$g_Z_inf <- p$nu_t * pmax(gR, 0)
  }
  out$A_Z <- p$A_Z
  structure(out, class = c("gro_ideas", "list"))
}

.gro_growth_list <- function(growth) {
  if (!is.list(growth) || (length(growth) > 0L && is.null(names(growth)))) {
    .gro_stop("'growth' must be NULL or a named list with g_H, g_KcZ and g_zeta.")
  }
  bad <- setdiff(names(growth), c("g_H", "g_KcZ", "g_zeta"))
  if (length(bad)) {
    .gro_stop("Unknown name(s) in 'growth': ", paste(bad, collapse = ", "), ".")
  }
  g <- utils::modifyList(list(g_H = 0, g_KcZ = 0, g_zeta = 0), growth)
  for (nm in names(g)) {
    if (!.gro_is_scalar(g[[nm]]) || !is.finite(g[[nm]])) {
      .gro_stop("'growth$", nm, "' must be a finite number.")
    }
  }
  g
}

#' @rdname gro_ideas
#' @param x An object of class `gro_ideas`.
#' @param ... Ignored.
#' @export
print.gro_ideas <- function(x, ...) .ie_wrap_print(x, function() {
  f <- function(v) paste(format(v, digits = 6), collapse = " ")
  cat("Idea production (gro_ideas), A_Z =", format(x$A_Z), "\n")
  cat("  Zdot:", f(x$Zdot), "  g_Z:", f(x$g_Z), "  R_Z:", f(x$R_Z), "\n")
  cat("  agent share s_A:", f(x$s_A), "\n")
  cat("  elasticities of Zdot: hours", f(x$e_H), ", agent compute", f(x$e_K),
      ", knowledge", f(x$e_Z), "\n")
  if (!is.null(x$g_Z_inf)) {
    cat("  asymptotic: g_R_inf", f(x$g_R_inf), ", g_Z_inf", f(x$g_Z_inf), "\n")
  }
  cat("  Zdot and g_Z depend on the units of the research input through A_Z.\n")
  invisible(x)
})

## ---- gro_compute_threshold ---------------------------------------------------

#' Compute thresholds supported by the corrected ideas equation
#'
#' Replaces "the compute level at which ideas stop depending on researchers",
#' which does not exist when hours and agent compute are perfect substitutes,
#' by the thresholds that the model supports, all in
#' closed form:
#'
#' * `K_cZ_share = share/(1 - share) H_Z/zeta`: agent compute at which agents
#'   supply the fraction `share` of the effective research input;
#' * `s_A` and `elast_H = nu_A (1 - s_A)` at the given `K_cZ`: the agent share
#'   and the elasticity of `Zdot` with respect to research hours (`> 0` at
#'   every finite `K_cZ`);
#' * `K_cZ_elast = H_Z (nu_A/tol_elast - 1)/zeta`: agent compute at which that
#'   elasticity falls to `tol_elast`;
#' * `tau_cross = (log(share/(1 - share)) - log(zeta K_cZ/H_Z))/(g_zeta + g_KcZ - g_H)`:
#'   the date at which the agent share reaches `share` (`Inf` if the
#'   denominator is `<= 0`; negative if already passed). It is a date computed
#'   from levels: it depends on the calibrated `zeta` and is reported with the
#'   normalisation of the research inputs;
#' * `nu_A_star = (1 - varsigma)(1 - abar_K_inf)`, `Theta` and `LS_inf`: the
#'   explosion threshold on `nu_A` in the capital regime; in the
#'   exogenous regime, which has no feedback from output to research, they are
#'   `Inf`, `NA` and `NA`. `nu_A > 1` is neither necessary nor sufficient for
#'   explosive growth;
#' * `cost_ratio = zeta w/uc_c` and `priced_out = uc_c/zeta < w`: the cost
#'   corner, a static diagnostic (a cost-minimising lab hires no researchers
#'   when an effective research hour from compute costs less than the wage);
#'   the dynamics keep fixed research shares (assumption);
#' * `status`: the [gro_bgp()] status when `par` is complete, else `NA`.
#'
#' The default `tokens = "capital"` differs from the other `gro_` functions on
#' purpose: `nu_A_star`, `Theta` and `LS_inf` exist only when tokens come from
#' accumulated compute.
#'
#' @param par Named list of `gro_` parameters (see [gro_bgp()]); needs
#'   `zeta`, `varsigma` and `nu_A`, and `alpha_K` and `a` for the threshold.
#' @param H_Z Research hours, `> 0`.
#' @param K_cZ `NULL` or agent compute, `>= 0`.
#' @param share Target agent share, in (0, 1). Default 0.5.
#' @param tol_elast `NULL` or a target elasticity in (0, `nu_A`).
#' @param growth `NULL` or a list with `g_H`, `g_KcZ` and `g_zeta` (needs
#'   `K_cZ`).
#' @param tokens `"capital"` (default) or `"exogenous"`.
#' @param w,uc_c `NULL`, or the wage and the user cost of compute capital per
#'   unit per year in output units (`> 0`). Both or neither.
#' @return An object of class `gro_threshold`: a list with `K_cZ_share`,
#'   `s_A`, `elast_H`, `K_cZ_elast`, `tau_cross`, `LS_inf`, `nu_A_star`,
#'   `Theta`, `status`, `cost_ratio` and `priced_out` (`NA` where an input is
#'   missing).
#' @family gro
#' @examples
#' BC <- list(alpha_K = 0.33, a = 0.30, s_K = 0.20, delta_K = 0.05, g_H = 0.01,
#'            g_E = 0.02, g_chi = 0.05, s_c = 0.10, s_Z = 0.20, chi_u = 1,
#'            zeta = 0.5, varsigma = 0.5, nu_A = 0.1)
#' ## Test values (calibration): nu_A_star 0.2345, tau_cross 23.1049060187
#' gro_compute_threshold(BC, H_Z = 0.1, K_cZ = 0.05, tol_elast = 0.01,
#'                       growth = list(g_H = 0.01, g_KcZ = 0.07, g_zeta = 0),
#'                       w = 2, uc_c = 0.8)
#' @export
gro_compute_threshold <- function(par, H_Z, K_cZ = NULL, share = 0.5,
                                  tol_elast = NULL, growth = NULL,
                                  tokens = c("capital", "exogenous"), w = NULL,
                                  uc_c = NULL) {
  tokens <- match.arg(tokens)
  p <- .gro_par(par, need = c("alpha_K", "a", "zeta", "varsigma", "nu_A"))
  .gro_level(H_Z, "H_Z")
  if (!.gro_is_scalar(share) || !(share > 0 && share < 1)) {
    .gro_stop("'share' must be a number in (0, 1).")
  }
  if (!is.null(K_cZ)) .gro_level(K_cZ, "K_cZ", zero_ok = TRUE)
  if (!is.null(tol_elast) && (!.gro_is_scalar(tol_elast) ||
                              !(tol_elast > 0 && tol_elast < p$nu_A))) {
    .gro_stop("'tol_elast' must be a number in (0, nu_A).")
  }
  if (xor(is.null(w), is.null(uc_c))) .gro_stop("Give both 'w' and 'uc_c', or neither.")
  if (!is.null(w)) { .gro_level(w, "w"); .gro_level(uc_c, "uc_c") }
  if (!is.null(growth) && is.null(K_cZ)) .gro_stop("'growth' needs 'K_cZ'.")
  na <- NA_real_
  out <- list(K_cZ_share = share / (1 - share) * H_Z / p$zeta, s_A = na,
              elast_H = na, K_cZ_elast = na, tau_cross = na)
  if (!is.null(K_cZ)) {
    sA <- p$zeta * K_cZ / (H_Z + p$zeta * K_cZ)
    out$s_A <- sA
    out$elast_H <- p$nu_A * (1 - sA)
  }
  if (!is.null(tol_elast)) out$K_cZ_elast <- H_Z * (p$nu_A / tol_elast - 1) / p$zeta
  if (!is.null(growth)) {
    g <- .gro_growth_list(growth)
    gap <- g$g_zeta + g$g_KcZ - g$g_H
    out$tau_cross <- if (gap > 0) {
      (log(share / (1 - share)) - log(p$zeta * K_cZ / H_Z)) / gap
    } else Inf
  }
  if (tokens == "capital") {
    abar <- .gro_abar_inf(p, TRUE)
    out$LS_inf <- 1 - abar
    out$nu_A_star <- (1 - p$varsigma) * (1 - abar)
    out$Theta <- p$nu_t / (1 - abar)
  } else {
    out$LS_inf <- na
    out$nu_A_star <- Inf
    out$Theta <- na
  }
  out$status <- tryCatch(suppressWarnings(gro_bgp(par, tokens, ideas = TRUE)$status),
                         error = function(e) NA_character_)
  out$cost_ratio <- if (is.null(w)) na else p$zeta * w / uc_c
  out$priced_out <- if (is.null(w)) NA else uc_c / p$zeta < w
  structure(out, class = c("gro_threshold", "list"))
}

#' @rdname gro_compute_threshold
#' @param x An object of class `gro_threshold`.
#' @param ... Ignored.
#' @export
print.gro_threshold <- function(x, ...) .ie_wrap_print(x, function() {
  f <- function(v) paste(format(v, digits = 8), collapse = " ")
  cat("Compute thresholds (gro_compute_threshold)\n")
  cat("  agent compute for the target share:", f(x$K_cZ_share), "\n")
  if (!all(is.na(x$s_A))) {
    cat("  at K_cZ: s_A", f(x$s_A), ", elasticity w.r.t. research hours", f(x$elast_H), "\n")
  }
  if (!all(is.na(x$K_cZ_elast))) cat("  K_cZ_elast:", f(x$K_cZ_elast), "\n")
  if (!all(is.na(x$tau_cross))) {
    cat("  tau_cross:", f(x$tau_cross), "years (a date: it depends on the levels and their units)\n")
  }
  cat("  explosion threshold nu_A_star:", f(x$nu_A_star), " Theta:", f(x$Theta),
      " LS_inf:", f(x$LS_inf), "\n")
  if (!is.na(x$status)) cat("  gro_bgp status:", x$status, "\n")
  if (!is.na(x$cost_ratio)) {
    cat("  cost corner: cost_ratio", f(x$cost_ratio), ", priced_out", x$priced_out,
        "(static diagnostic)\n")
  }
  invisible(x)
})

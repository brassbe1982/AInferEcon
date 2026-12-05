#' Notation used across AInferEcon
#'
#' Returns the single notation table shared by the package, the monograph and
#' the papers. It replaces the symbols that earlier versions used with
#' different meanings (for example `kappa`, `lambda`, `theta` and `phi`).
#'
#' @param layer Optional character vector of layer prefixes (for example
#'   `"tok"` or `c("dem", "reb")`) to keep. `NULL` returns every row.
#' @return A data frame with columns `symbol` (ASCII name used in code),
#'   `latex` (symbol used in manuscripts), `meaning`, `layer` and `replaces`
#'   (symbols in earlier versions that this entry supersedes).
#' @examples
#' head(ie_notation())
#' ie_notation("dem")
#' @export
ie_notation <- function(layer = NULL) {
  rows <- list(
    c("T", "T", "Billable tokens", "tok", "T, Q"),
    c("T_in", "T_{in}", "Fresh input tokens", "tok", ""),
    c("T_out", "T_{out}", "Output tokens (including reasoning tokens)", "tok", ""),
    c("T_cw", "T_{cw}", "Cache-write tokens", "tok", ""),
    c("T_cr", "T_{cr}", "Cache-read (hit) tokens", "tok", ""),
    c("p", "\\mathbf{p}", "Price vector per million tokens (in, out, cw, cr)", "tok", "scalar P"),
    c("P", "P", "Effective price per million tokens at a usage mix", "tok", "P"),
    c("q", "q", "Model capability index", "idx", "M"),
    c("E", "E", "Efficiency: successful tasks per 10^6 tokens on a fixed task set", "tpf", "E"),
    c("Y", "Y", "Output", "tpf", "S"),
    c("H", "H", "Human hours", "tpf", "H, C"),
    c("K", "K", "Physical capital", "gro", "K"),
    c("K_c", "K_c", "Compute capital (accelerators)", "cap", "K, C"),
    c("Z", "Z", "Knowledge stock", "gro", ""),
    c("alpha_T", "\\alpha_T", "Output elasticity of tokens", "tpf", "alpha, phi"),
    c("alpha_H", "\\alpha_H", "Output elasticity of human hours", "tpf", "beta, gamma"),
    c("sigma_HT", "\\sigma_{HT}", "Elasticity of substitution, human hours and tokens", "tpf", "sigma"),
    c("sigma_M", "\\sigma_M", "Elasticity of substitution across models", "mkt", "sigma"),
    c("sigma_u", "\\sigma_u", "Standard deviation of the intensity error", "dem", "sigma"),
    c("psi", "\\psi", "Return to test-time compute (logit per log thinking token)", "tpf", ""),
    c("epsilon", "\\varepsilon", "Own-price elasticity of token demand (positive number)", "reb", "eta_P, -1.72, -0.85"),
    c("epsilon_F", "\\varepsilon_F", "Supply elasticity of the open-weight fringe", "mkt", ""),
    c("xi", "\\xi", "Scope elasticity of token demand", "reb", "lambda"),
    c("eta_E", "\\eta_E", "Efficiency elasticity of tokens, epsilon + xi - 1", "reb", "eta_E"),
    c("b", "b", "Agent branching ratio (follow-on calls per call)", "agt", "lambda"),
    c("M_b", "M_b", "Agentic multiplier 1/(1 - b)", "agt", "mu"),
    c("h", "h", "50% horizon of a stated success curve, in hours", "agt", ""),
    c("omega_a", "\\omega_a", "Token burn per human-equivalent task-hour, in 10^6 tokens", "agt", ""),
    c("vartheta", "\\vartheta", "Local batching exponent d ln Pi / d ln D, a function of D", "agt", "theta"),
    c("D", "D", "Batch fan-out width", "agt", "D"),
    c("chi", "\\chi", "Tokens per accelerator-hour", "cap", "theta"),
    c("u", "u", "Capacity utilisation", "cap", ""),
    c("kappa", "\\kappa", "Conduct parameter in [0, 1]", "mkt", "kappa"),
    c("s_i", "s_i", "Revenue share of provider i", "mkt", ""),
    c("L_i", "L_i", "Lerner index of provider i", "mkt", ""),
    c("zeta", "\\zeta", "Effective research labour per unit of agent compute", "gro", "kappa"),
    c("delta", "\\delta", "Depreciation rate", "ge", "delta"),
    c("L_b", "L_b", "Build lag of compute investment (quarters)", "ge", ""),
    c("iota_Psi", "\\iota_\\Psi", "Investment response to the scarcity premium", "ge", "phi"),
    c("iota_pi", "\\iota_\\pi", "Investment response to profits", "ge", "psi"),
    c("rho_I", "\\rho_I", "Investment persistence", "ge", "lambda"),
    c("gamma", "\\gamma", "Participation coefficients", "dem", "alpha"),
    c("beta", "\\beta", "Intensity coefficients", "dem", "beta"),
    c("theta", "\\theta", "Copula parameter", "dem", "rho"),
    c("tau_K", "\\tau_K", "Kendall's tau implied by the copula", "dem", ""),
    c("rho", "\\rho", "Gaussian copula correlation", "dem", "rho"),
    c("nu_A", "\\nu_A", "Returns exponent of the research input R_Z = H_Z + zeta K_cZ in idea production", "gro", "gamma"),
    c("varsigma", "\\varsigma", "Knowledge spillover exponent", "gro", "phi"),
    # TOK v1.0, section 9 (frozen at G1/G2, 3 Dec 2026)
    c("m_tier", "m_{tier}", "Price multiplier for the service tier (batch, fast, priority)", "tok", ""),
    c("m_reg", "m_{reg}", "Price multiplier for the data region", "tok", ""),
    c("m_tok", "m_{tok}", "Tokenizer drift: tokens per reference token; m = m_tier * m_reg * m_tok", "tok", ""),
    c("T_pr", "T_{pr}", "Prompt tokens of a request, T_in + T_cw + T_cr", "tok", ""),
    c("T_pr_bar", "\\bar T_{pr}", "Largest prompt size charged at base prices", "tok", ""),
    c("m_long", "m_{long}", "Price factor for a request whose prompt exceeds the long-prompt threshold", "tok", ""),
    c("P_tok", "P^{tok}", "Effective price per million tokens excluding fees", "tok", ""),
    c("hit", "\\mathrm{hit}", "Share of uses of a prefix that are cache reads", "tok", ""),
    c("hit_star", "\\mathrm{hit}^{*}", "Break-even cache-read share", "tok", ""),
    c("ttl", "\\mathrm{ttl}", "Cache lifetime (minutes)", "tok", ""),
    c("mgap", "\\mathrm{mgap}", "Mean gap between uses of a prefix (minutes)", "tok", ""),
    c("T_lo", "T^{lo}", "Lower bound of usage at which a subscription beats pay-per-token", "tok", ""),
    c("T_hi", "T^{hi}", "Upper bound of usage at which a subscription beats pay-per-token", "tok", ""),
    c("V", "V(\\cdot)", "Buyer's gross value of tokens (USD)", "tok", ""),
    c("T_sat", "T^{sat}", "Tokens demanded at a zero marginal price", "tok", ""),
    c("p_max", "p^{max}", "Choke price of linear token demand (tok_menu)", "tok", ""),
    # IDX v1.0, section 9 (frozen at G1/G2, 3 Dec 2026)
    c("J_tau", "\\mathcal{J}_\\tau", "Set of models sold in period tau", "idx", ""),
    c("yr", "\\mathrm{yr}_\\tau", "Calendar time of period tau, in years", "idx", ""),
    c("s_jtau", "s_{j\\tau}", "Expenditure share of model j among matched models", "idx", ""),
    c("G_l", "G_l", "Coefficients of the hedonic function G(q)", "idx", ""),
    c("IF_jtau", "\\mathrm{IF}_{j\\tau}", "Influence value of model j for the log index in period tau", "idx", "psi"),
    c("infl_link", "\\mathrm{IF}^{link}_{j\\tau}", "Influence value of model j for a link of the chained index", "idx", "psi"),
    c("infl_slope","\\mathrm{IF}^{slope}_{j}", "Influence value of model j for the slope of the trend variant", "idx", ""),
    c("X_G", "X_G(q)", "Matrix of the terms of G, without intercept (code gmat)", "idx", "B(q), W(q)"),
    c("dum_tau", "\\mathrm{dum}_\\tau", "Indicator of period tau in the hedonic regression", "idx", "D_tau"),
    c("lev_tau", "\\mathrm{lev}_\\tau", "Log index used by idx_decline_rate", "idx", "ell_tau"),
    c("slope", "\\mathrm{slope}", "Fitted slope of the log index on yr", "idx", "b"),
    c("P_MM_J", "P^{MM,J}", "Matched-model index, Jevons variant", "idx", ""),
    c("P_MM_T", "P^{MM,T}", "Matched-model index, Tornqvist variant", "idx", ""),
    c("Bill_att", "\\mathrm{Bill}^{att}_{j\\tau}", "Bill per attempt of model j on the task set", "idx", ""),
    c("P_UV", "P^{UV}", "Unit value: spend per token over several models; not a price index", "idx", "blended"),
    c("P_S", "P^{S}", "Price per successful task at the model's own token mix, P/E", "idx", ""),
    c("g_inc", "g_{inc}", "Simulator: annual growth of an incumbent model's price", "idx", ""),
    c("g_vin", "g_{vin}", "Simulator: annual growth of quality-adjusted launch prices across vintages", "idx", ""),
    c("g_q", "g_q", "Simulator: annual change of launch capability", "idx", ""),
    c("vsh", "\\mathrm{vsh}", "Simulator: share of within-period capability variance due to vintage", "idx", ""),
    c("G_E", "G^{E}(\\cdot)", "Simulator: log efficiency as a function of capability", "idx", ""),
    c("pos", "\\mathrm{pos}", "Simulator: position of a model within its cohort", "idx", "k, tier"),
    c("n_pos", "n_{pos}", "Simulator: number of positions in a cohort", "idx", "n_tier"),
    c("rung", "\\mathrm{rung}", "Simulator: rung of the capability bar, qbar = q0 + step * rung", "idx", "B"),
    # MKT v1.0, section 1.2 (frozen at G1/G2, 2 Dec 2026)
    c("d0", "d_0", "Intercept of the linear inverse demand P = d0 - d1 T (teaching benchmark)", "mkt", "a"),
    c("d1", "d_1", "Slope of the linear inverse demand P = d0 - d1 T (teaching benchmark)", "mkt", "b"),
    c("P_i", "P_i", "Effective price of provider i", "mkt", ""),
    c("Q", "Q", "CES aggregate of provider tokens (quality-weighted index, not a token count)", "mkt", ""),
    c("P_ces", "P^{CES}", "CES price index, Q = B (P^CES)^(-epsilon)", "mkt", ""),
    c("eps_D", "\\varepsilon_D", "Elasticity of the strategic group's residual demand", "mkt", ""),
    c("Upsilon", "\\Upsilon(P)", "Excess function of the market simulator; its root is the period's price", "mkt", "h"),
    c("varpi", "\\varpi_i", "Demand weight of provider i in the CES aggregate", "mkt", "w"),
    c("s_F", "s_F", "Fringe share, 1 - s_D", "mkt", ""),
    c("s_D", "s_D", "Share of the dominant (strategic) group", "mkt", ""),
    c("s_tilde", "\\tilde s_i", "Conduct-adjusted share, s_i + kappa (s_D - s_i)", "mkt", ""),
    c("eps_i", "\\varepsilon_i", "Own-price elasticity of provider i's demand at given rival prices", "mkt", "eta"),
    c("B_F", "B_F", "Fringe supply shifter, T_F = B_F P^epsilon_F", "mkt", ""),
    c("Gamma", "\\Gamma", "Matrix of markup elasticities (pass-through)", "mkt", ""),
    c("sd_c", "\\sigma_c", "Simulator: s.d. of log cost shocks", "mkt", ""),
    c("sd_e", "\\sigma_e", "Simulator: s.d. of the margin measurement error", "mkt", ""),
    c("HHI", "\\mathrm{HHI}", "Herfindahl-Hirschman index (basis always stated: tokens or revenue)", "mkt", ""),
    c("W", "W", "Welfare", "mkt", ""),
    c("W_FB", "W_{FB}", "First-best welfare", "mkt", ""),
    c("DWL", "\\mathrm{DWL}", "Deadweight loss", "mkt", ""),
    c("CS", "\\mathrm{CS}", "Consumer surplus", "mkt", ""),
    c("PS", "\\mathrm{PS}", "Producer surplus", "mkt", ""),
    c("P_avg", "P^{avg}", "Revenue per token, sum of token-share-weighted provider prices", "mkt", "P bar"),
    c("wt_i", "\\mathrm{wt}_i", "Weight t_i^2 / sum_k t_k^2 in the revenue-basis HHI identity", "mkt", "omega_i"),
    # GE v1.0, section 1.2 (frozen at G1/G2, 2 Dec 2026)
    c("P_U", "P_i^U", "Unconstrained price of provider i", "cap", ""),
    c("P_K", "P_i^K", "Capacity-clearing price of provider i", "cap", ""),
    c("P_cap", "\\bar P_i", "Price cap of provider i", "cap", ""),
    c("u_target", "\\bar u", "Target utilisation of the investment rule", "cap", ""),
    c("ell0", "\\ell_0", "Delay per million tokens at zero utilisation, ell(u) = ell0 / (1 - u)", "cap", ""),
    c("J", "J", "Number of developers in the GE demand block", "ge", ""),
    c("lnA", "A_j", "Productivity of developer j (code stores ln A_j)", "ge", "A"),
    c("sd_A", "\\sigma_A", "S.d. of ln A_j", "ge", ""),
    c("e_chi", "e^{\\chi}", "Standard normal innovation of serving efficiency", "ge", ""),
    c("e_B", "e^{B}", "Standard normal innovation of demand", "ge", ""),
    c("e_I", "e^{I}", "Standard normal innovation of investment", "ge", ""),
    c("sd_chi", "\\sigma_\\chi", "S.d. of the efficiency innovation", "ge", ""),
    c("sd_B", "\\sigma_B", "S.d. of the demand innovation", "ge", ""),
    c("sd_I", "\\sigma_I", "S.d. of the investment innovation", "ge", ""),
    c("rho_B", "\\rho_B", "Persistence of the demand shock", "ge", ""),
    c("delta_g", "\\delta_g", "Weight of investment in the capital equation on a growing path, (g + delta)/(1 + g)", "ge", ""),
    c("delta_q", "\\delta_q", "Quarterly depreciation coefficient, first argument of ge_cycle(); delta/4", "ge", ""),
    c("omega", "\\omega", "Angular frequency of a root on the unit circle (investment cycle)", "ge", ""),
    c("Lambda_max", "\\Lambda^*(L_b)", "Largest loop gain compatible with a stable investment cycle", "ge", ""),
    c("calP", "\\mathcal{P}", "Sum of varpi_k P_k^(1 - sigma_M), so that P^CES = calP^(1/(1 - sigma_M))", "ge", ""),
    c("GS", "\\mathrm{GS}", "Gross surplus", "ge", ""),
    c("W_U", "W^{U}", "Welfare at the unconstrained equilibrium", "ge", ""),
    c("W_FBK", "W_{FBK}", "First-best welfare subject to the capacity limits", "ge", ""),
    c("dT", "\\Delta T", "Capacity shortfall in tokens below the Cournot output of the linear benchmark", "ge", "x"),
    # TPF v1.0, section 10 (frozen at G1/G2, 2 Dec 2026)
    c("T_S", "T^{S}", "Successful tasks delivered by T tokens, E T / 10^6 (effective tokens of C3)", "tpf", ""),
    c("eps_H", "\\varepsilon_H", "Supply elasticity of hours (0: hours fixed; Inf: hours elastic at a given wage)", "tpf", ""),
    c("alpha0", "\\alpha_T^{(0)}", "Token share at the normalisation point of the CES", "tpf", ""),
    c("H0", "H^{(0)}", "Hours at the normalisation point of the CES (geometric mean)", "tpf", ""),
    c("T_S0", "T^{S(0)}", "Effective tokens at the normalisation point of the CES (geometric mean)", "tpf", ""),
    c("T_star", "T_{th}^{*}", "Cost-minimising thinking budget", "tpf", ""),
    c("S_star", "S^{*}", "Success probability at the cost-minimising thinking budget", "tpf", ""),
    # Base symbols of constructs C3 and C4 used by TPF v1.0 and AGT v1.0 (concept v2.0, proposed table)
    c("A", "A", "Total factor productivity of the CES token production function", "tpf", ""),
    c("a", "a", "CES weight of effective tokens", "tpf", ""),
    c("r", "r", "CES exponent; sigma_HT = 1 / (1 - r)", "tpf", ""),
    c("eta", "\\eta", "Price elasticity of product demand (positive number)", "tpf", ""),
    c("w", "w", "Wage per human hour", "tpf", ""),
    c("P_Y", "P_Y", "Output price", "tpf", ""),
    c("S", "S(\\cdot)", "Success probability of a task or attempt", "agt", ""),
    c("T_th", "T_{th}", "Thinking (test-time compute) tokens per attempt", "tpf", ""),
    c("psi0", "\\psi_0", "Intercept of the thinking-budget logit", "tpf", ""),
    c("c0", "c_0", "Cost per attempt excluding thinking tokens", "tpf", ""),
    c("p_out", "p_{out}", "Price per output token (element of the price vector p)", "tpf", ""),
    c("t", "t", "Human-equivalent duration of a task (hours)", "agt", ""),
    c("t_star", "t^{*}", "Delegation frontier: longest task worth delegating", "agt", ""),
    c("mu_v", "\\mu_v", "Human verification time per agent attempt, as a share of task time", "agt", ""),
    c("T_0", "T_0", "Tokens of one stand-alone call", "agt", ""),
    c("o", "o", "Token overlap share of a batch", "agt", ""),
    c("Pi", "\\Pi", "Batching efficiency, T_raw / T_eff", "agt", ""),
    c("T_raw", "T_{raw}", "Tokens of separate calls for the subtasks of a batch", "agt", ""),
    c("T_eff", "T_{eff}", "Tokens of the batched call", "agt", ""),
    # AGT v1.0, section 10 (frozen at G1/G2, 2 Dec 2026)
    c("nu_W", "\\nu_W", "Shape of the Weibull success curve; 1 is the constant hazard", "agt", ""),
    c("nu_L", "\\nu_L", "Shape of the logistic success curve; minus the slope of logit S on ln t", "agt", ""),
    c("Sbar", "\\bar{S}", "Success ceiling of the constant-hazard curve with ceiling, in (1/2, 1]", "agt", ""),
    c("hc", "h_c", "Half-life of the hazard part of the ceiling curve, h / log2(2 Sbar)", "agt", ""),
    c("calS", "\\mathcal{S}(\\cdot)", "Standard success curve of the scale family, S(t) = calS(t/h), calS(1) = 1/2", "agt", ""),
    c("h80", "h_{80}", "Task duration at which the success probability is 0.8", "agt", ""),
    c("calR", "\\mathcal{R}", "Cost ratio w / (P omega_a + mu_v w); t* solves S(t*) = 1/calR (code: ratio)", "agt", ""),
    c("t1", "t_1", "Human duration of one subtask of a batch (hours)", "agt", ""),
    c("S1", "S_1", "Success probability of one subtask, S(t_1)", "agt", ""),
    c("D_target", "D^{tgt}", "Smallest batch width reaching a target efficiency", "agt", ""),
    c("D_opt", "D^{opt}", "Cost-minimising batch width", "agt", ""),
    c("D_be", "D^{be}", "Largest batch width at which batching pays", "agt", ""),
    c("D_max", "D^{max}", "Largest batch width that fits the context window", "agt", ""),
    c("T_win", "T^{win}", "Context window of one call (tokens)", "agt", ""),
    c("T_win_out", "T^{win}_{out}", "Output limit of one call (tokens)", "agt", ""),
    c("T_com", "T_{com}", "Tokens of a stand-alone call that are common context", "agt", ""),
    c("T_sub", "T_{sub}", "Tokens of a stand-alone call specific to the subtask", "agt", ""),
    c("o_c", "o_c", "Cost share of the common context in a stand-alone call", "agt", ""),
    c("Pi_cost", "\\Pi^{cost}", "Cost efficiency of a batch against separate calls without caching", "agt", ""),
    c("Pi_cache", "\\Pi^{cache}", "Cost efficiency of a batch against separate calls with a cached common prefix", "agt", ""),
    c("sigma_b2", "\\sigma_b^2", "Variance of the number of follow-on calls per call (code: var_off)", "agt", ""),
    c("n_max", "n^{max}", "Longest chain of calls that fits the context window", "agt", ""),
    c("g_h", "g_h", "Growth rate of the agent horizon", "agt", ""),
    c("DT_h", "\\mathrm{DT}_h", "Doubling time of the agent horizon, ln 2 / g_h", "agt", ""),
    c("depth", "\\mathrm{depth}", "Depth cap of the agent call tree", "agt", ""),
    c("carry", "\\mathrm{carry}", "Carry-forward rate of a chain's context", "agt", ""),
    # REB v1.0, section 1.1 (proposed symbols adopted at G1/G2)
    c("B", "B", "Demand shifter of token demand (users, income, the agentic multiplier M_b)", "reb", ""),
    c("P_MM", "P^{MM}", "Matched-model price index (C2)", "idx", ""),
    c("P_H", "P^{H}", "Hedonic price index (C2); refused as a price by the reb layer", "idx", ""),
    c("P_F", "P^{F}", "Frontier price index at fixed capability (C2); refused as a price by the reb layer", "idx", ""),
    c("beta_P", "\\beta_P", "Coefficient on ln P in the log-token (intensity) equation", "reb", ""),
    c("gamma_P", "\\gamma_P", "Coefficient on ln P in the participation equation", "dem", ""),
    c("g_x", "g_x", "Growth rate of a variable x (convention, e.g. g_P, g_E, g_B)", "reb", ""),
    c("P_tilde", "\\tilde P", "Full price: posted price plus the latency (congestion) cost (C8)", "cap", ""),
    c("Omega", "\\Omega", "Congestion term of the full price (C8)", "cap", ""),
    # REB v1.0, section 1.2 (frozen at G1/G2, 2 Dec 2026)
    c("mu_i", "\\mu_i", "Unit effect in ln B", "reb", ""),
    c("mu_tau", "\\mu_\\tau", "Period effect in ln B", "reb", ""),
    c("beta_E", "\\beta_E", "Coefficient on ln E in the log-token equation", "reb", ""),
    c("beta_1", "\\beta_1", "Coefficient on x in the shape regression", "reb", ""),
    c("beta_2", "\\beta_2", "Coefficient on x^2 in the shape regression", "reb", ""),
    c("x_l", "x_l", "Lower end of the range over which the shape is tested", "reb", ""),
    c("x_h", "x_h", "Upper end of the range over which the shape is tested", "reb", ""),
    c("x_star", "x^{*}", "Extremum of the quadratic, -beta_1 / (2 beta_2)", "reb", ""),
    c("x_c", "x_c", "Break point of the two-lines test", "reb", ""),
    c("tau_i0", "\\tau_i^{0}", "Adoption period of unit i; time since adoption is tau - tau_i0", "reb", ""),
    c("Spend", "\\mathrm{Spend}", "Sum over models of P_j T_j", "reb", ""),
    c("mix", "\\mathrm{mix}", "Mix index P^UV / P^MM", "reb", ""),
    c("arc", "\\mathrm{arc}", "Log arc elasticity, Delta ln T / (-Delta ln P^UV)", "reb", ""),
    c("B_Y", "B_Y", "Product-demand shifter, Y = B_Y P_Y^(-eta)", "reb", ""),
    c("P_list", "P^{list}", "Posted (list) price of the unit's provider (instrument)", "reb", ""),
    # GRO v1.0, section 9 (frozen at G1/G2, 2 Dec 2026), plus base symbols of construct C9
    c("alpha_K", "\\alpha_K", "Output elasticity of physical capital", "gro", ""),
    c("tau", "\\tau", "Time (years in the growth layer; the period index in idx)", "gro", ""),
    c("X", "X", "CES aggregate of hours and effective tokens, Y = A X (C3, C9)", "gro", ""),
    c("H_Z", "H_Z", "Research hours", "gro", ""),
    c("K_cZ", "K_{cZ}", "Compute capital used by research agents", "gro", ""),
    c("s_K", "s_K", "Investment rate: share of output invested in K", "gro", ""),
    c("delta_K", "\\delta_K", "Depreciation rate of K per year (GE's delta is the depreciation of compute capital)", "gro", "delta"),
    c("s_c", "s_c", "Share of K held as compute capital, K_c = s_c K", "gro", ""),
    c("s_Z", "s_Z", "Share of compute capital used by research agents, K_cZ = s_Z K_c", "gro", ""),
    c("chi_u", "\\chi u", "Tokens per unit of compute capital per year", "gro", ""),
    c("R_Z", "R_Z", "Effective research input, H_Z + zeta K_cZ", "gro", ""),
    c("s_A", "s_A", "Agent share of the effective research input, zeta K_cZ / R_Z", "gro", ""),
    c("nu_tilde", "\\tilde\\nu_A", "nu_A / (1 - varsigma)", "gro", ""),
    c("alpha_Kbar", "\\bar\\alpha_K", "Output elasticity of all accumulated capital", "gro", ""),
    c("abar_K_inf", "\\bar\\alpha_K^{\\infty}", "Asymptotic output elasticity of all accumulated capital", "gro", ""),
    c("Theta", "\\Theta", "Explosion index nu_tilde / (1 - abar_K_inf); BGP iff Theta < 1", "gro", ""),
    c("LS", "\\mathrm{LS}", "Labour share, (1 - alpha_K) alpha_H", "gro", ""),
    c("LS_inf", "\\mathrm{LS}_\\infty", "Asymptotic labour share", "gro", ""),
    c("KY", "K/Y", "Capital-output ratio", "gro", ""),
    c("tph", "\\mathrm{tph}", "Effective tokens per hour, E T / H", "gro", ""),
    c("g_YH", "g_{Y/H}", "Growth rate of output per hour, g_Y - g_H", "gro", ""),
    c("dg", "\\mathrm{dg}^{*}", "delta_K + g_Y on the asymptotic BGP (KY* = s_K / dg*)", "gro", ""),
    c("drv", "\\mathrm{drv}", "Exogenous drivers of growth in the capital regime", "gro", ""),
    c("drv0", "\\mathrm{drv}_0", "drv without the agent-effectiveness term", "gro", ""),
    c("conv", "\\mathrm{conv}", "Asymptotic convergence rate, min(conv_ev, rmix) with both research inputs", "gro", ""),
    c("hl", "\\mathrm{hl}", "Half-life of convergence, ln 2 / conv", "gro", ""),
    c("conv_ev", "\\mathrm{conv}_{ev}", "Minus the largest eigenvalue of the one-input linearisation", "gro", ""),
    c("rmix", "\\mathrm{rmix}", "Decay rate of the minority research input's share", "gro", ""),
    c("ev", "\\mathrm{ev}", "Eigenvalues of the linearised growth system", "gro", ""),
    c("Jac", "\\mathrm{Jac}", "Jacobian of the linearised growth system", "gro", ""),
    c("ray", "\\mathrm{ray}", "Ratio g_Z / g_K in the reduced system of P-R6", "gro", ""),
    c("ray_star", "\\mathrm{ray}^{*}", "Limit of ray, (nu_A + 1 - alpha_Kbar) / (2 - varsigma)", "gro", ""),
    c("tau_star", "\\tau^{*}", "Blow-up date of a Type II path", "gro", ""),
    c("tau_s", "\\tau_s", "Time scale of the polynomial path for Theta < 1", "gro", ""),
    c("A_K", "A_K", "Productivity of capital in the AK limit", "gro", ""),
    c("A_Y", "A_Y", "Productivity term in Y = A_Y K^alpha_Kbar", "gro", ""),
    c("A_Z", "A_Z", "Research productivity constant in the ideas equation (normalised to 1)", "gro", ""),
    c("tgap", "\\mathrm{tgap}", "Token Divide: log gap in E T / H", "gro", ""),
    c("cgap", "\\mathrm{cgap}", "Token Divide: log gap in E chi u", "gro", ""),
    c("ygap", "\\mathrm{ygap}", "Token Divide: log gap in Y / H", "gro", ""),
    c("lag", "\\mathrm{lag}", "Token Divide: access lag in years", "gro", ""),
    c("uc_c", "\\mathrm{uc}_c", "User cost of compute capital per unit per year, in output units", "gro", "")
  )
  out <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  names(out) <- c("symbol", "latex", "meaning", "layer", "replaces")
  if (!is.null(layer)) {
    if (!is.character(layer)) stop("'layer' must be a character vector or NULL.")
    out <- out[out$layer %in% layer, , drop = FALSE]
    rownames(out) <- NULL
  }
  out
}

#' Locate local data that the package does not ship
#'
#' Some inputs cannot be redistributed with the package (see
#' `inst/COPYRIGHTS`): third-party files kept as fetch-only and the
#' replication data of Demirer, Fradkin and Tadelis (2026), which is read from
#' a folder the user downloads with their own openICPSR account.
#' `ie_data_path()` returns the folder set in the environment variable
#' `AINFERECON_DATA_DIR`, and `ie_demirer_path()` the folder set in
#' `AINFERECON_DEMIRER_DIR`.
#'
#' @param ... Optional path components appended to the folder with
#'   [file.path()].
#' @param must_exist If `TRUE` (the default), stop with an informative message
#'   when the variable is unset or the path does not exist.
#' @return A character string: the path. With `must_exist = FALSE` and the
#'   variable unset, `NA_character_`.
#' @examples
#' ie_data_path(must_exist = FALSE)
#' ie_demirer_path(must_exist = FALSE)
#' @export
ie_data_path <- function(..., must_exist = TRUE) {
  .ie_env_path("AINFERECON_DATA_DIR", list(...), must_exist)
}

#' @rdname ie_data_path
#' @export
ie_demirer_path <- function(..., must_exist = TRUE) {
  .ie_env_path("AINFERECON_DEMIRER_DIR", list(...), must_exist)
}

.ie_env_path <- function(var, parts, must_exist) {
  if (!is.logical(must_exist) || length(must_exist) != 1L || is.na(must_exist)) {
    stop("'must_exist' must be TRUE or FALSE.", call. = FALSE)
  }
  root <- Sys.getenv(var, unset = "")
  if (!nzchar(root)) {
    if (must_exist) {
      stop(sprintf("Environment variable %s is not set. Set it to the folder that holds the data, e.g. Sys.setenv(%s = \"path/to/folder\").", var, var), call. = FALSE)
    }
    return(NA_character_)
  }
  path <- do.call(file.path, c(list(root), parts))
  if (must_exist && !file.exists(path)) {
    stop(sprintf("Path does not exist: %s (from %s).", path, var), call. = FALSE)
  }
  path
}

## ---- printing ---------------------------------------------------------------
## Every print method of the package writes its output through .ie_wrap_print(): the
## method's body runs inside `f`, its output is captured, and each line wider than
## getOption("width") is re-wrapped at word boundaries, keeping its indentation (continuation
## lines are indented two more spaces). Lines that look like table rows (two or more runs of
## two spaces after the indentation) are left as they are, so that columns stay aligned.
.ie_wrap_print <- function(x, f) {
  out <- utils::capture.output(f())
  w <- getOption("width", 80L)
  if (!is.numeric(w) || length(w) != 1L || is.na(w) || w < 20) w <- 80L
  for (ln in out) {
    if (nchar(ln, type = "width") <= w) {
      cat(ln, "\n", sep = "")
      next
    }
    ind <- nchar(ln) - nchar(sub("^ +", "", ln))
    body <- substring(ln, ind + 1L)
    if (lengths(regmatches(body, gregexpr("[^ ]  +[^ ]", body))) >= 2L &&
        !grepl(": |=", body)) {
      cat(ln, "\n", sep = "")
      next
    }
    if (ind > w %/% 2L) ind <- 0L
    cat(strwrap(body, width = w + 1L, indent = ind, exdent = ind + 2L), sep = "\n")
  }
  invisible(x)
}

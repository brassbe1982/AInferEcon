# Helper for test-reb.R, TP-REB-01 and the legacy parts of TP-REB-08, 14, 22, 23, 24 and 27 only.
# LEGACY (REB v1.0, section 11.3, decision 15): lines 24-143 of inference_economy_replication.R
# (Inference Economy draft), copied verbatim from 02_Monograph/audit/scripts_REB_spec/REB_legacy_ie.R
# into an environment so that their names do not reach the other test files. The data-generating
# process conflicts with construct C3 (section 11.4); every value it produces is a simulation output.
# Used only behind skip_on_cran() (100,000 rows).
reb_legacy <- local({
TRUE_PAR <- list(beta = 0.60, alpha = 0.30, gamma = 0.40,       # production
                 phi1 = 2.0, phi2 = -1.5,                       # Kuznets
                 etaP = -0.85, etaE = 1.10,                     # Jevons
                 thetaA = 0.80)
TRUE_PAR$Mstar  <- -TRUE_PAR$phi1 / (2 * TRUE_PAR$phi2)          # 0.667
TRUE_PAR$lambda <- TRUE_PAR$etaE + TRUE_PAR$etaP + 1             # 1.25

# ---------------------------------------------------------------------------
# 2. Data-generating process
# ---------------------------------------------------------------------------
simulate_panel <- function(n_dev = 10000, years = 10, kappa = 1.0, ell0 = 3,
                           cohort_prob = rep(0.25, 4), noise = 1,
                           het = TRUE, seed = 123) {
  set.seed(seed)
  N   <- n_dev * years
  id  <- rep(seq_len(n_dev), each = years)
  t   <- rep(seq_len(years), times = n_dev)
  P   <- TRUE_PAR
  # developer-level (time-invariant) characteristics
  cohort_i <- sample(1:4, n_dev, replace = TRUE, prob = cohort_prob)
  plat_i   <- sample(c("A", "B", "C"), n_dev, replace = TRUE, prob = c(.5, .3, .2))
  a_i      <- rnorm(n_dev, 0, 0.30)            # unobserved ability / demand
  exp0_i   <- runif(n_dev, 0.5, 6)             # experience at t = 1 (years)
  z_i      <- as.numeric(scale(log(exp0_i)))   # standardised baseline experience
  beta_i   <- if (het) P$beta - 0.03 * z_i else rep(P$beta, n_dev)
  etaE_i   <- if (het) P$etaE + 0.04 * z_i else rep(P$etaE, n_dev)
  # platform schedules
  disc  <- c(A = 1.00, B = 0.85, C = 0.70)     # list-price discount factor
  geff  <- c(A = 0.10, B = 0.08, C = 0.12)     # platform efficiency growth rate
  xi    <- matrix(rnorm(3 * years, 0, 0.10), 3, years,
                  dimnames = list(c("A", "B", "C"), NULL))  # platform-year price shocks
  # expand to panel
  cohort <- cohort_i[id]; plat <- plat_i[id]; a <- a_i[id]
  experience <- exp0_i[id] + (t - 1)
  lag   <- pmax(0, t - cohort)
  maturity <- plogis(kappa * (lag - ell0))                   # Eq. (7)
  agent_autonomy <- runif(N, 0, 1)
  ln_price_list <- log(0.02) - 0.15 * t + log(disc[plat]) + xi[cbind(match(plat, c("A", "B", "C")), t)]
  g_i     <- geff[plat_i] + rnorm(n_dev, 0, 0.02)   # developer-specific efficiency growth (model-tier mix)
  ln_eff  <- g_i[id] * t + rnorm(N, 0, 0.05)
  u <- rnorm(N, 0, 0.5 * noise)                              # token-demand shock
  # premium-tier self-selection: high-demand developers pay more per token
  ln_price <- ln_price_list + 0.02 * u + rnorm(N, 0, 0.10)
  ln_tokens <- -1.6 + a + P$phi1 * maturity + P$phi2 * maturity^2 +
    P$etaP * ln_price + etaE_i[id] * ln_eff + P$thetaA * agent_autonomy + u
  v <- rnorm(N, 0, 0.5 * noise)
  ln_output <- -0.5 + 0.5 * a + beta_i[id] * ln_tokens + P$alpha * log(experience) +
    P$gamma * agent_autonomy + v
  data.frame(developer_id = id, year = t, cohort, adoption_lag = lag, maturity,
             platform = plat, platform_discount = unname(disc[plat]),
             exp0 = exp0_i[id], experience, agent_autonomy,
             ln_price, ln_price_list, ln_eff, ln_tokens, ln_output,
             tokens = exp(ln_tokens), price_token = exp(ln_price),
             efficiency = exp(ln_eff), software_output = exp(ln_output))
}

# ---------------------------------------------------------------------------
# 3. Fast estimators for balanced panels (exactly equal to plm "within")
# ---------------------------------------------------------------------------
demean <- function(x, id, t, fe = c("twoway", "id", "time", "none")) {
  fe <- match.arg(fe)
  switch(fe,
         twoway = x - ave(x, id) - ave(x, t) + mean(x),
         id     = x - ave(x, id),
         time   = x - ave(x, t),
         none   = x)
}
cluster_vcov <- function(X, e, cl, bread) {
  G <- length(unique(cl)); N <- nrow(X); K <- ncol(X)
  S <- rowsum(X * e, cl)
  meat <- crossprod(S)
  (G / (G - 1)) * ((N - 1) / (N - K)) * bread %*% meat %*% bread
}
fit_ols <- function(d, y, x, fe = "twoway") {
  Y <- demean(d[[y]], d$developer_id, d$year, fe)
  X <- sapply(x, function(v) demean(d[[v]], d$developer_id, d$year, fe))
  if (fe == "none") X <- cbind(`(Intercept)` = 1, X)
  XtXi <- solve(crossprod(X)); b <- drop(XtXi %*% crossprod(X, Y))
  e <- drop(Y - X %*% b)
  V <- cluster_vcov(X, e, d$developer_id, XtXi)
  r2 <- 1 - sum(e^2) / sum((Y - mean(Y))^2)
  list(coef = b, se = sqrt(diag(V)), V = V, r2 = r2, n = length(Y))
}
fit_iv <- function(d, y, endog, exog, inst, fe = "twoway") {
  f <- function(v) demean(d[[v]], d$developer_id, d$year, fe)
  Y <- f(y); X <- cbind(sapply(c(endog, exog), f)); Z <- cbind(sapply(c(inst, exog), f))
  colnames(X) <- c(endog, exog); colnames(Z) <- c(inst, exog)
  if (fe == "none") { X <- cbind(`(Intercept)` = 1, X); Z <- cbind(`(Intercept)` = 1, Z) }
  ZtZi <- solve(crossprod(Z))
  Xh <- Z %*% (ZtZi %*% crossprod(Z, X))
  bread <- solve(crossprod(Xh))
  b <- drop(bread %*% crossprod(Xh, Y))
  e <- drop(Y - X %*% b)
  V <- cluster_vcov(Xh, e, d$developer_id, bread)
  # first stage, cluster-robust F on the excluded instrument
  fs_b <- drop(ZtZi %*% crossprod(Z, X[, endog]))
  fs_e <- drop(X[, endog] - Z %*% fs_b)
  fs_V <- cluster_vcov(Z, fs_e, d$developer_id, ZtZi)
  Fst  <- (fs_b[inst] / sqrt(fs_V[inst, inst]))^2
  r2 <- 1 - sum(e^2) / sum((Y - mean(Y))^2)
  list(coef = b, se = sqrt(diag(V)), V = V, r2 = r2, n = length(Y), F1 = Fst)
}
turning_point <- function(fit) {
  p1 <- fit$coef["maturity"]; p2 <- fit$coef["maturity2"]
  M  <- unname(-p1 / (2 * p2))
  g  <- c(-1 / (2 * p2), p1 / (2 * p2^2))
  se <- sqrt(drop(t(g) %*% fit$V[c("maturity", "maturity2"), c("maturity", "maturity2")] %*% g))
  c(M = M, se = se, lo = M - 1.96 * se, hi = M + 1.96 * se)
}
# Lind & Mehlum (2010) / Sasabuchi (1980) test for an inverted U on [lo, hi]
utest <- function(fit, lo, hi) {
  b <- fit$coef[c("maturity", "maturity2")]
  V <- fit$V[c("maturity", "maturity2"), c("maturity", "maturity2")]
  sl <- function(m) { g <- c(1, 2 * m); c(s = sum(g * b), se = sqrt(drop(t(g) %*% V %*% g))) }
  L <- sl(lo); H <- sl(hi)
  tL <- L["s"] / L["se"]; tH <- -H["s"] / H["se"]
  tmin <- min(tL, tH)
  c(slope_lo = unname(L["s"]), t_lo = unname(tL), slope_hi = unname(H["s"]),
    t_hi = unname(-tH), t_sasabuchi = unname(tmin), p = unname(pnorm(tmin, lower.tail = FALSE)))
}
environment()
})

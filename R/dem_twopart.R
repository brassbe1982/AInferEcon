# Layer dem_: copula two-part token demand (construct C5), part 2 of 3: the likelihood, the shared
# random intercept and the estimator `dem_twopart()` with its S3 methods.
# Implements the frozen specification DEM v1.0 (02_Monograph/specs/DEM_v1.0.md), sections 1.4, 2, 4, 5
# and 6. Imports: stats, utils, numDeriv. Internal helpers are prefixed `.dem_`.
# Every number in this file is a numerical setting of the method (thresholds [cal] of section 5.4 are
# calibration values, to be recalibrated); none is an estimate from data.

## ===========================================================================================
## Margins (section 2.2)
## ===========================================================================================

## two-tailed uniform of the threshold F_1(-z'gamma)
.dem_part_ua <- function(zg, link) {
  if (link == "probit") .dem_ua_z(-zg) else
    .dem_ua(stats::plogis(-zg, log.p = TRUE), stats::plogis(zg, log.p = TRUE))
}
.dem_F1 <- function(x, link) if (link == "probit") stats::pnorm(x) else stats::plogis(x)
.dem_lF1 <- function(x, link) if (link == "probit") stats::pnorm(x, log.p = TRUE) else stats::plogis(x, log.p = TRUE)

## log density of y = ln T given x, and the two-tailed intensity uniform; s = sigma_u or shape nu_gam
.dem_int_parts <- function(y, xb, s, margin) {
  if (margin == "lognormal") {
    e2 <- (y - xb) / s
    list(lf = stats::dnorm(e2, log = TRUE) - log(s), a2 = .dem_ua_z(e2))
  } else {
    nu <- s; q <- nu * exp(y - xb)
    list(lf = nu * log(nu) - lgamma(nu) + nu * (y - xb) - q,
         a2 = .dem_ua(stats::pgamma(q, nu, log.p = TRUE), stats::pgamma(q, nu, lower.tail = FALSE, log.p = TRUE)))
  }
}

## ===========================================================================================
## Parameter vector (internal scale) and the model object
## ===========================================================================================

## layout: beta (kx) | log_sigma_u or log_shape | gamma (kz) | theta link (npar) | log_sigma_mu, gamma_mu
.dem_unpack <- function(par, m) {
  kx <- m$kx; kz <- m$kz
  out <- list(beta = par[seq_len(kx)], s = exp(par[kx + 1L]), gamma = par[kx + 1L + seq_len(kz)])
  j <- kx + 1L + kz
  out$theta <- if (m$np) m$fam$linkinv(par[j + seq_len(m$np)]) else numeric(0)
  j <- j + m$np
  if (m$re) { out$sigma_mu <- exp(par[j + 1L]); out$gamma_mu <- par[j + 2L] }
  out
}
.dem_pack <- function(p, m) {
  c(p$beta, log(p$s), p$gamma, if (m$np) m$fam$link(p$theta),
    if (m$re) c(log(p$sigma_mu), p$gamma_mu))
}
.dem_par_names <- function(m) {
  c(paste0("beta:", m$xnames), if (m$margin == "lognormal") "log_sigma_u" else "log_shape",
    paste0("gamma:", m$znames), if (m$np) "theta_link", if (m$re) c("log_sigma_mu", "gamma_mu"))
}

## Build the model object from matrices (used by dem_twopart and by the tests at fixed parameters)
.dem_model_mat <- function(X, Z, d, y, fam, link = "probit", margin = "lognormal",
                           cl = NULL, re = FALSE, nq = 7L) {
  i1 <- which(d == 1)
  m <- list(X = X, Z = Z, d = d, y = y, i1 = i1, X1 = X[i1, , drop = FALSE], y1 = y[i1],
            n = length(d), n_part = length(i1), kx = ncol(X), kz = ncol(Z),
            xnames = colnames(X), znames = colnames(Z), fam = fam, np = as.integer(fam$npar),
            link = link, margin = margin, re = isTRUE(re), nq = as.integer(nq))
  if (is.null(m$xnames)) m$xnames <- paste0("x", seq_len(m$kx))
  if (is.null(m$znames)) m$znames <- paste0("z", seq_len(m$kz))
  if (!is.null(cl)) {
    m$cl_raw <- cl
    m$cl <- match(cl, unique(cl))
    m$G <- length(unique(cl))
  }
  if (m$re) {
    if (is.null(cl)) .dem_stop("the random intercept needs a cluster variable.")
    m$gh <- .dem_gh_nodes(m$nq)
  }
  m
}

## ===========================================================================================
## Likelihood (section 2.4)
## ===========================================================================================

## per-observation log-likelihood at natural parameters p; mu, mup: random-intercept shifts of the
## intensity location and of the participation index (vectors of length n, or scalars)
.dem_ll_obs <- function(p, m, mu = 0, mup = 0) {
  zg <- drop(m$Z %*% p$gamma) + mup
  ll <- .dem_lF1(-zg, m$link)                            # d = 0: log F_1(-z'gamma), never clamped (D-09)
  i <- m$i1
  if (length(i)) {
    a1 <- .dem_part_ua(zg[i], m$link)
    mu_i <- if (length(mu) > 1L) mu[i] else mu
    xb <- drop(m$X1 %*% p$beta) + mu_i
    ip <- .dem_int_parts(m$y1, xb, p$s, m$margin)
    h <- m$fam$log_h(a1, ip$a2, p$theta)
    ll[i] <- ip$lf + h$lhc
  }
  ll
}

## per-unit (no random intercept) or per-cluster (random intercept) log-likelihood at internal par
.dem_llvec <- function(par, m, adapt = NULL) {
  p <- .dem_unpack(par, m)
  if (!m$re) return(.dem_ll_obs(p, m))
  .dem_re_ll(p, m, adapt)
}

## ===========================================================================================
## Random intercept by adaptive Gauss-Hermite (section 6)
## ===========================================================================================

## Golub-Welsch nodes and weights for the weight exp(-x^2)
.dem_gh_nodes <- function(nq) {
  nq <- as.integer(nq)
  if (nq == 1L) return(list(x = 0, w = sqrt(pi)))
  J <- matrix(0, nq, nq); k <- seq_len(nq - 1L)
  J[cbind(k, k + 1L)] <- J[cbind(k + 1L, k)] <- sqrt(k / 2)
  e <- eigen(J, symmetric = TRUE)
  o <- order(e$values)
  list(x = e$values[o], w = sqrt(pi) * e$vectors[1, o]^2)
}

## log integrand of every cluster at cluster effects mvec (length G)
.dem_re_g <- function(p, m, mvec) {
  mu <- mvec[m$cl]
  ll <- .dem_ll_obs(p, m, mu = mu, mup = p$gamma_mu * mu)
  as.vector(rowsum(ll, m$cl, reorder = TRUE)) + stats::dnorm(mvec, 0, p$sigma_mu, log = TRUE)
}

## adaptive centre and scale of every cluster (section 6.3)
.dem_re_adapt <- function(p, m, maxit = 50L) {
  G <- m$G
  gfun <- function(mv) .dem_re_g(p, m, mv)
  mv <- rep(0, G); h <- 1e-4 * max(p$sigma_mu, 1e-3)
  for (it in seq_len(maxit)) {
    f0 <- gfun(mv); fp <- gfun(mv + h); fm <- gfun(mv - h)
    g1 <- (fp - fm) / (2 * h); g2 <- (fp - 2 * f0 + fm) / h^2
    step <- ifelse(is.finite(g2) & g2 < 0, -g1 / g2, 0)
    a <- rep(1, G)
    for (k in 1:10) {
      worse <- gfun(mv + a * step) < f0 - 1e-12
      if (!any(worse)) break
      a[worse] <- a[worse] / 2
    }
    mv <- mv + a * step
    if (all(abs(g1) < 1e-8 * pmax(1, abs(f0))) && max(abs(a * step)) < 1e-10) break
  }
  f0 <- gfun(mv); g2 <- (gfun(mv + h) - 2 * f0 + gfun(mv - h)) / h^2
  fb <- !is.finite(g2) | g2 >= 0
  list(mode = ifelse(fb, 0, mv), scale = ifelse(fb, p$sigma_mu, 1 / sqrt(pmax(-g2, 1e-300))),
       n_fallback = sum(fb))
}

## cluster log-likelihoods; adapt = NULL recomputes the adaptation; adaptive = FALSE: mode 0, scale sigma_mu
.dem_re_ll <- function(p, m, adapt = NULL, nq = NULL, adaptive = TRUE) {
  gh <- if (is.null(nq)) m$gh else .dem_gh_nodes(nq)
  G <- m$G
  a <- if (!is.null(adapt)) adapt else if (adaptive) .dem_re_adapt(p, m) else
    list(mode = rep(0, G), scale = rep(p$sigma_mu, G), n_fallback = 0L)
  nn <- length(gh$x)
  M <- outer(a$mode, rep(1, nn)) + sqrt(2) * outer(a$scale, gh$x)
  Gm <- vapply(seq_len(nn), function(q) .dem_re_g(p, m, M[, q]), numeric(G))
  if (G == 1L) Gm <- matrix(Gm, 1L)
  A <- sweep(Gm, 2, log(gh$w) + gh$x^2, "+")
  mx <- apply(A, 1, max)
  log(sqrt(2) * a$scale) + mx + log(rowSums(exp(A - mx)))
}

## ===========================================================================================
## Numerics of the estimator (sections 5.2 to 5.5)
## ===========================================================================================

.dem_with_seed <- function(seed, expr) {
  genv <- globalenv()
  had <- exists(".Random.seed", envir = genv, inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = genv, inherits = FALSE) else NULL
  on.exit({
    if (had) assign(".Random.seed", old, envir = genv)
    else if (exists(".Random.seed", envir = genv, inherits = FALSE)) rm(".Random.seed", envir = genv)
  })
  set.seed(seed)
  expr
}

## central differences, step h * max(1, |x_j|)
.dem_num_grad <- function(f, x, h = 1e-6) {
  vapply(seq_along(x), function(j) {
    e <- h * max(1, abs(x[j])); xp <- xm <- x
    xp[j] <- x[j] + e; xm[j] <- x[j] - e
    (f(xp) - f(xm)) / (2 * e)
  }, numeric(1))
}

## margins and the two-step dependence start (5.2, step 0)
.dem_margin_starts <- function(m) {
  X <- m$X; Z <- m$Z; d <- m$d; i <- m$i1; k <- m$kx; X1 <- m$X1; y1 <- m$y1
  g0 <- suppressWarnings(stats::glm.fit(Z, d, family = stats::binomial(m$link)))$coefficients
  zg <- drop(Z %*% g0)
  sc <- if (m$link == "probit") zg else stats::qnorm(stats::plogis(zg, log.p = TRUE), log.p = TRUE)
  imr <- exp(stats::dnorm(sc, log = TRUE) - stats::pnorm(sc, log.p = TRUE))
  ols <- stats::lm.fit(X1, y1); s_ols <- sqrt(mean(ols$residuals^2))
  hs <- stats::lm.fit(cbind(X1, imr[i]), y1); bl <- unname(hs$coefficients[k + 1L])
  if (!is.finite(bl)) bl <- 0
  s_hs <- sqrt(max(mean(hs$residuals^2) + bl^2 * mean(imr[i] * (imr[i] + sc[i])), 0.05 * s_ols^2))
  rho0 <- max(min(bl / s_hs, 0.9), -0.9); tau0 <- 2 / pi * asin(rho0)
  if (m$margin == "lognormal") {
    naive <- list(beta = unname(ols$coefficients), s = s_ols)
    twostep <- list(beta = unname(hs$coefficients[seq_len(k)]), s = s_hs)
  } else {
    gm <- suppressWarnings(stats::glm.fit(X1, exp(y1), family = stats::Gamma("log")))
    mu <- exp(drop(X1 %*% gm$coefficients))
    nu0 <- 1 / (sum(((exp(y1) - mu) / mu)^2) / (length(i) - k))
    naive <- twostep <- list(beta = unname(gm$coefficients), s = nu0)
  }
  list(gamma = unname(g0), naive = naive, twostep = twostep, tau0 = unname(tau0), rho0 = rho0, resid = hs$residuals)
}

.dem_fam_sign_start <- function(fam) {
  if (fam$npar == 0L) return(0)
  if (fam$base %in% c("gaussian", "frank")) return(0)
  s <- fam$sign
  if (is.null(s) || is.na(s)) 0 else s
}

## the starts of 5.2 (S1 to S7, then S8, S9, ... jittered)
.dem_make_starts <- function(ms, m, n_starts = 8L, seed = 20261203L, sig_mu0 = NULL) {
  fam <- m$fam; sg <- .dem_fam_sign_start(fam); one <- m$np == 1L
  th_of <- function(tau) if (one) fam$tau_inv(tau) else numeric(0)
  mk <- function(mg, tau, gmu = 0) {
    p <- list(beta = mg$beta, s = mg$s, gamma = ms$gamma, theta = th_of(tau))
    if (m$re) { p$sigma_mu <- sig_mu0; p$gamma_mu <- gmu }
    .dem_pack(p, m)
  }
  t1 <- if (sg == 0) max(min(ms$tau0, 0.8), -0.8) else sg * max(0.02, min(0.8, sg * ms$tau0))
  T2 <- ms$twostep; N <- ms$naive
  st <- if (sg == 0) list(
      S1 = mk(T2, t1), S2 = mk(N, 0), S3 = mk(T2, 0.3), S4 = mk(T2, -0.3),
      S5 = mk(T2, 0.6, 0.5), S6 = mk(T2, -0.6, 0.5), S7 = mk(T2, -t1, -0.5))
    else list(
      S1 = mk(T2, t1), S2 = mk(N, sg * 0.02), S3 = mk(T2, sg * 0.15), S4 = mk(T2, sg * 0.35),
      S5 = mk(T2, sg * 0.55, 0.5), S6 = mk(T2, sg * 0.75, 0.5), S7 = mk(N, sg * 0.35, -0.5))
  st
}
.dem_jitter_starts <- function(st, m, n_starts, seed) {
  it <- m$kx + 1L + m$kz + 1L                            # position of the theta link
  for (k in 8:max(8L, n_starts)) {
    base <- st$S1; np <- length(base)
    jit <- .dem_with_seed(seed + k, stats::rnorm(np, 0, 0.05))
    if (m$np == 1L) jit[it] <- .dem_with_seed(seed + 1000 + k, stats::rnorm(1, 0, 0.25))
    st[[paste0("S", k)]] <- base + jit
  }
  st[seq_len(max(8L, n_starts))]
}

## Newton polish, at most 5 steps (5.3, step 3); returns the last Hessian and gradient with their point
.dem_polish <- function(par, f) {
  H <- g <- Hpar <- NULL
  for (it in 1:5) {
    g <- -.dem_num_grad(f, par)
    H <- numDeriv::hessian(function(p) -f(p), par); Hpar <- par
    ok <- tryCatch({ chol(-H); TRUE }, error = function(e) FALSE)
    if (!ok) break
    step <- tryCatch(solve(-H, g), error = function(e) NULL)
    if (is.null(step) || sum(g * step) < 1e-14) break
    f0 <- f(par); a <- 1
    for (k in 1:10) { if (f(par + a * step) <= f0) break; a <- a / 2 }
    if (f(par + a * step) <= f0) par <- par + a * step else break
  }
  list(par = par, H = H, g = g, Hpar = Hpar)
}

.dem_optim <- function(st, f, ctrl_optim) {
  gr <- function(p) .dem_num_grad(f, p)
  oc <- utils::modifyList(list(maxit = 1000, reltol = 1e-12), if (is.null(ctrl_optim)) list() else ctrl_optim)
  o <- stats::optim(st, f, gr, method = "BFGS", control = oc)
  if (o$convergence != 0) {
    o2 <- stats::nlminb(st, f, gr, control = list(eval.max = 3000, iter.max = 2000))
    return(list(par = o2$par, convergence = o2$convergence, optimizer = "nlminb"))
  }
  list(par = o$par, convergence = o$convergence, optimizer = "BFGS")
}

## one run from one start (5.3; with the random intercept, the outer loop of 6.3)
.dem_run <- function(st, m, ctrl) {
  t0 <- proc.time()[[3]]
  if (!m$re) {
    f <- function(p) { v <- -sum(.dem_llvec(p, m)); if (is.finite(v)) v else 1e100 }
    o <- .dem_optim(st, f, ctrl$optim)
    pol <- .dem_polish(o$par, f)
    return(list(par = pol$par, value = f(pol$par), convergence = o$convergence, outer_ok = TRUE,
                adapt = NULL, H = pol$H, g = pol$g, Hpar = pol$Hpar, optimizer = o$optimizer,
                seconds = proc.time()[[3]] - t0))
  }
  par <- st; outer_ok <- FALSE; ad_new <- NULL; o <- NULL
  for (outer in 1:10) {
    ad <- .dem_re_adapt(.dem_unpack(par, m), m)
    f <- function(p) { v <- -sum(.dem_llvec(p, m, ad)); if (is.finite(v)) v else 1e100 }
    o <- .dem_optim(par, f, ctrl$optim)
    ad_new <- .dem_re_adapt(.dem_unpack(o$par, m), m)
    done <- abs(sum(.dem_llvec(o$par, m, ad_new)) - sum(.dem_llvec(o$par, m, ad))) < 1e-6 &&
      max(abs(o$par - par)) < 1e-5
    par <- o$par
    if (done) { outer_ok <- TRUE; break }
  }
  fz <- function(p) { v <- -sum(.dem_llvec(p, m, ad_new)); if (is.finite(v)) v else 1e100 }
  pol <- .dem_polish(par, fz)
  list(par = pol$par, value = fz(pol$par), convergence = o$convergence, outer_ok = outer_ok,
       adapt = ad_new, H = pol$H, g = pol$g, Hpar = pol$Hpar, optimizer = o$optimizer,
       seconds = proc.time()[[3]] - t0)
}

.dem_thresholds <- function(user = NULL) {
  utils::modifyList(list(R2a = 1e-6, R2b = 1e-10, R3b = 1e-8, R3c = 10, R4a = 0.95),
                    if (is.null(user)) list() else user)
}

.dem_tau_of <- function(fam, theta) {
  if (fam$npar == 0L) return(0)
  if (is.null(fam$tau)) return(NA_real_)
  as.numeric(fam$tau(theta))
}

## regular-maximum rule R1 to R4c (section 5.4) for one run
.dem_diag <- function(run, m, thr) {
  nl <- function(p) { v <- -sum(.dem_llvec(p, m, run$adapt)); if (is.finite(v)) v else 1e100 }
  if (!is.null(run$Hpar) && identical(run$Hpar, run$par)) {
    H <- run$H; g <- run$g
  } else {
    H <- numDeriv::hessian(function(p) -nl(p), run$par); g <- -.dem_num_grad(nl, run$par)
  }
  R3a <- all(is.finite(H)) && tryCatch({ chol(-H); TRUE }, error = function(e) FALSE)
  dd <- sqrt(abs(diag(-H)))
  ev <- if (all(is.finite(dd)) && all(dd > 0))
    min(eigen((-H) / outer(dd, dd), symmetric = TRUE, only.values = TRUE)$values) else -Inf
  VH <- if (R3a) tryCatch(solve(-H), error = function(e) NULL) else NULL
  se <- if (!is.null(VH)) sqrt(pmax(diag(VH), 0)) else rep(NA_real_, length(run$par))
  p <- .dem_unpack(run$par, m); fam <- m$fam
  tau <- .dem_tau_of(fam, p$theta)
  nms <- .dem_par_names(m)
  lk <- grep("^log_sigma_u$|^log_shape$|^theta_link$|^log_sigma_mu$", nms)
  b <- fam$base
  boundary <- m$np == 1L && ((b == "clayton" && p$theta < 0.01) || (b %in% c("gumbel", "joe") && p$theta < 1.01))
  su <- if (m$margin == "lognormal") p$s else sqrt(trigamma(p$s))
  re_bound <- m$re && (p$sigma_mu / su) < 0.02
  marg_bound <- if (m$margin == "lognormal") (p$s / stats::sd(m$y1)) < 1e-4 else (p$s < 1e-3 || p$s > 1e4)
  n_unit <- if (m$re) m$G else m$n
  out <- c(R1 = run$convergence == 0 && isTRUE(run$outer_ok),
           R2a = max(abs(g)) / n_unit <= thr$R2a,
           R2b = R3a && !is.null(VH) && sum(g * (VH %*% g)) <= thr$R2b,
           R3a = R3a, R3b = ev >= thr$R3b,
           R3c = R3a && !is.null(VH) && all(se[lk] <= thr$R3c),
           R4a = is.na(tau) || abs(tau) <= thr$R4a, R4b = !boundary,
           R4c = !re_bound && !marg_bound)
  list(rules = out, H = H, g = g, tau = tau, max_score = max(abs(g)), re_bound = re_bound, marg_bound = marg_bound)
}

## Several and distinct regular maxima. `several` is the rule of 5.4: two regular runs within 1e-4 in LL whose
## internal parameters differ by more than 1e-2. `distinct` (G3 audit m-4; the spec's 1e-4 band misses a weakly
## identified bimodal likelihood, e.g. tau_K -0.363 against +0.344 with a LL gap of 0.020): a regular run whose
## parameters differ from the selected run's by more than 1e-2 and whose LL is within chi2(1, 0.95)/2 = 1.92 of it,
## the auditor's band. `tau_K` lists the tau_K of the selected run and of each distinct maximum (one per 1e-2).
.dem_maxima_flags <- function(tab, runs, pick, ll_tol = 1e-4, par_tol = 1e-2, band = stats::qchisq(0.95, 1) / 2) {
  out <- list(several = FALSE, distinct = FALSE, tau_K = numeric(0), band = band)
  rg <- which(tab$regular)
  if (length(rg) < 2L) return(out)
  P <- do.call(rbind, lapply(runs[rg], function(r) r$par))
  ll <- tab$loglik[rg]
  for (a in seq_along(rg)) for (b in seq_along(rg)) if (a < b) {
    if (abs(ll[a] - ll[b]) < ll_tol && max(abs(P[a, ] - P[b, ])) > par_tol) out$several <- TRUE
  }
  k <- match(pick, rg)
  if (is.na(k)) return(out)
  far <- vapply(seq_along(rg), function(a) max(abs(P[a, ] - P[k, ])) > par_tol, logical(1)) & ll >= ll[k] - band
  if (any(far)) {
    out$distinct <- TRUE
    tk <- c(tab$tau_K[pick], tab$tau_K[rg[far]][order(-ll[far])])
    out$tau_K <- tk[!duplicated(round(tk / par_tol))]
  }
  out
}

## ---- multistart fit of one family (no boundary handling); returns runs, diagnostics, pick ----
.dem_fit_runs <- function(m, starts, ctrl) {
  thr <- .dem_thresholds(ctrl$thresholds)
  runs <- lapply(starts, .dem_run, m = m, ctrl = ctrl)
  dg <- lapply(runs, .dem_diag, m = m, thr = thr)
  R <- do.call(rbind, lapply(dg, function(x) x$rules))
  tab <- data.frame(start = names(starts), loglik = -vapply(runs, function(r) r$value, numeric(1)),
                    as.data.frame(R), stringsAsFactors = FALSE, row.names = NULL)
  tab$regular <- apply(R, 1, all)
  tab$tau_K <- vapply(dg, function(x) x$tau, numeric(1))
  tab$max_score <- vapply(dg, function(x) x$max_score, numeric(1))
  tab$optimizer <- vapply(runs, function(r) r$optimizer, character(1))
  tab$seconds <- vapply(runs, function(r) r$seconds, numeric(1))
  pick <- if (any(tab$regular)) which(tab$regular)[which.max(tab$loglik[tab$regular])] else which.max(tab$loglik)
  list(runs = runs, diag = dg, tab = tab, pick = pick)
}

## ===========================================================================================
## Data handling (section 1.4) and the model frame
## ===========================================================================================

.dem_prepare <- function(formula, participation, data, cluster = NULL, vcov_cluster = NULL) {
  if (inherits(data, "dem_sim")) data <- data$data
  if (!is.data.frame(data)) .dem_stop("'data' must be a data frame (or a dem_sim object).")
  if (!inherits(formula, "formula") || length(formula) != 3L)
    .dem_stop("'formula' must be a two-sided formula, e.g. tokens ~ ln_P + x1.")
  if (!inherits(participation, "formula"))
    .dem_stop("'participation' must be a one-sided formula, e.g. ~ ln_P + x1 + z1.")
  if (length(participation) == 3L) participation <- participation[-2L]
  for (cn in c(cluster, vcov_cluster)) if (!(cn %in% names(data))) .dem_stop("column '", cn, "' not found in 'data'.")
  vars <- unique(c(all.vars(formula), all.vars(participation), cluster, vcov_cluster))
  miss <- setdiff(vars, names(data))
  if (length(miss)) .dem_stop("variables not found in 'data': ", paste(miss, collapse = ", "), ".")
  data$.dem_row <- seq_len(nrow(data))
  ok <- stats::complete.cases(data[, vars, drop = FALSE])
  if (any(!ok)) {
    message(sum(!ok), " rows dropped because of missing values")
    data <- data[ok, , drop = FALSE]
  }
  if (!is.null(cluster)) data <- data[order(data[[cluster]], data$.dem_row), , drop = FALSE]
  mfx <- stats::model.frame(formula, data, na.action = stats::na.pass)
  Tk <- stats::model.response(mfx)
  if (!is.numeric(Tk) || any(!is.finite(Tk)) || any(Tk < 0))
    .dem_stop("the token column must be finite and >= 0.")
  ttx <- attr(mfx, "terms")
  X <- stats::model.matrix(ttx, mfx); rownames(X) <- NULL
  mfz <- stats::model.frame(participation, data, na.action = stats::na.pass)
  ttz <- attr(mfz, "terms")
  Z <- stats::model.matrix(ttz, mfz); rownames(Z) <- NULL
  d <- as.integer(Tk > 0)
  y <- rep(NA_real_, length(d)); y[d == 1] <- log(Tk[d == 1])
  if (sum(d == 0) < 1L) .dem_stop("at least one non-participant (tokens = 0) is required.")
  if (sum(d == 1) < ncol(X) + 2L) .dem_stop("at least ncol(X) + 2 = ", ncol(X) + 2L, " participants are required.")
  list(X = X, Z = Z, d = d, y = y, T = Tk, data = data, row_index = data$.dem_row,
       terms_x = ttx, terms_z = ttz, xlevels = list(x = stats::.getXlevels(ttx, mfx), z = stats::.getXlevels(ttz, mfz)),
       formula = formula, participation = participation,
       cluster = if (!is.null(cluster)) data[[cluster]], vcov_cluster = if (!is.null(vcov_cluster)) data[[vcov_cluster]])
}

## W-EXCL (5.1)
.dem_exclusion <- function(formula, participation, X, Z) {
  vx <- all.vars(formula[-2L]); vz <- all.vars(participation)
  excl <- setdiff(vz, vx)
  rank_same <- qr(cbind(X, Z))$rank == qr(X)$rank
  if (!length(excl) || rank_same) {
    .dem_warn("No variable of the participation equation is excluded from the intensity equation: ",
              "the dependence parameter is identified by functional form only. ",
              "Report results with an exclusion restriction if one is available.")
    return(list(exclusion = excl, identification = "functional form"))
  }
  list(exclusion = excl, identification = "exclusion restriction")
}

## natural coefficients (5.6)
.dem_natural <- function(par, m) {
  p <- .dem_unpack(unname(par), m)
  out <- c(stats::setNames(p$beta, paste0("beta:", m$xnames)),
           if (m$margin == "lognormal") c(sigma_u = p$s) else c(shape = p$s, sigma_u = sqrt(trigamma(p$s))),
           stats::setNames(p$gamma, paste0("gamma:", m$znames)))
  if (m$np == 1L) out <- c(out, theta = p$theta, tau_K = .dem_tau_of(m$fam, p$theta))
  if (m$re) out <- c(out, sigma_mu = p$sigma_mu, gamma_mu = p$gamma_mu)
  out
}

## Hessian of LL for the variances (5.7) at the selected run. G3 audit m-2: numDeriv's default steps (0.1 |x|,
## or 1e-4 for |x| < 1.8e-5, then halved 4 times) are so small for coefficients near 0 that rounding noise of LL
## reaches 1e-6 to 1e-5 relative in V. Initial steps of 3e-2 (1 + |x|) for |x| < 1 and 3e-2 |x| above, with r = 6
## Richardson halvings, agree with the auditor's three fourth-order Hessians (G05b designs) to <= 2.5e-7 (Frank,
## logit/lognormal) and 3.2e-8 (Gaussian, random intercept) in diag(V); the default settings: 1.6e-6 and 5.3e-6 [sim].
## The rule R1 to R4c (5.3, 5.4) keeps numDeriv's default settings. Falls back to H0 if a value is not finite.
.dem_HESS_ARGS <- list(eps = 3e-2, d = 3e-2, zero.tol = 1, r = 6, v = 2)
.dem_hessian_v <- function(par, m, adapt, H0 = NULL) {
  ll <- function(p) sum(.dem_llvec(p, m, adapt))
  H <- tryCatch(numDeriv::hessian(ll, unname(par), method.args = .dem_HESS_ARGS), error = function(e) NULL)
  if (is.null(H) || !all(is.finite(H))) return(H0)
  (H + t(H)) / 2
}

## variances on the internal scale at the selected run (5.7)
.dem_variances <- function(par, m, adapt, H, vc_cl = NULL) {
  S <- numDeriv::jacobian(function(p) .dem_llvec(p, m, adapt), par)
  nms <- .dem_par_names(m)
  inv <- function(A) tryCatch(solve(A), error = function(e) matrix(NA_real_, nrow(A), ncol(A)))
  VH <- inv(-H); nS <- nrow(S)
  V <- list(hessian = VH, opg = inv(crossprod(S)),
            sandwich = VH %*% (nS / (nS - 1) * crossprod(S)) %*% VH)
  if (!is.null(vc_cl)) {
    Sg <- rowsum(S, vc_cl, reorder = TRUE); G <- nrow(Sg)
    V$cluster <- VH %*% (G / (G - 1) * crossprod(Sg)) %*% VH
  }
  for (k in names(V)) dimnames(V[[k]]) <- list(nms, nms)
  dimnames(S) <- list(NULL, nms)
  list(V = V, scores = S)
}

## ===========================================================================================
## dem_twopart (sections 4, 5, 6)
## ===========================================================================================

#' Copula two-part model of token demand
#'
#' Joint maximum-likelihood estimation of a copula two-part model: a
#' participation
#' equation `d = 1{z'gamma + e_1 > 0}` and a latent log-intensity equation
#' `y = ln T_lat` with density `f(y | x)`, linked by a copula of
#' `(F_1(e_1), F(y | x))`. A participant contributes
#' `ln f(y) + ln[1 - h(F_1(-z'gamma) | F(y); theta)]`, a non-participant
#' `ln F_1(-z'gamma)`. With the Gaussian copula and
#' probit / lognormal margins this is Heckman's (1979) likelihood. An optional
#' random intercept shared by the buyers of a cluster enters both equations and
#' is integrated out by adaptive Gauss-Hermite quadrature.
#'
#' `f` is the density of the latent intensity of every potential buyer, not of
#' the intensity of buyers: with dependence the model is a selection model.
#' Both intensity margins are written as densities of `y = ln T`, so
#' log-likelihoods are comparable across margins; the log-likelihood of `T`
#' itself differs by `-sum(ln T)` over participants.
#'
#' Prices must enter as a column built by the user, normally `ln P` from
#' [tok_effective_price()]; an average subscription price (fee divided by
#' tokens) must not be used. Tokens must be counted with one tokenizer or
#' divided by the drift factor of [tok_drift()]. Survey weights are not
#' supported.
#'
#' **Numerics.** Eight deterministic and seeded starts (S1 to S8)
#' from the probit or logit GLM and the Heckman two-step; each start runs BFGS
#' with central-difference gradients (falling back to `nlminb`), then at most
#' five Newton steps. Every run is checked for a regular maximum (columns
#' `R1` to `R4c` of `runs`: convergence, small gradient and Newton
#' decrement, negative definite Hessian, finite link-scale standard errors,
#' `|tau_K| <= 0.95`, and parameters away from their bounds; the thresholds
#' are calibration values, to be recalibrated); the largest regular
#' log-likelihood is selected. When a
#' one-signed family (Clayton, Gumbel, Joe or a rotation) ends at independence
#' with no regular run, the independence model is returned with
#' `flags$boundary = TRUE`; `lr_indep` is then 0 by construction, and the
#' informative likelihood-ratio test is the one of [dem_select()]. Two
#' regular runs at different parameters within 1e-4 in log-likelihood set
#' `flags$several_maxima`. Separately, `flags$distinct_maxima` is set when a
#' regular run whose parameters differ from those of the selected run by more
#' than 1e-2 on the internal scale (largest absolute difference) has a
#' log-likelihood at most 1.92 below the selected run's (half the 0.95
#' quantile of chi-squared with 1 df). The sign of the dependence plays no
#' part in the rule. `flags$distinct_tau_K` lists the Kendall's tau of the
#' selected run and then of each such run, in decreasing log-likelihood,
#' keeping one value per 1e-2 of tau. A warning is given: the likelihood is
#' then multimodal in the dependence, and a likelihood-ratio interval, not the
#' Wald standard error, is the honest summary.
#'
#' **Variances**: `"hessian"`, `"opg"`, `"sandwich"` (default)
#' and `"cluster"`, with the small-sample factors of
#' `sandwich::vcovCL(type = "HC0", cadjust = TRUE)`; the bread is the observed
#' Hessian, computed at the selected run by `numDeriv::hessian` with initial
#' steps of about 3e-2 max(1, |x|) and six Richardson extrapolations. With
#' `random = TRUE` the unit of the score is the cluster.
#'
#' A warning is raised when every variable of the participation
#' formula is also a variable of the intensity formula: the dependence
#' parameter is then identified by functional form only. The check is
#' syntactic.
#'
#' @param formula Intensity equation with the token count on the left, e.g.
#'   `T ~ ln_P + x1`. Tokens are finite and >= 0; `d = 1{T > 0}`.
#' @param participation One-sided participation formula, e.g.
#'   `~ ln_P + x1 + z1`.
#' @param data A data frame, or a [dem_sim()] object.
#' @param family Copula family: a registered name (see [ie_copulas()]) or an
#'   `ie_copula` / `roy_dependence` object. Two-parameter families are not
#'   supported by the estimator.
#' @param rotation 0, 90, 180 or 270 (Clayton, Gumbel and Joe only).
#' @param part_link `"probit"` or `"logit"`.
#' @param int_margin `"lognormal"` or `"gamma"` (log link).
#' @param cluster `NULL` or the name of a cluster column (random intercept,
#'   and the default clustering of `vcov = "cluster"`).
#' @param random Add the shared random intercept (needs `cluster` with at
#'   least two clusters of two or more buyers).
#' @param nq Gauss-Hermite order (default 7).
#' @param vcov Variance type: `"sandwich"` (default), `"hessian"`, `"opg"` or
#'   `"cluster"`; `"cluster"` is the default when `cluster` is given and
#'   `random = FALSE`.
#' @param vcov_cluster `NULL` (use `cluster`) or a column name; with
#'   `random = TRUE` it must be constant within each random-intercept cluster.
#' @param n_starts Number of starts, at least 8.
#' @param start `NULL` or an internal-scale start vector (named as
#'   `fit$par`); it replaces S1.
#' @param seed Seed of the jittered starts; the caller's random-number state
#'   is restored.
#' @param control List: `thresholds` (of checks `R1` to `R4c`), `optim` (passed to
#'   `optim`), `quad_check` (default `TRUE`), `force_vcov` (variances even
#'   without a regular run), and the test-only settings `allow_few_starts` and
#'   `starts_subset` (names of the starts to run, e.g. `c("S1", "S3")`).
#' @return An object of class `"dem_twopart"`: a list with `call`, `family`
#'   (registry entry), `rotation`, `part_link`, `int_margin`, `coefficients`
#'   (natural scale), `derived`, `par` (internal scale), `vcov`,
#'   `vcov_internal`, `vcov_type`, `loglik`, `ll_i` (per unit, or per cluster
#'   with `random = TRUE`, in the sorted estimation order), `scores`, `hessian`,
#'   `n`, `n_part`, `n_clu`, `nq`, `runs`, `regular`, `flags`, `lr_indep`,
#'   `exclusion`, `identification`, `X`, `Z`, `d`, `y`, `cluster`, `terms`,
#'   `xlevels` and `adapt`.
#' @family dem
#' @examples
#' sim <- dem_sim(400, family = "gaussian", tau = 0.3, seed = 1)
#' fit <- dem_twopart(T ~ ln_P + x1, ~ ln_P + x1 + z1, data = sim, n_starts = 1L,
#'                    control = list(allow_few_starts = TRUE))
#' coef(fit)
#' logLik(fit)
#' @export
dem_twopart <- function(formula, participation, data, family = "gaussian", rotation = 0,
                        part_link = c("probit", "logit"), int_margin = c("lognormal", "gamma"),
                        cluster = NULL, random = FALSE, nq = 7L,
                        vcov = c("sandwich", "hessian", "opg", "cluster"), vcov_cluster = NULL,
                        n_starts = 8L, start = NULL, seed = 20261203L, control = list()) {
  cl_call <- match.call()
  part_link <- match.arg(part_link); int_margin <- match.arg(int_margin)
  vcov_missing <- missing(vcov)
  vcov <- match.arg(vcov)
  if (!is.list(control)) .dem_stop("'control' must be a list.")
  if (!is.logical(random) || length(random) != 1L || is.na(random)) .dem_stop("'random' must be TRUE or FALSE.")
  if (!is.numeric(nq) || length(nq) != 1L || nq < 1 || nq != round(nq)) .dem_stop("'nq' must be an integer >= 1.")
  if (!is.numeric(n_starts) || length(n_starts) != 1L || n_starts < 1 || n_starts != round(n_starts))
    .dem_stop("'n_starts' must be a whole number.")
  if (n_starts < 8 && !isTRUE(control$allow_few_starts))
    .dem_stop("'n_starts' must be at least 8 (control$allow_few_starts = TRUE is for tests only).")
  if (!is.numeric(seed) || length(seed) != 1L) .dem_stop("'seed' must be a number.")
  fam <- .dem_family(family, rotation)
  if (fam$npar > 1L) .dem_stop("family ", fam$name, " has ", fam$npar, " parameters; dem_twopart() supports 0 or 1.")
  for (a in c("cluster", "vcov_cluster")) {
    v <- get(a)
    if (!is.null(v) && (!is.character(v) || length(v) != 1L)) .dem_stop("'", a, "' must be NULL or a column name.")
  }
  if (random && is.null(cluster)) .dem_stop("random = TRUE needs 'cluster'.")
  if (vcov_missing && !is.null(cluster) && !random) vcov <- "cluster"
  if (vcov == "cluster" && is.null(cluster) && is.null(vcov_cluster))
    .dem_stop("vcov = \"cluster\" needs 'cluster' or 'vcov_cluster'.")
  D <- .dem_prepare(formula, participation, data, cluster, vcov_cluster)
  ex <- .dem_exclusion(formula, D$participation, D$X, D$Z)
  if (random) {
    sz <- table(D$cluster)
    if (all(sz == 1L)) .dem_stop("random = TRUE with singleton clusters only: the random intercept is not identified.")
    if (sum(sz >= 2L) < 2L) .dem_stop("random = TRUE needs at least two clusters of size >= 2.")
    if (mean(sz == 1L) > 0.5) .dem_warn("more than half of the clusters are singletons.")
  }
  m <- .dem_model_mat(D$X, D$Z, D$d, D$y, fam, part_link, int_margin,
                      cl = if (random) D$cluster else NULL, re = random, nq = nq)
  ## the clustering of the "cluster" variance
  vc_raw <- if (!is.null(vcov_cluster)) D$vcov_cluster else if (!is.null(cluster)) D$cluster else NULL
  vc_cl <- NULL
  if (!is.null(vc_raw)) {
    if (random) {
      tb <- tapply(vc_raw, m$cl, function(v) length(unique(v)))
      if (any(tb > 1)) .dem_stop("'vcov_cluster' must be constant within each random-intercept cluster.")
      vc_cl <- match(vc_raw, unique(vc_raw))[!duplicated(m$cl)]
    } else vc_cl <- match(vc_raw, unique(vc_raw))
  }
  fit <- .dem_fit(m, n_starts = as.integer(n_starts), start = start, seed = seed, control = control,
                  vc_cl = vc_cl, refit_args = list(D = D))
  fit$call <- cl_call
  fit$vcov_type <- vcov
  fit$vcov <- if (!is.null(fit$vcov_natural[[vcov]])) fit$vcov_natural[[vcov]] else {
    k <- length(fit$coefficients); matrix(NA_real_, k, k, dimnames = list(names(fit$coefficients), names(fit$coefficients)))
  }
  fit$exclusion <- ex$exclusion; fit$identification <- ex$identification
  fit$terms <- list(x = D$terms_x, z = D$terms_z); fit$xlevels <- D$xlevels
  fit$formula <- formula; fit$participation <- D$participation
  fit$row_index <- D$row_index
  fit$cluster <- D$cluster
  fit
}

## fit given a model object: starts, runs, selection, boundary rules, variances
.dem_fit <- function(m, n_starts = 8L, start = NULL, seed = 20261203L, control = list(), vc_cl = NULL,
                     refit_args = NULL, starts = NULL) {
  ms <- .dem_margin_starts(m)
  sig_mu0 <- NULL
  if (m$re) {
    r <- m$y1 - drop(m$X1 %*% ms$twostep$beta); g <- m$cl[m$i1]
    mm <- tapply(r, g, mean); nn <- tapply(r, g, length)
    vm <- if (length(mm) > 1L) stats::var(mm) else 0
    sb <- max(vm - mean(r^2) / mean(nn), 0.05 * stats::var(r))
    sig_mu0 <- sqrt(sb)
    if (m$margin == "lognormal") ms$twostep$s <- ms$naive$s <- sqrt(max(ms$twostep$s^2 - sb, 0.05 * stats::var(r)))
  }
  sg <- .dem_fam_sign_start(m$fam)
  if (sg != 0 && sign(ms$tau0) == -sg)
    message(sprintf("the two-step estimate of tau_K is %.4f; family %s allows only tau_K %s 0",
                    ms$tau0, m$fam$name, if (sg > 0) ">" else "<"))
  if (is.null(starts)) {
    st <- .dem_make_starts(ms, m, n_starts, seed, sig_mu0)
    if (!is.null(start)) {
      nms <- .dem_par_names(m)
      if (!is.numeric(start) || length(start) != length(nms)) .dem_stop("'start' must be a numeric vector of length ", length(nms), ".")
      if (!is.null(names(start))) {
        if (!setequal(names(start), nms)) .dem_stop("names of 'start' must be: ", paste(nms, collapse = ", "), ".")
        start <- start[nms]
      }
      st$S1 <- unname(start)
    }
    st <- .dem_jitter_starts(st, m, n_starts, seed)
    if (n_starts < 8L) st <- st[seq_len(n_starts)]
    if (!is.null(control$starts_subset)) {
      if (!isTRUE(control$allow_few_starts)) .dem_stop("control$starts_subset needs control$allow_few_starts = TRUE.")
      st <- st[intersect(control$starts_subset, names(st))]
    }
  } else st <- starts
  fr <- .dem_fit_runs(m, st, control)
  tab <- fr$tab; pick <- fr$pick
  nms <- .dem_par_names(m)
  flags <- list(top_irregular = FALSE, several_maxima = FALSE, distinct_maxima = FALSE, distinct_tau_K = numeric(0),
                boundary = FALSE, re_boundary = FALSE,
                n_fallback = if (m$re) fr$runs[[pick]]$adapt$n_fallback else 0L, quad_delta = NA_real_)
  rule_cols <- c("R1", "R2a", "R2b", "R3a", "R3b", "R3c", "R4a", "R4b", "R4c")
  ## ---- boundary rules (5.5) ----
  if (!any(tab$regular)) {
    best <- which.max(tab$loglik)
    failed <- rule_cols[!unlist(tab[best, rule_cols])]
    if (m$np == 1L && "R4b" %in% failed) {
      return(.dem_boundary_refit(m, fr, best, control, vc_cl, seed, nms, tab))
    }
    if (m$re && identical(failed, "R4c") && isTRUE(fr$diag[[best]]$re_bound) && !isTRUE(fr$diag[[best]]$marg_bound)) {
      return(.dem_re_boundary_refit(m, fr, best, control, vc_cl, seed, refit_args))
    }
    if (all(!tab$R4a)) {
      .dem_warn("the dependence is near comonotone (|tau_K| > 0.95 in every run); standard errors are not reported.")
    } else {
      .dem_warn("no regular maximum found")
    }
  } else {
    best_all <- which.max(tab$loglik)
    if (!tab$regular[best_all] && tab$loglik[best_all] - tab$loglik[pick] > 1e-3) {
      flags$top_irregular <- TRUE
      failed <- rule_cols[!unlist(tab[best_all, rule_cols])]
      .dem_warn("the run with the highest log-likelihood is irregular (", paste(failed, collapse = ", "), ")")
    }
    mx <- .dem_maxima_flags(tab, fr$runs, pick)
    flags$several_maxima <- mx$several
    flags$distinct_maxima <- mx$distinct; flags$distinct_tau_K <- mx$tau_K
    if (mx$several) .dem_warn("several regular maxima")
    if (mx$distinct)
      .dem_warn(sprintf(paste0("distinct regular maxima within %.2f of the selected log-likelihood (tau_K %s): ",
                               "the likelihood is multimodal in the dependence; report a likelihood-ratio interval, ",
                               "not the Wald standard error."), mx$band, paste(sprintf("%.4f", mx$tau_K), collapse = ", ")))
  }
  run <- fr$runs[[pick]]; dgp <- fr$diag[[pick]]
  par <- stats::setNames(run$par, nms)
  out <- .dem_assemble(m, par, run, dgp, tab, flags, control, vc_cl)
  if (m$re && !identical(control$quad_check, FALSE)) {
    p <- .dem_unpack(run$par, m)
    q2 <- sum(.dem_re_ll(p, m, adapt = NULL, nq = 2L * m$nq + 1L))
    out$flags$quad_delta <- q2 - out$loglik
    if (abs(out$flags$quad_delta) > max(1e-2, 1e-4 * m$G))
      .dem_warn(sprintf("the log-likelihood changes by %.3g with %d quadrature nodes; increase nq.", out$flags$quad_delta, 2L * m$nq + 1L))
  }
  if (m$re && out$flags$n_fallback > 0.01 * m$G)
    .dem_warn("the adaptive quadrature fell back to mode 0 and scale sigma_mu in ", out$flags$n_fallback, " clusters.")
  out
}

## assemble the fit object for the selected run
.dem_assemble <- function(m, par, run, dgp, tab, flags, control, vc_cl) {
  nms <- names(par)
  ll_i <- .dem_llvec(unname(par), m, run$adapt)
  loglik <- sum(ll_i)
  Hv <- .dem_hessian_v(par, m, run$adapt, dgp$H)           # m-2: the Hessian of 5.7, tighter steps
  vv <- .dem_variances(par, m, run$adapt, Hv, vc_cl)
  is_reg <- isTRUE(all(dgp$rules))
  keep_v <- is_reg || isTRUE(control$force_vcov)
  if (!keep_v) for (k in names(vv$V)) vv$V[[k]][] <- NA_real_
  coefs <- .dem_natural(par, m)
  J <- numDeriv::jacobian(function(p) .dem_natural(p, m), unname(par))
  dimnames(J) <- list(names(coefs), nms)
  Vn <- lapply(vv$V, function(V) { W <- J %*% V %*% t(J); dimnames(W) <- list(names(coefs), names(coefs)); W })
  derived <- stats::setNames(names(coefs) %in% c("tau_K", if (m$margin == "gamma") "sigma_u"), names(coefs))
  rownames(tab) <- NULL
  structure(list(family = m$fam, rotation = m$fam$rotation, part_link = m$link, int_margin = m$margin,
       coefficients = coefs, derived = derived, par = par, npar = length(par),
       vcov_internal = vv$V, vcov_natural = Vn, jacobian = J,
       loglik = loglik, ll_i = ll_i, scores = vv$scores, hessian = Hv,
       n = m$n, n_part = m$n_part, n_clu = if (m$re) m$G else if (!is.null(vc_cl)) length(unique(vc_cl)) else NA_integer_,
       nq = if (m$re) m$nq else NA_integer_, random = m$re,
       runs = tab, regular = is_reg, flags = flags, lr_indep = NULL,
       X = m$X, Z = m$Z, d = m$d, y = m$y, adapt = run$adapt, model = m, vc_cl = vc_cl),
    class = "dem_twopart")
}

## 5.5, one-signed families at independence: return the independence model
.dem_boundary_refit <- function(m, fr, best, control, vc_cl, seed, nms, tab) {
  fam <- m$fam
  ll_fam <- tab$loglik[best]
  m0 <- m; m0$fam <- .dem_family("independence"); m0$np <- 0L
  p_best <- .dem_unpack(fr$runs[[best]]$par, m)
  p0 <- p_best; p0$theta <- numeric(0)
  st0 <- .dem_pack(p0, m0)
  ctrl0 <- control; ctrl0$starts_subset <- NULL
  f0 <- .dem_fit(m0, n_starts = 8L, start = st0, seed = seed, control = ctrl0, vc_cl = vc_cl)
  LR <- max(0, 2 * (ll_fam - f0$loglik))
  pv <- if (LR > 0) 0.5 * stats::pchisq(LR, 1, lower.tail = FALSE) else 1
  .dem_warn("the ", fam$name, " estimate is at the independence boundary; the data show no dependence of this sign: ",
            "try rotation 90/270 or a two-sided family.")
  th0 <- if (is.na(fam$indep)) 0 else fam$indep
  f0$coefficients <- c(f0$coefficients, theta = th0, tau_K = 0)
  k <- length(f0$coefficients)
  f0$derived <- c(f0$derived, theta = FALSE, tau_K = TRUE)
  J <- rbind(f0$jacobian, theta = 0, tau_K = 0)
  f0$jacobian <- J
  f0$vcov_natural <- lapply(f0$vcov_natural, function(V) {
    W <- matrix(NA_real_, k, k, dimnames = list(names(f0$coefficients), names(f0$coefficients)))
    W[seq_len(nrow(V)), seq_len(ncol(V))] <- V; W })
  f0$family <- fam; f0$rotation <- fam$rotation
  f0$npar <- f0$npar + 1L
  f0$flags$boundary <- TRUE
  f0$lr_indep <- c(LR = LR, p = pv)
  f0$runs_family <- tab
  f0
}

## 5.5, random intercept with sigma_mu / sigma_u < 0.02 only: refit without it
.dem_re_boundary_refit <- function(m, fr, best, control, vc_cl, seed, refit_args) {
  ll_re <- fr$tab$loglik[best]
  m0 <- .dem_model_mat(m$X, m$Z, m$d, m$y, m$fam, m$link, m$margin, cl = NULL, re = FALSE)
  vc0 <- if (!is.null(vc_cl)) vc_cl[m$cl] else NULL
  f0 <- .dem_fit(m0, n_starts = 8L, start = NULL, seed = seed, control = control, vc_cl = vc0)
  LR <- 2 * (ll_re - f0$loglik)
  .dem_warn(sprintf(paste0("sigma_mu / sigma_u < 0.02: the model without the random intercept is returned. ",
                           "LR statistic %.4g; under sigma_mu = 0 the loading gamma_mu is not identified, so no p-value is reported."), LR))
  f0$flags$re_boundary <- TRUE
  f0$lr_re <- LR
  f0
}

## ===========================================================================================
## S3 methods
## ===========================================================================================

#' Methods for dem_twopart fits
#'
#' `print()`, `summary()`, `coef()`, `vcov()`, `logLik()`, `nobs()` and
#' `predict()` for objects returned by [dem_twopart()]. `summary()` reports
#' Wald z tests, or t tests with `n_clu - 1` degrees of freedom when the
#' variance is `"cluster"`. `vcov(object, type =)` returns the natural-scale
#' variance of any computed type. `logLik()` has `df` equal to the number of
#' internal parameters, so that `AIC()` and `BIC()` work; `nobs()` is the
#' number of units, or of clusters with the random intercept. `predict()`
#' calls [dem_mean()].
#'
#' @param object,x A `dem_twopart` fit.
#' @param type For `vcov()`: `"hessian"`, `"opg"`, `"sandwich"` or
#'   `"cluster"` (default: the type chosen at fit time). For `predict()`: the
#'   `type` of [dem_mean()].
#' @param newdata Optional data frame for `predict()`.
#' @param re `"marginal"` or `"zero"`, as in [dem_mean()].
#' @param digits Number of significant digits printed.
#' @param ... Unused.
#' @return `coef()` a named numeric vector; `vcov()` a matrix; `logLik()` an
#'   object of class `"logLik"`; `nobs()` an integer; `summary()` an object of
#'   class `"summary.dem_twopart"` with the coefficient table; `predict()` a
#'   [dem_mean()] vector; `print()` returns its argument invisibly.
#' @name dem-methods
#' @family dem
#' @examples
#' sim <- dem_sim(400, family = "gaussian", tau = 0.3, seed = 1)
#' fit <- dem_twopart(T ~ ln_P + x1, ~ ln_P + x1 + z1, data = sim, n_starts = 1L,
#'                    control = list(allow_few_starts = TRUE))
#' summary(fit)
#' vcov(fit, type = "hessian")[1:2, 1:2]
#' AIC(fit)
#' head(predict(fit, type = "participation"))
NULL

#' @rdname dem-methods
#' @export
coef.dem_twopart <- function(object, ...) object$coefficients

#' @rdname dem-methods
#' @export
vcov.dem_twopart <- function(object, type = NULL, ...) {
  if (is.null(type)) return(object$vcov)
  type <- match.arg(type, c("hessian", "opg", "sandwich", "cluster"))
  V <- object$vcov_natural[[type]]
  if (is.null(V)) .dem_stop("variance type '", type, "' was not computed for this fit.")
  V
}

#' @rdname dem-methods
#' @export
logLik.dem_twopart <- function(object, ...) {
  structure(object$loglik, df = object$npar, nobs = stats::nobs(object), class = "logLik")
}

#' @rdname dem-methods
#' @export
nobs.dem_twopart <- function(object, ...) if (isTRUE(object$random)) object$n_clu else object$n

#' @rdname dem-methods
#' @export
summary.dem_twopart <- function(object, ...) {
  b <- object$coefficients
  se <- sqrt(pmax(diag(object$vcov), 0))
  st <- b / se
  if (identical(object$vcov_type, "cluster") && !isTRUE(object$random) && is.finite(object$n_clu)) {
    dfr <- object$n_clu - 1
    pv <- 2 * stats::pt(-abs(st), dfr); lab <- "t value"
  } else {
    dfr <- NA; pv <- 2 * stats::pnorm(-abs(st)); lab <- "z value"
  }
  tab <- cbind(Estimate = b, `Std. Error` = se, stat = st, `Pr(>|.|)` = pv)
  colnames(tab)[3] <- lab
  structure(list(coefficients = tab, derived = object$derived, loglik = object$loglik, n = object$n,
                 n_part = object$n_part, n_clu = object$n_clu, family = object$family$name,
                 part_link = object$part_link, int_margin = object$int_margin, vcov_type = object$vcov_type,
                 df = dfr, regular = object$regular, flags = object$flags, identification = object$identification,
                 random = object$random),
            class = "summary.dem_twopart")
}

#' @rdname dem-methods
#' @export
print.summary.dem_twopart <- function(x, digits = 5, ...) .ie_wrap_print(x, function() {
  cat("Copula two-part model (dem_twopart): family ", x$family, ", ", x$part_link, " / ", x$int_margin,
      if (isTRUE(x$random)) ", random intercept", "\n", sep = "")
  cat(sprintf("n = %d, participants = %d%s; logLik = %.6f; variance: %s%s\n", x$n, x$n_part,
              if (is.finite(x$n_clu)) sprintf(", clusters = %d", x$n_clu) else "", x$loglik, x$vcov_type,
              if (is.finite(x$df)) sprintf(" (t with %d df)", x$df) else ""))
  cat("identification:", x$identification, "; regular maximum:", x$regular,
      if (isTRUE(x$flags$boundary)) "; at the independence boundary" else "", "\n")
  stats::printCoefmat(x$coefficients, digits = digits, signif.legend = FALSE, na.print = "NA")
  if (any(x$derived)) cat("derived:", paste(names(x$derived)[x$derived], collapse = ", "), "\n")
  invisible(x)
})

#' @rdname dem-methods
#' @export
print.dem_twopart <- function(x, digits = 5, ...) .ie_wrap_print(x, function() {
  cat("Copula two-part model (dem_twopart): family ", x$family$name, ", ", x$part_link, " / ",
      x$int_margin, if (isTRUE(x$random)) ", random intercept", "\n", sep = "")
  cat(sprintf("n = %d, participants = %d; logLik = %.6f; regular = %s\n", x$n, x$n_part, x$loglik, x$regular))
  print(signif(x$coefficients, digits))
  invisible(x)
})

#' @rdname dem-methods
#' @export
predict.dem_twopart <- function(object, newdata = NULL, type = "unconditional", re = "marginal", ...) {
  dem_mean(object, newdata = newdata, type = type, re = re)
}

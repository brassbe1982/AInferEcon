# Helpers for test-cap.R and test-ge.R (GE_v1.0.md, section 8).
#
# 1. Registers the S3 methods of the cap_ and ge_ layers when the package is
#    loaded with devtools::load_all() before roxygen2::document() has written
#    them to NAMESPACE. Guarded: does nothing for a method already registered.
# 2. ge_near(): maximum absolute difference check with a readable message.
# 3. ref_solve_eq(): the CompEcon engine's solve_eq() and lerner_ab(), copied
#    verbatim from ge_engine.R (MD5 6904db3a000bcf051dc28922386cb7e8, the
#    original code) as the reference for the identical() checks of TP-G06.

local({
  ns <- tryCatch(asNamespace("AInferEcon"), error = function(e) NULL)
  if (is.null(ns)) return(invisible(NULL))
  tbl <- get(".__S3MethodsTable__.", envir = baseenv())
  meth <- list(c("print", "cap_serving_cost"), c("print", "cap_fullprice"),
               c("print", "cap_scarcity"), c("print", "ge_calibration_fit"),
               c("print", "ge_eq"), c("print", "ge_path"), c("print", "ge_mc"),
               c("summary", "ge_mc"), c("print", "summary.ge_mc"),
               c("print", "ge_cycle"))
  for (m in meth) {
    fn <- paste0(m[1], ".", m[2])
    if (exists(fn, envir = ns, inherits = FALSE) &&
        !exists(fn, envir = tbl, inherits = FALSE)) {
      registerS3method(m[1], m[2], get(fn, envir = ns, inherits = FALSE),
                       envir = ns)
    }
  }
  invisible(NULL)
})

ge_near <- function(object, expected, tolerance = 1e-12) {
  a <- unname(as.numeric(object))
  e <- unname(as.numeric(expected))
  ok <- length(a) == length(e)
  d <- NA_real_
  if (ok) {
    special <- is.na(a) | is.na(e) | is.infinite(a) | is.infinite(e)
    ok <- identical(is.na(a), is.na(e)) &&
      all(a[special & !is.na(a)] == e[special & !is.na(e)])
    d <- if (any(!special)) max(abs(a[!special] - e[!special])) else 0
    ok <- ok && d <= tolerance
  }
  testthat::expect(isTRUE(ok), sprintf(
    "max |difference| %s > %g.\n  actual:   %s\n  expected: %s", format(d),
    tolerance, paste(format(a, digits = 15), collapse = ", "),
    paste(format(e, digits = 15), collapse = ", ")))
  invisible(object)
}

ref_lerner_ab <- function(s, strategic, eps, sigma, kappa = 0) {
  SF  <- sum(s[strategic])
  st  <- ifelse(strategic, s + kappa * (SF - s), 0)
  L   <- ifelse(strategic, st / eps + (1 - st) / sigma, 0)
  pmin(L, 0.95)
}

ref_solve_eq <- function(w, c, cap, A, eps, sigma, strategic, kappa = 0,
                         pcap = NULL, tol = 1e-9, maxit = 2000) {
  active <- w > 0
  n  <- length(w)
  L  <- ref_lerner_ab(w / sum(w), strategic, eps, sigma, kappa)
  p  <- c / (1 - L)
  pU <- p
  for (it in seq_len(maxit)) {
    P   <- sum(w[active] * p[active]^(1 - sigma))^(1 / (1 - sigma))
    Q   <- A * P^(-eps)
    q   <- ifelse(active, Q * w * (p / P)^(-sigma), 0)
    s   <- ifelse(active, w * p^(1 - sigma), 0); s <- s / sum(s)
    L   <- ref_lerner_ab(s, strategic & active, eps, sigma, kappa)
    pU  <- c / (1 - L)
    eta <- sigma * (1 - s) + eps * s
    pK  <- ifelse(is.finite(cap) & active, p * (q / cap)^(1 / eta), 0)
    pn  <- pmax(pU, pK)
    if (!is.null(pcap)) pn <- ifelse(pcap > 0, pmin(pn, pmax(pcap, c)), pn)
    pn  <- ifelse(active, pn, c)
    lp  <- 0.5 * log(p) + 0.5 * log(pn)
    if (max(abs(lp - log(p))) < tol) { p <- exp(lp); break }
    p   <- exp(lp)
  }
  P  <- sum(w[active] * p[active]^(1 - sigma))^(1 / (1 - sigma))
  Q  <- A * P^(-eps)
  q  <- ifelse(active, Q * w * (p / P)^(-sigma), 0)
  qs <- pmin(q, cap)
  s  <- ifelse(active, p * q, 0); s <- s / sum(s)
  list(p = p, q = q, qs = qs, pU = pU, s = s, P = P, Q = Q,
       L = ifelse(active, (p - c) / p, 0), iter = it,
       rationed = any(q > cap * (1 + 1e-6)))
}

# Base-R reader of the shipped manifest ("key": { "value": <number>).
ge_read_manifest <- function(f) {
  txt <- paste(readLines(f, warn = FALSE), collapse = "\n")
  mm <- regmatches(txt, gregexpr('"([A-Za-z0-9_]+)": \\{\\s*"value": ([^,\n]+)',
                                 txt, perl = TRUE))[[1]]
  key <- sub('^"([A-Za-z0-9_]+)".*$', "\\1", mm)
  val <- sub('^.*"value": ', "", mm)
  stats::setNames(as.list(suppressWarnings(as.numeric(val))), key)
}

ge_manifest_file <- function() {
  f <- system.file("extdata", "compecon_results_manifest.json",
                   package = "AInferEcon")
  if (!nzchar(f)) f <- testthat::test_path("..", "..", "inst", "extdata",
                                           "compecon_results_manifest.json")
  f
}

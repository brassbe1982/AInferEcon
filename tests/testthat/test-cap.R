# Tests of the cap_ layer against GE_v1.0.md (02_Monograph/specs/GE_v1.0.md):
# test points TP-C01 to TP-C07 (section 8.1) and propositions P-C1 to P-C3.
# Every input is an arbitrary test point or a calibration value of the
# linear teaching benchmark; none is data. Expected values: Appendix B
# (out_04_cap_ge_checks.txt, blocks C1-C3).

test_that("TP-C01: cap_capacity is chi * u * K_c", {
  expect_equal(cap_capacity(K_c = 1000, chi = 6, u = 0.8), 4800)
  expect_equal(cap_capacity(c(1, 2), 3), c(3, 6))
  expect_error(cap_capacity(-1, 1), "K_c")
  expect_error(cap_capacity(1, 0), "chi")
  expect_error(cap_capacity(1, 1, 1.2), "u")
})

test_that("TP-C02: cap_serving_cost (P-C1)", {
  z <- cap_serving_cost(T_in = 2, T_out = 0.5, chi_in = 30, chi_out = 6,
                        R_c = 3, u = 0.8)
  expect_s3_class(z, "cap_serving_cost")
  ge_near(z$hours, 0.15)
  ge_near(z$cost, 0.5625)
  ge_near(z$cost_in, 0.125)
  ge_near(z$cost_out, 0.625)
  ge_near(z$ratio, 5)
  ge_near(z$cost, 2 * z$cost_in + 0.5 * z$cost_out)
  expect_output(print(z), "accelerator-hours")
  expect_error(cap_serving_cost(1, 1, 1, 1, 1, u = 0), "u")
  expect_error(cap_serving_cost(1, 1, 0, 1, 1), "chi_in")
})

test_that("TP-C03: cap_fullprice, user-supplied delay and cap_latency (P-C2)", {
  ex <- c(u = 0.665285633720583, P_full = 2.195048794726915,
          Psi = 0.795048794726915, Omega = 1.082119570837336,
          Psi_K = 0.430271808371546, elasticity_posted = 0.253601312612745,
          T = 3.326428168602917)
  z1 <- cap_fullprice(P = 1, v = 2, B = 10, epsilon = 1.4, chi = 5, K_c = 1,
                      latency = function(u) 0.2 / (1 - u))
  expect_s3_class(z1, "cap_fullprice")
  expect_named(z1, names(ex))
  ge_near(unlist(z1), ex, 1e-9)
  z2 <- cap_fullprice(P = 1, v = 2, B = 10, epsilon = 1.4, chi = 5, K_c = 1,
                      latency = cap_latency, ell0 = 0.2)
  ge_near(unlist(z2), ex, 1e-9)
  expect_output(print(z2), "rigid")
  # with u given: the full price only
  zu <- cap_fullprice(P = 1, v = 2, u = 0.5, ell0 = 0.2)
  expect_named(zu, "P_full")
  ge_near(zu$P_full, 1 + 2 * 0.4)
  expect_error(cap_fullprice(1, 1, B = 1), "missing")
  expect_error(cap_fullprice(1, 1, B = 1, epsilon = 1, chi = 1, K_c = 1,
                             latency = function(u) 1 - u), "increase")
})

test_that("TP-C04: comparative statics of the full price by central differences", {
  fp <- function(P = 1, Kc = 1) cap_fullprice(P = P, v = 2, B = 10,
                                              epsilon = 1.4, chi = 5,
                                              K_c = Kc, ell0 = 0.2)
  d <- 1e-6
  z <- fp()
  num_el <- -(log(fp(P = exp(d))$T) - log(fp(P = exp(-d))$T)) / (2 * d)
  num_dp <- (fp(Kc = exp(d))$Psi - fp(Kc = exp(-d))$Psi) / (2 * d)
  ge_near(num_el, z$elasticity_posted, 1e-7)
  ge_near(num_dp, -z$P_full * z$Psi_K, 1e-7)
  ge_near(-z$P_full * z$Psi_K, -0.944467614370932, 1e-9)
})

test_that("TP-C05: utilisation falls with K_c; v -> 0 gives epsilon", {
  z <- cap_fullprice(P = 1, v = 2, B = 10, epsilon = 1.4, chi = 5, K_c = 1.1,
                     ell0 = 0.2)
  ge_near(z$u, 0.639452260240834, 1e-9)
  expect_lt(z$u, 0.665285633720583)
  expect_lt(z$Psi_K, 1 / 1.4)
  z0 <- cap_fullprice(P = 1, v = 1e-9, B = 2, epsilon = 1.4, chi = 5, K_c = 1,
                      ell0 = 0.2)
  ge_near(z0$elasticity_posted, 1.4, 1e-6)
})

test_that("TP-C06: cap_scarcity linear benchmark (P-C3; manifest group B)", {
  z <- cap_scarcity("linear", shortfall = 0.10, d0 = 5, d1 = 0.4, c = 0.5,
                    N = 4)
  expect_s3_class(z, "cap_scarcity")
  expect_named(z, c("dT", "Psi", "dW", "dW_share", "P_K", "inv_elasticity"))
  ge_near(z$dT, 0.9)
  ge_near(z$Psi, 0.36)
  ge_near(z$dW, 0.972)
  ge_near(z$dW_share, 0.0384)
  ge_near(z$inv_elasticity, 2.57142857142857, 1e-13)
  ig <- stats::integrate(function(q) 5 - 0.4 * q - 0.5, 9 - 0.9, 9)$value
  ge_near(z$dW, ig, 1e-10)
  # the two forms of dW (4.3)
  ge_near(z$dW, z$Psi * (1.4 - 0.5) / 0.4 + z$Psi^2 / (2 * 0.4), 1e-12)
  man <- ge_read_manifest(ge_manifest_file())
  ge_near(c(z$Psi, z$dW, 100 * z$dW_share, z$inv_elasticity),
          c(man$psi_10pct, man$dw_scar_10pct, man$dw_scar_10pct_share,
            man$prop3_implied_elast), 1e-8)
  expect_output(print(z), "teaching")
  expect_error(cap_scarcity("linear", shortfall = 1, d0 = 5, d1 = 0.4,
                            c = 0.5, N = 4), "shortfall")
  expect_error(cap_scarcity("linear", shortfall = 0.1, d0 = 0.4, d1 = 0.4,
                            c = 0.5, N = 4), "d0")
})

test_that("TP-C07: cap_latency and the log premium", {
  expect_equal(cap_latency(0.5, 0.2), 0.4)
  expect_equal(cap_latency(0.5, 0.2, deriv = TRUE), 0.8)
  expect_error(cap_latency(1), "u")
  expect_error(cap_latency(0.5, 0), "ell0")
  pr <- cap_scarcity("premium", P = c(7.5, 0.6), P_U = c(6, 0.6))
  ge_near(pr, c(0.223143551314210, 0), 1e-15)
  expect_error(cap_scarcity("premium", P = 1, P_U = c(1, 2)), "same length")
  expect_error(cap_scarcity("premium", P = 0, P_U = 1), "P")
})

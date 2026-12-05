test_that("ie_notation returns a unique, complete table", {
  n <- ie_notation()
  expect_s3_class(n, "data.frame")
  expect_named(n, c("symbol", "latex", "meaning", "layer", "replaces"))
  expect_false(anyDuplicated(n$symbol) > 0)
  expect_true(all(nzchar(n$meaning)))
  expect_true(all(n$layer %in% c("tok", "idx", "tpf", "agt", "dem", "reb",
                                 "mkt", "cap", "ge", "gro", "ie")))
})

test_that("ie_notation filters by layer", {
  d <- ie_notation("dem")
  expect_true(nrow(d) > 0)
  expect_true(all(d$layer == "dem"))
  expect_equal(nrow(ie_notation("none")), 0L)
  expect_error(ie_notation(1), "character")
})

test_that("notation uses ASCII symbols only", {
  n <- ie_notation()
  expect_true(all(!grepl("[^ -~]", n$symbol)))
})

test_that("E is measured per 10^6 tokens (G1/G2 decision 1)", {
  n <- ie_notation()
  expect_match(n$meaning[n$symbol == "E"], "10^6 tokens", fixed = TRUE)
  expect_true(all(c("P_tok", "P_UV", "P_S", "m_tok", "X_G") %in% n$symbol))
})

test_that("ie_data_path and ie_demirer_path read their environment variables", {
  withr_set <- function(var, val, code) {
    old <- Sys.getenv(var, unset = NA)
    on.exit(if (is.na(old)) Sys.unsetenv(var) else do.call(Sys.setenv, setNames(list(old), var)))
    if (is.na(val)) Sys.unsetenv(var) else do.call(Sys.setenv, setNames(list(val), var))
    force(code)
  }
  withr_set("AINFERECON_DATA_DIR", NA, {
    expect_true(is.na(ie_data_path(must_exist = FALSE)))
    expect_error(ie_data_path(), "AINFERECON_DATA_DIR")
  })
  d <- tempdir()
  withr_set("AINFERECON_DEMIRER_DIR", d, {
    expect_equal(ie_demirer_path(), d)
    expect_equal(ie_demirer_path("x.csv", must_exist = FALSE), file.path(d, "x.csv"))
    expect_error(ie_demirer_path("no-such-file.csv"), "does not exist")
  })
  expect_error(ie_data_path(must_exist = NA), "TRUE or FALSE")
})

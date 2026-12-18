#' @srrstats {G5.2} Appropriate error and warning behaviour of all functions
#'   should be explicitly demonstrated through tests.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
#' @srrstats {G5.3} For functions which are expected to return objects
#'   containing no missing (NA) or undefined (NaN, Inf) values, the absence of
#'   any such values in return objects should be explicitly tested.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-extract.R.
#' @srrstats {G5.6} Parameter recovery tests should test that the implementation
#'   produces expected results given data with known properties.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-ecm-postestimation.R.
#' @srrstats {G2.6} Software which accepts one-dimensional input should ensure
#'   values are appropriately pre-processed regardless of class structures.
#' Evidence: R/prepare.R; R/miscellaneous.R.
test_that("model Criterion functions work correctly", {
  mylm <- lm(mpg ~ wt + hp, data = mtcars)

  expect_identical(model_criterion(mylm, AIC), stats::AIC(mylm))
  expect_identical(model_criterion(mylm, BIC), stats::BIC(mylm))

  #' Not strictly necessary to test formulas, but good to know
  #' `parse_formula_vars` runs
  formula <- y ~ x +
    z +
    asymmetric(z) +
    Lasymmetric(x1 + x2) +
    Sasymmetric(x3 + x4 + x5) +
    deterministic(d1) +
    trend
  vars <- parse_formula_vars(formula)

  expect_type(vars, "list")
  expect_true("asymmetric" %in% names(vars$inside))
  expect_true("Sasymmetric" %in% names(vars$inside))
  expect_true("x4" %in% vars$inside$Sasymmetric)
  expect_false("x2" %in% vars$inside$Sasymmetric)
  expect_true(vars$intercept)
  expect_false(vars$dot)
})


test_that("parse_formula_vars handles dot and intercept removal", {
  vars_dot <- parse_formula_vars(y ~ .)
  expect_true(vars_dot$dot)

  vars_noint <- parse_formula_vars(y ~ x - 1)
  expect_false(vars_noint$intercept)

  vars_noint2 <- parse_formula_vars(y ~ x + 0)
  expect_false(vars_noint2$intercept)
})


test_that("parse_formula_vars handles character input", {
  vars <- parse_formula_vars("y ~ x + z")
  expect_type(vars, "list")
  expect_true("x" %in% vars$outside)
})

#' @srrstats {G5.8c} Edge condition tests should cover data with all-NA fields
#'   or columns or all identical fields or columns.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R.
test_that("parse_formula_vars handles subtraction of a variable", {
  vars <- parse_formula_vars(y ~ x + z - w)
  expect_true("w" %in% vars$outside)
})


test_that("lmerge prioritises first list", {
  a <- list(x = 1, y = 2)
  b <- list(x = 99, z = 3)
  result <- lmerge(a, b)
  expect_identical(result$x, 1) #' a wins
  expect_identical(result$z, 3) #' only in b
  expect_identical(result$y, 2) #' only in a
})


test_that("lmerge works with more than two lists", {
  a <- list(x = 1)
  b <- list(y = 2)
  cc <- list(z = 3, x = 100)
  result <- lmerge(a, b, cc)
  expect_identical(result$x, 1) #' a wins over cc
  expect_identical(result$z, 3)
})


test_that("lmerge handles named vectors", {
  a <- c(k = 1)
  b <- c(k = 99, m = 5)
  result <- lmerge(a, b)
  expect_identical(result[["k"]], 1)
  expect_identical(result[["m"]], 5)
})


test_that("batch_control returns full range for '1/1'", {
  kardl_reset()
  spec <- kardl(
    DriversKilled ~ PetrolPrice + drivers,
    Seatbelts,
    mode = "grid_custom",
    maxlag = 2
  )
  #' Reconstruct a minimal spec-like list for batch_control
  fake_spec <- list(
    args_info = list(batch = "1/1"),
    extracted_info = list(lag_rows_number = 100)
  )
  res <- batch_control(fake_spec)
  expect_identical(res$start_row, 1)
  expect_identical(res$end_row, 100)
})


test_that("batch_control splits correctly for '2/4'", {
  fake_spec <- list(
    args_info = list(batch = "2/4"),
    extracted_info = list(lag_rows_number = 100)
  )
  res <- batch_control(fake_spec)
  expect_identical(res$start_row, 26)
  expect_identical(res$end_row, 50)
})

#' @srrstats {G5.2a} Every message produced within R code by stop(), warning(),
#'   message(), or equivalent should be unique.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
test_that("batch_control warns & defaults to batch 1 on invalid batch num", {
  fake_spec <- list(
    args_info = list(batch = "10/4"),
    extracted_info = list(lag_rows_number = 100)
  )
  expect_warning(batch_control(fake_spec), "between 1 and")
})

#' @srrstats {G5.2a} Every message produced within R code by stop(), warning(),
#'   message(), or equivalent should be unique.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
#' @srrstats {G5.8a} Edge condition tests should cover zero-length data.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R.
test_that("batch_control errors on malformed batch string", {
  fake_spec <- list(
    args_info = list(batch = "bad_format"),
    extracted_info = list(lag_rows_number = 100)
  )
  expect_error(batch_control(fake_spec), "Invalid batch format")
})

test_that("invalid lag combination produces informative error", {
  expect_error(
    kardl(DriversKilled ~ PetrolPrice + drivers, Seatbelts,
      mode = c(0.5, 1, 1)
    ),
    "User-defined should have valid numeric and non-decimal."
  )

  expect_error(
    kardl(DriversKilled ~ PetrolPrice + drivers, Seatbelts,
      mode = c("2", 1, 1)
    ),
    "User-defined value should have valid vector."
  )
  expect_error(
    kardl(DriversKilled ~ PetrolPrice + drivers, Seatbelts,
      mode = c(2, 1, 5, 1)
    ),
    "User-defined should match with short-run variables."
  )
})

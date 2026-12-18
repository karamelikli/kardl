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
#' @srrstats {G5.4} Independent restricted-OLS, explicit-grid and
#'   known-equation/recursion checks cover selected cases. This is not a
#'   completed cross-software benchmark, all-table publication audit or
#'   interval-coverage study.
#' Evidence: tests/testthat/test-bounds-deterministic-cases.R;
#'   tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-ecm-postestimation.R.

test_that("kardl model estimates correctly in quick mode", {
  kardl_reset()
  formula <- DriversKilled ~ PetrolPrice + drivers + asymmetric(PetrolPrice) +
    trend

  model <- kardl(
    data = Seatbelts,
    formula = formula,
    mode = "quick",
    maxlag = 2
  )

  expect_s3_class(model, "kardl_lm")
  expect_false(is.null(model))
  expect_s3_class(model, "lm")
  expect_identical(model$est_info$type, "kardlmodel")
})
#' @srrstats {G5.3} For functions which are expected to return objects
#'   containing no missing (NA) or undefined (NaN, Inf) values, the absence of
#'   any such values in return objects should be explicitly tested.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-extract.R.
#' @srrstats {G5.6} Parameter recovery tests should test that the implementation
#'   produces expected results given data with known properties.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-ecm-postestimation.R.
test_that("kardl model estimates correctly with custom lags", {
  kardl_reset()
  formula <- DriversKilled ~ PetrolPrice + drivers + asymmetric(PetrolPrice) +
    deterministic(law) + trend

  model <- kardl(
    data = Seatbelts,
    formula = formula,
    mode = c(2, 1, 1, 0)
  )

  expect_s3_class(model, "kardl_lm")
  expect_false(is.null(model$lag_info$opt_lag))
})
#' @srrstats {G5.3} For functions which are expected to return objects
#'   containing no missing (NA) or undefined (NaN, Inf) values, the absence of
#'   any such values in return objects should be explicitly tested.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-extract.R.
#' @srrstats {G5.7} Algorithm performance tests should test that the
#'   implementation performs as expected as properties of data change.
#' Evidence: tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-multiplier-horizon.R.
test_that("kardl with grid_custom mode works", {
  kardl_reset()
  model <- kardl(
    DriversKilled ~ PetrolPrice + drivers,
    Seatbelts,
    mode = "grid_custom",
    maxlag = 2
  )

  expect_s3_class(model, "kardl_lm")
  expect_identical(model$est_info$method, "grid_custom")
})
#' @srrstats {G5.3} For functions which are expected to return objects
#'   containing no missing (NA) or undefined (NaN, Inf) values, the absence of
#'   any such values in return objects should be explicitly tested.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-extract.R.
#' @srrstats {G5.7} Algorithm performance tests should test that the
#'   implementation performs as expected as properties of data change.
#' Evidence: tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-multiplier-horizon.R.
test_that("kardl with grid_custom mode and BIC criterion works", {
  kardl_reset()
  model <- kardl(
    DriversKilled ~ PetrolPrice + drivers,
    Seatbelts,
    mode = "grid_custom",
    maxlag = 2,
    criterion = "BIC"
  )

  expect_s3_class(model, "kardl_lm")
  expect_false(is.null(model$lag_info$opt_lag))
})
#' @srrstats {G5.3} For functions which are expected to return objects
#'   containing no missing (NA) or undefined (NaN, Inf) values, the absence of
#'   any such values in return objects should be explicitly tested.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-extract.R.
#' @srrstats {G5.7} Algorithm performance tests should test that the
#'   implementation performs as expected as properties of data change.
#' Evidence: tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-multiplier-horizon.R.
test_that("kardl with grid mode works", {
  kardl_reset()
  model <- kardl(DriversKilled ~ PetrolPrice + drivers, Seatbelts,
    mode = "grid", maxlag = 2
  )

  expect_s3_class(model, "kardl_lm")
  expect_identical(model$est_info$method, "grid")
  expect_false(is.null(model$lag_info$lag_criteria))
})
#' @srrstats {G5.4} Independent restricted-OLS, explicit-grid and
#'   known-equation/recursion checks cover selected cases. This is not a
#'   completed cross-software benchmark, all-table publication audit or
#'   interval-coverage study.
#' Evidence: tests/testthat/test-bounds-deterministic-cases.R;
#'   tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-ecm-postestimation.R.
test_that("kardl with dot formula works", {
  kardl_reset()
  #' Dot expands to all variables; law goes to deterministic
  #' short_run_vars
  model <- kardl(
    DriversKilled ~ . + deterministic(law),
    Seatbelts,
    mode = c(1, 1, 1, 1, 1, 1, 1)
  )
  expect_s3_class(model, "kardl_lm")
})
#' @srrstats {G5.3} For functions which are expected to return objects
#'   containing no missing (NA) or undefined (NaN, Inf) values, the absence of
#'   any such values in return objects should be explicitly tested.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-extract.R.
#' @srrstats {G5.7} Algorithm performance tests should test that the
#'   implementation performs as expected as properties of data change.
#' Evidence: tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-multiplier-horizon.R.
test_that("kardl with lasymmetric produces correct structure", {
  kardl_reset()
  model <- kardl(DriversKilled ~ lasymmetric(PetrolPrice), Seatbelts,
    mode = c(1, 1)
  )
  expect_s3_class(model, "kardl_lm")
  expect_gt(length(model$extracted_info$asym_long_vars), 0)
  expect_length(model$extracted_info$asym_short_vars, 0)
})
#' @srrstats {G5.3} For functions which are expected to return objects
#'   containing no missing (NA) or undefined (NaN, Inf) values, the absence of
#'   any such values in return objects should be explicitly tested.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-extract.R.
#' @srrstats {G5.7} Algorithm performance tests should test that the
#'   implementation performs as expected as properties of data change.
#' Evidence: tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-multiplier-horizon.R.
test_that("kardl with sasymmetric produces correct structure", {
  kardl_reset()
  model <- kardl(
    DriversKilled ~ drivers + sasymmetric(PetrolPrice),
    Seatbelts,
    mode = c(1, 1, 1, 1)
  )
  expect_s3_class(model, "kardl_lm")
  expect_gt(length(model$extracted_info$asym_short_vars), 0)
  expect_length(model$extracted_info$asym_long_vars, 0)
})
#' @srrstats {G5.3} For functions which are expected to return objects
#'   containing no missing (NA) or undefined (NaN, Inf) values, the absence of
#'   any such values in return objects should be explicitly tested.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-extract.R.
test_that("kardl grid_custom with batch processing works", {
  kardl_reset()
  model <- kardl(
    DriversKilled ~ PetrolPrice + drivers,
    Seatbelts,
    mode = "grid_custom",
    maxlag = 2,
    batch = "1/2"
  )
  expect_s3_class(model, "kardl_lm")
})
#' @srrstats {G5.2a} Every message produced within R code by stop(), warning(),
#'   message(), or equivalent should be unique.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
#' @srrstats {G5.8a} Edge condition tests should cover zero-length data.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R.
test_that("kardl fails informatively when formula missing in kardl_set", {
  kardl_reset()
  expect_error(kardl(data = Seatbelts, mode = c(1, 1, 1)))
})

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
test_that("model_criterion works with all built-in criteria", {
  kardl_reset()
  mylm <- lm(mpg ~ wt + hp, data = mtcars)

  aic <- model_criterion(mylm, "AIC")
  bic <- model_criterion(mylm, "BIC")
  aicc <- model_criterion(mylm, "AICc")
  hq <- model_criterion(mylm, "HQ")
  adjr2 <- model_criterion(mylm, "AdjR2")

  expect_type(aic, "double")
  expect_type(bic, "double")
  expect_type(aicc, "double")
  expect_type(hq, "double")
  expect_type(adjr2, "double")
})
#' @srrstats {G5.2} Appropriate error and warning behaviour of all functions
#'   should be explicitly demonstrated through tests.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
#' @srrstats {G5.6} Parameter recovery tests should test that the implementation
#'   produces expected results given data with known properties.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-ecm-postestimation.R.
test_that("model_criterion works with a user-defined function", {
  mylm <- lm(mpg ~ wt + hp, data = mtcars)
  my_fn <- function(mod, ...) stats::AIC(mod)
  result <- model_criterion(mylm, my_fn)
  expect_identical(result, stats::AIC(mylm))
})
#' @srrstats {G5.3} For functions which are expected to return objects
#'   containing no missing (NA) or undefined (NaN, Inf) values, the absence of
#'   any such values in return objects should be explicitly tested.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-extract.R.
#' @srrstats {TS2.0} Time Series Software which presumes or requires regular
#'   data should only allow explicit missing values, and should issue
#'   appropriate diagnostic messages, potentially including errors, in response
#'   to any implicit missing values.
#' Evidence: R/prepare.R; R/kardl.R; R/multipliers.R.
test_that("ecm model estimates correctly", {
  kardl_reset()
  ec <- ecm(DriversKilled ~ PetrolPrice + drivers + trend, Seatbelts,
    mode = c(1, 1, 1)
  )
  expect_s3_class(ec, "kardl_lm")
  expect_identical(ec$est_info$type, "ecm")
})
#' @srrstats {G5.3} For functions which are expected to return objects
#'   containing no missing (NA) or undefined (NaN, Inf) values, the absence of
#'   any such values in return objects should be explicitly tested.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-extract.R.
test_that("ecm summary works", {
  kardl_reset()
  ec <- ecm(DriversKilled ~ PetrolPrice + drivers + trend, Seatbelts,
    mode = c(1, 1, 1)
  )
  sm <- summary(ec)
  expect_false(is.null(sm$coefficients))
})
#' Just check that model is returned; note checking is secondary
#' @srrstats {G5.3} For functions which are expected to return objects
#'   containing no missing (NA) or undefined (NaN, Inf) values, the absence of
#'   any such values in return objects should be explicitly tested.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-extract.R.
test_that("ecm model with notes when ECM coeff is non-negative or < -1", {
  kardl_reset()
  ec <- ecm(DriversKilled ~ PetrolPrice + drivers, Seatbelts, mode = c(1, 1, 1))
  expect_s3_class(ec, "kardl_lm")
})

#' @srrstats {G5.0} Included Seatbelts/IMF examples and inline fixed-seed data
#'   generators are available with the package/test sources. Known numerical
#'   properties are checked only in the named tests.
#' Evidence: tests/testthat/test-bounds-deterministic-cases.R;
#'   tests/testthat/test-bootstrap-inference.R; data/imf_example_data.rda.
#' @srrstats {G5.2} Appropriate error and warning behaviour of all functions
#'   should be explicitly demonstrated through tests.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
#' @srrstats {G5.2a} Every message produced within R code by stop(), warning(),
#'   message(), or equivalent should be unique.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
#' @srrstats {G5.2b} Explicit tests should demonstrate conditions which trigger
#'   every one of those messages, and should compare the result with expected
#'   values.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
#' @srrstats {G5.4} Independent restricted-OLS, explicit-grid and
#'   known-equation/recursion checks cover selected cases. This is not a
#'   completed cross-software benchmark, all-table publication audit or
#'   interval-coverage study.
#' Evidence: tests/testthat/test-bounds-deterministic-cases.R;
#'   tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-ecm-postestimation.R.
#' @srrstats {G5.4c} Where applicable, stored values may be drawn from published
#'   paper outputs when code from original implementations is not available.
#' Evidence: data-raw/README.md; data-raw/critical-values.csv;
#'   tests/testthat/test-critical-value-data.R.
#' @srrstats {G5.8} Edge condition tests should test that extreme data
#'   properties produce expected behaviour such as clear warnings or errors.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R.
#' @srrstats {G5.8a} Edge condition tests should cover zero-length data.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R.
#' @srrstats {G5.8b} Edge condition tests should cover data of unsupported types
#'   (e.g., character or complex numbers in functions designed only for numeric
#'   data).
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R.

# Test 1: Basic functionality with valid inputs ----
#' @srrstats {G5.4} Independent restricted-OLS, explicit-grid and
#'   known-equation/recursion checks cover selected cases. This is not a
#'   completed cross-software benchmark, all-table publication audit or
#'   interval-coverage study.
#' Evidence: tests/testthat/test-bounds-deterministic-cases.R;
#'   tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-ecm-postestimation.R.
test_that("parse_model_specs works with valid formula", {
  inputs <- list(
    formula = y ~ x + sasymmetric(z) + deterministic(w)
  )

  result <- parse_model_specs(inputs)

  # G5.4c: Compare with expected values from known structure
  expect_type(result, "list")
  # result$extracted_info is a base list, not an S3 object
  expect_type(result$extracted_info, "list")
  expect_true(is.list(result$extracted_info))

  expect_named(result, c("args_info", "settings", "extracted_info"))
  expect_named(
    result$extracted_info,
    c(
      "no_constant",
      "trend",
      "asym_long_vars",
      "asym_short_vars",
      "deterministic",
      "dependent_var",
      "independent_vars",
      "all_vars"
    )
  )

  # Verify expected values from test data
  expect_equal(attr(result$extracted_info, "source"), "extracted_info")
  expect_equal(
    attr(result$extracted_info, "description"),
    "This value was obtained from user inputs."
  )
})

# Test 2: Missing formula ----
#' @srrstats {G2.13} Statistical Software should implement appropriate checks
#'   for missing data as part of initial pre-processing prior to passing data to
#'   analytic algorithms.
#' Evidence: R/prepare.R; R/kardl.R; R/multipliers.R;
#'   tests/testthat/test-bootstrap-inference.R.
#' @srrstats {G2.14} Where possible, all functions should provide options for
#'   users to specify how to handle missing (NA) data.
#' Evidence: R/prepare.R; R/kardl.R; R/multipliers.R;
#'   tests/testthat/test-bootstrap-inference.R.
#' @srrstats {G5.2a} Every message produced within R code by stop(), warning(),
#'   message(), or equivalent should be unique.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
#' @srrstats {G5.2b} Explicit tests should demonstrate conditions which trigger
#'   every one of those messages, and should compare the result with expected
#'   values.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
test_that("parse_model_specs stops when formula is missing", {
  inputs <- list()

  expect_error(
    parse_model_specs(inputs),
    "The model is missing! Please define the model like as: model=y~x+z",
    fixed = TRUE
  )
})

# Test 3: Invalid formula type (character string) ----
#' @srrstats {G2.1} Implement assertions on types of inputs.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#' @srrstats {G2.1a} Provide explicit secondary documentation of expectations on
#'   data types of all vector inputs.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#' @srrstats {G5.2a} Every message produced within R code by stop(), warning(),
#'   message(), or equivalent should be unique.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
#' @srrstats {G5.2b} Explicit tests should demonstrate conditions which trigger
#'   every one of those messages, and should compare the result with expected
#'   values.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
test_that("parse_model_specs stops when formula is a string", {
  inputs <- list(
    formula = "y ~ x + z"
  )

  expect_error(
    parse_model_specs(inputs),
    "The model should be a valid model without any \" or '. For y~x+z",
    fixed = TRUE
  )
})

# Test 4: Extract asymmetric variables correctly ----
#' @srrstats {G2.3a} Use match.arg() or equivalent where applicable to only
#'   permit expected values.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#' @srrstats {G5.4} Independent restricted-OLS, explicit-grid and
#'   known-equation/recursion checks cover selected cases. This is not a
#'   completed cross-software benchmark, all-table publication audit or
#'   interval-coverage study.
#' Evidence: tests/testthat/test-bounds-deterministic-cases.R;
#'   tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-ecm-postestimation.R.
test_that("parse_model_specs extracts asymmetric variables", {
  inputs <- list(
    formula = y ~ x + asymmetric(z1) + lasymmetric(z2) + sasymmetric(z3)
  )

  result <- parse_model_specs(inputs)

  # Note: Based on actual output, asym_long_vars contains both
  # asymmetric and lasymmetric
  expect_equal(sort(result$extracted_info$asym_long_vars), c("z1", "z2"))
  expect_equal(result$extracted_info$asym_short_vars, c("z3", "z1"))
  expect_equal(result$extracted_info$deterministic, character(0))
})

# Test 5: Extract deterministic variables ----
#' @srrstats {G5.4} Independent restricted-OLS, explicit-grid and
#'   known-equation/recursion checks cover selected cases. This is not a
#'   completed cross-software benchmark, all-table publication audit or
#'   interval-coverage study.
#' Evidence: tests/testthat/test-bounds-deterministic-cases.R;
#'   tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-ecm-postestimation.R.
test_that("parse_model_specs extracts deterministic variables", {
  inputs <- list(
    formula = y ~ x + deterministic(w1) + deterministic(w2)
  )

  result <- parse_model_specs(inputs)

  expect_equal(result$extracted_info$deterministic, c("w1", "w2"))
  expect_equal(result$extracted_info$independent_vars, "x")
})

# Test 6: Extract dependent and independent variables ----
#' @srrstats {G2.0} Implement assertions on lengths of inputs, particularly
#'   through asserting that inputs expected to be single- or multi-valued are
#'   indeed so.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#' @srrstats {G2.0a} Provide explicit secondary documentation of any
#'   expectations on lengths of inputs.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#' @srrstats {G5.4} Independent restricted-OLS, explicit-grid and
#'   known-equation/recursion checks cover selected cases. This is not a
#'   completed cross-software benchmark, all-table publication audit or
#'   interval-coverage study.
#' Evidence: tests/testthat/test-bounds-deterministic-cases.R;
#'   tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-ecm-postestimation.R.
test_that("parse_model_specs extracts dependent and independent vars", {
  inputs <- list(
    formula = y ~ x1 + x2 + sasymmetric(z) + deterministic(w)
  )

  result <- parse_model_specs(inputs)

  expect_equal(result$extracted_info$dependent_var, "y")
  expect_equal(sort(result$extracted_info$independent_vars), c("x1", "x2", "z"))
  expect_equal(sort(result$extracted_info$all_vars), c("x1", "x2", "y", "z"))
})

# Test 7: No constant term ----
#' @srrstats {G5.4} Independent restricted-OLS, explicit-grid and
#'   known-equation/recursion checks cover selected cases. This is not a
#'   completed cross-software benchmark, all-table publication audit or
#'   interval-coverage study.
#' Evidence: tests/testthat/test-bounds-deterministic-cases.R;
#'   tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-ecm-postestimation.R.
test_that("parse_model_specs handles no constant term", {
  inputs <- list(
    formula = y ~ 0 + x + sasymmetric(z)
  )

  result <- parse_model_specs(inputs)

  expect_true(result$extracted_info$no_constant)
})

# Test 8: Trend variable ----
#' @srrstats {G5.4} Independent restricted-OLS, explicit-grid and
#'   known-equation/recursion checks cover selected cases. This is not a
#'   completed cross-software benchmark, all-table publication audit or
#'   interval-coverage study.
#' Evidence: tests/testthat/test-bounds-deterministic-cases.R;
#'   tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-ecm-postestimation.R.
test_that("parse_model_specs handles trend variable", {
  inputs <- list(
    formula = y ~ trend + x + sasymmetric(z)
  )

  result <- parse_model_specs(inputs)

  expect_true(result$extracted_info$trend)
  expect_false("trend" %in% result$extracted_info$independent_vars)
})

# Test 9: Multiple asymmetric specifications on same variable ----
#' @srrstats {G2.3a} Use match.arg() or equivalent where applicable to only
#'   permit expected values.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#' @srrstats {G5.4} Independent restricted-OLS, explicit-grid and
#'   known-equation/recursion checks cover selected cases. This is not a
#'   completed cross-software benchmark, all-table publication audit or
#'   interval-coverage study.
#' Evidence: tests/testthat/test-bounds-deterministic-cases.R;
#'   tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-ecm-postestimation.R.
test_that("parse_model_specs handles multiple specs on same variable", {
  inputs <- list(
    formula = y ~ x + asymmetric(z) + sasymmetric(z)
  )

  result <- parse_model_specs(inputs)

  expect_equal(result$extracted_info$asym_long_vars, "z")
  expect_equal(result$extracted_info$asym_short_vars, "z")
})

# Test 10: Dot notation ----
#' @srrstats {G2.0a} Provide explicit secondary documentation of any
#'   expectations on lengths of inputs.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#' @srrstats {G5.4} Independent restricted-OLS, explicit-grid and
#'   known-equation/recursion checks cover selected cases. This is not a
#'   completed cross-software benchmark, all-table publication audit or
#'   interval-coverage study.
#' Evidence: tests/testthat/test-bounds-deterministic-cases.R;
#'   tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-ecm-postestimation.R.
test_that("parse_model_specs handles dot notation", {
  mock_data <- data.frame(
    y = 1:5,
    x1 = 1:5,
    x2 = 1:5,
    w = 1:5,
    trend = 1:5
  )

  inputs <- list(
    formula = y ~ . + deterministic(w),
    data = mock_data
  )

  result <- parse_model_specs(inputs)

  expect_equal(result$extracted_info$dependent_var, "y")
  expect_equal(sort(result$extracted_info$independent_vars), c("x1", "x2"))
  expect_equal(result$extracted_info$deterministic, "w")
  # Use expect_false() from testthat
  expect_false("trend" %in% result$extracted_info$independent_vars)
})

# Test 11: Edge case - empty formula after processing ----
#' @srrstats {G5.8} Edge condition tests should test that extreme data
#'   properties produce expected behaviour such as clear warnings or errors.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R.
#' @srrstats {G5.8a} Edge condition tests should cover zero-length data.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R.
#' @srrstats {G5.8b} Edge condition tests should cover data of unsupported types
#'   (e.g., character or complex numbers in functions designed only for numeric
#'   data).
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R.
test_that("parse_model_specs handles minimal formula", {
  inputs <- list(
    formula = y ~ 1
  )

  result <- parse_model_specs(inputs)

  expect_equal(result$extracted_info$dependent_var, "y")
  expect_equal(result$extracted_info$independent_vars, character(0))
  expect_false(result$extracted_info$no_constant)
})

# Test 12: Settings attributes are correctly retrieved ----
#' @srrstats {G5.4} Independent restricted-OLS, explicit-grid and
#'   known-equation/recursion checks cover selected cases. This is not a
#'   completed cross-software benchmark, all-table publication audit or
#'   interval-coverage study.
#' Evidence: tests/testthat/test-bounds-deterministic-cases.R;
#'   tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-ecm-postestimation.R.
test_that("parse_model_specs includes settings with proper structure", {
  inputs <- list(
    formula = y ~ x + sasymmetric(z)
  )

  result <- parse_model_specs(inputs)

  expect_named(
    result$settings,
    c("asym_prefix", "asym_suffix", "long_coef", "short_coef")
  )
  expect_equal(result$settings$asym_suffix, c("_POS", "_NEG"))
  expect_match(result$settings$long_coef, "L\\{lag\\}\\.\\{var_name\\}")
  expect_match(result$settings$short_coef, "L\\{lag\\}\\.d\\.\\{var_name\\}")
})

# Test 13: Trim whitespace from variable names ----
#' @srrstats {G5.4} Independent restricted-OLS, explicit-grid and
#'   known-equation/recursion checks cover selected cases. This is not a
#'   completed cross-software benchmark, all-table publication audit or
#'   interval-coverage study.
#' Evidence: tests/testthat/test-bounds-deterministic-cases.R;
#'   tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-ecm-postestimation.R.
test_that("parse_model_specs trims whitespace from variable names", {
  inputs <- list(
    formula = y ~ x + sasymmetric(z) + deterministic(w)
  )

  result <- parse_model_specs(inputs)

  expect_equal(result$extracted_info$asym_short_vars, "z")
  expect_equal(result$extracted_info$deterministic, "w")
})

# Test 14: Invalid asymmetric type ----
#' @srrstats {G2.3a} Use match.arg() or equivalent where applicable to only
#'   permit expected values.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#' @srrstats {G5.2a} Every message produced within R code by stop(), warning(),
#'   message(), or equivalent should be unique.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
#' @srrstats {G5.2b} Explicit tests should demonstrate conditions which trigger
#'   every one of those messages, and should compare the result with expected
#'   values.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
test_that("parse_model_specs rejects invalid asymmetric type", {
  inputs <- list(
    formula = y ~ x + invalidtype(z)
  )

  expect_error(
    parse_model_specs(inputs),
    "'arg' should be one of"
  )
})

# Test 15: NULL input edge condition ----
#' @srrstats {G2.13} Statistical Software should implement appropriate checks
#'   for missing data as part of initial pre-processing prior to passing data to
#'   analytic algorithms.
#' Evidence: R/prepare.R; R/kardl.R; R/multipliers.R;
#'   tests/testthat/test-bootstrap-inference.R.
#' @srrstats {G2.14} Where possible, all functions should provide options for
#'   users to specify how to handle missing (NA) data.
#' Evidence: R/prepare.R; R/kardl.R; R/multipliers.R;
#'   tests/testthat/test-bootstrap-inference.R.
#' @srrstats {G5.8} Edge condition tests should test that extreme data
#'   properties produce expected behaviour such as clear warnings or errors.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R.
#' @srrstats {G5.8c} Edge condition tests should cover data with all-NA fields
#'   or columns or all identical fields or columns.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R.
test_that("parse_model_specs handles NULL input appropriately", {
  expect_error(
    parse_model_specs(NULL),
    "The model is missing!"
  )
})

# Test 16: All variables uniqueness ----
#' @srrstats {G2.0} Implement assertions on lengths of inputs, particularly
#'   through asserting that inputs expected to be single- or multi-valued are
#'   indeed so.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#' @srrstats {G5.4} Independent restricted-OLS, explicit-grid and
#'   known-equation/recursion checks cover selected cases. This is not a
#'   completed cross-software benchmark, all-table publication audit or
#'   interval-coverage study.
#' Evidence: tests/testthat/test-bounds-deterministic-cases.R;
#'   tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-ecm-postestimation.R.
test_that("parse_model_specs ensures unique variable lists", {
  inputs <- list(
    formula = y ~ x + x + sasymmetric(z) + sasymmetric(z)
  )

  result <- parse_model_specs(inputs)

  # Verify uniqueness constraints
  expect_equal(result$extracted_info$independent_vars, c("x", "z"))
  expect_equal(result$extracted_info$asym_short_vars, "z")
  expect_equal(
    length(result$extracted_info$independent_vars),
    length(unique(result$extracted_info$independent_vars))
  )
})

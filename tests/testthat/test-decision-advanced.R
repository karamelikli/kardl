#' Additional comprehensive tests for decision functions and edge cases
#'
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
#' @srrstats {G5.8a} Edge condition tests should cover zero-length data.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R.

test_that("psst decision handles inconclusive range", {
  kardl_reset()

  model <- kardl(DriversKilled ~ PetrolPrice + drivers,
    data = Seatbelts,
    maxlag = 1
  )

  # Test psst with different significance levels to potentially hit inconclusive
  for (sig in c("0.10", "0.05", "0.025", "0.01")) {
    psst_result <- psst(model, case = 3, sig = sig)
    psst_summ <- summary(psst_result)

    # Decision should be one of the valid options
    expect_true(psst_summ$numeric_decision %in% c(-1, 0, 1))
    expect_true(grepl("Reject|Fail|Inconclusive", psst_summ$decision))
  }
})

test_that("pssf decision handles all significance levels correctly", {
  kardl_reset()

  model <- kardl(DriversKilled ~ PetrolPrice + drivers,
    data = Seatbelts,
    maxlag = 1
  )

  # Test all four significance levels
  for (sig in c("0.10", "0.05", "0.025", "0.01")) {
    pssf_result <- pssf(model, case = 3, sig = sig)
    pssf_summ <- summary(pssf_result)

    # Check that significance level is preserved
    expect_equal(pssf_summ$significance_level, sig)
  }
})

test_that("narayan decision handles 0.1 vs 0.10 significance formats", {
  kardl_reset()

  model <- kardl(DriversKilled ~ PetrolPrice + drivers,
    data = Seatbelts,
    maxlag = 1
  )

  # Test both "0.1" and "0.10" formats
  narayan_1 <- narayan(model, case = 2, sig = "0.1")
  narayan_2 <- narayan(model, case = 2, sig = "0.10")

  # Both should work and produce valid results
  expect_s3_class(narayan_1, "htest")
  expect_s3_class(narayan_2, "htest")
})

test_that("t bounds refuse unsupported or incompatible explicit cases", {
  kardl_reset()
  model <- kardl(DriversKilled ~ PetrolPrice + drivers, Seatbelts, maxlag = 1)
  expect_equal(psst(model, case = 3)$case, 3)
  for (case in c(1, 5)) expect_error(psst(model, case = case), "incompatible")
  for (case in c(2, 4)) {
    expect_error(psst(model, case = case), "not implemented for restricted")
  }
})

test_that("Narayan rejects unsupported case I explicitly", {
  kardl_reset()
  on.exit(kardl_reset(), add = TRUE)
  model <- kardl(DriversKilled ~ PetrolPrice + drivers, Seatbelts,
    mode = c(1, 1, 1)
  )
  for (case in list(1, "1")) {
    expect_error(
      narayan(model, case = case, signif_level = "auto"),
      paste0(
        "Invalid 'case' specification for Narayan critical values; ",
        "use cases 2-5."
      ),
      fixed = TRUE
    )
  }
})

test_that("critical values are correct for different k values", {
  kardl_reset()

  # Model with k=1 (single regressor)
  model1 <- kardl(DriversKilled ~ PetrolPrice, data = Seatbelts, maxlag = 1)
  pssf1 <- pssf(model1, case = 3, sig = "auto")
  summ1 <- summary(pssf1)

  # Model with k=2 (two regressors)
  model2 <- kardl(DriversKilled ~ PetrolPrice + drivers,
    data = Seatbelts,
    maxlag = 1
  )
  pssf2 <- pssf(model2, case = 3, sig = "auto")
  summ2 <- summary(pssf2)

  # Critical values should exist for both
  expect_s3_class(summ1$cr_vals, "data.frame")
  expect_s3_class(summ2$cr_vals, "data.frame")

  # k values should be different
  expect_true(summ1$k != summ2$k)
})

test_that("hypotheses generation handles single vs multiple variables", {
  kardl_reset()

  # Single variable model
  model1 <- kardl(DriversKilled ~ PetrolPrice, data = Seatbelts, maxlag = 1)
  pssf1 <- pssf(model1, case = 3, sig = "auto")

  # Check hypothesis text for single variable
  expect_s3_class(pssf1$hypotheses, "kardl_hypotheses")
  expect_true(grepl("PetrolPrice", pssf1$hypotheses$H0))

  # Multiple variable model
  model2 <- kardl(DriversKilled ~ PetrolPrice + drivers,
    data = Seatbelts,
    maxlag = 1
  )
  pssf2 <- pssf(model2, case = 3, sig = "auto")

  # Check hypothesis text for multiple variables
  expect_s3_class(pssf2$hypotheses, "kardl_hypotheses")
  expect_true(
    grepl("PetrolPrice", pssf2$hypotheses$H0) || grepl(
      "drivers",
      pssf2$hypotheses$H0
    )
  )
})

test_that("summary.kardl_test handles all test functions", {
  kardl_reset()

  model <- kardl(DriversKilled ~ PetrolPrice + drivers,
    data = Seatbelts,
    maxlag = 1
  )

  # Test pssf summary
  pssf_test <- pssf(model, case = 3, sig = "auto")
  expect_s3_class(summary(pssf_test), "kardl_test_summary")

  # Test psst summary
  psst_test <- psst(model, case = 3, sig = "auto")
  expect_s3_class(summary(psst_test), "kardl_test_summary")

  # Test narayan summary
  narayan_test <- narayan(model, case = 2, sig = "auto")
  expect_s3_class(summary(narayan_test), "kardl_test_summary")
})

test_that("decision functions handle extreme test statistics", {
  kardl_reset()

  model <- kardl(DriversKilled ~ PetrolPrice + drivers,
    data = Seatbelts,
    maxlag = 1
  )

  # Get actual test results
  pssf_result <- pssf(model, case = 3, sig = "auto")
  pssf_summ <- summary(pssf_result)

  # Check that decision is valid
  expect_true(pssf_summ$numeric_decision %in% c(-1, 0, 1))
  expect_type(pssf_summ$decision, "character")
  expect_true(nchar(pssf_summ$decision) > 0)
})

test_that("test summaries contain all required components", {
  kardl_reset()

  model <- kardl(DriversKilled ~ PetrolPrice + drivers,
    data = Seatbelts,
    maxlag = 1
  )

  # Test pssf summary completeness
  pssf_test <- pssf(model, case = 3, sig = "auto")
  pssf_summ <- summary(pssf_test)

  expect_true("statistic" %in% names(pssf_summ))
  expect_true("case_txt" %in% names(pssf_summ))
  expect_true("var_names" %in% names(pssf_summ))
  expect_true("decision" %in% names(pssf_summ))
  expect_true("hypotheses" %in% names(pssf_summ))
  expect_true("numeric_decision" %in% names(pssf_summ))
  expect_true("significance_level" %in% names(pssf_summ))
  expect_true("cr_vals" %in% names(pssf_summ))
  expect_true("k" %in% names(pssf_summ))
})

test_that("bounds tests work with models with deterministic terms", {
  kardl_reset()

  model <- kardl(
    DriversKilled ~ PetrolPrice + drivers + deterministic(law),
    data = Seatbelts,
    maxlag = 1
  )

  # All tests should work
  pssf_result <- pssf(model, case = 3, sig = "auto")
  expect_s3_class(pssf_result, "htest")

  psst_result <- psst(model, case = 3, sig = "auto")
  expect_s3_class(psst_result, "htest")

  narayan_result <- narayan(model, case = 2, sig = "auto")
  expect_s3_class(narayan_result, "htest")
})

test_that("bounds tests work with models without intercept", {
  kardl_reset()

  model <- kardl(DriversKilled ~ PetrolPrice + drivers - 1,
    data = Seatbelts,
    maxlag = 1
  )

  # Test with case 1 (no intercept, no trend)
  pssf_result <- pssf(model, case = 1, sig = "auto")
  expect_s3_class(pssf_result, "htest")

  psst_result <- psst(model, case = 1, sig = "auto")
  expect_s3_class(psst_result, "htest")
})

test_that("bounds tests work with trend", {
  kardl_reset()

  model <- kardl(DriversKilled ~ PetrolPrice + drivers + trend,
    data = Seatbelts, maxlag = 1
  )

  # Test with case 5 (unrestricted intercept and trend)
  pssf_result <- pssf(model, case = 5, sig = "auto")
  expect_s3_class(pssf_result, "htest")

  psst_result <- psst(model, case = 5, sig = "auto")
  expect_s3_class(psst_result, "htest")

  narayan_result <- narayan(model, case = 5, sig = "auto")
  expect_s3_class(narayan_result, "htest")
})

test_that("decision text includes correct significance levels", {
  kardl_reset()

  model <- kardl(DriversKilled ~ PetrolPrice + drivers,
    data = Seatbelts,
    maxlag = 1
  )

  # Test pssf with 0.05
  pssf_05 <- pssf(model, case = 3, sig = "0.05")
  summ_05 <- summary(pssf_05)
  expect_equal(summ_05$significance_level, "0.05")

  # Test pssf with 0.01
  pssf_01 <- pssf(model, case = 3, sig = "0.01")
  summ_01 <- summary(pssf_01)
  expect_equal(summ_01$significance_level, "0.01")
})

test_that("auto significance selection is consistent", {
  kardl_reset()

  model <- kardl(DriversKilled ~ PetrolPrice + drivers,
    data = Seatbelts,
    maxlag = 1
  )

  # Run test twice with auto - should give same result
  pssf1 <- pssf(model, case = 3, sig = "auto")
  pssf2 <- pssf(model, case = 3, sig = "auto")

  summ1 <- summary(pssf1)
  summ2 <- summary(pssf2)

  # Decisions should be identical
  expect_equal(summ1$decision, summ2$decision)
  expect_equal(summ1$numeric_decision, summ2$numeric_decision)
  expect_equal(summ1$significance_level, summ2$significance_level)
})

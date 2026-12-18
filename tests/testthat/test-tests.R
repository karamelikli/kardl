#' @srrstats {TS4.3} Return values should explicitly include all appropriate
#'   units and/or time scales.
#' Evidence: R/extract.R; R/multipliers.R; R/prepare.R.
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
test_that("Post-estimation tests run correctly", {
  kardl_reset()
  formula <- DriversKilled ~ PetrolPrice + drivers + trend

  model <- kardl(
    data = Seatbelts,
    formula = formula,
    mode = "quick",
    maxlag = 2
  )

  #' Test kardl_longrun
  expect_warning(
    lr <- kardl_longrun(model)
  )
  expect_s3_class(lr, c("kardl_long_run", "lm"))
  expect_gt(length(lr$coef), 0)

  #' Test symmetrytest
  symm_model <- kardl(
    data = Seatbelts,
    formula = DriversKilled ~ PetrolPrice + drivers + asymmetric(PetrolPrice) +
      trend,
    mode = "quick",
    maxlag = 2
  )
  st <- symmetrytest(symm_model)
  expect_s3_class(st, c("kardl_symmetric", "list"))
  expect_s3_class(st$long_wald_summary, c("anova", "data.frame"))
  expect_identical(st$long_wald_summary$Df, 1L)

  summar <- kardl_longrun(symm_model)
  summar_st <- symmetrytest(summar)

  # excpect st = summar_st
  expect_equal(st$long_wald_summary, summar_st$long_wald_summary)


  #' Test pssf
  pf <- pssf(model, case = "auto", signif_level = "auto")
  expect_s3_class(pf, c("kardl_test", "htest"))
  expect_identical(pf$type, "cointegration")
  expect_false(is.null(pf$statistic))

  #' Test psst
  pt <- psst(model, case = "auto", signif_level = "auto")
  expect_s3_class(pt, c("kardl_test", "htest"))
  expect_identical(pt$type, "cointegration")
  expect_false(is.null(pt$statistic))

  #' Test narayan
  nr <- narayan(model, case = "auto", signif_level = "auto")
  expect_s3_class(nr, c("kardl_test", "htest"))
  expect_identical(nr$type, "cointegration")
  expect_false(is.null(nr$statistic))

  #' Test mplier
  mp <- mplier(symm_model, horizon = 38)
  expect_s3_class(mp, "kardl_mplier")
  expect_identical(mp$horizon, 38)
  expect_false(is.null(mp$mpsi))

  #' Test ecm
  ec <- ecm(
    formula = formula,
    data = Seatbelts,
    mode = "quick"
  )
  expect_s3_class(ec, c("kardl_lm", "lm"))
})

#' @srrstats {G5.7} Algorithm performance tests should test that the
#'   implementation performs as expected as properties of data change.
#' Evidence: tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-multiplier-horizon.R.
test_that("symmetrytest with component = 'longrun' only works", {
  kardl_reset()
  model <- kardl(
    DriversKilled ~ PetrolPrice + drivers + asymmetric(PetrolPrice) + trend,
    Seatbelts,
    mode = c(1, 1, 1, 1)
  )
  st <- symmetrytest(model, component = "longrun")
  expect_s3_class(st, "kardl_symmetric")
  expect_false(is.null(st$long_wald_summary))
  expect_null(st$short_wald_summary)
})
#' @srrstats {G5.7} Algorithm performance tests should test that the
#'   implementation performs as expected as properties of data change.
#' Evidence: tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-multiplier-horizon.R.
test_that("symmetrytest with component = 'shortrun' only works", {
  kardl_reset()
  model <- kardl(
    DriversKilled ~ drivers + sasymmetric(PetrolPrice),
    Seatbelts,
    mode = c(1, 1, 1, 1)
  )
  st <- symmetrytest(model, component = "shortrun")
  expect_s3_class(st, "kardl_symmetric")
  expect_null(st$long_wald_summary)
  expect_false(is.null(st$short_wald_summary))
})
#' @srrstats {G5.7} Algorithm performance tests should test that the
#'   implementation performs as expected as properties of data change.
#' Evidence: tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-multiplier-horizon.R.
test_that("symmetrytest with type = 'Chisq' works", {
  kardl_reset()
  model <- kardl(
    DriversKilled ~ PetrolPrice + drivers + asymmetric(PetrolPrice) + trend,
    Seatbelts,
    mode = c(1, 1, 1, 1)
  )
  st <- symmetrytest(model, type = "Chisq")
  expect_s3_class(st, "kardl_symmetric")
  expect_identical(st$type, "Chisq")
  expect_true("Pr(>Chisq)" %in% colnames(st$long_wald_summary))
})
#' @srrstats {G5.7} Algorithm performance tests should test that the
#'   implementation performs as expected as properties of data change.
#' Evidence: tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-multiplier-horizon.R.
test_that("symmetrytest with specific vars argument works", {
  kardl_reset()
  model <- kardl(
    DriversKilled ~ PetrolPrice + drivers + asymmetric(PetrolPrice) + trend,
    Seatbelts,
    mode = c(1, 1, 1, 1)
  )
  st <- symmetrytest(model, selected_vars = "PetrolPrice")
  expect_s3_class(st, "kardl_symmetric")
  expect_identical(rownames(st$long_wald_summary), "PetrolPrice")
})
#' @srrstats {G5.2b} Explicit tests should demonstrate conditions which trigger
#'   every one of those messages, and should compare the result with expected
#'   values.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
#' @srrstats {G5.8} Edge condition tests should test that extreme data
#'   properties produce expected behaviour such as clear warnings or errors.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R.
test_that("symmetrytest errors on bad vars", {
  kardl_reset()
  model <- kardl(
    DriversKilled ~ PetrolPrice + drivers + asymmetric(PetrolPrice) + trend,
    Seatbelts,
    mode = c(1, 1, 1, 1)
  )
  expect_error(symmetrytest(model, selected_vars = "NOTAVAR"))
})
#' @srrstats {G5.2b} Explicit tests should demonstrate conditions which trigger
#'   every one of those messages, and should compare the result with expected
#'   values.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
test_that("symmetrytest errors on ECM model", {
  kardl_reset()
  ec <- ecm(DriversKilled ~ PetrolPrice + drivers + trend, Seatbelts,
    mode = c(1, 1, 1)
  )
  expect_error(symmetrytest(ec), "ECM")
})

#' @srrstats {G5.2b} Explicit tests should demonstrate conditions which trigger
#'   every one of those messages, and should compare the result with expected
#'   values.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
test_that("symmetrytest errors on non-kardl_lm input", {
  expect_error(symmetrytest(lm(mpg ~ wt, data = mtcars)))
})

#' @srrstats {G5.7} Algorithm performance tests should test that the
#'   implementation performs as expected as properties of data change.
#' Evidence: tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-multiplier-horizon.R.
test_that("pssf with specific signif_level works", {
  kardl_reset()
  model <- kardl(DriversKilled ~ PetrolPrice + drivers + trend, Seatbelts,
    mode = c(1, 1, 1)
  )
  pf <- pssf(model, signif_level = "0.05")
  expect_s3_class(pf, "kardl_test")
  sm <- summary(pf)
  expect_s3_class(sm, "kardl_test_summary")
})

#' @srrstats {G5.7} Algorithm performance tests should test that the
#'   implementation performs as expected as properties of data change.
#' Evidence: tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-multiplier-horizon.R.
test_that("pssf with numeric signif_level works", {
  kardl_reset()
  model <- kardl(DriversKilled ~ PetrolPrice + drivers + trend, Seatbelts,
    mode = c(1, 1, 1)
  )
  pf <- pssf(model, signif_level = 0.05)
  expect_s3_class(pf, "kardl_test")
})

#' @srrstats {G5.7} Algorithm performance tests should test that the
#'   implementation performs as expected as properties of data change.
#' Evidence: tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-multiplier-horizon.R.
test_that("pssf with case = 5 (trend model) works", {
  kardl_reset()
  model <- kardl(DriversKilled ~ PetrolPrice + drivers + trend, Seatbelts,
    mode = c(1, 1, 1)
  )
  pf <- pssf(model, case = 5)
  expect_s3_class(pf, "kardl_test")
})

#' @srrstats {G5.2b} Explicit tests should demonstrate conditions which trigger
#'   every one of those messages, and should compare the result with expected
#'   values.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
test_that("pssf errors on ECM model", {
  kardl_reset()
  ec <- ecm(DriversKilled ~ PetrolPrice + drivers + trend, Seatbelts,
    mode = c(1, 1, 1)
  )
  expect_error(pssf(ec))
})

#' @srrstats {G5.8} Edge condition tests should test that extreme data
#'   properties produce expected behaviour such as clear warnings or errors.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R.
test_that("pssf errors on invalid case", {
  kardl_reset()
  model <- kardl(DriversKilled ~ PetrolPrice + drivers + trend, Seatbelts,
    mode = c(1, 1, 1)
  )
  expect_error(pssf(model, case = 99))
})

#' @srrstats {G5.8} Edge condition tests should test that extreme data
#'   properties produce expected behaviour such as clear warnings or errors.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R.
test_that("pssf errors on invalid signif_level", {
  kardl_reset()
  model <- kardl(DriversKilled ~ PetrolPrice + drivers + trend, Seatbelts,
    mode = c(1, 1, 1)
  )
  expect_error(pssf(model, signif_level = "0.03"))
})

#' @srrstats {G5.7} Algorithm performance tests should test that the
#'   implementation performs as expected as properties of data change.
#' Evidence: tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-multiplier-horizon.R.
test_that("psst rejects an unvalidated two-stage ECM reference distribution", {
  kardl_reset()
  ec <- ecm(DriversKilled ~ PetrolPrice + drivers + trend, Seatbelts,
    mode = c(1, 1, 1)
  )
  expect_error(psst(ec), "not validated.*two-stage ECM")
})

#' @srrstats {G5.4} Independent restricted-OLS, explicit-grid and
#'   known-equation/recursion checks cover selected cases. This is not a
#'   completed cross-software benchmark, all-table publication audit or
#'   interval-coverage study.
#' Evidence: tests/testthat/test-bounds-deterministic-cases.R;
#'   tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-ecm-postestimation.R.
test_that(
  "psst auto uses case 5 for generated trends without changing explicit case 3",
  {
    kardl_reset()
    model <- kardl(
      DriversKilled ~ PetrolPrice + drivers + trend, Seatbelts,
      mode = c(1, 1, 1)
    )
    pt <- psst(model, case = "auto")
    expect_s3_class(pt, "kardl_test")
    expect_identical(pt$case, 5)
    expect_error(psst(model, case = 3), "incompatible")
  }
)

#' @srrstats {G5.8} Edge condition tests should test that extreme data
#'   properties produce expected behaviour such as clear warnings or errors.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R.
test_that("psst errors on invalid case", {
  kardl_reset()
  model <- kardl(DriversKilled ~ PetrolPrice + drivers + trend, Seatbelts,
    mode = c(1, 1, 1)
  )
  expect_error(psst(model, case = 99))
})

#' @srrstats {G5.7} Algorithm performance tests should test that the
#'   implementation performs as expected as properties of data change.
#' Evidence: tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-multiplier-horizon.R.
test_that("narayan with case = 5 works", {
  kardl_reset()
  model <- kardl(DriversKilled ~ PetrolPrice + drivers + trend, Seatbelts,
    mode = c(1, 1, 1)
  )
  nr <- narayan(model, case = 5)
  expect_s3_class(nr, "kardl_test")
})

#' @srrstats {G5.7} Algorithm performance tests should test that the
#'   implementation performs as expected as properties of data change.
#' Evidence: tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-multiplier-horizon.R.
test_that("narayan with specific signif_level works", {
  kardl_reset()
  model <- kardl(DriversKilled ~ PetrolPrice + drivers, Seatbelts,
    mode = c(1, 1, 1)
  )
  nr <- narayan(model, signif_level = "0.01")
  expect_s3_class(nr, "kardl_test")
  sm <- summary(nr)
  expect_s3_class(sm, "kardl_test_summary")
})

#' @srrstats {G5.2b} Explicit tests should demonstrate conditions which trigger
#'   every one of those messages, and should compare the result with expected
#'   values.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
test_that("narayan errors on ECM model", {
  kardl_reset()
  ec <- ecm(DriversKilled ~ PetrolPrice + drivers + trend, Seatbelts,
    mode = c(1, 1, 1)
  )
  expect_error(narayan(ec))
})

#' @srrstats {G5.8} Edge condition tests should test that extreme data
#'   properties produce expected behaviour such as clear warnings or errors.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R.
test_that("narayan errors on invalid case", {
  kardl_reset()
  model <- kardl(DriversKilled ~ PetrolPrice + drivers, Seatbelts,
    mode = c(1, 1, 1)
  )
  expect_error(narayan(model, case = 1))
})

#' @srrstats {G5.7} Algorithm performance tests should test that the
#'   implementation performs as expected as properties of data change.
#' Evidence: tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-multiplier-horizon.R.
#' @srrstats {TS4.3} Return values should explicitly include all appropriate
#'   units and/or time scales.
#' Evidence: R/extract.R; R/multipliers.R; R/prepare.R.
test_that("mplier with min_prob > 0 works", {
  kardl_reset()
  model <- kardl(
    DriversKilled ~ PetrolPrice + drivers + asymmetric(PetrolPrice) + trend,
    Seatbelts,
    mode = c(1, 1, 1, 1)
  )
  mp <- mplier(model, horizon = 10, min_prob = 0.1)
  expect_s3_class(mp, "kardl_mplier")
  expect_identical(nrow(mp$mpsi), 11L)
})

#' @srrstats {G5.2b} Explicit tests should demonstrate conditions which trigger
#'   every one of those messages, and should compare the result with expected
#'   values.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
test_that("mplier errors on non-kardl_lm input", {
  expect_error(mplier(lm(mpg ~ wt, data = mtcars)))
})

#' @srrstats {G5.7} Algorithm performance tests should test that the
#'   implementation performs as expected as properties of data change.
#' Evidence: tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-multiplier-horizon.R.
test_that("mplier with lasymmetric model works", {
  kardl_reset()
  model <- kardl(DriversKilled ~ lasymmetric(PetrolPrice), Seatbelts,
    mode = c(1, 1)
  )
  mp <- mplier(model, horizon = 10)
  expect_s3_class(mp, "kardl_mplier")
})

#' @srrstats {G5.7} Algorithm performance tests should test that the
#'   implementation performs as expected as properties of data change.
#' Evidence: tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-multiplier-horizon.R.
test_that("mplier with sasymmetric model works", {
  kardl_reset()
  model <- kardl(
    DriversKilled ~ drivers + sasymmetric(PetrolPrice),
    Seatbelts,
    mode = c(1, 1, 1, 1)
  )
  mp <- mplier(model, horizon = 10)
  expect_s3_class(mp, "kardl_mplier")
})


#' @srrstats {G5.5} Correctness tests should be run with a fixed random seed.
#' Evidence: tests/testthat/test-multipliers.R;
#'   tests/testthat/test-bootstrap-inference.R.
#' @srrstats {G5.3} For functions which are expected to return objects
#'   containing no missing (NA) or undefined (NaN, Inf) values, the absence of
#'   any such values in return objects should be explicitly tested.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-extract.R.
test_that("bootstrap with asymmetric model works", {
  kardl_reset()
  model <- kardl(DriversKilled ~ asymmetric(PetrolPrice), Seatbelts,
    mode = c(1, 1, 1)
  )
  bt <- bootstrap(model, horizon = 10, replications = 5, level = 95)
  expect_s3_class(bt, "kardl_boot")
  expect_identical(bt$level, 95)
  expect_identical(bt$horizon, 10)
  expect_false(is.null(bt$mpsi))
})

#' @srrstats {G5.2b} Explicit tests should demonstrate conditions which trigger
#'   every one of those messages, and should compare the result with expected
#'   values.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
test_that("bootstrap errors on non-kardl_lm input", {
  expect_error(bootstrap(lm(mpg ~ wt, data = mtcars)))
})

#' @srrstats {G5.7} Algorithm performance tests should test that the
#'   implementation performs as expected as properties of data change.
#' Evidence: tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-multiplier-horizon.R.
test_that("bootstrap with linear model (no CI columns) still works", {
  kardl_reset()
  model <- kardl(DriversKilled ~ PetrolPrice + drivers, Seatbelts,
    mode = c(1, 1, 1)
  )
  bt <- bootstrap(model, horizon = 5, replications = 3)
  expect_s3_class(bt, "kardl_boot")
})

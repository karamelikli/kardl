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

local_models <- local({
  kardl_reset()
  linear <- kardl(DriversKilled ~ PetrolPrice + drivers + trend, Seatbelts,
    mode = c(1, 1, 1)
  )
  asym <- kardl(
    DriversKilled ~ PetrolPrice + drivers + asymmetric(PetrolPrice) + trend,
    Seatbelts,
    mode = c(1, 1, 1, 1)
  )
  list(linear = linear, asym = asym)
})


#' @srrstats {G5.3} For functions which are expected to return objects
#'   containing no missing (NA) or undefined (NaN, Inf) values, the absence of
#'   any such values in return objects should be explicitly tested.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-extract.R.
test_that("print.kardl_lm produces expected output", {
  expect_output(print(local_models$linear), "Optimal lags")
  expect_output(print(local_models$asym), "Optimal lags")
})


#' @srrstats {G5.3} For functions which are expected to return objects
#'   containing no missing (NA) or undefined (NaN, Inf) values, the absence of
#'   any such values in return objects should be explicitly tested.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-extract.R.
test_that("summary_kardl_longrun works (class is kardl_longrun)", {
  expect_warning(
    lr <- kardl_longrun(local_models$linear)
  )
  # The actual class assigned in longrun.R is "kardl_longrun"
  expect_s3_class(lr, "kardl_longrun")

  # summary dispatches correctly via summary.kardl_longrun
  sm <- summary(lr)
  expect_s3_class(sm, "summary_kardl_longrun")
  expect_false(is.null(sm$coefficients))

  expect_output(print(sm), "Estimation type")
  expect_output(print(sm), "Coefficients")
})

#' @srrstats {G5.3} For functions which are expected to return objects
#'   containing no missing (NA) or undefined (NaN, Inf) values, the absence of
#'   any such values in return objects should be explicitly tested.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-extract.R.
test_that("print and summary of kardl_symmetric (type F) work", {
  st <- symmetrytest(local_models$asym)

  # print.kardl_symmetric
  expect_output(print(st))

  sm <- summary(st)
  expect_s3_class(sm, "summary.kardl_symmetric")
  expect_output(print(sm), "Symmetry Test Summary")
})

#' @srrstats {G5.7} Algorithm performance tests should test that the
#'   implementation performs as expected as properties of data change.
#' Evidence: tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-multiplier-horizon.R.
test_that("summary.kardl_symmetric with a custom level works", {
  st <- symmetrytest(local_models$asym)
  sm_strict <- summary(st, level = 0.01)
  expect_s3_class(sm_strict, "summary.kardl_symmetric")
})

#' @srrstats {G5.7} Algorithm performance tests should test that the
#'   implementation performs as expected as properties of data change.
#' Evidence: tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-multiplier-horizon.R.
test_that("print and summary of kardl_symmetric (type Chisq) work", {
  st_chi <- symmetrytest(local_models$asym, type = "Chisq")
  expect_output(print(st_chi))

  sm_chi <- summary(st_chi)
  expect_s3_class(sm_chi, "summary.kardl_symmetric")
  expect_output(print(sm_chi), "Symmetry Test Summary")
})

#' @srrstats {G5.7} Algorithm performance tests should test that the
#'   implementation performs as expected as properties of data change.
#' Evidence: tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-multiplier-horizon.R.
test_that("print.kardl_symmetric handles short-run-only results", {
  kardl_reset()
  sasym_model <- kardl(
    DriversKilled ~ drivers + sasymmetric(PetrolPrice),
    Seatbelts,
    mode = c(1, 1, 1, 1)
  )
  st_sr <- symmetrytest(sasym_model, component = "shortrun")
  expect_output(print(st_sr))

  sm_sr <- summary(st_sr)
  expect_output(print(sm_sr), "Symmetry Test Summary")
})

#' @srrstats {G5.3} For functions which are expected to return objects
#'   containing no missing (NA) or undefined (NaN, Inf) values, the absence of
#'   any such values in return objects should be explicitly tested.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-extract.R.
test_that("summary.kardl_test dispatches correctly for pssf", {
  pf <- pssf(local_models$linear)
  sm <- summary(pf)
  expect_s3_class(sm, "kardl_test_summary")
  expect_output(print(sm), "Critical Values")
})

#' @srrstats {G5.3} For functions which are expected to return objects
#'   containing no missing (NA) or undefined (NaN, Inf) values, the absence of
#'   any such values in return objects should be explicitly tested.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-extract.R.
test_that("summary.kardl_test dispatches correctly for psst", {
  pt <- psst(local_models$linear)
  sm <- summary(pt)
  expect_s3_class(sm, "kardl_test_summary")
  expect_output(print(sm), "Critical Values")
})

#' @srrstats {G5.3} For functions which are expected to return objects
#'   containing no missing (NA) or undefined (NaN, Inf) values, the absence of
#'   any such values in return objects should be explicitly tested.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-extract.R.
test_that("summary.kardl_test dispatches correctly for narayan", {
  nr <- narayan(local_models$linear)
  sm <- summary(nr)
  expect_s3_class(sm, "kardl_test_summary")
  expect_output(print(sm), "Critical Values")
})

#' @srrstats {G5.3} For functions which are expected to return objects
#'   containing no missing (NA) or undefined (NaN, Inf) values, the absence of
#'   any such values in return objects should be explicitly tested.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-extract.R.
#' @srrstats {TS4.3} Return values should explicitly include all appropriate
#'   units and/or time scales.
#' Evidence: R/extract.R; R/multipliers.R; R/prepare.R.
test_that("print and summary for kardl_mplier work", {
  mp <- mplier(local_models$asym, horizon = 10)

  expect_output(print(mp), "kardl Dynamic Multiplier Object")
  expect_output(print(mp), "Horizon: 10")

  sm <- summary(mp)
  expect_s3_class(sm, "summary.kardl_mplier")
  expect_output(print(sm), "Summary of Dynamic Multipliers")
  expect_output(print(sm), "Horizon: 10")
})

#' @srrstats {G5.3} For functions which are expected to return objects
#'   containing no missing (NA) or undefined (NaN, Inf) values, the absence of
#'   any such values in return objects should be explicitly tested.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-extract.R.
#' @srrstats {G5.5} Correctness tests should be run with a fixed random seed.
#' Evidence: tests/testthat/test-multipliers.R;
#'   tests/testthat/test-bootstrap-inference.R.
test_that("print and summary for kardl_boot work", {
  kardl_reset()
  asym_only <- kardl(DriversKilled ~ asymmetric(PetrolPrice), Seatbelts,
    mode = c(1, 1, 1)
  )
  bt <- bootstrap(asym_only, horizon = 10, replications = 5, level = 90)

  expect_s3_class(bt, "kardl_boot")
  expect_output(print(bt), "kardl Bootstrap Results")
  expect_output(print(bt), "Confidence level: 90")

  sm <- summary(bt)
  expect_s3_class(sm, "summary.kardl_boot")
  expect_output(print(sm), "Summary of Dynamic Multipliers")
})

#' @srrstats {TS5.0} Implement default plot methods for any implemented class
#'   system.
#' Evidence: R/print.R; R/multipliers.R; tests/testthat/test-print.R.
test_that("plot.kardl_mplier runs without error", {
  mp <- mplier(local_models$asym, horizon = 5)
  expect_warning(
    plot(mp),
    "Multiple variables selected. Only the first one will be plotted."
  )
  expect_no_error(plot(mp, variables = "PetrolPrice"))
})

#' @srrstats {G5.2a} Every message produced within R code by stop(), warning(),
#'   message(), or equivalent should be unique.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
test_that("plot.kardl_mplier warns for unknown variable", {
  mp <- mplier(local_models$asym, horizon = 5)
  expect_error(
    plot(mp, variables = "NOTAVAR"),
    "NOTAVAR is not exits among independent variables!"
  )
})

#' @srrstats {TS5.5} Provide options to determine whether plots of data with
#'   missing values should generate continuous or broken lines.
#' Evidence: R/print.R; R/multipliers.R; tests/testthat/test-print.R.
test_that("plot on kardl_longrun runs without error", {
  # Note: class is "kardl_longrun", so plot.lm is dispatched
  # (not plot.kardl_long_run)
  expect_warning(lr <- kardl_longrun(local_models$linear))
  expect_no_error(plot(lr, which = 1))
})

test_that(
  "selected fitted-model accessors return exact roles and time metadata",
  {
    kardl_reset()
    on.exit(kardl_reset(), add = TRUE)
    f <- DriversKilled ~ lasymmetric(PetrolPrice) + sasymmetric(drivers) +
      deterministic(law) + trend
    fit <- kardl(f, Seatbelts, mode = c(1, 1, 2, 0))
    expect_identical(kardl_extract(fit, "dependent_var"), "DriversKilled")
    expect_setequal(kardl_extract(fit, "asym_long_vars"), "PetrolPrice")
    expect_setequal(kardl_extract(fit, "asym_short_vars"), "drivers")
    expect_setequal(kardl_extract(fit, "deterministic"), c("law", "trend"))
    expect_true(kardl_extract(fit, "trend"))
    expect_false(kardl_extract(fit, "no_constant"))
    expect_equal(kardl_extract(fit, "data_start"), c(1969, 1))
    expect_equal(kardl_extract(fit, "data_end"), c(1984, 12))
    expect_equal(kardl_extract(fit, "data_frequency"), 12)
    expect_equal(kardl_extract(fit, "data_time"), time(Seatbelts))
    expect_equal(unname(kardl_extract(fit, "opt_lag")), c(1, 1, 2, 0))
    expect_equal(kardl_extract(fit, "n"), nobs(fit))
    expect_equal(kardl_extract(fit, "k"), length(coef(fit)))
  }
)

test_that("formula parsing separates full, partial and deterministic roles", {
  kardl_reset()
  on.exit(kardl_reset(), add = TRUE)
  p <- parse_model_specs(list(
    formula = y ~ asymmetric(x) + lasymmetric(z) +
      sasymmetric(w) + deterministic(control) + trend - 1
  ))$extracted_info
  expect_identical(p$dependent_var, "y")
  expect_setequal(p$asym_long_vars, c("x", "z"))
  expect_setequal(p$asym_short_vars, c("x", "w"))
  expect_setequal(p$deterministic, "control")
  expect_setequal(p$independent_vars, c("x", "z", "w"))
  expect_setequal(p$all_vars, c("y", "x", "z", "w"))
  expect_true(p$trend)
  expect_true(p$no_constant)
})

test_that(
  "custom grid selection preserves the optimum under affine score changes",
  {
    kardl_reset()
    on.exit(kardl_reset(), add = TRUE)
    # Derive the criterion directly; do not reuse model_criterion as the oracle.
    score <- function(m) {
      log(sum(residuals(m)^2) / nobs(m)) +
        2 * length(coef(m)) / nobs(m)
    }
    candidates <- expand.grid(y = 1:2, x = 0:2)
    fits <- lapply(seq_len(nrow(candidates)), function(i) {
      kardl(
        DriversKilled ~ PetrolPrice, Seatbelts,
        mode = as.numeric(candidates[i, ])
      )
    })
    scores <- vapply(fits, score, numeric(1))
    expect_equal(sum(scores == min(scores)), 1L)
    expected <- fits[[which.min(scores)]]
    for (shift in c(-1e9, 0, 1e9)) {
      criterion <- function(m) 3 * score(m) + shift
      result <- kardl(
        DriversKilled ~ PetrolPrice, Seatbelts,
        mode = "grid_custom", maxlag = 3, criterion = criterion
      )
      expect_equal(
        unname(result$lag_info$opt_lag), unname(expected$lag_info$opt_lag)
      )
      expect_equal(coef(result), coef(expected), tolerance = 1e-8)
      expect_equal(fitted(result), fitted(expected), tolerance = 1e-8)
      expect_equal(residuals(result), residuals(expected), tolerance = 1e-8)
      expect_equal(
        as.numeric(model_criterion(result, criterion)),
        3 * min(scores) + shift
      )
    }
  }
)

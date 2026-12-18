#' @srrstats {G5.9b} Running under different random seeds or initial conditions
#'   does not meaningfully change results.
#' Evidence: tests/testthat/test-multipliers.R.
test_that("seeds affect draws but not point multipliers", {
  kardl_reset()
  on.exit(kardl_reset(), add = TRUE)
  fit <- kardl(
    DriversKilled ~ asymmetric(PetrolPrice), Seatbelts,
    mode = c(1, 1, 1)
  )
  a <- bootstrap(fit, horizon = 4, replications = 5, seed = 1)
  b <- bootstrap(fit, horizon = 4, replications = 5, seed = 99)
  expect_equal(a$mpsi$PetrolPrice_dif, b$mpsi$PetrolPrice_dif)
  expect_false(isTRUE(all.equal(a$draws, b$draws)))
})

#' @srrstats {G5.9b} Running under different random seeds or initial conditions
#'   does not meaningfully change results.
#' Evidence: tests/testthat/test-multipliers.R.
test_that("Same seed yields identical bootstrap output", {
  fit_base <- kardl(DriversKilled ~ asymmetric(PetrolPrice), Seatbelts,
    mode = c(1, 1, 1)
  )
  b_a <- bootstrap(fit_base, horizon = 10, replications = 10, seed = 42L)
  b_b <- bootstrap(fit_base, horizon = 10, replications = 10, seed = 42L)

  expect_equal(b_a$mpsi, b_b$mpsi)
})

#' @srrstats {G5.9a} A machine-epsilon relative perturbation check compares one
#'   fixed Seatbelts specification and its bootstrap output. No global
#'   robustness guarantee is inferred.
#' Evidence: tests/testthat/test-multipliers.R.

test_that("Adding machine-epsilon noise to data does not change results", {
  fit_base <- kardl(DriversKilled ~ asymmetric(PetrolPrice), Seatbelts,
    mode = c(1, 1, 1)
  )

  data_noisy <- Seatbelts
  numeric_cols <- sapply(data_noisy, is.numeric)

  # Scale noise relative to each column's magnitude, not absolute eps.
  # This ensures the perturbation stays at machine-epsilon *relative*
  # scale even after cumulative summation inside kardl's asymmetric
  # decomposition.
  col_scales <- sapply(
    data_noisy[, numeric_cols, drop = FALSE],
    function(x) mean(abs(x), na.rm = TRUE)
  )
  col_scales <- pmax(col_scales, 1) # floor at 1 to avoid zero scale

  noise_matrix <- matrix(
    rnorm(
      sum(numeric_cols) * nrow(data_noisy),
      mean = 0,
      sd = .Machine$double.eps
    ),
    nrow = nrow(data_noisy)
  )
  noise_matrix <- sweep(noise_matrix, 2, col_scales, `*`)

  data_noisy[, numeric_cols] <- data_noisy[, numeric_cols] +
    noise_matrix

  fit_noisy <- kardl(DriversKilled ~ asymmetric(PetrolPrice), data_noisy,
    mode = c(1, 1, 1)
  )

  b_clean <- bootstrap(fit_base, horizon = 10, replications = 10, seed = 7L)
  b_noisy <- bootstrap(fit_noisy, horizon = 10, replications = 10, seed = 7L)

  # Multiplier point estimates should be virtually identical
  expect_equal(
    b_clean$mpsi[["PetrolPrice_dif"]],
    b_noisy$mpsi[["PetrolPrice_dif"]],
    tolerance = 1e-4,
    label = paste0(
      "PetrolPrice_dif multipliers changed meaningfully under",
      " trivial noise"
    )
  )

  # CI bounds should also be negligibly different
  expect_equal(
    b_clean$mpsi[["PetrolPrice_CI_upper"]],
    b_noisy$mpsi[["PetrolPrice_CI_upper"]],
    tolerance = 1e-3,
    label = "Upper CI changed meaningfully under trivial noise"
  )
})

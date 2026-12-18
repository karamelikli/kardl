test_that("integer and double fixed orders fit the same supported equations", {
  on.exit(kardl_reset(), add = TRUE)
  kardl_reset()
  cases <- list(
    list(
      f = DriversKilled ~ PetrolPrice + deterministic(law),
      orders = c(1L, 0L)
    ),
    list(
      f = DriversKilled ~ asymmetric(PetrolPrice) + deterministic(law),
      orders = c(1L, 1L, 0L)
    ),
    list(
      f = DriversKilled ~ sasymmetric(PetrolPrice) + drivers,
      orders = c(2L, 1L, 0L, 1L)
    ),
    list(
      f = DriversKilled ~ asymmetric(PetrolPrice),
      orders = c(PetrolPrice_NEG = 0L, DriversKilled = 1L, PetrolPrice_POS = 1L)
    )
  )
  for (case in cases) {
    integer_fit <- kardl(case$f, Seatbelts, mode = case$orders)
    double_orders <- case$orders
    storage.mode(double_orders) <- "double"
    double_fit <- kardl(case$f, Seatbelts, mode = double_orders)
    expect_s3_class(integer_fit, "kardl_lm")
    expect_equal(coef(integer_fit), coef(double_fit))
    expect_equal(residuals(integer_fit), residuals(double_fit))
    expect_identical(
      rownames(model.frame(integer_fit)), rownames(model.frame(double_fit))
    )
    expect_equal(model.matrix(integer_fit), model.matrix(double_fit))
    expect_equal(
      as.numeric(kardl_extract(integer_fit, "opt_lag")),
      as.numeric(kardl_extract(double_fit, "opt_lag"))
    )
  }
})
test_that("integer orders reach the two-stage ECM route", {
  on.exit(kardl_reset(), add = TRUE)
  kardl_reset()
  f <- DriversKilled ~ PetrolPrice + drivers
  a <- ecm(f, Seatbelts, mode = c(1L, 1L, 1L))
  b <- ecm(f, Seatbelts, mode = c(1, 1, 1))
  expect_equal(coef(a), coef(b))
  expect_equal(residuals(a), residuals(b))
  expect_equal(
    kardl_extract(mplier(a, horizon = 3), "multipliers"),
    kardl_extract(mplier(b, horizon = 3), "multipliers")
  )
})
test_that("integer acceptance preserves fixed-order value and type refusals", {
  on.exit(kardl_reset(), add = TRUE)
  kardl_reset()
  f <- DriversKilled ~ PetrolPrice
  expect_error(kardl(f, Seatbelts, mode = c(0L, 1L)), "greater than zero")
  expect_error(kardl(f, Seatbelts, mode = c(1L, -1L)), "positive values")
  expect_error(
    kardl(f, Seatbelts, mode = c(1L, 0L, 1L)), "match with short-run variables"
  )
  expect_error(kardl(f, Seatbelts, mode = c("1", "0")), "valid vector")
  expect_error(kardl(f, Seatbelts, mode = c(TRUE, FALSE)), "valid vector")
  expect_error(kardl(f, Seatbelts, mode = c(1, .5)), "non-decimal")
})

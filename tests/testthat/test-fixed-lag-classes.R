test_that("classed lag orders are refused before class-specific arithmetic", {
  on.exit(kardl_reset(), add = TRUE)
  kardl_reset()
  bad <- list(
    factor(c("1", "0")), ordered(c("1", "0")),
    as.Date(c(1, 0), origin = "1970-01-01"),
    as.POSIXct(c(1, 0), origin = "1970-01-01", tz = "UTC"),
    as.difftime(c(1, 0), units = "days"),
    I(c(1, 0)), I(c(DriversKilled = 1L, PetrolPrice = 0L))
  )
  for (mode in bad) {
    expect_error(
      kardl(DriversKilled ~ PetrolPrice, Seatbelts, mode = mode),
      "Supply a plain numeric vector",
      fixed = TRUE
    )
    expect_error(
      ecm(DriversKilled ~ PetrolPrice, Seatbelts, mode = mode),
      "Supply a plain numeric vector",
      fixed = TRUE
    )
  }
})
test_that(
  "plain integer and double vectors preserve valid named and unnamed fits",
  {
    on.exit(kardl_reset(), add = TRUE)
    kardl_reset()
    f <- DriversKilled ~ asymmetric(PetrolPrice) + deterministic(law)
    reference <- kardl(f, Seatbelts, mode = c(1, 0, 1))
    independent <- lm.fit(
      model.matrix(reference), model.response(model.frame(reference))
    )
    expect_equal(unname(coef(reference)), unname(independent$coefficients))
    expect_equal(unname(residuals(reference)), unname(independent$residuals))
    for (mode in list(
      c(1L, 0L, 1L), c(1, 0, 1),
      c(PetrolPrice_NEG = 1L, DriversKilled = 1L, PetrolPrice_POS = 0L),
      c(PetrolPrice_NEG = 1, DriversKilled = 1, PetrolPrice_POS = 0)
    )) {
      fit <- kardl(f, Seatbelts, mode = mode)
      expect_equal(coef(fit), coef(reference))
      expect_equal(residuals(fit), residuals(reference))
      expect_identical(
        rownames(model.frame(fit)), rownames(model.frame(reference))
      )
      expect_equal(model.matrix(fit), model.matrix(reference))
    }
  }
)

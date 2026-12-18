test_that(
  "malformed fixed lag names fail before fitting with model-specific guidance",
  {
    on.exit(kardl_reset(), add = TRUE)
    kardl_reset()
    f <- DriversKilled ~ asymmetric(PetrolPrice) + deterministic(law)
    bad <- list(
      c(DriversKilled = 1, PetrolPrice_POS = 0, unknown = 1),
      setNames(
        c(1, 0, 1), c("DriversKilled", "PetrolPrice_POS", "PetrolPrice_POS")
      ),
      setNames(c(1, 0, 1), c("DriversKilled", "PetrolPrice_POS", "")),
      setNames(c(1, 0, 1), c("DriversKilled", "PetrolPrice_POS", NA_character_))
    )
    msg <- paste0(
      "Named fixed lag mode must name each expected component exactly once: ",
      "DriversKilled, PetrolPrice_POS, PetrolPrice_NEG"
    )
    for (mode in bad) {
      expect_error(
        kardl(f, Seatbelts, mode = mode),
        msg,
        fixed = TRUE
      )
    }
    expect_error(
      ecm(f, Seatbelts, mode = bad[[1]]), "expected component exactly once"
    )
  }
)
test_that("fixed lag shape and finite values have deliberate errors", {
  on.exit(kardl_reset(), add = TRUE)
  kardl_reset()
  f <- DriversKilled ~ PetrolPrice
  bad_vals <- list(
    c(1, NA_real_), c(1L, NA_integer_), c(1, NaN), c(1, Inf), c(1, -Inf)
  )
  for (mode in bad_vals) {
    expect_error(kardl(f, Seatbelts, mode = mode), "finite lag orders")
  }
  for (mode in list(numeric(0), integer(0), character(0))) {
    expect_error(kardl(f, Seatbelts, mode = mode), "non-empty")
  }
  bad_dims <- list(
    matrix(c(1, 0), nrow = 1), array(c(1L, 0L), dim = c(2, 1, 1))
  )
  for (mode in bad_dims) {
    expect_error(kardl(f, Seatbelts, mode = mode), "no dimensions")
  }
})
test_that(
  "valid reordered named orders preserve the equation and existing boundaries",
  {
    on.exit(kardl_reset(), add = TRUE)
    kardl_reset()
    f <- DriversKilled ~ asymmetric(PetrolPrice) + deterministic(law)
    reference <- kardl(f, Seatbelts, mode = c(1, 0, 1))
    for (mode in list(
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
    expect_error(
      kardl(f, Seatbelts, mode = c(1, 0)), "match with short-run variables"
    )
    expect_error(kardl(f, Seatbelts, mode = c(0, 0, 1)), "greater than zero")
    expect_error(kardl(f, Seatbelts, mode = c(1, -1, 1)), "positive values")
    expect_error(kardl(f, Seatbelts, mode = c(1, .5, 1)), "non-decimal")
  }
)

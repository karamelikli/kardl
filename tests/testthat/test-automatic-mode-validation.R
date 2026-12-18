test_that("automatic modes are single nonmissing undimensioned names", {
  on.exit(kardl_reset(), add = TRUE)
  kardl_reset()
  bad <- list(
    c("grid", "quick"), c("grid", "grid"), matrix("grid", 1),
    array("quick", c(1, 1, 1)),
    NA_character_, c("grid", NA_character_), "GRID", "", c("1", "0")
  )
  msg <- paste0(
    "Automatic mode must be one non-missing character value ",
    "without dimensions"
  )
  for (mode in bad) {
    expect_error(
      kardl(DriversKilled ~ PetrolPrice, Seatbelts, mode = mode, maxlag = 3),
      msg,
      fixed = TRUE
    )
    expect_error(
      ecm(DriversKilled ~ PetrolPrice, Seatbelts, mode = mode, maxlag = 3),
      msg,
      fixed = TRUE
    )
  }
})
test_that(
  "valid automatic modes retain OLS fits, scalar names and NULL inheritance",
  {
    on.exit(kardl_reset(), add = TRUE)
    kardl_reset()
    for (mode in c("quick", "grid", "grid_custom")) {
      fit <- kardl(
        DriversKilled ~ PetrolPrice, Seatbelts,
        mode = mode, maxlag = 3
      )
      reference <- lm.fit(model.matrix(fit), model.response(model.frame(fit)))
      expect_equal(unname(coef(fit)), unname(reference$coefficients))
      expect_equal(unname(residuals(fit)), unname(reference$residuals))
      named <- kardl(
        DriversKilled ~ PetrolPrice, Seatbelts,
        mode = setNames(mode, "selector"), maxlag = 3
      )
      expect_equal(coef(named), coef(fit))
      expect_equal(residuals(named), residuals(fit))
      kardl_set(mode = mode)
      inherited <- kardl(
        DriversKilled ~ PetrolPrice, Seatbelts,
        mode = NULL, maxlag = 3
      )
      expect_equal(coef(inherited), coef(fit))
    }
  }
)

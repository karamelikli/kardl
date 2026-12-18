test_that("response horizon reflects persistence rather than lag order alone", {
  kardl_reset()
  on.exit(kardl_reset(), add = TRUE)
  fit <- kardl(DriversKilled ~ PetrolPrice, Seatbelts, mode = c(1, 0))
  fit$lag_info$opt_lag[["DriversKilled"]] <- 0L
  # Known ARDL(1,0): y[t] = phi*y[t-1] + (1-phi)*x[t] + u[t].
  # In difference form both x[t-1] and dx[t] have coefficient 1-phi.
  for (phi in c(0.5, 0.99)) {
    fit$coefficients <- c(
      "(Intercept)" = 0, "L1.DriversKilled" = phi - 1,
      "L1.PetrolPrice" = 1 - phi, "L0.d.PetrolPrice" = 1 - phi
    )
    default <- mplier(fit)
    extended <- mplier(fit, horizon = 500)
    expected <- 1 - phi^(1:501)
    expect_equal(default$horizon, 80)
    expect_equal(default$mpsi[, "h"], 0:80)
    expect_equal(unname(extended$mpsi[, "PetrolPrice_POS"]), expected)
    expect_equal(default$mpsi, extended$mpsi[1:81, , drop = FALSE])
    expect_equal(unname(extended$mpsi[, "PetrolPrice_NEG"]), -expected)
    expect_equal(unname(extended$mpsi[, "PetrolPrice_dif"]), rep(0, 501))
    if (phi == 0.99) {
      expect_gt(1 - default$mpsi[81, "PetrolPrice_POS"], 0.44)
      expect_lt(1 - extended$mpsi[501, "PetrolPrice_POS"], 0.01)
    } else {
      expect_equal(unname(default$mpsi[81, "PetrolPrice_POS"]), 1,
        tolerance = 1e-12
      )
    }
    short <- mplier(fit, horizon = 12)
    expect_equal(dim(short$mpsi), c(13L, 4L))
    expect_equal(short$mpsi, extended$mpsi[1:13, , drop = FALSE])
  }
})

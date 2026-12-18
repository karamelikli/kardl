test_that(
  "ECM sequence returns first-stage long-run estimates",
  {
    kardl_reset()
    on.exit(kardl_reset(), add = TRUE)
    f <- DriversKilled ~ asymmetric(PetrolPrice + drivers) +
      deterministic(law) + trend
    fit <- ecm(f, Seatbelts, mode = "grid", maxlag = 2)
    expect_warning(lr <- kardl_longrun(fit), "NOT centered")
    nm <- names(lr$coefficients)
    stage <- summary(fit$ecm$ecm_l)$coefficients[nm, , drop = FALSE]
    expect_equal(summary(lr)$coefficients, stage)
    expect_identical(lr$original_model, fit)
    paths <- kardl_extract(mplier(fit), "multipliers")
    expect_equal(dim(paths), c(81L, 7L))
    expect_true(all(is.finite(paths)))
    expect_equal(mplier(lr)$mpsi, paths)
    expect_error(mplier(fit, min_prob = 0.05), "filtering is not supported")
    expect_error(
      bootstrap(fit, replications = 5), "does not yet support two-stage"
    )
    expect_lt(coef(fit)[["EcmRes"]], -1)
    expect_match(paste(fit$notes, collapse = " "), "magnitude exceeds 1")
    expect_match(paste(fit$notes, collapse = " "), "full lag structure")
  }
)

test_that("ECM paths agree with direct simulation of the difference equation", {
  kardl_reset()
  on.exit(kardl_reset(), add = TRUE)
  for (term in c("asymmetric", "sasymmetric", "lasymmetric")) {
    f <- as.formula(paste0(
      "DriversKilled ~ ", term,
      "(PetrolPrice) + drivers"
    ))
    fit <- ecm(f, Seatbelts, mode = "grid", maxlag = 2)
    b <- coef(fit)
    stage <- coef(fit$ecm$ecm_l)
    result <- mplier(fit, horizon = 40)$mpsi
    for (side in c("POS", "NEG")) {
      sr <- if (term == "lasymmetric") {
        "PetrolPrice"
      } else {
        paste0("PetrolPrice_", side)
      }
      lr <- if (term == "sasymmetric") {
        "PetrolPrice"
      } else {
        paste0("PetrolPrice_", side)
      }
      # Independently propagate a permanent unit change through the fitted
      # difference equation, rather than the multiplier's levels recursion.
      response <- numeric(41)
      at <- function(h) if (h < 0) 0 else response[h + 1L]
      for (h in 0:40) {
        dy <- b[["EcmRes"]] *
          (at(h - 1L) - stage[[paste0("L1.", lr)]] * (h >= 1L))
        for (j in seq_len(fit$lag_info$opt_lag[["DriversKilled"]])) {
          gamma <- b[paste0("L", j, ".d.DriversKilled")]
          if (!is.na(gamma)) {
            dy <- dy + gamma *
              (at(h - j) - at(h - j - 1L))
          }
        }
        beta <- b[paste0("L", h, ".d.", sr)]
        if (!is.na(beta)) dy <- dy + beta
        response[h + 1L] <- at(h - 1L) + dy
      }
      sign <- if (side == "POS") 1 else -1
      expect_equal(unname(result[, paste0("PetrolPrice_", side)]),
        sign * response,
        tolerance = 1e-8
      )
    }
    expect_equal(
      mplier(fit, horizon = 0)$mpsi,
      result[1, , drop = FALSE]
    )
    expect_equal(
      mplier(fit, horizon = 1)$mpsi,
      result[1:2, , drop = FALSE]
    )
  }
})

test_that("zero difference lags and short horizons match an analytic model", {
  kardl_reset()
  on.exit(kardl_reset(), add = TRUE)
  fit <- kardl(DriversKilled ~ PetrolPrice, Seatbelts, mode = c(1, 0))
  # Known model: dy[t] = -.5*y[t-1] + x[t-1] + .5*dx[t].
  # Its permanent-unit-change response is 2 - 1.5 * .5^h.
  fit$coefficients <- c(
    "(Intercept)" = 0, "L1.DriversKilled" = -0.5,
    "L1.PetrolPrice" = 1, "L0.d.PetrolPrice" = 0.5
  )
  fit$lag_info$opt_lag[["DriversKilled"]] <- 0L
  for (h in c(0, 1, 40)) {
    result <- mplier(fit, horizon = h)
    expected <- 2 - 1.5 * 0.5^(0:h)
    expect_equal(unname(result$mpsi[, "PetrolPrice_POS"]), expected)
    expect_equal(unname(result$mpsi[, "PetrolPrice_NEG"]), -expected)
    expect_equal(unname(result$mpsi[, "PetrolPrice_dif"]), rep(0, h + 1))
    expect_equal(result$omega, 0.5)
  }
  expect_error(mplier(fit, horizon = -1), "non-negative integer")
  expect_error(mplier(fit, horizon = 1.5), "non-negative integer")
  expect_error(mplier(fit, horizon = NA_real_), "non-negative integer")
  expect_error(mplier(fit, min_prob = NA_real_), "between 0 and 1")
})

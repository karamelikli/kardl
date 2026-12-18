test_that(
  "NULL inherits stored settings and explicit arguments take precedence",
  {
    kardl_reset()
    on.exit(kardl_reset(), add = TRUE)
    kardl_set(
      formula = DriversKilled ~ PetrolPrice, data = Seatbelts,
      maxlag = 2L, mode = "quick", criterion = "BIC",
      different_asym_lag = FALSE
    )
    inherited <- kardl()
    null <- kardl(maxlag = NULL, criterion = NULL, mode = NULL)
    explicit <- kardl(maxlag = 3L, criterion = "AIC", different_asym_lag = TRUE)
    expect_equal(as.integer(inherited$args_info$maxlag), 2L)
    expect_equal(as.character(inherited$args_info$criterion), "BIC")
    expect_equal(coef(null), coef(inherited))
    expect_equal(as.integer(explicit$args_info$maxlag), 3L)
    expect_equal(as.character(explicit$args_info$criterion), "AIC")
    expect_true(as.logical(explicit$args_info$different_asym_lag))
    fixed <- kardl(mode = c(1, 1))
    expect_equal(as.numeric(fixed$args_info$mode), c(1, 1))
    expect_identical(attr(fixed$args_info$mode, "source"), "argument")
    expect_equal(kardl_get("criterion"), "BIC")
    expect_equal(kardl_get("maxlag"), 2L)
    kardl_reset()
    expect_equal(kardl_get("mode"), "quick")
    expect_equal(kardl_get("batch"), "1/1")
  }
)

test_that("generated trends and supplied fixed controls are unambiguous", {
  kardl_reset()
  on.exit(kardl_reset(), add = TRUE)
  d <- cbind(Seatbelts, trend = sin(seq_len(nrow(Seatbelts))))
  colnames(d) <- c(colnames(Seatbelts), "trend")
  expect_error(
    kardl(DriversKilled ~ PetrolPrice + trend, d, mode = c(1, 1)),
    "conflicts with a data column"
  )
  expect_error(
    kardl(
      DriversKilled ~ PetrolPrice + trend + deterministic(trend),
      d,
      mode = c(1, 1)
    ),
    "conflicts with a data column"
  )
  expect_error(
    kardl(DriversKilled ~ asymmetric(trend), d), "Rename the data variable"
  )
  expect_error(kardl(trend ~ PetrolPrice, d), "Rename the data variable")
  supplied <- kardl(DriversKilled ~ PetrolPrice + deterministic(trend),
    d,
    mode = c(1, 1)
  )
  expect_false(supplied$extracted_info$trend)
  expect_equal(
    as.numeric(supplied$extracted_info$data[, "trend"]),
    as.numeric(d[, "trend"])
  )
  expect_true("trend" %in% names(coef(supplied)))
  generated <- kardl(DriversKilled ~ PetrolPrice + trend,
    Seatbelts,
    mode = c(1, 1)
  )
  expect_true(generated$extracted_info$trend)
  expect_equal(
    as.numeric(generated$extracted_info$data[, "trend"]),
    seq_len(nrow(Seatbelts))
  )
  colnames(d)[ncol(d)] <- "custom_index"
  both <- kardl(
    DriversKilled ~ PetrolPrice + deterministic(custom_index) + trend,
    d,
    mode = c(1, 1)
  )
  expect_true(all(c("custom_index", "trend") %in% names(coef(both))))
  expect_equal(
    as.numeric(both$extracted_info$data[, "custom_index"]),
    as.numeric(d[, "custom_index"])
  )
})
test_that("bootstrap refits regenerate the synthetic time trend", {
  kardl_reset()
  on.exit(kardl_reset(), add = TRUE)
  set.seed(123)
  fit <- kardl(DriversKilled ~ asymmetric(PetrolPrice) + trend,
    Seatbelts,
    mode = c(1, 1, 1)
  )
  expect_s3_class(bootstrap(fit, horizon = 4, replications = 2), "kardl_boot")
})

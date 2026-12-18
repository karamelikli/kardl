test_that("empty grid bounds fail clearly without changing other modes", {
  kardl_reset()
  on.exit(kardl_reset(), add = TRUE)
  for (estimator in list(kardl, ecm)) {
    for (mode in c("grid", "grid_custom")) {
      expect_error(
        estimator(
          DriversKilled ~ PetrolPrice, Seatbelts,
          mode = mode, maxlag = 1
        ),
        "Grid searches require maxlag >= 2"
      )
    }
  }
  expect_s3_class(
    kardl(DriversKilled ~ PetrolPrice, Seatbelts, mode = c(1, 0)),
    "kardl_lm"
  )
  expect_s3_class(
    kardl(DriversKilled ~ PetrolPrice, Seatbelts, mode = "quick", maxlag = 1),
    "kardl_lm"
  )
  criterion <- function(model) as.numeric(model_criterion(model, "BIC"))
  expect_error(
    kardl(
      DriversKilled ~ PetrolPrice, Seatbelts,
      mode = "grid", maxlag = 2, criterion = criterion
    ),
    "built-in criteria only"
  )
  custom <- kardl(DriversKilled ~ PetrolPrice, Seatbelts,
    mode = "grid_custom", maxlag = 2, criterion = criterion
  )
  builtin <- kardl(DriversKilled ~ PetrolPrice, Seatbelts,
    mode = "grid_custom", maxlag = 2, criterion = "BIC"
  )
  expect_equal(coef(custom), coef(builtin))
  expect_equal(custom$lag_info$opt_lag, builtin$lag_info$opt_lag)
})

test_that("grid selection agrees with independent fixed-lag enumeration", {
  kardl_reset()
  on.exit(kardl_reset(), add = TRUE)
  f <- DriversKilled ~ PetrolPrice + drivers + deterministic(law) + trend
  for (bound in c(2, 3)) {
    # Independent Cartesian enumeration, fitted via the fixed-lag API.
    candidates <- expand.grid(
      y = seq_len(bound - 1), x1 = 0:(bound - 1),
      x2 = 0:(bound - 1)
    )
    models <- lapply(seq_len(nrow(candidates)), function(i) {
      kardl(f, Seatbelts, mode = as.numeric(candidates[i, ]))
    })
    for (criterion in c("AIC", "BIC", "AICc", "HQ", "AdjR2")) {
      scores <- vapply(models, model_criterion, numeric(1), cr = criterion)
      reference <- models[[which.min(scores)]]
      result <- kardl(f, Seatbelts,
        mode = "grid", maxlag = bound,
        criterion = criterion
      )
      expect_equal(
        unname(result$lag_info$opt_lag),
        unname(reference$lag_info$opt_lag)
      )
      expect_equal(coef(result), coef(reference), tolerance = 1e-8)
      expect_equal(
        unname(residuals(result)), unname(residuals(reference)),
        tolerance = 1e-8
      )
      expect_equal(
        unname(fitted(result)), unname(fitted(reference)),
        tolerance = 1e-8
      )
      expect_identical(deparse(formula(result)), deparse(formula(reference)))
      expect_equal(result$est_info$n, nobs(result))
      expect_equal(result$est_info$k, length(coef(result)))
      expect_identical(
        deparse(result$est_info$model_formula), deparse(formula(result))
      )
      table <- result$lag_info$lag_criteria
      reported <- as.numeric(table[result$lag_info$proper_row, criterion])
      if (criterion == "AdjR2") reported <- -reported
      expect_equal(
        as.numeric(model_criterion(result, cr = criterion)), reported
      )
    }
  }
})

test_that(
  "selected asymmetric grid fits preserve lag restrictions and refit correctly",
  {
    kardl_reset()
    on.exit(kardl_reset(), add = TRUE)
    for (f in list(
      DriversKilled ~ drivers + asymmetric(PetrolPrice) +
        deterministic(law) + trend,
      DriversKilled ~ asymmetric(PetrolPrice + drivers) +
        deterministic(law) + trend
    )) {
      for (separate in c(FALSE, TRUE)) {
        result <- kardl(
          f, Seatbelts,
          mode = "grid", maxlag = 2,
          different_asym_lag = separate
        )
        reference <- kardl(
          f, Seatbelts,
          mode = as.numeric(result$lag_info$opt_lag)
        )
        expect_equal(coef(result), coef(reference), tolerance = 1e-8)
        expect_equal(
          unname(residuals(result)), unname(residuals(reference)),
          tolerance = 1e-8
        )
        expect_equal(result$est_info$n, nobs(reference))
        if (!separate) {
          matrix <- result$lag_info$lag_matrix
          for (v in result$extracted_info$asym_short_vars) {
            expect_equal(
              matrix[, paste0(v, "_POS")], matrix[, paste0(v, "_NEG")]
            )
          }
        }
      }
    }
  }
)

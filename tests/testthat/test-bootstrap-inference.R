test_that(
  "recursive refits reproduce the original equation with original innovations",
  {
    kardl_reset()
    on.exit(kardl_reset(), add = TRUE)
    cases <- list(
      list(f = DriversKilled ~ PetrolPrice + drivers, lags = c(1, 1, 1)),
      list(
        f = DriversKilled ~ asymmetric(PetrolPrice) + drivers,
        lags = c(1, 1, 2, 0)
      ),
      list(
        f = DriversKilled ~ lasymmetric(PetrolPrice) + drivers - 1,
        lags = c(1, 1, 1)
      ),
      list(
        f = DriversKilled ~ sasymmetric(PetrolPrice) + drivers,
        lags = c(2, 1, 1, 0)
      ),
      list(
        f = DriversKilled ~ asymmetric(PetrolPrice + drivers) +
          deterministic(law) + trend,
        lags = c(1, 1, 2, 1, 0)
      ),
      list(
        f = DriversKilled ~ lasymmetric(PetrolPrice) +
          sasymmetric(drivers) + deterministic(law) - 1,
        lags = c(2, 1, 1, 0)
      )
    )
    for (case in cases) {
      fit <- kardl(case$f, Seatbelts, mode = case$lags)
      plan <- kardl:::.kardl_bootstrap_plan(fit)
      result <- kardl:::.kardl_bootstrap_refit(plan, as.numeric(residuals(fit)))
      expect_equal(
        result$levels[plan$rows], plan$y[plan$rows],
        tolerance = 1e-8
      )
      expect_equal(result$design, model.matrix(fit), tolerance = 1e-8)
      expect_equal(result$coefficients, coef(fit), tolerance = 1e-7)
      expect_equal(mean(plan$residuals), 0, tolerance = 1e-12)
      # Each invocation starts with the observed history, not a previous draw.
      other <- kardl:::.kardl_bootstrap_refit(plan, rev(plan$residuals))
      again <- kardl:::.kardl_bootstrap_refit(plan, as.numeric(residuals(fit)))
      expect_equal(again$levels, result$levels)
      fixed <- setdiff(seq_len(ncol(plan$x)), plan$dynamic)
      expect_equal(
        other$design[, fixed, drop = FALSE],
        plan$x[, fixed, drop = FALSE]
      )
      boot <- bootstrap(fit, horizon = 1, replications = 3, seed = 23)
      targets <- unique(c(
        fit$extracted_info$asym_long_vars,
        fit$extracted_info$asym_short_vars
      ))
      expect_setequal(
        boot$bootstrap_info$target,
        if (length(targets)) paste0(targets, "_dif") else character(0)
      )
      if (length(targets)) {
        expect_equal(boot$bootstrap_info$successful, 3)
        expect_true(all(is.finite(boot$draws)))
      } else {
        expect_equal(boot$bootstrap_info$successful, 0)
        expect_false(any(grepl("CI_", colnames(boot$mpsi))))
      }
    }
  }
)

test_that(
  "the simulation agrees with an independent levels-equation recursion",
  {
    kardl_reset()
    on.exit(kardl_reset(), add = TRUE)
    for (constant in c(FALSE, TRUE)) {
      f <- if (constant) {
        DriversKilled ~ PetrolPrice
      } else {
        DriversKilled ~ PetrolPrice - 1
      }
      fit <- kardl(f, Seatbelts, mode = c(1, 1))
      b <- c(
        "L1.DriversKilled" = -0.4, "L1.PetrolPrice" = 0.2,
        "L1.d.DriversKilled" = 0.3, "L0.d.PetrolPrice" = 0.1,
        "L1.d.PetrolPrice" = -0.05
      )
      if (constant) b <- c("(Intercept)" = 0.7, b)
      fit$coefficients <- b[names(coef(fit))]
      plan <- kardl:::.kardl_bootstrap_plan(fit)
      innovations <- sin(seq_along(plan$rows))
      actual <- kardl:::.kardl_bootstrap_refit(plan, innovations)
      y <- plan$y
      x <- as.numeric(Seatbelts[, "PetrolPrice"])
      for (i in seq_along(plan$rows)) {
        t <- plan$rows[i]
        # Expanded level recursion corresponding to the ECM coefficients above.
        y[t] <- (if (constant) 0.7 else 0) + .9 * y[t - 1] - .3 * y[t - 2] +
          .1 * x[t] + .05 * x[t - 1] + .05 * x[t - 2] + innovations[i]
      }
      expect_equal(actual$levels, y, tolerance = 1e-10)
      expect_equal(actual$response, diff(y)[plan$rows - 1], tolerance = 1e-10)
    }
  }
)

test_that("percentile limits interpolate valid tail ranks and expose draws", {
  kardl_reset()
  on.exit(kardl_reset(), add = TRUE)
  fit <- kardl(DriversKilled ~ asymmetric(PetrolPrice + drivers),
    Seatbelts,
    mode = c(1, 1, 1, 1, 1)
  )
  boot <- bootstrap(fit, horizon = 4, replications = 5, level = 80, seed = 2)
  expect_equal(dim(boot$draws), c(5L, 2L, 5L))
  plan <- kardl:::.kardl_bootstrap_plan(fit)
  set.seed(2)
  innovations <- plan$residuals[
    sample.int(length(plan$residuals), replace = TRUE)
  ]
  first <- fit
  first$coefficients <- kardl:::.kardl_bootstrap_refit(
    plan, innovations
  )$coefficients
  first_paths <- mplier(first, horizon = 4)$mpsi
  for (v in dimnames(boot$draws)[[2]]) {
    expect_equal(
      unname(boot$draws[, v, 1]),
      unname(
        first_paths[, paste0(v, "_POS")] + first_paths[, paste0(v, "_NEG")]
      )
    )
  }
  for (v in dimnames(boot$draws)[[2]]) {
    for (h in 1:5) {
      ordered <- sort(boot$draws[h, v, ])
      # Type-7 quantiles at .1/.9 with B=5 have ranks 1.4 and 4.6.
      expect_equal(
        boot$mpsi[[paste0(v, "_CI_lower")]][h],
        unname(.6 * ordered[1] + .4 * ordered[2])
      )
      expect_equal(
        boot$mpsi[[paste0(v, "_CI_upper")]][h],
        unname(.4 * ordered[4] + .6 * ordered[5])
      )
    }
  }
  short <- bootstrap(fit, horizon = 0, replications = 2, level = 99, seed = 2)
  expect_true(all(is.finite(as.matrix(short$mpsi))))
  expect_equal(kardl_extract(short, "bootstrap_info"), short$bootstrap_info)
  expect_equal(kardl_extract(short, "draws"), short$draws)
  expect_equal(short$bootstrap_info$failed, 0L)
  expect_equal(
    short$mpsi[, names(as.data.frame(mplier(fit, horizon = 0)$mpsi))],
    as.data.frame(mplier(fit, horizon = 0)$mpsi)
  )
})

test_that("bootstrap input limits and failed refits are explicit", {
  kardl_reset()
  on.exit(kardl_reset(), add = TRUE)
  fit <- kardl(
    DriversKilled ~ asymmetric(PetrolPrice), Seatbelts,
    mode = c(1, 1, 1)
  )
  for (value in list(0, 1, 2.5, NA_real_, Inf)) {
    expect_error(bootstrap(fit, replications = value), "integer of at least 2")
  }
  for (value in list(0, 100, NA_real_, Inf)) {
    expect_error(bootstrap(fit, level = value), "percentage strictly between")
  }
  expect_error(bootstrap(fit, min_prob = .05), "filtering is not supported")
  expect_error(bootstrap(fit, seed = NA_real_), "finite integer")
  weighted <- fit
  weighted$weights <- rep(1, nobs(fit))
  expect_error(bootstrap(weighted), "unweighted OLS")
  offset <- fit
  offset$offset <- rep(0, nobs(fit))
  expect_error(bootstrap(offset), "without offsets")
  missing <- fit
  rownames(missing$model)[5] <- "999"
  expect_error(bootstrap(missing), "contiguous observations")
  calls <- 0L
  local_mocked_bindings(.kardl_bootstrap_refit = function(...) {
    calls <<- calls + 1L
    stop("deliberate refit failure")
  }, .package = "kardl")
  expect_error(
    bootstrap(fit, replications = 3),
    "replication 1 failed: deliberate refit failure"
  )
  expect_equal(calls, 1L)
})

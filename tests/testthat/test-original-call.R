test_that("estimation calls are preserved without changing lm internals", {
  kardl_reset()
  on.exit(kardl_reset(), add = TRUE)
  f <- DriversKilled ~ PetrolPrice + drivers
  for (estimate in list(kardl, ecm)) {
    fit <- estimate(formula = f, data = Seatbelts, mode = c(1, 1, 1))
    expect_false("original_call" %in% names(fit))
    expect_identical(
      fit$est_info$original_call,
      quote(estimate(formula = f, data = Seatbelts, mode = c(1, 1, 1)))
    )
    expect_identical(fit$call[[1]], quote(lm))
    internal_call <- fit$call
    output <- capture.output(returned <- print(fit))
    expect_identical(returned, fit)
    expect_match(paste(output, collapse = "\n"), "estimate\\(formula = f")
    expect_false(any(grepl("data = (model_data|ecm_data)", output)))
    result <- summary(fit)
    expect_identical(result$call, fit$est_info$original_call)
    expect_equal(result$coefficients, stats::summary.lm(fit)$coefficients)
    expect_identical(fit$call, internal_call)
    expect_identical(stats::getCall(fit), internal_call)
    expect_true(all(is.finite(predict(fit))))
  }
})

test_that("namespaced calls and calls using stored settings are preserved", {
  kardl_reset()
  on.exit(kardl_reset(), add = TRUE)
  kardl_set(
    formula = DriversKilled ~ PetrolPrice, data = Seatbelts,
    mode = c(1, 1)
  )
  fit <- kardl::kardl()
  expect_identical(fit$est_info$original_call, quote(kardl::kardl()))
  expect_identical(summary(fit)$call, quote(kardl::kardl()))
  expect_match(paste(capture.output(print(fit)), collapse = "\n"),
    "kardl::kardl()",
    fixed = TRUE
  )
  expect_equal(as.numeric(fit$args_info$mode), c(1, 1))
})

test_that("older models retain their original print and summary behavior", {
  kardl_reset()
  on.exit(kardl_reset(), add = TRUE)
  fit <- kardl(DriversKilled ~ PetrolPrice, Seatbelts, mode = c(1, 1))
  fit$est_info$original_call <- NULL
  expect_identical(summary(fit)$call, fit$call)
  expect_match(paste(capture.output(print(fit)), collapse = "\n"),
    "lm(formula =",
    fixed = TRUE
  )
})

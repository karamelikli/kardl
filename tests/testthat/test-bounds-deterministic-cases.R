case_fits <- function() {
  set.seed(210026)
  d <- ts(cbind(y = cumsum(rnorm(120)), x = cumsum(rnorm(120))))
  list(
    none = kardl(y ~ x - 1, d, mode = c(1, 0)),
    constant = kardl(y ~ x, d, mode = c(1, 0)),
    trend = kardl(y ~ x + trend, d, mode = c(1, 0))
  )
}

# Independent restricted least squares: remove tested columns and compare
# residual sums of squares, without using car::linearHypothesis().
case_f_statistic <- function(fit, restriction) {
  x <- model.matrix(fit)
  y <- model.response(model.frame(fit))
  full <- lm.fit(x, y)
  restricted <- lm.fit(x[, !colnames(x) %in% restriction, drop = FALSE], y)
  q <- full$rank - restricted$rank
  ((sum(restricted$residuals^2) - sum(full$residuals^2)) / q) /
    (sum(full$residuals^2) / (nrow(x) - full$rank))
}

test_that("all five compatible explicit F cases preserve exact restrictions", {
  kardl_reset()
  on.exit(kardl_reset(), add = TRUE)
  fits <- case_fits()
  by_case <- list(
    fits$none, fits$constant, fits$constant, fits$trend, fits$trend
  )
  for (case in 1:5) {
    fit <- by_case[[case]]
    restrictions <- c(
      "L1.y", "L1.x",
      if (case == 2) "(Intercept)", if (case == 4) "trend"
    )
    result <- pssf(
      fit,
      case = case, signif_level = .05, critical_values = "pss"
    )
    expect_equal(result$case, case)
    expect_setequal(result$var_names, restrictions)
    expect_equal(
      unname(result$statistic), case_f_statistic(fit, restrictions),
      tolerance = 1e-10
    )
    if (case > 1) {
      wrapper <- narayan(fit, case = as.character(case), signif_level = .05)
      expect_equal(wrapper$case, case)
      expect_identical(result$statistic, wrapper$statistic)
    }
  }
  expect_false(isTRUE(all.equal(
    pssf(fits$constant, case = 2)$statistic,
    pssf(fits$constant, case = 3)$statistic
  )))
  expect_false(isTRUE(all.equal(
    pssf(fits$trend, case = 4)$statistic,
    pssf(fits$trend, case = 5)$statistic
  )))
})

test_that(
  "auto is an unrestricted convention and preserves supported t cases",
  {
    kardl_reset()
    on.exit(kardl_reset(), add = TRUE)
    fits <- case_fits()
    for (i in seq_along(fits)) {
      case <- c(1, 3, 5)[i]
      fit <- fits[[i]]
      f <- pssf(fit, case = "auto", critical_values = "pss")
      t <- psst(fit, case = "auto")
      expect_equal(f$case, case)
      expect_equal(t$case, case)
      expect_match(paste(f$notes, collapse = " "), "does not select restricted")
      expect_identical(
        f$statistic,
        pssf(fit, case = case, critical_values = "pss")$statistic
      )
      expect_identical(
        t$statistic, psst(fit, case = as.character(case))$statistic
      )
      x <- model.matrix(fit)
      y <- model.response(model.frame(fit))
      b <- solve(crossprod(x), crossprod(x, y))
      sigma2 <- sum((y - x %*% b)^2) / (nrow(x) - ncol(x))
      expected <- b["L1.y", 1] /
        sqrt(sigma2 * solve(crossprod(x))["L1.y", "L1.y"])
      expect_equal(unname(t$statistic), unname(expected), tolerance = 1e-9)
    }
  }
)

test_that(
  "explicit incompatible cases fail instead of selecting another null",
  {
    kardl_reset()
    on.exit(kardl_reset(), add = TRUE)
    fits <- case_fits()
    invalid <- list(c(2, 3, 4, 5), c(1, 4, 5), c(1, 2, 3))
    for (i in seq_along(fits)) {
      for (case in invalid[[i]]) {
        expect_error(pssf(fits[[i]], case = case), "incompatible")
        expect_error(
          narayan(fits[[i]], case = case),
          if (case == 1) "cases 2-5" else "incompatible"
        )
      }
    }
    for (fit in fits) {
      expect_error(psst(fit, case = 2), "not implemented for restricted")
      expect_error(psst(fit, case = 4), "not implemented for restricted")
    }
    expect_error(psst(fits$constant, case = 1), "incompatible")
    expect_error(psst(fits$constant, case = 5), "incompatible")
    expect_error(psst(fits$trend, case = 3), "incompatible")
    for (bad in list(NULL, NA, c(1, 3), 0, 6)) {
      expect_error(pssf(fits$constant, case = bad), "Invalid 'case'")
      expect_error(psst(fits$constant, case = bad), "Invalid 'case'")
    }
    for (bad in list(NULL, NA, c(.01, .05))) {
      expect_error(
        psst(fits$constant, signif_level = bad), "Invalid significance"
      )
    }
  }
)

test_that(
  paste0(
    "generated trends without intercepts and ",
    "ambiguous supplied controls are explicit"
  ),
  {
    kardl_reset()
    on.exit(kardl_reset(), add = TRUE)
    d <- ts(cbind(
      y = as.numeric(Seatbelts[, "DriversKilled"]),
      x = as.numeric(Seatbelts[, "PetrolPrice"])
    ))
    unsupported <- kardl(y ~ x + trend - 1, d, mode = c(1, 0))
    expect_error(pssf(unsupported), "incompatible")
    expect_error(psst(unsupported), "incompatible")
    supplied <- cbind(d, trend = seq_len(nrow(d)))
    colnames(supplied) <- c("y", "x", "trend")
    fit <- kardl(y ~ x + deterministic(trend), supplied, mode = c(1, 0))
    expect_error(pssf(fit), "requires an explicit PSS case")
    expect_error(psst(fit), "requires an explicit PSS case")
    for (case in c(4, 5)) {
      result <- pssf(fit, case = case, critical_values = "pss")
      restriction <- c("L1.y", "L1.x", if (case == 4) "trend")
      expect_equal(result$case, case)
      expect_equal(
        unname(result$statistic), case_f_statistic(fit, restriction),
        tolerance = 1e-9
      )
    }
    expect_equal(psst(fit, case = 5)$case, 5)
  }
)

test_that("partial-sum notes disclose the actual level-column convention", {
  kardl_reset()
  on.exit(kardl_reset(), add = TRUE)
  set.seed(20261023)
  d <- ts(cbind(
    y = cumsum(rnorm(90)), x = cumsum(rnorm(90)), z = cumsum(rnorm(90))
  ))
  specs <- list(
    list(
      f = y ~ x, mode = c(1, 1), k = 1,
      terms = c("L1.y", "L1.x"), note = FALSE
    ),
    list(
      f = y ~ asymmetric(x), mode = c(1, 1, 1), k = 2,
      terms = c("L1.y", "L1.x_POS", "L1.x_NEG"), note = TRUE
    ),
    list(
      f = y ~ lasymmetric(x), mode = c(1, 1), k = 2,
      terms = c("L1.y", "L1.x_POS", "L1.x_NEG"), note = TRUE
    ),
    list(
      f = y ~ sasymmetric(x), mode = c(1, 1, 1), k = 1,
      terms = c("L1.y", "L1.x"), note = TRUE
    ),
    list(
      f = y ~ asymmetric(x) + z, mode = c(1, 1, 1, 1), k = 3,
      terms = c("L1.y", "L1.x_POS", "L1.x_NEG", "L1.z"), note = TRUE
    )
  )
  for (s in specs) {
    for (case in c(3L, 5L)) {
      f <- if (case == 5L) update(s$f, . ~ . + trend) else s$f
      fit <- kardl(f, d, mode = s$mode)
      # Independent restricted QR regression, not the production hypothesis
      # helper.
      x_mat <- model.matrix(fit)
      y <- model.response(model.frame(fit))
      restricted <- lm.fit(
        x_mat[, !colnames(x_mat) %in% s$terms, drop = FALSE], y
      )
      q <- length(s$terms)
      f_manual <- ((sum(restricted$residuals^2) - sum(residuals(fit)^2)) / q) /
        (sum(residuals(fit)^2) / df.residual(fit))
      tmanual <- coef(fit)[["L1.y"]] / sqrt(vcov(fit)["L1.y", "L1.y"])
      for (source in c("pss", "narayan")) {
        out <- pssf(fit, case = case, critical_values = source)
        expect_equal(out$k, s$k)
        expect_setequal(out$var_names, s$terms)
        expect_equal(unname(out$statistic), f_manual, tolerance = 1e-9)
        expect_identical(
          any(grepl("Partial-sum specification", out$notes)), s$note
        )
        expect_identical(
          any(grepl("Partial-sum specification", summary(out)$notes)), s$note
        )
      }
      t <- psst(fit, case = case)
      expect_equal(t$k, s$k)
      expect_equal(unname(t$statistic), tmanual, tolerance = 1e-9)
      expect_identical(any(grepl("Partial-sum specification", t$notes)), s$note)
      if (s$note) {
        expect_match(
          paste(capture.output(summary(t)), collapse = "\n"),
          paste0("table k = ", s$k)
        )
      }
    }
  }
})

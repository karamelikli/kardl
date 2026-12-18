test_that(
  "AICc agrees with independent Gaussian RSS and likelihood parameter counts",
  {
    reference <- function(fit) {
      w <- weights(fit)
      if (is.null(w)) w <- rep(1, length(residuals(fit)))
      keep <- w > 0
      n_obs <- sum(keep)
      k_df <- fit$rank + 1
      if (n_obs <= k_df + 1) {
        return(Inf)
      }
      rss <- sum(w[keep] * residuals(fit)[keep]^2)
      log(2 * pi) + 1 + log(rss / n_obs) -
        sum(log(w[keep])) / n_obs + 2 * k_df / (n_obs - k_df - 1)
    }
    d <- mtcars
    d$copy_wt <- d$wt
    missing <- d
    missing$hp[1:3] <- NA
    fits <- list(
      lm(mpg ~ wt + hp, d), lm(mpg ~ wt + hp - 1, d),
      lm(mpg ~ wt + copy_wt, d), lm(mpg ~ wt + hp, missing),
      lm(mpg ~ wt + hp, d, weights = seq_len(nrow(d))),
      lm(mpg ~ wt + hp, d, weights = c(rep(0, 3), rep(1, 29)))
    )
    for (fit in fits) {
      expect_equal(
        model_criterion(fit, "AICc"), reference(fit),
        tolerance = 1e-10
      )
      # Other predefined score conventions are deliberately preserved.
      k <- length(coef(fit))
      n <- length(residuals(fit))
      ell <- logLik(fit)
      expect_equal(model_criterion(fit, "AIC"), (2 * k - 2 * ell) / n)
      expect_equal(model_criterion(fit, "BIC"), (log(n) * k - 2 * ell) / n)
      expect_equal(
        model_criterion(fit, "HQ"), (2 * log(log(n)) * k - 2 * ell) / n
      )
      expect_equal(model_criterion(fit, "AdjR2"), -summary(fit)$adj.r.squared)
    }
    fit <- fits[[1]]
    k_df <- fit$rank + 1
    n <- nobs(fit)
    expect_equal(
      model_criterion(fit, "AICc"),
      (stats::AIC(fit) + 2 * k_df * (k_df + 1) / (n - k_df - 1)) / n
    )
    expect_equal(
      model_criterion(fit, function(x) stats::AIC(x)), stats::AIC(fit)
    )
  }
)

test_that(
  "AICc rejects unavailable denominators rather than rewarding tiny samples",
  {
    for (n in c(4, 5)) {
      fit <- lm(mpg ~ wt + hp, head(mtcars, n))
      expect_identical(model_criterion(fit, "AICc"), Inf)
    }
    fit <- lm(mpg ~ wt + hp, head(mtcars, 6))
    expect_true(is.finite(model_criterion(fit, "AICc")))
  }
)

test_that("AICc lag searches agree with independently enumerated candidates", {
  kardl_reset()
  on.exit(kardl_reset(), add = TRUE)
  set.seed(420261023)
  n <- 70
  x <- cumsum(rnorm(n))
  y <- .7 * x + as.numeric(arima.sim(list(ar = .55), n = n))
  d <- ts(cbind(y = y, x = x))
  rows <- list()
  for (p in 1:2) {
    for (q in 0:2) {
      at <- (max(p, q) + 2):n
      x_mat <- cbind(1, y[at - 1], x[at - 1])
      for (j in 1:p) x_mat <- cbind(x_mat, y[at - j] - y[at - j - 1])
      for (j in 0:q) x_mat <- cbind(x_mat, x[at - j] - x[at - j - 1])
      y_vec <- y[at] - y[at - 1]
      fit <- lm.fit(x_mat, y_vec)
      n_obs <- length(y_vec)
      k_df <- fit$rank + 1
      score <- log(2 * pi) + 1 + log(sum(fit$residuals^2) / n_obs) +
        2 * k_df / (n_obs - k_df - 1)
      rows[[length(rows) + 1]] <- data.frame(p = p, q = q, score = score)
    }
  }
  tab <- do.call(rbind, rows)
  best <- tab[which.min(tab$score), ]
  for (mode in c("grid", "grid_custom")) {
    model <- kardl(y ~ x, d, maxlag = 3, mode = mode, criterion = "AICc")
    expect_equal(as.numeric(model$lag_info$opt_lag), c(best$p, best$q))
    expect_equal(model_criterion(model, "AICc"), best$score, tolerance = 1e-9)
    if (mode == "grid") {
      values <- model$lag_info$lag_criteria
      # Rows are matched by lag label, not production ordering.
      for (i in seq_len(nrow(tab))) {
        lag_key <- paste(tab$p[i], tab$q[i], sep = ",")
        found <- values[values[, "lag"] == lag_key, "AICc"]
        expect_equal(as.numeric(found), tab$score[i], tolerance = 1e-9)
      }
    }
  }
  quick <- kardl(y ~ x, d, maxlag = 3, mode = "quick", criterion = "AICc")
  expect_equal(min(quick$lag_info$lag_criteria[, "criterion_value"]),
    model_criterion(quick, "AICc"),
    tolerance = 1e-9
  )
})

test_that(
  "AICc searches report when all candidate corrections are unavailable",
  {
    kardl_reset()
    on.exit(kardl_reset(), add = TRUE)
    set.seed(42)
    d <- ts(cbind(y = rnorm(8), x = rnorm(8)))
    for (mode in c("quick", "grid", "grid_custom")) {
      expect_error(
        kardl(y ~ x, d, maxlag = 2, mode = mode, criterion = "AICc"),
        "require n > K \\+ 1"
      )
    }
  }
)

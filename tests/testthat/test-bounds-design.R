.review_bounds_error <- function(f) {
  tryCatch(
    {
      f()
      "NO ERROR"
    },
    error = function(e) conditionMessage(e)
  )
}
.review_design_apis <- function(m) {
  list(
    F = function() pssf(m, case = 3, critical_values = "pss"),
    Narayan = function() narayan(m, case = 3), t = function() psst(m, case = 3)
  )
}

test_that(
  "one-sided partial sums cannot produce apparently valid bounds inference",
  {
    kardl_reset()
    on.exit(kardl_reset(), add = TRUE)
    set.seed(4501)
    n_obs <- 90
    y <- cumsum(rnorm(n_obs))
    increments <- runif(n_obs, .2, 1)
    for (x in list(cumsum(increments), -cumsum(increments), rep(1, n_obs))) {
      m <- kardl(y ~ asymmetric(x), ts(cbind(y = y, x = x)), mode = c(1, 1, 1))
      x_mat <- model.matrix(m)
      expect_lt(qr(x_mat)$rank, ncol(x_mat))
      expect_true(anyNA(coef(m)))
      for (f in .review_design_apis(m)) {
        expect_match(
          .review_bounds_error(f),
          "full-rank fitted design without aliased coefficients",
          fixed = TRUE
        )
      }
    }
  }
)

test_that(
  paste0(
    "redundant controls are rejected for all bounds routes ",
    "and longrun representations"
  ),
  {
    kardl_reset()
    on.exit(kardl_reset(), add = TRUE)
    set.seed(4503)
    n_obs <- 90
    d <- ts(cbind(
      y = cumsum(rnorm(n_obs)),
      x = cumsum(rnorm(n_obs)),
      a = rnorm(n_obs)
    ))
    d <- ts(cbind(d, b = d[, "a"]))
    colnames(d) <- c("y", "x", "a", "b")
    for (policy in c("candidate", "common")) {
      m <- kardl(
        y ~ x + deterministic(a) + deterministic(b), d,
        mode = "quick", maxlag = 2, selection_sample = policy
      )
      expect_lt(qr(model.matrix(m))$rank, ncol(model.matrix(m)))
      for (f in .review_design_apis(m)) {
        expect_match(
          .review_bounds_error(f), "full-rank fitted design",
          fixed = TRUE
        )
      }
      # The representation itself need not normalize an aliased model to test
      # dispatch.
      lr <- structure(list(original_model = m), class = "kardl_longrun")
      for (f in .review_design_apis(lr)) {
        expect_match(
          .review_bounds_error(f), "full-rank fitted design",
          fixed = TRUE
        )
      }
    }
  }
)

test_that(
  "a saturated full-rank equation cannot return NaN bounds statistics",
  {
    kardl_reset()
    on.exit(kardl_reset(), add = TRUE)
    set.seed(4502)
    m <- kardl(
      y ~ x, ts(cbind(y = cumsum(rnorm(8)), x = cumsum(rnorm(8)))),
      mode = c(1, 1)
    )
    expect_equal(qr(model.matrix(m))$rank, ncol(model.matrix(m)))
    expect_equal(df.residual(m), 0)
    objs <- list(
      m, structure(list(original_model = m), class = "kardl_longrun")
    )
    for (object in objs) {
      for (f in .review_design_apis(object)) {
        expect_match(
          .review_bounds_error(f), "positive residual degrees of freedom",
          fixed = TRUE
        )
      }
    }
  }
)

test_that(
  "valid full-rank bounds retain independent restricted-OLS F and signed t",
  {
    kardl_reset()
    on.exit(kardl_reset(), add = TRUE)
    set.seed(4504)
    n_obs <- 120
    d <- ts(cbind(
      y = cumsum(rnorm(n_obs)),
      x = cumsum(rnorm(n_obs)),
      z = cumsum(rnorm(n_obs))
    ))
    specs <- list(
      y ~ x, y ~ asymmetric(x), y ~ asymmetric(x) + sasymmetric(z)
    )
    for (spec in specs) {
      for (case in 1:5) {
        form <- if (case == 1) {
          update(spec, . ~ . - 1)
        } else if (case >= 4) {
          update(spec, . ~ . + trend)
        } else {
          spec
        }
        q <- if (identical(spec, y ~ x)) {
          2
        } else if (identical(spec, y ~ asymmetric(x))) {
          3
        } else {
          5
        }
        # Fixed lags plus a separate automatic common-sample fit exercise both
        # routes.
        m <- kardl(form, d, mode = rep(1, q))
        x_mat <- model.matrix(m)
        y_vec <- model.response(model.frame(m))
        fit <- lm.fit(x_mat, y_vec)
        level <- grepl("^L1[.](?!d[.])", colnames(x_mat), perl = TRUE)
        tested <- level |
          (case == 2 & colnames(x_mat) == "(Intercept)") |
          (case == 4 & colnames(x_mat) == "trend")
        restricted <- lm.fit(x_mat[, !tested, drop = FALSE], y_vec)
        rss <- sum(fit$residuals^2)
        df <- nrow(x_mat) - fit$rank
        f_stat <- ((sum(restricted$residuals^2) - rss) / sum(tested)) /
          (rss / df)
        i <- match("L1.y", colnames(x_mat))
        v_mat <- chol2inv(qr.R(fit$qr)) * rss / df
        t <- fit$coefficients[i] / sqrt(v_mat[i, i])
        expect_equal(fit$rank, ncol(x_mat))
        expect_equal(
          unname(pssf(m, case = case, critical_values = "pss")$statistic),
          f_stat,
          tolerance = 1e-8
        )
        if (case >= 2) {
          expect_equal(
            unname(narayan(m, case = case)$statistic),
            f_stat,
            tolerance = 1e-8
          )
        }
        if (case %in% c(1, 3, 5)) {
          expect_equal(
            unname(psst(m, case = case)$statistic), unname(t),
            tolerance = 1e-8
          )
        }
      }
    }
    m <- kardl(
      y ~ asymmetric(x), d,
      mode = "grid", maxlag = 3,
      selection_sample = "common", criterion = "BIC"
    )
    expect_equal(qr(model.matrix(m))$rank, ncol(model.matrix(m)))
    expect_true(is.finite(pssf(m, case = 3)$statistic))
    expect_true(is.finite(psst(m, case = 3)$statistic))
  }
)

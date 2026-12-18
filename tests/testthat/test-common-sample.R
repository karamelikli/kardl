# Independent original-series designs; no production preparation or score
# helper.
.review_common_oracle <- function(d, levels, shorts, bound = 2, coupled = NULL,
                                  intercept = TRUE, controls = character(),
                                  trend = FALSE) {
  d <- as.data.frame(d)
  n_obs <- nrow(d)
  lag <- function(x, j) if (j == 0) x else c(rep(NA_real_, j), head(x, -j))
  for (v in c("x", "z")) {
    if (v %in% names(d)) {
      d[[paste0(v, "_POS")]] <- c(NA_real_, cumsum(pmax(diff(d[[v]]), 0)))
      d[[paste0(v, "_NEG")]] <- c(NA_real_, cumsum(pmin(diff(d[[v]]), 0)))
    }
  }
  diff <- function(x) c(NA_real_, base::diff(x))
  design <- function(order) {
    x_mat <- matrix(numeric(), n_obs, 0)
    add <- function(mat, x, name) {
      mat <- cbind(mat, x)
      colnames(mat)[ncol(mat)] <- name
      mat
    }
    if (intercept) x_mat <- add(x_mat, rep(1, n_obs), "(Intercept)")
    x_mat <- add(x_mat, lag(d$y, 1), "L1.y")
    for (v in levels) x_mat <- add(x_mat, lag(d[[v]], 1), paste0("L1.", v))
    for (j in seq_len(order[1])) {
      x_mat <- add(x_mat, lag(diff(d$y), j), paste0("L", j, ".d.y"))
    }
    for (k in seq_along(shorts)) {
      for (j in 0:order[k + 1]) {
        x_mat <- add(
          x_mat,
          lag(diff(d[[shorts[k]]]), j),
          paste0("L", j, ".d.", shorts[k])
        )
      }
    }
    for (v in controls) x_mat <- add(x_mat, d[[v]], v)
    if (trend) x_mat <- add(x_mat, seq_len(n_obs), "trend")
    x_mat
  }
  y_vec <- diff(d$y)
  union <- design(rep(bound, 1 + length(shorts)))
  rows <- which(complete.cases(cbind(y_vec, union)))
  if (is.null(coupled)) {
    queue <- expand.grid(
      c(list(seq_len(bound)), rep(list(0:bound), length(shorts)))
    )
  } else {
    queue <- expand.grid(
      c(list(seq_len(bound)), rep(list(0:bound), max(coupled)))
    )
    queue <- queue[, c(1, coupled + 1), drop = FALSE]
  }
  fits <- lapply(seq_len(nrow(queue)), function(i) {
    order <- as.numeric(queue[i, ])
    x_mat <- design(order)[rows, , drop = FALSE]
    response <- y_vec[rows]
    fit <- lm.fit(x_mat, response)
    stopifnot(fit$rank == ncol(x_mat))
    n <- length(rows)
    p <- ncol(x_mat)
    rss <- sum(fit$residuals^2)
    minus2ell <- n * (log(2 * pi) + 1 + log(rss / n))
    k_df <- p + 1
    total <- if (intercept) {
      sum((response - mean(response))^2)
    } else {
      sum(response^2)
    }
    scores <- c(
      AIC = (minus2ell + 2 * p) / n,
      BIC = (minus2ell + log(n) * p) / n,
      AICc = if (n > k_df + 1) {
        (minus2ell + 2 * k_df + 2 * k_df * (k_df + 1) / (n - k_df - 1)) / n
      } else {
        Inf
      },
      HQ = (minus2ell + 2 * log(log(n)) * p) / n,
      AdjR2 = -(1 - (rss / (n - p)) / (total / (n - as.integer(intercept))))
    )
    list(
      order = order,
      X = x_mat,
      Y = response,
      coef = fit$coefficients,
      scores = scores
    )
  })
  list(rows = as.integer(rows), fits = fits)
}

test_that(
  "common grid rows, scores and selected OLS match original-series enumeration",
  {
    kardl_reset()
    on.exit(kardl_reset(), add = TRUE)
    set.seed(4301)
    n_obs <- 85
    x <- cumsum(rnorm(n_obs))
    z <- cumsum(rnorm(n_obs))
    d <- ts(
      cbind(
        y = .5 * x - .2 * z + rnorm(n_obs),
        x = x,
        z = z,
        w = sin(seq_len(n_obs) / 7)
      ),
      start = c(2000, 1), frequency = 12
    )
    ref <- .review_common_oracle(
      d, c("x", "z"), c("x", "z"),
      controls = "w", trend = TRUE
    )
    for (criterion in c("AIC", "BIC", "AICc", "HQ", "AdjR2")) {
      scores <- vapply(
        ref$fits, function(m) m$scores[[criterion]], numeric(1)
      )
      expected <- ref$fits[[which.min(scores)]]
      for (mode in c("grid", "grid_custom")) {
        m <- kardl(
          y ~ x + z + deterministic(w) + trend, d,
          mode = mode, maxlag = 3,
          criterion = criterion, selection_sample = "common"
        )
        expect_identical(as.integer(rownames(m$model)), ref$rows)
        expect_equal(unname(m$lag_info$opt_lag), expected$order)
        expect_equal(
          coef(m)[names(expected$coef)], expected$coef,
          tolerance = 1e-8
        )
        expect_equal(
          as.numeric(model_criterion(m, criterion)),
          expected$scores[[criterion]],
          tolerance = 1e-9
        )
        expect_equal(m$model$trend, ref$rows)
        expect_equal(
          m$est_info$selection_sample$response_time,
          as.numeric(time(d))[ref$rows]
        )
        expect_identical(m$est_info$selection_sample$lag_ceiling, 2L)
        if (mode == "grid") {
          for (candidate in ref$fits) {
            lag_key <- paste(candidate$order, collapse = ",")
            lc <- m$lag_info$lag_criteria
            value <- lc[lc$lag == lag_key, criterion]
            sign_mult <- if (criterion == "AdjR2") -1 else 1
            expected_value <- candidate$scores[[criterion]] * sign_mult
            expect_equal(as.numeric(value), expected_value, tolerance = 1e-8)
          }
        }
      }
    }
  }
)

test_that(
  "common samples preserve full, partial, coupled and mixed histories",
  {
    kardl_reset()
    on.exit(kardl_reset(), add = TRUE)
    set.seed(4302)
    n_obs <- 90
    d <- ts(cbind(
      y = cumsum(rnorm(n_obs)),
      x = cumsum(rnorm(n_obs)),
      z = cumsum(rnorm(n_obs))
    ))
    specs <- list(
      list(
        f = y ~ asymmetric(x) + z,
        lr = c("x_POS", "x_NEG", "z"),
        sr = c("x_POS", "x_NEG", "z")
      ),
      list(
        f = y ~ lasymmetric(x) + sasymmetric(z),
        lr = c("x_POS", "x_NEG", "z"),
        sr = c("x", "z_POS", "z_NEG")
      ),
      list(
        f = y ~ asymmetric(x + z) - 1,
        lr = c("x_POS", "x_NEG", "z_POS", "z_NEG"),
        sr = c("x_POS", "x_NEG", "z_POS", "z_NEG"), intercept = FALSE
      ),
      list(
        f = y ~ asymmetric(x), lr = c("x_POS", "x_NEG"),
        sr = c("x_POS", "x_NEG"), coupled = c(1, 1)
      )
    )
    for (s in specs) {
      intercept <- !identical(s$intercept, FALSE)
      ref <- .review_common_oracle(
        d, s$lr, s$sr,
        coupled = s$coupled, intercept = intercept
      )
      bic_scores <- vapply(
        ref$fits, function(m) m$scores[["BIC"]], numeric(1)
      )
      expected <- ref$fits[[which.min(bic_scores)]]
      for (mode in c("grid", "grid_custom")) {
        m <- kardl(
          s$f, d,
          mode = mode, maxlag = 3, criterion = "BIC",
          different_asym_lag = is.null(s$coupled), selection_sample = "common"
        )
        expect_identical(as.integer(rownames(m$model)), ref$rows)
        expect_equal(unname(m$lag_info$opt_lag), expected$order)
        expect_equal(
          coef(m)[names(expected$coef)], expected$coef,
          tolerance = 1e-8
        )
        expect_equal(
          unname(model.matrix(m)[, colnames(expected$X)]),
          unname(expected$X),
          tolerance = 1e-10
        )
        expect_equal(
          as.numeric(model_criterion(m, "BIC")), expected$scores[["BIC"]],
          tolerance = 1e-9
        )
        expect_equal(NROW(m$extracted_info$data), n_obs)
      }
    }
  }
)

test_that(
  "quick and batched custom scores see the complete common response set",
  {
    kardl_reset()
    on.exit(kardl_reset(), add = TRUE)
    set.seed(4303)
    n_obs <- 70
    d <- ts(cbind(y = cumsum(rnorm(n_obs)), x = cumsum(rnorm(n_obs))))
    for (mode in c("quick", "grid_custom")) {
      for (batch in if (mode == "quick") "1/1" else c("1/2", "2/2")) {
        seen_env <- new.env(parent = emptyenv())
        seen_env$rows <- list()
        score <- function(m) {
          seen_env$rows[[length(seen_env$rows) + 1L]] <- as.integer(
            rownames(m$model)
          )
          log(sum(residuals(m)^2) / nobs(m)) + 2 * length(coef(m)) / nobs(m)
        }
        m <- kardl(
          y ~ x, d,
          mode = mode, maxlag = 3, batch = batch,
          criterion = score, selection_sample = "common"
        )
        ceiling <- if (mode == "quick") 3L else 2L
        rows <- .review_common_oracle(d, "x", "x", bound = ceiling)$rows
        expect_true(length(seen_env$rows) > 1L)
        expect_true(all(vapply(seen_env$rows, identical, logical(1), rows)))
        expect_identical(m$est_info$selection_sample$rows, rows)
        expect_identical(m$est_info$selection_sample$lag_ceiling, ceiling)
        expect_equal(as.numeric(model_criterion(m, score)), score(m))
      }
    }
  }
)

test_that(
  "missing response and control rows do not reset history or bootstrap indices",
  {
    kardl_reset()
    on.exit(kardl_reset(), add = TRUE)
    set.seed(4304)
    n_obs <- 85
    d <- ts(cbind(
      y = cumsum(rnorm(n_obs)),
      x = cumsum(rnorm(n_obs)),
      w = rnorm(n_obs)
    ))
    complete <- d
    d[38, "y"] <- NA
    d[49, "w"] <- NA
    ref <- .review_common_oracle(d, "x", "x", controls = "w", trend = TRUE)
    m <- kardl(
      y ~ x + deterministic(w) + trend, d,
      mode = "grid_custom", maxlag = 3,
      selection_sample = "common"
    )
    expect_identical(as.integer(rownames(m$model)), ref$rows)
    expect_equal(m$model$trend, ref$rows)
    expect_equal(NROW(m$extracted_info$data), n_obs)
    expect_error(
      bootstrap(m, replications = 5, horizon = 2), "contiguous observations"
    )
    regular <- kardl(
      y ~ x, complete,
      mode = "grid_custom", maxlag = 3, selection_sample = "common"
    )
    plan <- kardl:::.kardl_bootstrap_plan(regular)
    replay <- kardl:::.kardl_bootstrap_refit(
      plan, as.numeric(residuals(regular))
    )
    expect_equal(
      replay$levels[plan$rows], as.numeric(complete[plan$rows, "y"]),
      tolerance = 1e-8
    )
    expect_equal(
      unname(replay$coefficients), unname(coef(regular)),
      tolerance = 1e-8
    )
    expect_equal(as.numeric(predict(regular)), as.numeric(fitted(regular)))
  }
)

test_that(
  paste0(
    "candidate compatibility, common validation ",
    "and two-stage routing are explicit"
  ),
  {
    kardl_reset()
    on.exit(kardl_reset(), add = TRUE)
    set.seed(4305)
    d <- ts(cbind(y = cumsum(rnorm(70)), x = cumsum(rnorm(70))))
    settings <- kardl_get()
    for (mode in c("quick", "grid", "grid_custom")) {
      a <- kardl(y ~ x, d, mode = mode, maxlag = 3)
      b <- kardl(
        y ~ x, d,
        mode = mode, maxlag = 3, selection_sample = "candidate"
      )
      expect_identical(coef(a), coef(b))
      expect_identical(a$lag_info, b$lag_info)
      expect_identical(as.matrix(a$model), as.matrix(b$model))
    }
    expect_identical(kardl_get(), settings)
    for (bad in list(NULL, NA, 1, TRUE, c("common", "candidate"), "com")) {
      expect_error(
        kardl(y ~ x, d, selection_sample = bad), "selection_sample must be"
      )
    }
    expect_error(
      kardl(y ~ x, d, mode = c(1, 1), selection_sample = "common"),
      "automatic search mode"
    )
    for (name in c("weights", "w", "offset", "subset", "na.action")) {
      args <- list(
        formula = y ~ x, data = d, mode = "quick", maxlag = 2,
        selection_sample = "common"
      )
      args[name] <- list(
        if (name == "na.action") {
          na.omit
        } else if (name == "subset") {
          seq_len(60)
        } else {
          rep(1, 70)
        }
      )
      expect_error(do.call(kardl, args), "requires unweighted OLS")
    }
    blank <- d
    blank[, "y"] <- NA
    expect_error(
      kardl(
        y ~ x, blank,
        mode = "quick", maxlag = 3, selection_sample = "common"
      ),
      "No common complete response rows"
    )
    first <- kardl(
      y ~ x, d,
      mode = "grid_custom", maxlag = 3, selection_sample = "common"
    )
    second <- ecm(
      y ~ x, d,
      mode = "grid_custom", maxlag = 3, selection_sample = "common"
    )
    expect_identical(
      second$est_info$selection_sample, first$est_info$selection_sample
    )
  }
)

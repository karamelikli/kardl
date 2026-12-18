.quick_tied_example <- function() {
  set.seed(20261027L)
  n <- 400L
  x <- cumsum(c(0, rnorm(n - 1L)))
  pos <- c(0, cumsum(pmax(diff(x), 0)))
  neg <- c(0, cumsum(pmin(diff(x), 0)))
  e <- rnorm(n, sd = .3)
  y <- numeric(n)
  for (t in 3:n) {
    dy <- -.2 * (y[t - 1] - .6 * pos[t - 1] - .6 * neg[t - 1]) +
      .1 * (y[t - 1] - y[t - 2]) +
      .25 * (pos[t] - pos[t - 1]) + .1 * (neg[t] - neg[t - 1]) +
      .5 * (neg[t - 1] - neg[t - 2]) + e[t]
    y[t] <- y[t - 1] + dy
  }
  ts(cbind(y = y, x = x, z = cumsum(rnorm(n)), w = cumsum(rnorm(n))))
}

test_that(
  paste0(
    "quick selection honors tied branches ",
    "on the reproduced unequal-order example"
  ),
  {
    kardl_reset()
    on.exit(kardl_reset(), add = TRUE)
    d <- .quick_tied_example()
    for (policy in c("candidate", "common")) {
      separate <- kardl(
        y ~ asymmetric(x), d,
        mode = "quick", maxlag = 1,
        criterion = "BIC", selection_sample = policy
      )
      tied <- kardl(
        y ~ asymmetric(x), d,
        mode = "quick", maxlag = 1,
        criterion = "BIC", different_asym_lag = FALSE,
        selection_sample = policy
      )
      expect_identical(unname(separate$lag_info$opt_lag), c(1, 0, 1))
      expect_equal(
        tied$lag_info$opt_lag[["x_POS"]], tied$lag_info$opt_lag[["x_NEG"]]
      )
      # Enumerate the two admissible models independently of quick traversal.
      admissible <- lapply(
        0:1, function(q) kardl(y ~ asymmetric(x), d, mode = c(1, q, q))
      )
      full <- admissible[[2]]
      prepared <- as.data.frame(full$extracted_info$data)
      common_rows <- as.integer(rownames(model.frame(full)))
      scores <- vapply(admissible, function(m) {
        if (policy == "common") {
          m <- lm(formula(m), data = prepared[common_rows, , drop = FALSE])
        }
        n <- nobs(m)
        p <- length(coef(m))
        rss <- sum(residuals(m)^2)
        log(2 * pi) + 1 + log(rss / n) + log(n) * p / n
      }, numeric(1))
      q <- which.min(scores) - 1L
      expect_equal(unname(tied$lag_info$opt_lag), c(1, q, q))
    }
  }
)

test_that(
  paste0(
    "every quick candidate respects each asymmetric pair ",
    "without tying symmetric variables"
  ),
  {
    kardl_reset()
    on.exit(kardl_reset(), add = TRUE)
    d <- .quick_tied_example()
    specifications <- list(
      list(form = y ~ asymmetric(x), pairs = "x"),
      list(form = y ~ z + asymmetric(x), pairs = "x"),
      list(form = y ~ lasymmetric(z) + sasymmetric(x), pairs = "x"),
      list(form = y ~ asymmetric(x + z) + w, pairs = c("x", "z"))
    )
    for (policy in c("candidate", "common")) {
      for (s in specifications) {
        evaluated <- list()
        criterion <- function(m, ...) {
          terms <- grep("^L[0-9]+[.]d[.]", names(coef(m)), value = TRUE)
          vars <- sort(unique(sub("^L[0-9]+[.]d[.]", "", terms)))
          orders <- vapply(vars, function(v) {
            matched <- terms[endsWith(terms, paste0(".d.", v))]
            max(as.integer(sub("^L([0-9]+).*", "\\1", matched)))
          }, integer(1))
          evaluated[[length(evaluated) + 1L]] <<- orders
          stats::BIC(m)
        }
        fit <- kardl(
          s$form, d,
          mode = "quick", maxlag = 2, criterion = criterion,
          different_asym_lag = FALSE, selection_sample = policy
        )
        table <- do.call(rbind, evaluated)
        expect_gt(nrow(table), 0)
        for (v in s$pairs) {
          expect_true(
            all(table[, paste0(v, "_POS")] == table[, paste0(v, "_NEG")])
          )
          expect_equal(
            fit$lag_info$opt_lag[[paste0(v, "_POS")]],
            fit$lag_info$opt_lag[[paste0(v, "_NEG")]]
          )
        }
        if (identical(s$form, y ~ z + asymmetric(x))) {
          expect_true(any(table[, "z"] != table[, "x_POS"]))
        }
      }
    }
  }
)

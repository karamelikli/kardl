bounds_fit <- function(n, k = 1L) {
  set.seed(2026)
  d <- matrix(rnorm((n + 2L) * (k + 1L)), ncol = k + 1L)
  colnames(d) <- c("y", paste0("x", seq_len(k)))
  d <- ts(d, start = c(2000, 1), frequency = 12)
  f <- reformulate(paste0("x", seq_len(k)), response = "y")
  kardl(f, d, mode = c(1, rep(0, k)))
}

test_that("F entry points share statistics and use the effective sample", {
  kardl_reset()
  on.exit(kardl_reset(), add = TRUE)
  for (n in c(30, 53, 80)) {
    fit <- bounds_fit(n)
    expect_equal(nobs(fit), n)
    fit$est_info$end <- 99999
    pss <- pssf(fit, signif_level = .05)
    finite <- narayan(fit, signif_level = .05)
    explicit <- pssf(fit, signif_level = .05, critical_values = "narayan")
    expected <- car::linearHypothesis(
      fit, c("L1.y = 0", "L1.x1 = 0"),
      test = "F"
    )$F[2]
    expect_equal(unname(pss$statistic), expected)
    expect_identical(pss$statistic, finite$statistic)
    expect_identical(finite$statistic, explicit$statistic)
    expect_equal(pss$n, n)
    expect_equal(pss$sample.size, n)
    expect_identical(pss$critical_values, "narayan")
    expect_equal(pss$critical_sample_size, 5 * floor(n / 5))
    expect_equal(summary(pss)$cr_vals, summary(finite)$cr_vals)
  }
  expect_equal(
    unname(as.matrix(
      summary(narayan(bounds_fit(50), signif_level = .05))$cr_vals["0.05", ]
    )),
    matrix(c(5.22, 6.07), nrow = 1)
  )
})

test_that(
  "selection boundaries and unsupported table dimensions are explicit",
  {
    kardl_reset()
    on.exit(kardl_reset(), add = TRUE)
    for (n in c(29, 81)) {
      fit <- bounds_fit(n)
      expect_identical(pssf(fit)$critical_values, "pss")
      result <- narayan(fit)
      expect_identical(result$critical_values, "pss")
      expect_true(any(grepl("without truncating", result$notes)))
      expect_true(is.na(result$critical_sample_size))
    }
    fit <- bounds_fit(50)
    expect_identical(pssf(fit, signif_level = .025)$critical_values, "pss")
    expect_error(narayan(fit, signif_level = .025), "2.5%", fixed = TRUE)
    expect_identical(pssf(fit, critical_values = "pss")$critical_values, "pss")
    many <- pssf(bounds_fit(50, k = 8))
    expect_equal(many$k, 8)
    expect_identical(many$critical_values, "pss")
    expect_error(pssf(bounds_fit(100, k = 11)), "no k truncation")
    expect_error(pssf(fit, case = c(2, 3)), "Invalid 'case'")
    expect_error(pssf(fit, signif_level = NA_real_), "Invalid significance")
  }
)

test_that("decision regions include equality and respect the signed t tail", {
  fcv <- data.frame(L = 3, U = 5, row.names = "0.05")
  tcv <- data.frame(L = -3, U = -5, row.names = "0.05")
  f <- vapply(
    c(2, 3, 4, 5, 6),
    function(x) pssf_decision(x, fcv, "0.05")$numeric_decision,
    numeric(1)
  )
  t <- vapply(
    c(-6, -5, -4, -3, -2, 6),
    function(x) psst_decision(x, tcv, "0.05")$numeric_decision,
    numeric(1)
  )
  expect_equal(f, c(-1, 0, 0, 0, 1))
  expect_equal(t, c(1, 0, 0, 0, -1, -1))
  expect_match(
    pssf_decision(6, fcv, "0.05")$decision,
    "remaining testing sequence"
  )
  expect_match(
    psst_decision(6, tcv, "0.05")$decision,
    "does not establish absence"
  )
})

test_that("summaries retain source notes and signed statistics", {
  kardl_reset()
  on.exit(kardl_reset(), add = TRUE)
  fit <- bounds_fit(53)
  result <- pssf(fit, signif_level = .05)
  result$notes <- c(result$notes, "second diagnostic note")
  s <- summary(result)
  expect_true(any(grepl("preceding tabulated", s$notes)))
  expect_true("second diagnostic note" %in% s$notes)
  expect_match(
    paste(capture.output(print(s)), collapse = "\n"),
    "Effective observations: 53"
  )
  t <- psst(fit, signif_level = .05)
  t$statistic[["t"]] <- 100
  ts <- summary(t)
  expect_equal(ts$numeric_decision, -1)
  output <- paste(capture.output(print(ts)), collapse = "\n")
  expect_match(output, "t statistic = 100")
  expect_false(grepl("move together|Cointegrating relationship exists", output))
  ec <- ecm(y ~ x1, fit$extracted_info$data[, c("y", "x1")], mode = c(1, 0))
  expect_error(pssf(ec), "two-stage ECM")
  expect_error(psst(ec), "two-stage ECM")
})

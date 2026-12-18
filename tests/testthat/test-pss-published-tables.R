test_that("all PSS asymptotic entries agree with the published reference", {
  ref <- read.csv(test_path("fixtures", "pss-published-values.csv"),
    colClasses = c(
      "character", "integer", "integer", "character", "character",
      "numeric", "numeric", "character", "character"
    )
  )
  expect_equal(nrow(ref), 352L)
  expect_false(
    anyDuplicated(ref[c("method", "case", "k", "significance")]) > 0L
  )
  expect_true(all(is.finite(ref$L)) && all(is.finite(ref$U)))
  for (method in c("pssf", "psst")) {
    cases <- if (method == "pssf") 1:5 else c(1L, 3L, 5L)
    for (case in cases) {
      for (k in 0:10) {
        expected <- ref[ref$method == method & ref$case == case & ref$k == k, ]
        idx <- match(
          c("0.10", "0.05", "0.025", "0.01"), expected$significance
        )
        expected <- expected[idx, ]
        actual <- if (method == "pssf") {
          kardl:::pssf_critvals(case, k)
        } else {
          kardl:::psst_critvals(case, k)
        }
        # Signed I(0)/I(1) column order is preserved, including k=0 rounding
        # differences.
        expect_identical(unname(as.matrix(actual)),
          unname(as.matrix(expected[c("L", "U")])),
          info = paste(method, "case", case, "k", k)
        )
      }
    }
  }
})

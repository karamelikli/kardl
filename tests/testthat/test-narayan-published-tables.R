test_that(
  "all Narayan finite-sample entries agree with the published appendix",
  {
    ref <- read.csv(
      test_path("fixtures", "narayan-published-values.csv"),
      colClasses = c(
        "character", "integer", "integer", "integer", "character",
        "numeric", "numeric", "character", "character"
      )
    )
    expect_equal(nrow(ref), 1056L)
    expect_false(anyDuplicated(ref[c("case", "k", "n", "significance")]) > 0L)
    expect_true(all(is.finite(ref$L)) && all(is.finite(ref$U)))
    for (case in 2:5) {
      for (k in 0:7) {
        for (n in seq(30L, 80L, 5L)) {
          expected <- ref[ref$case == case & ref$k == k & ref$n == n, ]
          idx <- match(c("0.10", "0.05", "0.01"), expected$significance)
          expected <- expected[idx, ]
          # The private helper accepts a sample-size index, not n itself.
          actual <- kardl:::narayan_critvals(case, k, (n - 30L) / 5L + 1L)
          expect_identical(
            unname(as.matrix(actual)),
            unname(as.matrix(expected[c("L", "U")])),
            info = paste("case", case, "k", k, "n", n)
          )
        }
      }
    }
  }
)

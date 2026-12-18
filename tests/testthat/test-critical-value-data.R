test_that("internal-data lookups retain fixed boundary snapshots and labels", {
  # Fixed pre-migration snapshots catch axis, sample-index and sign swaps.
  expect_identical(
    unname(as.matrix(kardl:::pssf_critvals(1, 0))),
    cbind(c(3, 4.2, 5.47, 7.17), c(3, 4.2, 5.47, 7.17))
  )
  expect_identical(
    unname(as.matrix(kardl:::pssf_critvals(5, 10))),
    cbind(c(2.07, 2.33, 2.56, 2.84), c(3.16, 3.46, 3.76, 4.10))
  )
  expect_identical(
    unname(as.matrix(kardl:::psst_critvals(5, 10))),
    cbind(c(-3.13, -3.41, -3.65, -3.96), c(-4.96, -5.29, -5.59, -5.94))
  )
  expect_identical(
    unname(as.matrix(kardl:::narayan_critvals(2, 0, 1))),
    cbind(c(4.025, 5.070, 7.595), c(4.025, 5.070, 7.595))
  )
  expect_identical(
    unname(as.matrix(kardl:::narayan_critvals(5, 7, 11))),
    cbind(c(2.504, 2.885, 3.728), c(3.631, 4.111, 5.160))
  )
  expect_identical(
    rownames(kardl:::pssf_critvals(3, 2)),
    c("0.10", "0.05", "0.025", "0.01")
  )
  expect_identical(
    rownames(kardl:::narayan_critvals(3, 2, 5)),
    c("0.10", "0.05", "0.01")
  )
  expect_identical(names(kardl:::psst_critvals(3, 2)), c("L", "U"))
})

test_that("internal data preserve t aliases and are safe to reuse", {
  expect_identical(kardl:::psst_critvals(2, 4), kardl:::psst_critvals(3, 4))
  expect_identical(kardl:::psst_critvals(4, 4), kardl:::psst_critvals(5, 4))
  original <- kardl:::pssf_critvals(3, 2)
  changed <- kardl:::pssf_critvals(3, 2)
  changed$L[1] <- 999
  expect_identical(kardl:::pssf_critvals(3, 2), original)
  expect_false(".kardl_critical_values" %in% getNamespaceExports("kardl"))
  expect_error(
    kardl:::pssf_critvals(3, 11), "Unsupported critical-value lookup"
  )
  expect_error(
    kardl:::narayan_critvals(3, 2, 12), "Unsupported critical-value lookup"
  )
})

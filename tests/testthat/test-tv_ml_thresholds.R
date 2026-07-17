test_that("tv_ml_thresholds() parses the ml threshold from T-prefixed column names", {
  expect_equal(tv_ml_thresholds(c("T1", "T2", "T10", "T25")), c(1, 2, 10, 25))
})

test_that("tv_ml_thresholds() matches the actual nl1997/nl1997_lines tv column names", {
  expect_equal(
    tv_ml_thresholds(colnames(tanner::nl1997$tv)[-1]),
    c(2, 3, 4, 5, 6, 8, 10, 12, 15, 20, 25)
  )
  expect_equal(
    tv_ml_thresholds(colnames(tanner::nl1997_lines$tv)[-1]),
    c(1, 2, 3, 4, 5, 6, 8, 10, 12, 15, 20, 25)
  )
})

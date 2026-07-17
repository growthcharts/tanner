test_that("find_stage_segments() treats a constant vector as one segment", {
  seg <- find_stage_segments(c(1, 1, 1))
  expect_equal(dim(seg), c(1, 3))
  expect_true(all(seg))
})

test_that("find_stage_segments() gives each element its own segment when alternating", {
  seg <- find_stage_segments(c(1, 2, 1, 2))
  expect_equal(dim(seg), c(4, 4))
  expect_true(all(diag(seg)))
  expect_equal(sum(seg), 4)
})

test_that("find_stage_segments() ignores leading/trailing NA without starting spurious segments", {
  seg <- find_stage_segments(c(NA, 1, 1, NA))
  expect_equal(dim(seg), c(1, 4))
  expect_equal(seg[1, ], c(FALSE, TRUE, TRUE, FALSE))
})

test_that("find_stage_segments() handles a single element", {
  seg <- find_stage_segments(c(5))
  expect_equal(dim(seg), c(1, 1))
  expect_true(seg[1, 1])
})

test_that("find_stage_segments() handles an all-NA vector without erroring", {
  seg <- find_stage_segments(c(NA_real_, NA_real_))
  expect_equal(dim(seg), c(1, 2))
  expect_true(all(!seg))
})

test_that("find_stage_segments() splits on a real value change with an NA in between", {
  seg <- find_stage_segments(c(1, 1, NA, 2, 2))
  expect_equal(dim(seg), c(2, 5))
  expect_equal(seg[1, ], c(TRUE, TRUE, FALSE, FALSE, FALSE))
  expect_equal(seg[2, ], c(FALSE, FALSE, FALSE, TRUE, TRUE))
})

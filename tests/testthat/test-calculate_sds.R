test_that("calculate_sds() returns a known SDS per type (regression anchors)", {
  # each value is calculate_sds()'s own current output at the time these
  # tests were written; these are regression anchors (they pin current
  # behavior so a later refactor can't silently change the numbers), not
  # independently-verified ground truth
  expect_equal(calculate_sds(12, 3, "gen"), 1.11301962732891, tolerance = 1e-8)
  expect_equal(calculate_sds(12, 3, "phb"), 1.22865815876829, tolerance = 1e-8)
  expect_equal(calculate_sds(11, 2, "bre"), 0.257231588680492, tolerance = 1e-8)
  expect_equal(calculate_sds(11, 2, "phg"), 0.403065554120813, tolerance = 1e-8)
  expect_equal(calculate_sds(13, 2, "men"), 0.773882972229037, tolerance = 1e-8)
  expect_equal(calculate_sds(13, 8, "tv"), -0.0205557993711801, tolerance = 1e-8)
})

test_that("calculate_sds() handles the lowest and highest stage bracket", {
  expect_equal(calculate_sds(10, 1, "gen"), -0.365551193349387, tolerance = 1e-8)
  expect_equal(calculate_sds(15, 5, "gen"), 0.811636919657297, tolerance = 1e-8)
})

test_that("calculate_sds() brackets tv between Prader beads (step function)", {
  # tv values are bracketed between the two surrounding bead thresholds
  # via findInterval(): the SDS is constant across an entire bead
  # interval and only changes at the next bead threshold -- e.g. 10ml
  # and 11ml (both in the [10, 12) bracket) give the identical SDS,
  # which only changes once ml reaches 12
  expect_equal(calculate_sds(13, 10, "tv"), 0.316398572939818, tolerance = 1e-8)
  expect_equal(calculate_sds(13, 11, "tv"), 0.316398572939818, tolerance = 1e-8)
  expect_equal(calculate_sds(13, 12, "tv"), 0.658993410691381, tolerance = 1e-8)
})

test_that("calculate_sds() brackets tv readings outside the bead range", {
  # below the smallest bead (T2) and above the largest (T25) still return
  # a finite value, via findInterval()'s open-ended outer breaks (0, Inf)
  expect_true(is.finite(calculate_sds(10, 1, "tv")))
  expect_true(is.finite(calculate_sds(16, 30, "tv")))
})

test_that("calculate_sds() returns NA for ages outside the reference range", {
  expect_true(is.na(calculate_sds(5, 3, "gen")))
  expect_true(is.na(calculate_sds(25, 3, "gen")))
})

test_that("calculate_sds() is vectorized over age/stage", {
  ages <- c(10, 12, 14)
  stages <- c(1, 3, 4)
  result <- calculate_sds(ages, stages, "gen")
  expect_length(result, 3)
  expect_true(all(is.finite(result)))

  # matches calling it one row at a time
  expected <- vapply(seq_along(ages), function(i) {
    calculate_sds(ages[i], stages[i], "gen")
  }, numeric(1))
  expect_equal(result, expected)
})

test_that("calculate_sds() is vectorized over age/stage for tv too", {
  ages <- c(11, 13, 15)
  mls <- c(3, 11, 20)
  result <- calculate_sds(ages, mls, "tv")
  expect_length(result, 3)
  expect_true(all(is.finite(result)))

  expected <- vapply(seq_along(ages), function(i) {
    calculate_sds(ages[i], mls[i], "tv")
  }, numeric(1))
  expect_equal(result, expected)
})

test_that("calculate_sds() accepts an explicit ref argument", {
  expect_equal(
    calculate_sds(12, 3, "gen", ref = tanner::nl1997),
    calculate_sds(12, 3, "gen")
  )
})

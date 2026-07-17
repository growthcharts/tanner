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

test_that("calculate_sds() interpolates tv continuously between Prader beads", {
  # a reading exactly on a bead (10ml, 12ml) reproduces the original
  # exact-bead SDS; a reading strictly between beads (11ml, between the
  # 10ml and 12ml beads) gets its own percentile via interpolating on a
  # continuous bead-index scale (so both the low and high percentiles
  # move together), landing strictly between the two beads' own SDS
  # values rather than being bracketed by them wholesale
  expect_equal(calculate_sds(13, 10, "tv"), 0.316398572939818, tolerance = 1e-8)
  expect_equal(calculate_sds(13, 11, "tv"), 0.480601147137245, tolerance = 1e-8)
  expect_equal(calculate_sds(13, 12, "tv"), 0.658993410691381, tolerance = 1e-8)
  expect_true(calculate_sds(13, 11, "tv") > calculate_sds(13, 10, "tv"))
  expect_true(calculate_sds(13, 11, "tv") < calculate_sds(13, 12, "tv"))
})

test_that("calculate_sds() for tv has no discontinuity at bead boundaries", {
  # earlier implementations jumped discontinuously right at each bead
  # threshold (e.g. 11.99ml vs 12.00ml) because only the low percentile
  # was made continuous while the high percentile stayed pinned to a
  # fixed bead; both must move together for the curve to be smooth
  xs <- seq(8, 15, by = 0.01)
  z <- calculate_sds(rep(13, length(xs)), xs, "tv")
  expect_true(all(diff(z) > 0)) # strictly increasing, no jumps or reversals
  expect_true(max(diff(z)) < 0.01) # no single 0.01ml step causes a big jump
})

test_that("calculate_sds() brackets tv readings outside the bead range", {
  # below the smallest bead (T2) and above the largest (T25) still return
  # a finite value, via the ml grid's open-ended outer breakpoints (0, Inf)
  expect_true(is.finite(calculate_sds(10, 1, "tv")))
  expect_true(is.finite(calculate_sds(16, 30, "tv")))
})

test_that("calculate_sds() returns NA for ages outside the reference range", {
  expect_true(is.na(calculate_sds(5, 3, "gen")))
  expect_true(is.na(calculate_sds(25, 3, "gen")))
})

test_that("calculate_sds() propagates NA age/stage for tv instead of a bogus finite value", {
  # regression test: approx()'s default na.rm = TRUE silently drops NA (x,y)
  # pairs before interpolating, so an NA age (which makes every bead
  # column NA except the two artificial boundary values P(TV>=0)=1 and
  # P(TV>=Inf)=0) used to interpolate between just those two boundaries
  # and return a finite, wrong SDS instead of NA
  expect_true(is.na(calculate_sds(NA, 12, "tv")))
  expect_true(is.na(calculate_sds(13, NA, "tv")))

  result <- calculate_sds(c(13, NA, 13), c(10, 11, 12), "tv")
  expect_equal(result, c(0.316398572939818, NA, 0.658993410691381), tolerance = 1e-8)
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

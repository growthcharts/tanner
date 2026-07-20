test_that("prob_geq_stage() returns a known probability (regression anchor)", {
  expect_equal(prob_geq_stage(12.86, 4, "gen"), 0.171456, tolerance = 1e-6)
})

test_that("prob_geq_stage() handles the stage boundaries", {
  # stage 1: everyone has reached it, for every age, by definition
  expect_equal(prob_geq_stage(10, 1, "gen"), 1)
  expect_equal(prob_geq_stage(c(8, 21), c(1, 1), "gen"), c(1, 1))

  # one past the highest tabulated stage: nobody exceeds it
  expect_equal(prob_geq_stage(10, 6, "gen"), 0)
})

test_that("prob_geq_stage() matches calculate_sds()'s own internal lookup", {
  # calculate_sds()'s mid-P value averages prob_geq_stage(stage) and
  # prob_geq_stage(stage + 1); reconstructing that average manually from
  # prob_geq_stage() should reproduce calculate_sds()'s output exactly
  age <- 12; stage <- 3; type <- "gen"
  low <- prob_geq_stage(age, stage, type)
  high <- prob_geq_stage(age, stage + 1, type)
  expect_equal(qnorm(1 - (low + high) / 2), calculate_sds(age, stage, type))
})

test_that("prob_geq_stage() returns NA for ages outside the reference range", {
  expect_true(is.na(prob_geq_stage(5, 3, "gen")))
  expect_true(is.na(prob_geq_stage(25, 3, "gen")))
})

test_that("prob_geq_stage() returns NA for NA stage", {
  expect_true(is.na(prob_geq_stage(12, NA, "gen")))
})

test_that("prob_geq_stage() is vectorized over age/stage", {
  ages <- c(10, 12, 14)
  stages <- c(1, 3, 4)
  result <- prob_geq_stage(ages, stages, "gen")
  expect_length(result, 3)

  expected <- vapply(seq_along(ages), function(i) {
    prob_geq_stage(ages[i], stages[i], "gen")
  }, numeric(1))
  expect_equal(result, expected)
})

test_that("prob_geq_stage() rejects type = \"tv\"", {
  expect_error(prob_geq_stage(13, 8, "tv"), "tv")
})

test_that("prob_geq_stage() accepts an explicit ref argument", {
  expect_equal(
    prob_geq_stage(12, 3, "gen", ref = tanner::nl1997),
    prob_geq_stage(12, 3, "gen")
  )
})

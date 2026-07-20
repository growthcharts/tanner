test_that("prob_in_stage() equals the difference of two prob_geq_stage() calls", {
  age <- 12.86
  stage <- 4
  type <- "gen"
  expect_equal(
    prob_in_stage(age, stage, type),
    prob_geq_stage(age, stage, type) - prob_geq_stage(age, stage + 1, type)
  )
})

test_that("prob_in_stage() sums to 1 across all stages at a fixed age", {
  # every reference population member is in exactly one of stages 1..5 at
  # any given age, so the point-mass probabilities must sum to 1
  age <- 12.86
  type <- "gen"
  total <- sum(vapply(1:5, function(s) prob_in_stage(age, s, type), numeric(1)))
  expect_equal(total, 1, tolerance = 1e-8)
})

test_that("prob_in_stage() is non-negative everywhere prob_geq_stage() is monotone", {
  # P(Y>=stage) is non-increasing in stage, so the difference must be >= 0
  ages <- rep(12.86, 5)
  stages <- 1:5
  result <- prob_in_stage(ages, stages, "gen")
  expect_true(all(result >= 0))
})

test_that("prob_in_stage() returns NA for ages outside the reference range", {
  expect_true(is.na(prob_in_stage(5, 3, "gen")))
  expect_true(is.na(prob_in_stage(25, 3, "gen")))
})

test_that("prob_in_stage() is vectorized over age/stage", {
  ages <- c(10, 12, 14)
  stages <- c(1, 3, 4)
  result <- prob_in_stage(ages, stages, "gen")
  expect_length(result, 3)
})

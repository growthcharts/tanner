test_that("prob_lt_stage() is the complement of prob_geq_stage()", {
  age <- 12.86
  stage <- 4
  type <- "gen"
  expect_equal(
    prob_lt_stage(age, stage, type),
    1 - prob_geq_stage(age, stage, type)
  )
})

test_that("prob_lt_stage() handles the stage boundaries", {
  # stage 1: nobody is below it, for every age, by definition
  expect_equal(prob_lt_stage(10, 1, "gen"), 0)

  # one past the highest tabulated stage: everybody is below it
  expect_equal(prob_lt_stage(10, 6, "gen"), 1)
})

test_that("prob_lt_stage() returns NA for ages outside the reference range", {
  expect_true(is.na(prob_lt_stage(5, 3, "gen")))
  expect_true(is.na(prob_lt_stage(25, 3, "gen")))
})

test_that("prob_lt_stage() is vectorized over age/stage", {
  ages <- c(10, 12, 14)
  stages <- c(1, 3, 4)
  result <- prob_lt_stage(ages, stages, "gen")
  expect_length(result, 3)
  expect_equal(result, 1 - prob_geq_stage(ages, stages, "gen"))
})

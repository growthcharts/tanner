test_that("prob_mid() exactly reproduces calculate_sds() via qnorm(1 - prob_mid())", {
  # this is the key correctness check: prob_mid() must match what
  # calculate_sds() actually computes internally, not the textbook mid-P
  # value pi_c = P(Y<c)+P(Y=c)/2 (which is 1 - prob_mid(), a related but
  # numerically different quantity -- see prob_mid()'s documentation)
  ages <- c(9, 10, 11, 12, 13, 14, 15, 16)
  stages <- c(1, 2, 3, 4, 5, 2, 3, 4)
  type <- "gen"

  z_from_prob_mid <- qnorm(1 - prob_mid(ages, stages, type))
  z_from_calculate_sds <- calculate_sds(ages, stages, type)
  expect_equal(z_from_prob_mid, z_from_calculate_sds)
})

test_that("prob_mid() equals the average of two adjacent prob_geq_stage() calls", {
  age <- 12
  stage <- 3
  type <- "gen"
  expect_equal(
    prob_mid(age, stage, type),
    (prob_geq_stage(age, stage, type) + prob_geq_stage(age, stage + 1, type)) / 2
  )
})

test_that("prob_mid() is NOT the textbook mid-P value pi_c (it's 1 - pi_c)", {
  # regression guard against re-introducing the sign confusion: prob_mid()
  # must NOT equal prob_lt_stage(stage) + 0.5*prob_in_stage(stage), which
  # is the textbook pi_c and differs from prob_mid() by 1 - pi_c
  age <- 12
  stage <- 3
  type <- "gen"
  pi_c <- prob_lt_stage(age, stage, type) + 0.5 * prob_in_stage(age, stage, type)
  expect_equal(prob_mid(age, stage, type), 1 - pi_c)
  expect_false(isTRUE(all.equal(prob_mid(age, stage, type), pi_c)))
})

test_that("prob_mid() matches across other reference types too", {
  expect_equal(
    qnorm(1 - prob_mid(11, 2, "bre")),
    calculate_sds(11, 2, "bre")
  )
  expect_equal(
    qnorm(1 - prob_mid(13, 2, "men")),
    calculate_sds(13, 2, "men")
  )
})

test_that("prob_mid() returns NA for ages outside the reference range", {
  expect_true(is.na(prob_mid(5, 3, "gen")))
  expect_true(is.na(prob_mid(25, 3, "gen")))
})

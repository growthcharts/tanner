test_that("calculate_age_equivalent() returns known ages (regression anchors)", {
  # t50: the age at which 50% of the reference population has reached
  # genital stage 3 -- the classic auxology timing anchor
  expect_equal(calculate_age_equivalent(0.5, 3, "gen"), 12.8803841676368,
               tolerance = 1e-6)

  # percentile-matching: age at which the reference population reaches the
  # same probability of attainment as an SDS of 2.65 for genital stage 3
  expect_equal(calculate_age_equivalent(pnorm(2.65), 3, "gen"),
               17.1188528643104, tolerance = 1e-6)
})

test_that("calculate_age_equivalent() is the true inverse of prob_geq_stage(), not of calculate_sds()", {
  # round-tripping through prob_geq_stage() recovers the original age
  age <- 12.86; stage <- 4; type <- "gen"
  p <- prob_geq_stage(age, stage, type)
  expect_equal(calculate_age_equivalent(p, stage, type), age, tolerance = 1e-4)

  # by contrast, feeding a stage's own calculate_sds() z-score through
  # calculate_age() is tautological (returns the same age back for a
  # different reason: it's the exact algebraic inverse of the very z that
  # was computed at that age) -- calculate_age_equivalent() is not a
  # drop-in replacement for that pairing and answers a different question
  z <- calculate_sds(age, stage, type)
  age_from_calculate_age <- calculate_age(z, stage, type)
  expect_equal(age_from_calculate_age, age, tolerance = 1e-4)
})

test_that("calculate_age_equivalent() returns NA for stage = 1", {
  expect_true(is.na(calculate_age_equivalent(0.5, 1, "gen")))
})

test_that("calculate_age_equivalent() returns NA when target_prob has no root in age_range", {
  # P(Y>=5|age) never exceeds ~0.961 within the tabulated 8-21yr range for
  # genital stage 5, so a target above that ceiling has no root
  expect_true(is.na(calculate_age_equivalent(0.99, 5, "gen")))
})

test_that("calculate_age_equivalent() returns NA for NA target_prob or stage", {
  expect_true(is.na(calculate_age_equivalent(NA, 3, "gen")))
  expect_true(is.na(calculate_age_equivalent(0.5, NA, "gen")))
})

test_that("calculate_age_equivalent() is vectorized and recycles", {
  result <- calculate_age_equivalent(0.5, c(2, 3, 4), "gen")
  expect_length(result, 3)

  expected <- vapply(c(2, 3, 4), function(s) {
    calculate_age_equivalent(0.5, s, "gen")
  }, numeric(1))
  expect_equal(result, expected)
})

test_that("calculate_age_equivalent() accepts an explicit ref argument", {
  expect_equal(
    calculate_age_equivalent(0.5, 3, "gen", ref = tanner::nl1997),
    calculate_age_equivalent(0.5, 3, "gen")
  )
})

test_that("calculate_age_equivalent() honors an explicit age_range", {
  full <- calculate_age_equivalent(0.5, 3, "gen")
  expect_true(is.finite(full))
  narrow <- calculate_age_equivalent(0.5, 3, "gen", age_range = c(8, 10))
  expect_true(is.na(narrow))
})

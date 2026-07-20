test_that("calculate_age() returns a known age per type (regression anchors)", {
  # each value is calculate_age()'s own current output at the time these
  # tests were written; these are regression anchors (they pin current
  # behavior so a later refactor can't silently change the numbers), not
  # independently-verified ground truth
  expect_equal(calculate_age(0, 3, "gen"), 13.41244, tolerance = 1e-5)
})

test_that("calculate_age() round-trips with calculate_sds()", {
  # calculate_age(calculate_sds(age, stage, type), stage, type) == age,
  # for a stage/age combination strictly inside the tabulated range (so
  # the root is not clipped against age_range's boundary)
  cases <- list(
    list(age = 12, stage = 3, type = "gen"),
    list(age = 12, stage = 3, type = "phb"),
    list(age = 11, stage = 2, type = "bre"),
    list(age = 11, stage = 2, type = "phg"),
    list(age = 13, stage = 2, type = "men")
  )
  for (cs in cases) {
    z <- calculate_sds(cs$age, cs$stage, cs$type)
    age_hat <- calculate_age(z, cs$stage, cs$type)
    expect_equal(age_hat, cs$age, tolerance = 1e-4,
                 label = sprintf("type = %s, stage = %d", cs$type, cs$stage))
  }
})

test_that("calculate_age() returns NA for stage = 1", {
  # P(Y>=1|age) = 1 for every age by definition (everyone starts in stage
  # 1), so no z pins down a unique root
  expect_true(is.na(calculate_age(0, 1, "gen")))
  expect_true(is.na(calculate_age(-2, 1, "men")))
})

test_that("calculate_age() returns NA when the target z has no root in age_range", {
  # an extremely low z for the highest stage has no crossing within the
  # tabulated age range (the reference population never gets that far
  # below "reaching stage 5" within 8-21 years)
  expect_true(is.na(calculate_age(-10, 5, "gen")))
})

test_that("calculate_age() returns NA for NA z or stage", {
  expect_true(is.na(calculate_age(NA, 3, "gen")))
  expect_true(is.na(calculate_age(0, NA, "gen")))
})

test_that("calculate_age() is vectorized over z/stage", {
  zs <- c(0, 0.5, -2)
  stages <- c(3, 4, 2)
  result <- calculate_age(zs, stages, "gen")
  expect_length(result, 3)
  expect_true(all(is.finite(result)))

  expected <- vapply(seq_along(zs), function(i) {
    calculate_age(zs[i], stages[i], "gen")
  }, numeric(1))
  expect_equal(result, expected)
})

test_that("calculate_age() recycles a length-1 z or stage against the other", {
  result <- calculate_age(0, c(2, 3, 4), "gen")
  expect_length(result, 3)

  expected <- vapply(c(2, 3, 4), function(s) calculate_age(0, s, "gen"), numeric(1))
  expect_equal(result, expected)
})

test_that("calculate_age() rejects type = \"tv\"", {
  expect_error(calculate_age(0, 8, "tv"), "tv")
})

test_that("calculate_age() accepts an explicit ref argument", {
  expect_equal(
    calculate_age(0, 3, "gen", ref = tanner::nl1997),
    calculate_age(0, 3, "gen")
  )
})

test_that("calculate_age() honors an explicit age_range", {
  # a z reachable in the full range but not within a narrower age_range
  # should return NA instead of extrapolating past the requested window
  full <- calculate_age(0, 3, "gen")
  expect_true(is.finite(full))
  narrow <- calculate_age(0, 3, "gen", age_range = c(8, 10))
  expect_true(is.na(narrow))
})

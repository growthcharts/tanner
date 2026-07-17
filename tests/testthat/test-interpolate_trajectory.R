test_that("interpolate_trajectory() matches its own documented example", {
  refx <- seq(8, 21, 0.25)
  refy <- tanner::nl1997_lines$gen[, -1]
  patx <- c(10, 11, 13)
  pats <- c(1, 1, 3)

  curve <- interpolate_trajectory(refx = refx, refy = refy, patx = patx, pats = pats)

  expect_equal(curve$x, c(10, 10.25, 10.5, 10.75, 11, 13))
  expect_equal(
    curve$y,
    c(-0.3655511933, -0.4074193738, -0.4519569446, -0.4992546486, -0.5530926052, 0.3237860741),
    tolerance = 1e-8
  )
  expect_equal(curve$stage, c(1, 1, 1, 1, 1, 3))
  expect_equal(curve$patient, c(TRUE, FALSE, FALSE, FALSE, TRUE, TRUE))

  # all four components describe the same points, so must stay the same length
  lens <- lengths(curve)
  expect_true(length(unique(lens)) == 1)
})

test_that("interpolate_trajectory() handles a single patient point with no interpolation range", {
  refx <- seq(8, 21, 0.25)
  refy <- tanner::nl1997_lines$gen[, -1]

  curve <- interpolate_trajectory(refx = refx, refy = refy, patx = 12, pats = 2)

  expect_equal(curve$x, 12)
  expect_equal(curve$stage, 2)
  expect_true(curve$patient)
  expect_length(curve$y, 1)
})

test_that("interpolate_trajectory() handles tied patient ages within a segment", {
  refx <- seq(8, 21, 0.25)
  refy <- tanner::nl1997_lines$gen[, -1]

  curve <- interpolate_trajectory(refx = refx, refy = refy, patx = c(10, 10, 11), pats = c(1, 1, 1))

  # both tied points at age 10 are kept (not deduplicated) and flagged as patient points
  expect_equal(sum(curve$x == 10), 2)
  expect_true(all(curve$patient[curve$x == 10]))
  lens <- lengths(curve)
  expect_true(length(unique(lens)) == 1)
})

test_that("interpolate_trajectory() handles patient ages at the reference range's edges", {
  refx <- seq(8, 21, 0.25)
  refy <- tanner::nl1997_lines$gen[, -1]

  # patient ages exactly at min(refx) and max(refx): the interpolation range
  # refx[refx > min(x1) & refx < max(x1)] spans the whole reference grid
  curve <- interpolate_trajectory(refx = refx, refy = refy, patx = c(8, 21), pats = c(1, 1))

  expect_equal(range(curve$x), c(8, 21))
  expect_true(curve$patient[1])
  expect_true(curve$patient[length(curve$patient)])
  lens <- lengths(curve)
  expect_true(length(unique(lens)) == 1)
})

test_that("interpolate_trajectory() output components always have matching length", {
  # regression test: stage used to be built from the cumulative length of
  # yout across all segments instead of the current segment's own length,
  # producing a stage vector longer than x/y/patient once more than one
  # segment was present
  refx <- seq(8, 21, 0.25)
  refy <- tanner::nl1997_lines$gen[, -1]
  patx <- c(10, 11, 12, 14, 16)
  pats <- c(1, 1, 2, 2, 4)

  curve <- interpolate_trajectory(refx = refx, refy = refy, patx = patx, pats = pats)
  lens <- lengths(curve)
  expect_true(length(unique(lens)) == 1)
})

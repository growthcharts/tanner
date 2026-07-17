test_that("snap_tv_to_nearest_bead() snaps to the nearest bead", {
  refy_colnames <- colnames(tanner::nl1997_lines$tv[, -1])
  expect_equal(refy_colnames, paste0("T", c(1:6, 8, 10, 12, 15, 20, 25)))

  # exact bead values snap to themselves
  expect_equal(snap_tv_to_nearest_bead(1, refy_colnames), 1L)
  expect_equal(snap_tv_to_nearest_bead(8, refy_colnames), 7L)
  expect_equal(snap_tv_to_nearest_bead(25, refy_colnames), 12L)

  # 7ml is between the T6 (index 6) and T8 (index 7) beads, closer to T6
  expect_equal(snap_tv_to_nearest_bead(7, refy_colnames), 6L)

  # 16ml is between T15 (index 10) and T20 (index 11), closer to T15
  expect_equal(snap_tv_to_nearest_bead(16, refy_colnames), 10L)
})

test_that("snap_tv_to_nearest_bead() ties round down to the lower bead", {
  refy_colnames <- colnames(tanner::nl1997_lines$tv[, -1])
  # 9ml is equidistant from T8 (index 7) and T10 (index 8); which.min()
  # returns the first minimum, i.e. the lower bead
  expect_equal(snap_tv_to_nearest_bead(9, refy_colnames), 7L)
})

test_that("snap_tv_to_nearest_bead() propagates NA and is vectorized", {
  refy_colnames <- colnames(tanner::nl1997_lines$tv[, -1])
  result <- snap_tv_to_nearest_bead(c(NA, 1, 7, 8, 9, 25, 30), refy_colnames)
  expect_equal(result, c(NA, 1L, 6L, 7L, 7L, 12L, 12L))
})

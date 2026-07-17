# smoke tests for the plot_stadia* family: these draw to a graphics device
# and return invisible NULL, so unlike calculate_sds()/interpolate_trajectory()
# there's no return value to assert on. These tests only confirm the
# functions run without error and return NULL, on a null pdf() device so no
# file is written and no window opens.

synthetic_data <- data.frame(
  id = c(1, 1, 2, 2),
  age = c(10, 11, 13, 14),
  sex = c("M", "M", "F", "F"),
  gen = c(1, 2, NA, NA),
  phb = c(1, 2, NA, NA),
  tv = c(3, 4, NA, NA),
  bre = c(NA, NA, 2, 3),
  phg = c(NA, NA, 2, 3),
  men = c(NA, NA, 1, 1)
)

test_that("plot_stadia() runs without error for males and females", {
  pdf(NULL)
  on.exit(dev.off())
  result <- plot_stadia(data = synthetic_data, persons = unique(synthetic_data$id))
  expect_null(result)
})

test_that("plot_stadia() runs without error with overlay = TRUE", {
  pdf(NULL)
  on.exit(dev.off())
  result <- plot_stadia(data = synthetic_data, overlay = TRUE, ovsex = "M")
  expect_null(result)
})

test_that("plot_stadia() skips person ids that are not present in the data", {
  pdf(NULL)
  on.exit(dev.off())
  result <- plot_stadia(data = synthetic_data, persons = c(1, 999))
  expect_null(result)
})

test_that("plot_stadia_general() runs without error for each opt combination", {
  pdf(NULL)
  on.exit(dev.off())
  expect_null(plot_stadia_general(opt = c(TRUE, TRUE, TRUE, TRUE, TRUE)))
  expect_null(plot_stadia_general(opt = c(TRUE, FALSE, FALSE, FALSE, FALSE)))
  expect_null(plot_stadia_general(opt = c(FALSE, FALSE, FALSE, FALSE, FALSE)))
})

test_that("plot_stadia_lines() runs without error for both sexes", {
  pdf(NULL)
  on.exit(dev.off())
  plot_stadia_general(opt = c(TRUE, FALSE, FALSE, FALSE, FALSE))
  colors <- c("#0060A0", "#00A000", "#A00000")
  expect_null(plot_stadia_lines(c(TRUE, TRUE, TRUE), colors, "M", tanner::nl1997_lines))
  expect_null(plot_stadia_lines(c(TRUE, TRUE, TRUE), colors, "F", tanner::nl1997_lines))
  expect_null(plot_stadia_lines(c(FALSE, FALSE, FALSE), colors, "M", tanner::nl1997_lines))
})

test_that("plot_stadia_data() runs without error for males (incl. tv) and females", {
  pdf(NULL)
  on.exit(dev.off())
  plot_stadia_general(opt = c(TRUE, FALSE, FALSE, FALSE, FALSE))
  colors <- c("#0060A0", "#00A000", "#A00000")

  male_pubs <- data.frame(gen = c(1, 2), phb = c(1, 2), tv = c(3, 11))
  expect_null(
    plot_stadia_data(
      ages = c(10, 11), pubs = male_pubs, sex = "M",
      type = c(TRUE, TRUE, TRUE), colors = colors, ref = tanner::nl1997_lines
    )
  )

  female_pubs <- data.frame(bre = c(2, 3), phg = c(2, 3), men = c(NA, 1))
  expect_null(
    plot_stadia_data(
      ages = c(13, 14), pubs = female_pubs, sex = "F",
      type = c(TRUE, TRUE, TRUE), colors = colors, ref = tanner::nl1997_lines
    )
  )
})

test_that("plot_stadia_data() handles a tv reading between Prader beads", {
  pdf(NULL)
  on.exit(dev.off())
  plot_stadia_general(opt = c(TRUE, FALSE, FALSE, FALSE, FALSE))
  colors <- c("#0060A0", "#00A000", "#A00000")

  # 11ml is not one of the 12 Prader bead volumes; plot_stadia_data() snaps
  # it to the nearest bead curve (via snap_tv_to_nearest_bead()) rather
  # than erroring
  pubs <- data.frame(gen = c(NA, NA), phb = c(NA, NA), tv = c(10, 11))
  expect_null(
    plot_stadia_data(
      ages = c(12, 13), pubs = pubs, sex = "M",
      type = c(FALSE, FALSE, TRUE), colors = colors, ref = tanner::nl1997_lines
    )
  )
})

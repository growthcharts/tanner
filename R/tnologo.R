# TNO logo
#
# Stef van Buuren, TNO Quality of Life
# (c) 2008 TNO

#' Draw the TNO logo
#'
#' Plots the current TNO logo (upright "TN" wordmark plus a ring-shaped "O")
#' using the current coordinate system. Used by
#' \code{\link{plot_stadia_general}} to brand the puberty stadia plots.
#'
#' @param col Foreground color.
#' @param bcol Background color.
#' @param at (x, y) coordinate of the lower left corner of the logo.
#' @param size Horizontal size, measured in the units of the x-axis.
#' @param aspect Unit size of the y-axis divided by the unit size of the
#'   x-axis.
#' @return Invisibly returns \code{NULL}; the function draws on the current
#'   graphics device.
#' @export
#' @importFrom graphics polygon
tnologo <- function(
  col = "darkblue",
  bcol = "white",
  at = c(0, 0),
  size = 300,
  aspect = 1
) {
  # plots the current TNO logo using the current coordinate system
  # argument 'at' is the (x,y)-coordinate of the lower left corner of the logo
  # size is horizontal size measured in the units of the x-axis
  # aspect = unit size y-axis / unit size x-axis
  # coordinates ported from chartdesigner::tnologoGrob()'s logo.coordinates()
  # SvB 2026
  outline_tn <- c(
    19.84, 14.76,
    19.84, 22.19,
    19.984, 23.386,
    20.141, 23.886,
    20.438, 24.386,
    20.750, 24.652,
    21.062, 24.886,
    21.344, 24.996,
    21.625, 25.105,
    22.109, 25.199,
    22.88, 25.22,
    27.68, 25.22,
    27.68, 39.63,
    27.781, 40.761,
    28.047, 41.480,
    28.359, 41.917,
    28.641, 42.183,
    28.953, 42.355,
    29.266, 42.496,
    29.578, 42.589,
    29.844, 42.636,
    30.156, 42.667,
    30.469, 42.699,
    30.76, 42.71,
    38.62, 42.71,
    38.62, 25.22,
    45.25, 25.22,
    45.25, 39.63,
    45.344, 40.671,
    45.617, 41.480,
    45.929, 41.917,
    46.211, 42.183,
    46.523, 42.355,
    46.836, 42.496,
    47.148, 42.589,
    47.414, 42.636,
    47.726, 42.667,
    48.039, 42.699,
    48.33, 42.71,
    55.59, 42.71,
    55.59, 31.81,
    61.78, 40.24,
    62.750, 41.339,
    63.406, 41.855,
    64.062, 42.214,
    64.828, 42.480,
    65.875, 42.667,
    66.71, 42.71,
    73.40, 42.71,
    73.40, 17.84,
    73.312, 16.777,
    73.078, 16.074,
    72.734, 15.574,
    72.484, 15.339,
    72.031, 15.042,
    71.281, 14.871,
    70.32, 14.76,
    63.06, 14.76,
    63.06, 25.66,
    56.85, 17.23,
    56.281, 16.574,
    55.734, 16.001,
    55.094, 15.558,
    54.594, 15.277,
    53.719, 14.980,
    52.969, 14.839,
    52.375, 14.777,
    51.92, 14.76,
    19.84, 14.76
  )
  tn <- matrix(outline_tn, ncol = 2, byrow = TRUE)
  o_radii <- c((43.19 - 14.28) / 2, (33.05 - 24.42) / 2)
  o_center <- c(87.64, 28.73)

  # the raw design coordinates increase downward; flip y to match R's
  # plotting convention (y increasing upward) before scaling
  ymax <- max(tn[, 2], o_center[2] + o_radii[1])
  tn[, 2] <- ymax - tn[, 2]
  o_center[2] <- ymax - o_center[2]

  # design canvas: x in [19.8, 102], y in [0, 28.9] (native units, post-flip)
  xmin <- min(tn[, 1])
  ymin <- min(tn[, 2], o_center[2] - o_radii[1])
  width <- max(o_center[1] + o_radii[1]) - xmin
  height <- max(tn[, 2], o_center[2] + o_radii[1]) - ymin

  scalex <- size / width
  scaley <- scalex * aspect
  offsetx <- at[1]
  offsety <- at[2]

  x <- offsetx + (tn[, 1] - xmin) * scalex
  y <- offsety + (tn[, 2] - ymin) * scaley
  unit.circle <- complex(argument = seq(-pi, pi, length = 40))

  polygon(
    x = offsetx + c(0, 0, width, width) * scalex,
    y = offsety + c(0, height, height, 0) * scaley,
    col = bcol,
    border = FALSE
  )
  polygon(x = x, y = y, col = col, border = FALSE)
  polygon(
    x = offsetx +
      ((o_center[1] - xmin) + Re(unit.circle) * o_radii[1]) * scalex,
    y = offsety +
      ((o_center[2] - ymin) + Im(unit.circle) * o_radii[1]) * scaley,
    col = col,
    border = FALSE
  )
  polygon(
    x = offsetx +
      ((o_center[1] - xmin) + Re(unit.circle) * o_radii[2]) * scalex,
    y = offsety +
      ((o_center[2] - ymin) + Im(unit.circle) * o_radii[2]) * scaley,
    col = bcol,
    border = FALSE
  )
}

# testing code
# plot.new();plot.window(xlim=c(0,10),ylim=c(0,10)); tnologo(at=c(5,5),size=5,bcol="green")
# tnologo(at=c(4,4),size=1,bcol="red",col="white"); tnologo(at=c(0,0),size=4,bcol="yellow",col="black")

# stadia plot - functions
#
# Stef van Buuren, TNO Quality of Life
# Version: Oct 23, 2008
# (c) 2008 TNO

#' Plot a puberty stadia diagram
#'
#' Plots Tanner pubertal stage measurements for one or more persons against
#' the Dutch 1997 reference curves, expressed as standard deviation scores
#' (SDS) by age.
#'
#' @param data A data frame with columns \code{id}, \code{age}, \code{sex}
#'   and the pubertal stage variables (\code{gen}, \code{phb}, \code{tv} for
#'   males; \code{bre}, \code{phg}, \code{men} for females). \code{tv}
#'   (testicular volume) is the raw reading in **ml** — any value, not just
#'   the 12 Prader orchidometer bead volumes (1, 2, 3, 4, 5, 6, 8, 10, 12,
#'   15, 20, 25) — the trajectory is traced along the nearest reference
#'   curve. The other stage variables are the integer Tanner stage.
#' @param persons Vector of person identifiers (values of \code{data$id}) to
#'   plot.
#' @param plotline Logical vector of length 3 indicating which reference
#'   lines to draw.
#' @param type Logical vector of length 3 indicating which pubertal stage
#'   variables to plot.
#' @param colors Character vector of length 3 with the colors used for the
#'   three pubertal stage variables.
#' @param overlay If \code{TRUE}, plot all persons on a single graph.
#' @param ovsex Sex (\code{"M"} or \code{"F"}) used to select the reference
#'   lines when \code{overlay = TRUE}.
#' @param ref Reference data used to draw the reference lines, as produced
#'   by \code{\link{pub.ref.lines}}.
#' @param title Plot title.
#' @param padid If \code{TRUE}, append the person identifier to the title.
#' @return Invisibly returns \code{NULL}; the function draws on the current
#'   graphics device.
#' @export
plot_stadia <- function(
  data = pub.data,
  persons = unique(data$id),
  plotline = c(TRUE, FALSE, FALSE),
  type = c(TRUE, FALSE, FALSE),
  colors = c("#0060A0", "#00A000", "#A00000"),
  overlay = FALSE,
  ovsex = "M",
  ref = tanner::pub.ref.lines,
  title = "Tanner pubertal stages - Patient ",
  padid = TRUE
) {
  if (overlay) {
    # plot everything on one graph
    plot_stadia_general(
      " ",
      opt = c(TRUE, TRUE, FALSE, FALSE, FALSE),
      title = title
    )
    plot_stadia_lines(plotline, colors, ovsex, ref)
    plot_stadia_general(opt = c(FALSE, FALSE, TRUE, TRUE, TRUE))
  }
  for (i in 1:length(persons)) {
    pnr <- persons[i]
    select <- data$id == pnr
    if (any(select, na.rm = TRUE)) {
      # skip persons that do not exist in the data
      sex <- data[select, "sex"][1]
      ages <- data[select, "age"]
      if (sex == "M") {
        pubs <- data[select, c("gen", "phb", "tv")]
      } else {
        pubs <- data[select, c("bre", "phg", "men")]
      }

      if (!overlay) {
        plot_stadia_general(
          toString(pnr),
          opt = c(TRUE, TRUE, FALSE, FALSE, FALSE),
          title = title,
          padid = padid
        )
        plot_stadia_lines(plotline, colors, sex, ref)
        plot_stadia_general(opt = c(FALSE, FALSE, TRUE, TRUE, TRUE))
      }
      plot_stadia_data(ages, pubs, sex, type, colors, ref = ref)
    }
  }
}


#' Draw the frame, percentile bands and axes of a puberty stadia plot
#'
#' Internal helper used by \code{\link{plot_stadia}} to draw the plot frame,
#' the early/late percentile bands, the TNO logo and the axes.
#'
#' @param i Person identifier appended to the title when \code{padid = TRUE}.
#' @param opt Logical vector of length 5 selecting which elements to draw:
#'   frame and title, extreme percentile regions, TNO logo, axes, margin
#'   reference text.
#' @param title Plot title.
#' @param padid If \code{TRUE}, append \code{i} to the title.
#' @return Invisibly returns \code{NULL}; the function draws on the current
#'   graphics device.
#' @export
#' @importFrom graphics plot title polygon par text abline box axis mtext
#' @importFrom stats qnorm
#' @importFrom grDevices rgb
plot_stadia_general <- function(
  i = " ",
  opt = c(TRUE, TRUE, TRUE, TRUE, TRUE),
  title = " ",
  padid = TRUE
) {
  # opt 1 : plot frame and title
  # opt 2 : plot the extreme regions
  # opt 3 : plot TNO logo
  # opt 4 : plot axes
  # opt 5 : add reference to margin
  xgrid <- seq(8, 21, 0.25)
  if (opt[1]) {
    if (padid) {
      title <- paste(title, i)
    }
    plot(
      c(xgrid[1], xgrid[length(xgrid)]),
      c(-3, 3),
      type = "n",
      xlab = "Age",
      ylab = "SDS",
      lab = c(10, 12, 5),
      las = 1,
      cex = 1.5,
      cex.lab = 1.2,
      tck = -0.01,
      axes = FALSE
    )
    title(main = title, cex = 0.8)
  }
  if (opt[2]) {
    # band colors sampled from "growth diagram breast.pdf" (TNO stage line
    # diagram template): pale blue tints for early maturation, pale red
    # tints for late maturation, darkest at the 1% tail
    polygon(
      x = c(rep(par("usr")[1], 2), rep(par("usr")[2], 2)),
      y = c(qnorm(0.05), qnorm(0.025), qnorm(0.025), qnorm(0.05)),
      col = "#FFEFEF",
      border = FALSE
    )
    polygon(
      x = c(rep(par("usr")[1], 2), rep(par("usr")[2], 2)),
      y = c(qnorm(0.025), qnorm(0.005), qnorm(0.005), qnorm(0.025)),
      col = "#FFCFCF",
      border = FALSE
    )
    polygon(
      x = c(rep(par("usr")[1], 2), rep(par("usr")[2], 2)),
      y = c(qnorm(0.005), rep(par("usr")[3], 2), qnorm(0.005)),
      col = "#FFAFAF",
      border = FALSE
    )

    polygon(
      x = c(rep(par("usr")[1], 2), rep(par("usr")[2], 2)),
      y = c(qnorm(0.95), qnorm(0.975), qnorm(0.975), qnorm(0.95)),
      col = "#EFEFFF",
      border = FALSE
    )
    polygon(
      x = c(rep(par("usr")[1], 2), rep(par("usr")[2], 2)),
      y = c(qnorm(0.975), qnorm(0.995), qnorm(0.995), qnorm(0.975)),
      col = "#DFDFFF",
      border = FALSE
    )
    polygon(
      x = c(rep(par("usr")[1], 2), rep(par("usr")[2], 2)),
      y = c(qnorm(0.995), rep(par("usr")[4], 2), qnorm(0.995)),
      col = "#CFCFFF",
      border = FALSE
    )

    text(
      x = c(9, 9, 9, 21, 21, 21),
      y = c(-1.8, -2.27, -2.9, 1.8, 2.27, 2.9),
      labels = c(
        "10% late",
        "5% late",
        "1% late",
        "10% early",
        "5% early",
        "1% early"
      ),
      adj = 1,
      cex = 1.2
    )

    abline(0, 0, lty = 2)
  }

  if (opt[3]) {
    tnologo(
      at = c(20.5, -3.2),
      size = 0.8,
      aspect = (7 / 14) * (11.7 / 8.3),
      bcol = "#FFAFAF"
    )
  }
  if (opt[4]) {
    box()
    axis(1, cex.lab = 1.2, cex.axis = 1.2)
    axis(2, las = 1, cex.lab = 1.2, cex.axis = 1.2)
    axis(3, labels = FALSE)
    axis(4, las = 1, labels = FALSE)
  }
  if (opt[5]) {
    mtext("Dutch 1997 references", 1, line = 3.3, at = 8, cex = 0.7, adj = 0)
  }
}

#' Draw reference percentile lines on a puberty stadia plot
#'
#' Internal helper used by \code{\link{plot_stadia}} to add the Dutch
#' reference lines for males (Genital, Pubic hair, Testis) or females
#' (Breast, Pubic hair, Menarche) to the current plot.
#'
#' @param plotlines Logical vector of length 3 indicating which reference
#'   lines to draw.
#' @param colors Character vector of length 3 with the colors for the three
#'   pubertal stage variables.
#' @param sex \code{"M"} or \code{"F"}.
#' @param ref Reference data, as produced by \code{\link{pub.ref.lines}}.
#' @return Invisibly returns \code{NULL}; the function draws on the current
#'   graphics device.
#' @export
#' @importFrom graphics matlines text
plot_stadia_lines <- function(plotlines, colors, sex, ref) {
  # adds the Dutch reference lines for males and females to the plot (Genital, Pubic, Testis, Breast, Pubic, Menarche)

  xgrid <- seq(8, 21, 0.25)

  if (sex == "M") {
    if (plotlines[3]) {
      col <- colors[3]
      matlines(xgrid, ref$tv[, 2:13], lwd = 1, lty = 1, col = col)
      text(
        x = c(9, 9, 9, 9),
        y = c(-1.37, -0.29, 0.63, 1.33) + 0.075,
        labels = c("1ml", "2ml", "3ml", "4ml"),
        cex = 1.2,
        adj = 0,
        col = col
      )
      text(
        x = c(9, 9.75, 10.5, 11.25),
        y = c(1.66, 1.6, 1.54, 1.48) + 0.075,
        labels = c("5ml", "6ml", "8ml", "10ml"),
        cex = 1.2,
        adj = 0,
        col = col
      )
      text(
        x = c(18, 18, 18, 18, 18),
        y = c(-2.12, -1.58, -0.86, -0.05, 0.94) + 0.075,
        labels = c("10ml", "12ml", "15ml", "20ml", "25ml"),
        cex = 1.2,
        adj = 0,
        col = col
      )
      text(21, 1, labels = "Testis", col = col, adj = 1, cex = 1.2)
    }

    if (plotlines[1]) {
      col <- colors[1]
      matlines(xgrid, ref$gen[, 2:6], lwd = 1, lty = 1, col = col)
      text(
        x = c(8, 8, 8),
        y = c(-0.3, 1.3, 2.35),
        labels = c("G1", "G2", "G3"),
        cex = 1.2,
        adj = 0,
        col = c(col, col, col)
      )
      text(
        x = c(15.5, 20, 20, 20),
        y = c(-3, -2.7, -1.6, 0.25),
        labels = c("G1", "G3", "G4", "G5"),
        cex = 1.2,
        adj = 0,
        col = col
      )
      text(21, 1.5, labels = "Genital", col = col, adj = 1, cex = 1.2)
    }

    if (plotlines[2]) {
      col <- colors[2]
      matlines(xgrid, ref$phb[, 2:6], lwd = 1, lty = 1, col = col)
      text(
        x = c(8, 8, 9.6, 11.1),
        y = c(0.2, 2.1, 3, 3),
        labels = c("P1", "P2", "P3", "P5"),
        cex = 1.2,
        adj = 0,
        col = col
      )
      text(
        x = c(16.5, 18.8, 20),
        y = c(-3, -3, -2.24),
        labels = c("P1", "P3", "P4"),
        cex = 1.2,
        adj = 0,
        col = col
      )
      text(21, 1.25, labels = "Pubic hair", col = col, adj = 1, cex = 1.2)
    }
  }

  if (sex == "F") {
    if (plotlines[1]) {
      col <- colors[1]
      matlines(x = xgrid, y = ref$bre[, 2:6], lwd = 1, lty = 1, col = col)
      text(
        x = c(8, 8, 8),
        y = c(-0.2, 2.0, 3),
        labels = c("B1", "B2", "B3"),
        cex = 1.2,
        adj = 0,
        col = col
      )
      text(
        x = c(20, 20, 20),
        y = c(-2.7, -1.5, 0.2),
        labels = c("B3", "B4", "B5"),
        cex = 1.2,
        adj = 0,
        col = col
      )
      text(21, 1.5, labels = "Breast", col = col, adj = 1, cex = 1.2)
    }

    if (plotlines[2]) {
      col <- colors[2]
      matlines(x = xgrid, y = ref$phg[, 2:6], lwd = 1, lty = 1, col = col)
      text(
        x = c(8, 8, 8.6, 9.5, 10.1),
        y = c(0.2, 2.45, 3, 3, 3),
        labels = c("P1", "P2", "P3", "P4", "P5"),
        cex = 1.2,
        adj = 0,
        col = col
      )
      text(
        x = c(15.3, 16.5, 18.5, 20, 20),
        y = c(-3, -3, -3, -2.1, -0.2),
        labels = c("P1", "P2", "P3", "P4", "P5"),
        cex = 1.2,
        adj = 0,
        col = col
      )
      text(21, 1.25, labels = "Pubic hair", col = col, adj = 1, cex = 1.2)
    }

    if (plotlines[3]) {
      col <- colors[3]
      matlines(x = xgrid, y = ref$men[, 2:3], lwd = 1, lty = 1, col = col)
      text(21, 1, labels = "Menarche", col = col, adj = 1, cex = 1.2)
    }
  }
}

#' Draw a person's pubertal stage trajectory on a puberty stadia plot
#'
#' Internal helper used by \code{\link{plot_stadia}} to draw a single
#' person's pubertal stage trajectory, interpolated along the reference
#' curves, on the current plot.
#'
#' @param ages Vector of ages at measurement.
#' @param pubs Data frame with the pubertal stage variables for this person;
#'   \code{tv} is the raw testicular volume in ml (see
#'   \code{\link{plot_stadia}}).
#' @param sex \code{"M"} or \code{"F"}.
#' @param type Logical vector of length 3 indicating which pubertal stage
#'   variables to plot.
#' @param colors Character vector of length 3 with the colors for the three
#'   pubertal stage variables.
#' @param ref Reference data, as produced by \code{\link{pub.ref.lines}}.
#' @return Invisibly returns \code{NULL}; the function draws on the current
#'   graphics device.
#' @export
#' @importFrom graphics lines points
plot_stadia_data <- function(ages, pubs, sex, type, colors, ref) {
  xgrid <- seq(8, 21, 0.25)

  if (sex == "M") {
    if (type[1]) {
      col <- colors[1]
      stages <- unlist(pubs[, "gen"])
      refy <- ref$gen[, -1]
      curve <- findXY(refx = xgrid, refy = refy, patx = ages, pats = stages)
      lines(curve, lwd = 2.5, col = col)
      points(
        x = curve$x[curve$patient],
        y = curve$y[curve$patient],
        pch = 16,
        col = col,
        cex = 1.5
      )
    }

    if (type[2]) {
      col <- colors[2]
      stages <- unlist(pubs[, "phb"])
      refy <- ref$phb[, -1]
      curve <- findXY(refx = xgrid, refy = refy, patx = ages, pats = stages)
      lines(curve, lwd = 2.5, col = col)
      points(
        x = curve$x[curve$patient],
        y = curve$y[curve$patient],
        pch = 16,
        col = col,
        cex = 1.5
      )
    }

    if (type[3]) {
      col <- colors[3]
      refy <- ref$tv[, -1]
      # tv is recorded as raw ml; snap to the nearest reference curve
      # (T1, T2, ..., T25 -> 1, 2, ..., 25 ml) for tracing the trajectory
      ml_curves <- as.numeric(sub("^T", "", colnames(refy)))
      stages <- vapply(
        unlist(pubs[, "tv"]),
        function(ml) if (is.na(ml)) NA_integer_ else which.min(abs(ml_curves - ml)),
        integer(1)
      )
      curve <- findXY(refx = xgrid, refy = refy, patx = ages, pats = stages)
      lines(curve, lwd = 2.5, col = col)
      points(
        x = curve$x[curve$patient],
        y = curve$y[curve$patient],
        pch = 16,
        col = col,
        cex = 1.5
      )
    }
  }

  if (sex == "F") {
    if (type[1]) {
      col <- colors[1]
      stages <- unlist(pubs[, "bre"])
      refy <- ref$bre[, -1]
      curve <- findXY(refx = xgrid, refy = refy, patx = ages, pats = stages)
      lines(curve, lwd = 2.5, col = col)
      points(
        x = curve$x[curve$patient],
        y = curve$y[curve$patient],
        pch = 16,
        col = col,
        cex = 1.5
      )
    }

    if (type[2]) {
      col <- colors[2]
      stages <- unlist(pubs[, "phg"])
      refy <- ref$phg[, -1]
      curve <- findXY(refx = xgrid, refy = refy, patx = ages, pats = stages)
      lines(curve, lwd = 2.5, col = col)
      points(
        x = curve$x[curve$patient],
        y = curve$y[curve$patient],
        pch = 16,
        col = col,
        cex = 1.5
      )
    }

    if (type[3]) {
      col <- colors[3]
      stages <- unlist(pubs[, "men"])
      refy <- ref$men[, -1]
      curve <- findXY(refx = xgrid, refy = refy, patx = ages, pats = stages)
      lines(curve, lwd = 2.5, col = col)
      points(
        x = curve$x[curve$patient],
        y = curve$y[curve$patient],
        pch = 16,
        col = col,
        cex = 1.5
      )
    }
  }
}


#' Interpolate a pubertal stage trajectory along reference curves
#'
#' Computes the x/y coordinates needed to plot a patient's pubertal stage
#' trajectory along the reference curves, including the interpolated
#' segments between measurement ages within the same stage.
#'
#' @param refx Vector of reference ages.
#' @param refy Matrix of reference values, one column per stage.
#' @param patx Vector of patient ages.
#' @param pats Vector of patient stages (column indices into \code{refy}).
#' @return A list with components \code{x}, \code{y}, \code{stage} and
#'   \code{patient} (a logical flag indicating whether a point is an
#'   observed patient measurement or an interpolated reference point).
#' @examples
#' # reference ages and genital stage percentile curves for boys
#' refx <- seq(8, 21, 0.25)
#' refy <- tanner::pub.ref.lines$gen[, -1]
#'
#' # a boy observed at G1 at age 10, still G1 at age 11, then G3 at age 13
#' patx <- c(10, 11, 13)
#' pats <- c(1, 1, 3)
#'
#' curve <- findXY(refx = refx, refy = refy, patx = patx, pats = pats)
#' curve
#'
#' # curve$patient flags the observed measurements; the other points
#' # interpolate along the reference curve between them
#' plot(curve$x, curve$y, type = "l")
#' points(curve$x[curve$patient], curve$y[curve$patient], pch = 16)
#' @export
#' @importFrom stats approx
findXY <- function(refx, refy, patx, pats) {
  # calculates the coordinates and symbols of the data line to be plotted
  # refx - vector of reference ages
  # refy - matrix of reference values for each stage
  # patx - vector of patient ages
  # pats - vector of patient stages

  # returns a array with x, y and symbol

  # declare return vectors
  yout <- vector("numeric", 0)
  xout <- vector("numeric", 0)
  patient <- vector("logical", 0)
  stage <- vector("numeric", 0)

  # identify the segments
  segments <- findSegments(pats)

  for (i in 1:nrow(segments)) {
    select <- segments[i, ]
    theStage <- pats[select][1]
    if (any(select, na.rm = TRUE)) {
      # append reference data
      x1 <- patx[select & !is.na(select)]
      x2 <- refx[refx > min(x1, na.rm = TRUE) & refx < max(x1, na.rm = TRUE)] # x2 is needed for plotting along the curve
      xo <- c(x1, x2)
      flags <- c(rep(TRUE, sum(select, na.rm = TRUE)), rep(FALSE, length(x2)))

      # sort in proper order
      ix <- order(xo)
      flags <- flags[ix]
      xo <- xo[ix]

      # interpolate the Y values
      y <- approx(x = refx, y = refy[, theStage], xo)$y

      # and store
      yout <- c(yout, y)
      xout <- c(xout, xo)
      patient <- c(patient, flags)
      stage <- c(stage, rep(theStage, length(yout)))
    }
  }
  return(list(x = xout, y = yout, stage = stage, patient = patient))
}

#' Find segments of constant value in a vector
#'
#' Determines the runs (segments) in \code{z} over which the value does not
#' change, ignoring missing values. Used by \code{\link{findXY}} to split a
#' patient's stage trajectory into per-stage segments.
#'
#' @param z A vector, typically of pubertal stages.
#' @return A logical matrix with one row per segment and one column per
#'   element of \code{z}, where \code{TRUE} marks membership of that element
#'   in the segment.
#' @export
findSegments <- function(z) {
  # determines the segments of z in which z does not change
  y <- z[!is.na(z)]
  nsegments <- sum(diff(y) != 0) + 1

  selector <- matrix(FALSE, nrow = nsegments, ncol = length(z))
  k <- 1
  z.old <- z[1]
  for (i in 1:length(z)) {
    if (!is.na(z[i]) && !is.na(z.old) && (z.old != z[i])) {
      k <- k + 1
    } # new segment
    if (!is.na(z[i])) {
      selector[k, i] <- TRUE
      z.old <- z[i]
    }
  }
  return(selector)
}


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

#' Calculate the standard deviation score (SDS) of a pubertal stage
#'
#' Calculates the SDS for a pubertal stage measurement, given the patient's
#' age and observed stage, by interpolating between the surrounding
#' reference percentiles.
#'
#' @param age Vector of patient ages.
#' @param stage Vector of patient stages. For \code{type = "tv"} this is the
#'   raw testicular volume in **ml**, as read off a Prader orchidometer or
#'   otherwise measured; it need not be one of the 12 Prader bead volumes
#'   (1, 2, 3, 4, 5, 6, 8, 10, 12, 15, 20, 25) — any intermediate value (e.g.
#'   11 or 16 ml) is interpolated between the surrounding reference
#'   percentiles. For all other types, \code{stage} is the integer Tanner
#'   stage (1-5 for \code{"gen"}, \code{"phb"}, \code{"bre"}, \code{"phg"};
#'   1-2 for \code{"men"}).
#' @param type Reference type: one of \code{"gen"}, \code{"phb"},
#'   \code{"tv"}, \code{"bre"}, \code{"phg"} or \code{"men"}.
#' @param ref Reference data, as produced by \code{\link{pub.ref}}.
#' @return A numeric vector of SDS values, one per element of \code{age}.
#' @export
#' @importFrom stats approx qnorm
calculateSDS <- function(age, stage, type, ref = tanner::pub.ref) {
  # calculates the SDS
  # age - vector of patient ages
  # stage - vector of patient stages (tv: raw ml, not a bead index)
  # type of reference: "gen","phb","tv","bre","phg" or "men"

  r <- ref[[type]]
  m <- ncol(r)
  q <- matrix(1, nrow = length(age), ncol = m + 1)
  q[, m + 1] <- 0
  for (j in 2:m) {
    q[, j] <- approx(x = r[, 1], y = r[, j], xout = age)$y
  }

  if (type == "tv") {
    # tv columns are labeled by their ml threshold (T2, T3, ..., T25);
    # bracket the raw ml reading between the two surrounding thresholds,
    # so intermediate values (e.g. 11 or 16 ml) interpolate correctly
    breaks <- c(0, as.numeric(sub("^T", "", colnames(r)[-1])), Inf)
    stage <- findInterval(stage, breaks)
  }

  low <- q[matrix(c(1:length(age), stage), ncol = 2, byrow = FALSE)]
  high <- q[matrix(c(1:length(age), stage + 1), ncol = 2, byrow = FALSE)]
  z <- qnorm(1 - (low + high) / 2)
  return(z)
}

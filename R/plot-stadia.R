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
#'   by \code{\link{nl1997_lines}}.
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
  ref = tanner::nl1997_lines,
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
      at = c(19.8, -3.06),
      size = 1.2,
      aspect = (7 / 14) * (11.7 / 8.3),
      col = "white",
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
#' @param ref Reference data, as produced by \code{\link{nl1997_lines}}.
#' @return Invisibly returns \code{NULL}; the function draws on the current
#'   graphics device.
#' @export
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

#' Snap raw testicular volume readings to the nearest Prader bead curve
#'
#' Internal helper used by \code{\link{plot_stadia_data}} to trace a tv
#' trajectory along the single nearest reference curve, since \code{tv} is
#' recorded as a raw ml reading rather than one of the 12 Prader bead
#' volumes. Unlike \code{\link{calculate_sds}}'s tv handling (which
#' interpolates continuously between the two surrounding beads), this
#' snaps to whichever bead is closest, since a trajectory line can only
#' follow one reference curve at a time.
#'
#' @param ml Vector of raw testicular volume readings, in ml.
#' @param refy_colnames Column names of the tv reference curves (e.g.
#'   \code{"T1"}, \code{"T2"}, ..., \code{"T25"}), i.e.
#'   \code{colnames(ref$tv[, -1])} (see \code{\link{nl1997_lines}}), with
#'   the leading \code{"age"} column already dropped.
#' @return Integer vector the same length as \code{ml}: the column index
#'   (into \code{refy_colnames}) of the nearest bead curve, or \code{NA}
#'   where \code{ml} is \code{NA}.
#' @keywords internal
snap_tv_to_nearest_bead <- function(ml, refy_colnames) {
  ml_curves <- as.numeric(sub("^T", "", refy_colnames))
  vapply(
    ml,
    function(x) if (is.na(x)) NA_integer_ else which.min(abs(ml_curves - x)),
    integer(1)
  )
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
#' @param ref Reference data, as produced by \code{\link{nl1997_lines}}.
#' @return Invisibly returns \code{NULL}; the function draws on the current
#'   graphics device.
#' @export
plot_stadia_data <- function(ages, pubs, sex, type, colors, ref) {
  xgrid <- seq(8, 21, 0.25)

  if (sex == "M") {
    if (type[1]) {
      col <- colors[1]
      stages <- unlist(pubs[, "gen"])
      refy <- ref$gen[, -1]
      curve <- interpolate_trajectory(refx = xgrid, refy = refy, patx = ages, pats = stages)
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
      curve <- interpolate_trajectory(refx = xgrid, refy = refy, patx = ages, pats = stages)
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
      stages <- snap_tv_to_nearest_bead(unlist(pubs[, "tv"]), colnames(refy))
      curve <- interpolate_trajectory(refx = xgrid, refy = refy, patx = ages, pats = stages)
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
      curve <- interpolate_trajectory(refx = xgrid, refy = refy, patx = ages, pats = stages)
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
      curve <- interpolate_trajectory(refx = xgrid, refy = refy, patx = ages, pats = stages)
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
      curve <- interpolate_trajectory(refx = xgrid, refy = refy, patx = ages, pats = stages)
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

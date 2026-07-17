# trajectory geometry helpers
#
# Stef van Buuren, TNO Quality of Life
# Version: Oct 23, 2008
# (c) 2008 TNO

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
#' curve <- interpolate_trajectory(
#'   refx = refx, refy = refy, patx = patx, pats = pats
#' )
#' curve
#'
#' # curve$patient flags the observed measurements; the other points
#' # interpolate along the reference curve between them
#' plot(curve$x, curve$y, type = "l")
#' points(curve$x[curve$patient], curve$y[curve$patient], pch = 16)
#' @export
interpolate_trajectory <- function(refx, refy, patx, pats) {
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
  segments <- find_stage_segments(pats)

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

#' Find segments of constant stage in a vector
#'
#' Determines the runs (segments) in \code{z} over which the value does not
#' change, ignoring missing values. Used by
#' \code{\link{interpolate_trajectory}} to split a patient's stage
#' trajectory into per-stage segments.
#'
#' @param z A vector, typically of pubertal stages.
#' @return A logical matrix with one row per segment and one column per
#'   element of \code{z}, where \code{TRUE} marks membership of that element
#'   in the segment.
#' @export
find_stage_segments <- function(z) {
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

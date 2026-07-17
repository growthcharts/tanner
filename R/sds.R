# standard deviation score (SDS) calculation
#
# Stef van Buuren, TNO Quality of Life
# (c) 2008 TNO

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
#' @examples
#' # a single boy, genital stage 3 at age 12
#' calculate_sds(age = 12, stage = 3, type = "gen")
#'
#' # a boy's genital-stage trajectory over three visits
#' calculate_sds(age = c(10, 12, 14), stage = c(1, 3, 4), type = "gen")
#'
#' # testicular volume in ml, interpolated between Prader beads
#' calculate_sds(age = 13, stage = 11, type = "tv")
#' @export
calculate_sds <- function(age, stage, type, ref = tanner::pub.ref) {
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

# standard deviation score (SDS) calculation
#
# Stef van Buuren, TNO Quality of Life
# (c) 2008 TNO

#' Parse Prader bead ml thresholds from tv reference column names
#'
#' Internal helper shared by \code{\link{calculate_sds}} and
#' \code{\link{snap_tv_to_nearest_bead}}: both need the raw ml threshold
#' each \code{"T"}-prefixed tv reference column represents (e.g.
#' \code{"T12"} -> \code{12}), though what they do with those thresholds
#' afterward differs (bracket-and-interpolate vs. snap-to-nearest).
#'
#' @param colnames Character vector of \code{"T"}-prefixed column names
#'   (e.g. \code{"T1"}, \code{"T2"}, ..., \code{"T25"}), as found in
#'   \code{ref$tv} (see \code{\link{nl1997}}/\code{\link{nl1997_lines}}),
#'   with any leading \code{"age"} column already excluded.
#' @return Numeric vector the same length as \code{colnames}: the ml
#'   threshold each column represents.
#' @keywords internal
tv_ml_thresholds <- function(colnames) {
  as.numeric(sub("^T", "", colnames))
}

#' Calculate the standard deviation score (SDS) of a pubertal stage
#'
#' Calculates the SDS for a pubertal stage measurement, given the patient's
#' age and observed stage, by interpolating between the surrounding
#' reference percentiles.
#'
#' Implements the mid-P value method of van Buuren & Ooms (2009), equation
#' (6): treating the observed stage \code{c} as a coarsened version of a
#' continuous latent variable, uniformly distributed within the stage's
#' probability interval \code{[P(Y<c|X), P(Y<c+1|X))}. The mid-P value
#' \code{pi_c = P(Y<c|X) + P(Y=c|X)/2} is the mean of that latent variable,
#' and \code{Z = qnorm(1 - pi_c) = qnorm(1 - (P(Y>=c|X) + P(Y>=c+1|X))/2)}
#' converts it to a Z-score/SDS. This is why the SDS averages the
#' surrounding-stage percentiles rather than looking up a single stage's
#' percentile directly: the averaging is the mid-P value itself, not an ad
#' hoc smoothing step. The same formula applies to \code{tv}'s 12 Prader
#' bead categories, treating each raw ml reading as belonging to the
#' bead-category interval it falls into (see below).
#'
#' @param age Vector of patient ages. The length of \code{age} determines the
#'   length of the return value (see \code{Value} below).
#' @param stage Vector of patient stages, the \strong{same length as}
#'   \code{age} (one stage per age; not recycled). For \code{type = "tv"}
#'   this is the raw testicular volume in **ml**, as read off a Prader
#'   orchidometer or otherwise measured; it need not be one of the 12
#'   Prader bead volumes (1, 2, 3, 4, 5, 6, 8, 10, 12, 15, 20, 25) — any
#'   intermediate value (e.g. 11 or 16 ml) is bracketed between the
#'   surrounding reference percentiles. For all other types, \code{stage}
#'   is the integer Tanner stage (1-5 for \code{"gen"}, \code{"phb"},
#'   \code{"bre"}, \code{"phg"}; 1-2 for \code{"men"}). A \code{stage}
#'   shorter or longer than \code{age} is \strong{not} supported: it is
#'   silently truncated or padded rather than recycled (e.g. a length-1
#'   \code{stage} does \emph{not} apply to every element of \code{age}) and
#'   can also produce \code{NA}s, a warning, or a "subscript out of
#'   bounds" error depending on \code{type} -- do not rely on any of these
#'   behaviors, always pass \code{stage} the same length as \code{age}.
#' @param type Reference type: one of \code{"gen"}, \code{"phb"},
#'   \code{"tv"}, \code{"bre"}, \code{"phg"} or \code{"men"}.
#' @param ref Reference data, as produced by \code{\link{nl1997}}.
#' @return A numeric vector of SDS values, the same length as \code{age}
#'   (one value per element of \code{age}).
#' @references van Buuren S, Ooms JCL (2009). Stage line diagram: An
#'   age-conditional reference diagram for tracking development.
#'   \emph{Statistics in Medicine}, 28(11), 1569-1579.
#'   \doi{10.1002/sim.3567}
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
calculate_sds <- function(age, stage, type, ref = tanner::nl1997) {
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
    # tv columns are labeled by their ml threshold (T2, T3, ..., T25), which
    # are NOT 1ml apart, so "stage+1" can't be used directly as it is for
    # integer Tanner stages. Instead, map the raw ml reading onto a
    # continuous bead-index scale (bead 1 = T2, bead 2 = T3, ..., bead 11 =
    # T25) via interpolation, so a reading between two beads gets a
    # fractional index between them. low/high are then q evaluated at that
    # index and index+1 -- both continuous in the same variable, so the
    # SDS varies smoothly with ml instead of jumping at every bead
    # threshold (which happened when only "low" was made continuous while
    # "high" stayed pinned to a fixed bead).
    beadml <- tv_ml_thresholds(colnames(r)[-1])
    beadidx <- seq_along(beadml)
    idxbreaks <- c(0, beadidx, max(beadidx) + 1)
    mlbreaks <- c(0, beadml, Inf)
    idx <- approx(x = mlbreaks, y = idxbreaks, xout = stage)$y
    # na.rm = FALSE: an NA age makes q[i, ] all-NA except for the two
    # artificial boundary columns (P(TV>=0)=1, P(TV>=Inf)=0); approx()'s
    # default na.rm = TRUE would silently drop the NA points and
    # interpolate between just those two boundaries, returning a finite
    # (wrong) value instead of propagating the NA
    low <- sapply(seq_along(age), function(i) {
      approx(idxbreaks, q[i, ], xout = idx[i], na.rm = FALSE)$y
    })
    high <- sapply(seq_along(age), function(i) {
      approx(idxbreaks, q[i, ], xout = idx[i] + 1, na.rm = FALSE)$y
    })
  } else {
    # mid-P value (van Buuren & Ooms 2009, eq. 4/6): the mean of the
    # continuous latent variable underlying stage c, uniform on
    # [P(Y<c|X), P(Y<c+1|X)); converted to a Z-score via qnorm(1 - mid-P)
    low <- q[matrix(c(1:length(age), stage), ncol = 2, byrow = FALSE)]
    high <- q[matrix(c(1:length(age), stage + 1), ncol = 2, byrow = FALSE)]
  }
  z <- qnorm(1 - (low + high) / 2)
  return(z)
}

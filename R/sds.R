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

#' Raw age-conditional probability of having reached at least a pubertal stage
#'
#' Looks up \code{P(Y >= stage | age)}, the probability that the reference
#' population has reached at least \code{stage} by \code{age} ("geq" for
#' \eqn{\geq}), directly from \code{ref[[type]]} -- linearly interpolated
#' over the table's age grid, with no extrapolation past its tabulated
#' range.
#'
#' This is one of a family of four \code{prob_*} functions distinguishing
#' the different stage-probability quantities that share the name
#' "percentile" in casual use:
#' \itemize{
#'   \item \code{prob_geq_stage()}: \eqn{P(Y \geq c \mid X)}, cumulative,
#'     "at least this stage or beyond" (this function).
#'   \item \code{\link{prob_lt_stage}}: \eqn{P(Y < c \mid X)}, the
#'     complement, \code{1 - prob_geq_stage()}.
#'   \item \code{\link{prob_in_stage}}: \eqn{P(Y = c \mid X)}, the
#'     point-mass probability of currently being in exactly this stage.
#'   \item \code{\link{prob_mid}}: \eqn{(P(Y \geq c \mid X) + P(Y \geq c+1
#'     \mid X))/2}, the quantity \code{\link{calculate_sds}} converts to a
#'     Z-score via \code{qnorm(1 - prob_mid(...))} (equal to \code{1} minus
#'     the "mid-P value" \eqn{\pi_c} of van Buuren & Ooms 2009, see
#'     \code{prob_mid()}'s own documentation for the algebra).
#' }
#'
#' \code{stage = 1} always returns 1 (nobody transitions \emph{into} the
#' lowest stage; everyone starts there) and \code{stage} one past the
#' highest tabulated stage always returns 0 (nobody exceeds the highest
#' stage), matching the boundary convention \code{calculate_sds()} uses
#' internally.
#'
#' @param age Vector of ages. The length of \code{age} determines the
#'   length of the return value (see \code{Value} below).
#' @param stage Vector of integer stages, the \strong{same length as}
#'   \code{age} (one stage per age; not recycled), from 1 to one past the
#'   highest tabulated stage for \code{type} (e.g. 1-6 for \code{"gen"},
#'   whose highest tabulated stage is 5). \code{type = "tv"} is not
#'   supported (its reference columns are indexed by raw ml threshold, not
#'   integer stage; use \code{\link{calculate_sds}} directly for \code{tv}).
#' @param type Reference type: one of \code{"gen"}, \code{"phb"},
#'   \code{"bre"}, \code{"phg"} or \code{"men"}.
#' @param ref Reference data, as produced by \code{\link{nl1997}}.
#' @return A numeric vector of probabilities, the same length as \code{age}.
#'   \code{NA} where \code{age} falls outside \code{ref[[type]]}'s tabulated
#'   range.
#' @references van Buuren S, Ooms JCL (2009). Stage line diagram: An
#'   age-conditional reference diagram for tracking development.
#'   \emph{Statistics in Medicine}, 28(11), 1569-1579.
#'   \doi{10.1002/sim.3567}
#' @examples
#' # probability a boy has reached at least genital stage 3 by age 12
#' prob_geq_stage(age = 12, stage = 3, type = "gen")
#'
#' # a trajectory of ages, one stage each
#' prob_geq_stage(age = c(10, 12, 14), stage = c(2, 3, 4), type = "gen")
#' @export
prob_geq_stage <- function(age, stage, type, ref = tanner::nl1997) {
  if (identical(type, "tv")) {
    stop(
      "prob_geq_stage() does not support type = \"tv\" (its reference ",
      "columns are indexed by raw ml threshold, not integer stage); ",
      "use calculate_sds() directly for tv."
    )
  }

  r <- ref[[type]]
  m <- ncol(r)
  n <- max(length(age), length(stage))
  age <- rep_len(age, n)
  stage <- rep_len(stage, n)

  vapply(
    seq_len(n),
    function(i) {
      s <- stage[i]
      if (is.na(s)) {
        return(NA_real_)
      }
      if (s <= 1) {
        return(1)
      }
      if (s >= m + 1) {
        return(0)
      }
      approx(x = r[, 1], y = r[, s], xout = age[i])$y
    },
    numeric(1)
  )
}

#' Raw age-conditional probability of not yet having reached a pubertal stage
#'
#' Looks up \code{P(Y < stage | age)}, the complement of
#' \code{\link{prob_geq_stage}}: \code{1 - prob_geq_stage(age, stage, type,
#' ref)}. See \code{\link{prob_geq_stage}} for the full \code{prob_*}
#' family this belongs to.
#'
#' @inheritParams prob_geq_stage
#' @return A numeric vector of probabilities, the same length as \code{age}.
#'   \code{NA} where \code{age} falls outside \code{ref[[type]]}'s tabulated
#'   range.
#' @references van Buuren S, Ooms JCL (2009). Stage line diagram: An
#'   age-conditional reference diagram for tracking development.
#'   \emph{Statistics in Medicine}, 28(11), 1569-1579.
#'   \doi{10.1002/sim.3567}
#' @examples
#' # probability a boy has NOT yet reached genital stage 3 by age 12
#' prob_lt_stage(age = 12, stage = 3, type = "gen")
#' @export
prob_lt_stage <- function(age, stage, type, ref = tanner::nl1997) {
  1 - prob_geq_stage(age = age, stage = stage, type = type, ref = ref)
}

#' Raw age-conditional probability of currently being in a pubertal stage
#'
#' Looks up \code{P(Y = stage | age)}, the point-mass probability that the
#' reference population is in \emph{exactly} \code{stage} (as opposed to
#' having reached at least it) at \code{age}: \code{prob_geq_stage(age,
#' stage, ...) - prob_geq_stage(age, stage + 1, ...)}. See
#' \code{\link{prob_geq_stage}} for the full \code{prob_*} family this
#' belongs to.
#'
#' @inheritParams prob_geq_stage
#' @return A numeric vector of probabilities, the same length as \code{age}.
#'   \code{NA} where \code{age} falls outside \code{ref[[type]]}'s tabulated
#'   range.
#' @references van Buuren S, Ooms JCL (2009). Stage line diagram: An
#'   age-conditional reference diagram for tracking development.
#'   \emph{Statistics in Medicine}, 28(11), 1569-1579.
#'   \doi{10.1002/sim.3567}
#' @examples
#' # probability a boy is currently AT (exactly) genital stage 3 at age 12
#' prob_in_stage(age = 12, stage = 3, type = "gen")
#' @export
prob_in_stage <- function(age, stage, type, ref = tanner::nl1997) {
  prob_geq_stage(age = age, stage = stage, type = type, ref = ref) -
    prob_geq_stage(age = age, stage = stage + 1, type = type, ref = ref)
}

#' Mid-P value for a pubertal stage
#'
#' The exact quantity \code{\link{calculate_sds}} converts to a Z-score via
#' \code{qnorm(1 - prob_mid(...))}: the average of the two surrounding
#' \code{\link{prob_geq_stage}} values,
#' \code{(prob_geq_stage(stage) + prob_geq_stage(stage + 1)) / 2}.
#'
#' Note this is \eqn{1 - \pi_c} in the notation of van Buuren & Ooms
#' (2009), where \eqn{\pi_c = P(Y<c\mid X) + P(Y=c\mid X)/2} is their
#' "mid-P value" as ordinarily defined (the mean of the continuous latent
#' variable underlying a coarsened stage reading): algebraically,
#' \eqn{(P(Y \geq c\mid X) + P(Y \geq c+1 \mid X))/2 = 1 - \pi_c}, since
#' \eqn{P(Y \geq c \mid X) = 1 - P(Y < c \mid X)}. \code{prob_mid()} is
#' named and documented for what it actually computes -- the argument fed
#' to \code{calculate_sds()}'s \code{qnorm(1 - ...)} step -- rather than
#' for \eqn{\pi_c} itself, since that is the quantity a caller reproducing
#' \code{calculate_sds()}'s calculation from its \code{prob_*} pieces
#' actually needs.
#'
#' @inheritParams prob_geq_stage
#' @return A numeric vector, the same length as \code{age}, of
#'   \code{(prob_geq_stage(stage) + prob_geq_stage(stage + 1)) / 2}.
#'   \code{NA} where \code{age} falls outside \code{ref[[type]]}'s tabulated
#'   range.
#' @references van Buuren S, Ooms JCL (2009). Stage line diagram: An
#'   age-conditional reference diagram for tracking development.
#'   \emph{Statistics in Medicine}, 28(11), 1569-1579.
#'   \doi{10.1002/sim.3567}
#' @examples
#' # prob_mid() for genital stage 3 at age 12, and the Z-score it implies
#' m <- prob_mid(age = 12, stage = 3, type = "gen")
#' qnorm(1 - m)
#' calculate_sds(age = 12, stage = 3, type = "gen") # same value
#' @export
prob_mid <- function(age, stage, type, ref = tanner::nl1997) {
  (prob_geq_stage(age = age, stage = stage, type = type, ref = ref) +
    prob_geq_stage(age = age, stage = stage + 1, type = type, ref = ref)) / 2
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
#' \code{pi_c = P(Y<c|X) + P(Y=c|X)/2} is the mean of that latent variable
#' (see \code{\link{prob_mid}}, which computes the algebraically related
#' quantity \code{1 - pi_c = (P(Y>=c|X) + P(Y>=c+1|X))/2} that this
#' function actually uses below), and \code{Z = qnorm(1 - (P(Y>=c|X) +
#' P(Y>=c+1|X))/2)} converts it to a Z-score/SDS. This is why the SDS
#' averages the surrounding-stage percentiles rather than looking up a
#' single stage's percentile directly: the averaging is (one minus) the
#' mid-P value itself, not an ad hoc smoothing step. The same formula
#' applies to \code{tv}'s 12 Prader bead categories, treating each raw ml
#' reading as belonging to the bead-category interval it falls into (see
#' below).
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

#' Calculate the age at which a target SDS is reached for a pubertal stage
#'
#' The inverse of \code{\link{calculate_sds}}: given a target SDS (or
#' percentile) and a pubertal stage, finds the age at which the reference
#' population's mid-P value for that stage equals the target, by inverting
#' \code{calculate_sds(age, stage, type)} numerically over age.
#'
#' Solves \code{qnorm(1 - (P(Y>=stage|age) + P(Y>=stage+1|age)) / 2) == z}
#' for \code{age} via \code{\link[stats]{uniroot}}, i.e. the same mid-P
#' value method of van Buuren & Ooms (2009) used by \code{calculate_sds()},
#' run in reverse. \code{P(Y>=c|age)} increases monotonically with age for
#' every \code{type} this function supports, so the root (when it exists in
#' \code{age_range}) is unique.
#'
#' \code{stage = 1} has no defined age: \code{P(Y>=1|age) = 1} for every age
#' by definition (nobody transitions \emph{into} the lowest stage; everyone
#' starts there), so there is no age at which the reference population
#' "reaches" it and no \code{z} pins down a unique root. Callers who need an
#' anchor age for stage 1 (e.g. the youngest plausible age for a
#' pre-pubertal child) must supply one themselves; this function returns
#' \code{NA} for \code{stage = 1} rather than guessing.
#'
#' \code{type = "tv"} is not yet supported: \code{calculate_sds()} maps a
#' raw ml reading onto a continuous bead-index scale before interpolating
#' (see its source), so inverting it means solving for an ml reading (or an
#' age, holding ml fixed) on that same continuous scale rather than a
#' simple integer-stage column lookup -- a harder problem than the
#' integer-stage case handled here. Calling with \code{type = "tv"}
#' currently raises an error; see the package's issue tracker for status.
#'
#' @param z Vector of target SDS values (e.g. from \code{calculate_sds()},
#'   or \code{qnorm(p)} for a target percentile \code{p}). Recycled against
#'   \code{stage} by the usual R rules; the length of the longer of the two
#'   determines the length of the return value.
#' @param stage Vector of target integer Tanner stages (1-5 for
#'   \code{"gen"}, \code{"phb"}, \code{"bre"}, \code{"phg"}; 1-2 for
#'   \code{"men"}). \code{type = "tv"} is not supported (see Details).
#' @param type Reference type: one of \code{"gen"}, \code{"phb"},
#'   \code{"bre"}, \code{"phg"} or \code{"men"}.
#' @param ref Reference data, as produced by \code{\link{nl1997}}.
#' @param age_range Two-element vector giving the age window to search for
#'   the root. Defaults to the full tabulated range of \code{ref[[type]]}.
#'   A \code{z} whose implied percentile is not reached anywhere in this
#'   window (e.g. an extreme \code{z} for a stage that saturates within the
#'   table's age range) returns \code{NA} rather than extrapolating beyond
#'   \code{age_range}.
#' @return A numeric vector of ages, the same length as the recycled
#'   \code{z}/\code{stage}. \code{NA} where \code{stage == 1}, or where the
#'   target \code{z} has no root inside \code{age_range}.
#' @references van Buuren S, Ooms JCL (2009). Stage line diagram: An
#'   age-conditional reference diagram for tracking development.
#'   \emph{Statistics in Medicine}, 28(11), 1569-1579.
#'   \doi{10.1002/sim.3567}
#' @examples
#' # age at which the reference population reaches the median (z = 0) for
#' # genital stage 3
#' calculate_age(z = 0, stage = 3, type = "gen")
#'
#' # round-trips with calculate_sds() for a stage/age strictly inside the
#' # tabulated range
#' z <- calculate_sds(age = 12, stage = 3, type = "gen")
#' calculate_age(z = z, stage = 3, type = "gen")
#' @export
calculate_age <- function(
  z,
  stage,
  type,
  ref = tanner::nl1997,
  age_range = NULL
) {
  if (identical(type, "tv")) {
    stop(
      "calculate_age() does not yet support type = \"tv\" ",
      "(inverting the continuous bead-index interpolation used by ",
      "calculate_sds() is not implemented); see the package issue ",
      "tracker for status."
    )
  }

  r <- ref[[type]]
  if (is.null(age_range)) {
    age_range <- range(r[, 1])
  }

  n <- max(length(z), length(stage))
  z <- rep_len(z, n)
  stage <- rep_len(stage, n)

  vapply(
    seq_len(n),
    function(i) {
      s <- stage[i]
      if (is.na(s) || is.na(z[i]) || s <= 1) {
        return(NA_real_)
      }
      f <- function(age) {
        calculate_sds(age = age, stage = s, type = type, ref = ref) - z[i]
      }
      lo <- f(age_range[1])
      hi <- f(age_range[2])
      if (any(is.na(c(lo, hi))) || sign(lo) == sign(hi)) {
        return(NA_real_)
      }
      uniroot(f, age_range)$root
    },
    numeric(1)
  )
}

#' Estimate a pubertal timing shift from an observed stage and age
#'
#' Percentile-matching estimate of pubertal timing: converts an observed
#' (stage, age) reading into "the age at which the reference population
#' reaches the same probability of \emph{having attained this stage}", by
#' inverting \code{\link{prob_geq_stage}} rather than
#' \code{\link{calculate_sds}}.
#'
#' This deliberately does \strong{not} use \code{calculate_sds()}/
#' \code{\link{calculate_age}} as an inverse pair: \code{calculate_sds()}'s
#' mid-P value already reflects both the observed age and stage together,
#' so inverting it with \code{calculate_age()} on a z-score derived from
#' that \emph{same} (age, stage) pair is tautological -- it just returns the
#' original age back (up to root-finding tolerance), carrying no timing
#' information. \code{calculate_age_equivalent()} instead asks a genuinely
#' different question: given this child's probability of stage attainment
#' (\code{target_prob}, e.g. from \code{prob_geq_stage(age_obs, stage,
#' type)} or from an external SDS via \code{pnorm(z)}), at what age does the
#' \emph{reference population} reach that same probability for that stage?
#' The gap between that age and \code{age_obs} is the timing shift: a child
#' observed unusually early for their probability of attainment is running
#' ahead of the reference schedule, and vice versa.
#'
#' \code{P(Y>=stage|age)} increases monotonically with age for every
#' \code{type} this function supports, so the root (when it exists in
#' \code{age_range}) is unique. \code{stage = 1} has no defined age (see
#' \code{\link{prob_geq_stage}}) and returns \code{NA}, same as
#' \code{\link{calculate_age}}.
#'
#' @param target_prob Vector of target probabilities in (0, 1) (e.g.
#'   \code{pnorm(z)} for an SDS \code{z}, or the output of
#'   \code{\link{prob_geq_stage}}). Recycled against \code{stage} by the
#'   usual R rules; the length of the longer of the two determines the
#'   length of the return value.
#' @param stage Vector of target integer Tanner stages (1-5 for
#'   \code{"gen"}, \code{"phb"}, \code{"bre"}, \code{"phg"}; 1-2 for
#'   \code{"men"}). \code{type = "tv"} is not supported (see
#'   \code{\link{prob_geq_stage}}).
#' @param type Reference type: one of \code{"gen"}, \code{"phb"},
#'   \code{"bre"}, \code{"phg"} or \code{"men"}.
#' @param ref Reference data, as produced by \code{\link{nl1997}}.
#' @param age_range Two-element vector giving the age window to search for
#'   the root. Defaults to the full tabulated range of \code{ref[[type]]}.
#'   A \code{target_prob} not reached anywhere in this window returns
#'   \code{NA} rather than extrapolating beyond \code{age_range}.
#' @return A numeric vector of ages, the same length as the recycled
#'   \code{target_prob}/\code{stage}. \code{NA} where \code{stage == 1},
#'   or where \code{target_prob} has no root inside \code{age_range}.
#' @references van Buuren S, Ooms JCL (2009). Stage line diagram: An
#'   age-conditional reference diagram for tracking development.
#'   \emph{Statistics in Medicine}, 28(11), 1569-1579.
#'   \doi{10.1002/sim.3567}
#' @examples
#' # a boy observed at genital stage 3, age 8.91, is well ahead of the
#' # reference population's own age-of-reaching-stage-3 schedule: find that
#' # reference age via his own probability of attainment for stage 3
#' prob_obs <- prob_geq_stage(age = 8.91, stage = 3, type = "gen")
#' age_ref <- calculate_age_equivalent(prob_obs, stage = 3, type = "gen")
#' age_ref - 8.91 # positive: ahead of the reference schedule
#'
#' # the age at which 50% of the reference population has reached genital
#' # stage 3 (the classic "t50" auxology timing anchor)
#' calculate_age_equivalent(0.5, stage = 3, type = "gen")
#' @export
calculate_age_equivalent <- function(
  target_prob,
  stage,
  type,
  ref = tanner::nl1997,
  age_range = NULL
) {
  r <- ref[[type]]
  if (is.null(age_range)) {
    age_range <- range(r[, 1])
  }

  n <- max(length(target_prob), length(stage))
  target_prob <- rep_len(target_prob, n)
  stage <- rep_len(stage, n)

  vapply(
    seq_len(n),
    function(i) {
      s <- stage[i]
      if (is.na(s) || is.na(target_prob[i]) || s <= 1) {
        return(NA_real_)
      }
      f <- function(age) {
        prob_geq_stage(age = age, stage = s, type = type, ref = ref) -
          target_prob[i]
      }
      lo <- f(age_range[1])
      hi <- f(age_range[2])
      if (any(is.na(c(lo, hi))) || sign(lo) == sign(hi)) {
        return(NA_real_)
      }
      uniroot(f, age_range)$root
    },
    numeric(1)
  )
}

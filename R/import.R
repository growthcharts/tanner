# consolidated @importFrom tags for the package
#
# roxygen2 generates NAMESPACE import() directives from wherever these
# tags appear; collecting them here (rather than scattered across each
# function that happens to use them) keeps the package's full set of
# non-base dependencies visible in one place.

#' @importFrom grDevices dev.off pdf png rgb
#' @importFrom graphics abline axis box lines matlines mtext par plot points polygon text title
#' @importFrom haven read_sav
#' @importFrom stats approx qnorm runif uniroot
#' @importFrom utils dump.frames read.csv read.table write.csv write.table
NULL

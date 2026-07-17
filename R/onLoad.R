#' Directory where generated plot and data files are written
#'
#' Set on package load to \code{/tmp/plotfiles}. Used by the rApache
#' handlers \code{\link{plotter}} and \code{\link{plotterpro}} as the
#' destination directory for generated PDF, PNG, CSV and TXT files. The
#' directory itself is only created lazily, on the first actual write
#' inside \code{plotter()}/\code{plotterpro()} -- not merely by loading the
#' package -- so calling \code{library(tanner)} to use unrelated functions
#' like \code{\link{calculate_sds}} has no disk side effects. Reassign this
#' before calling \code{plotter()}/\code{plotterpro()} to change where they
#' write.
#'
#' @export
#The default
plotdumpdir <- ""

# GET, POST and FILES are injected into the global environment by rApache
# at request time; setContentType() is an rApache built-in. Neither exists
# outside that runtime, so they are declared here to satisfy R CMD check.
utils::globalVariables(c("GET", "POST", "FILES", "setContentType", "pub.data"))

#Override during load?
.onLoad <- function(...) {
  plotdumpdir <<- "/tmp/plotfiles"
}

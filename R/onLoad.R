#' Directory where generated plot and data files are written
#'
#' Set on package load to a \code{"plotfiles"} subdirectory of
#' \code{\link{tempdir}()}. Used by the rApache handlers \code{\link{plotter}}
#' and \code{\link{plotterpro}} as the destination directory for generated
#' PDF, PNG, CSV and TXT files, and by \code{\link{upload_tryCatch_pro}} as
#' the destination for uploaded data files and the \code{.RData} file it
#' hands off to \code{plotterpro}. The directory itself is only created
#' lazily, on the first actual write inside these handlers -- not merely by
#' loading the package -- so calling \code{library(tanner)} to use unrelated
#' functions like \code{\link{calculate_sds}} has no disk side effects.
#' Reassign this before calling the handlers to change where they read/write.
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
  plotdumpdir <<- file.path(tempdir(), "plotfiles")
}

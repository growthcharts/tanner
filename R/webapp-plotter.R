#PLOTTER.RHTML

#' rApache handler for the puberty plot webapp
#'
#' Reads pubertal staging data from the rApache \code{GET} request, builds
#' a puberty plot and writes it to PDF and PNG files in \code{plotdumpdir}.
#' This function is intended to be called from the rApache web frontend
#' shipped in \code{inst/webapps}, not interactively from R.
#'
#' @return Invisibly returns the generated file name stem (also written,
#'   via \code{cat()}, to the response -- under rApache, standard output
#'   \emph{is} the HTTP response body).
#' @family webapp-internals
#' @export
plotter <- function() {
  setContentType('text/html')

  # the webapp's stage/age <select> fields default to the literal
  # string "NA" (see puberty.js) for an unfilled row, not an empty
  # string; as.numeric("NA") correctly returns NA but always raises
  # "NAs introduced by coercion", which is expected here, not an error
  parse_numeric_field <- function(x) {
    suppressWarnings(as.numeric(chartr(",", ".", strsplit(as.character(x), ":")[[1]])))
  }

  gender <- as.character(GET$gender[1])
  name <- as.character(GET$name[1])
  number <- as.integer(GET$number[1])

  reflines <- as.character(GET$reflines[1])
  refVector <- as.logical(strsplit(reflines, ",")[[1]])

  id <- rep(1, number)
  sex <- rep(gender, number)
  pub.data <- "empty"

  if (gender == "M") {
    age <- parse_numeric_field(GET$age[1])
    gen <- parse_numeric_field(GET$gen[1])
    phb <- parse_numeric_field(GET$phb[1])
    # tv is the raw testicular volume in ml (Prader orchidometer or other
    # measurement); calculate_sds()/plot_stadia() interpolate it directly
    tv <- parse_numeric_field(GET$tv[1])

    bre <- rep(NA, number)
    phg <- rep(NA, number)
    men <- rep(NA, number)

    pub.data <- data.frame(id, age, gen, phb, tv, bre, phg, men, sex)
  }

  if (gender == "F") {
    age <- parse_numeric_field(GET$age[1])
    bre <- parse_numeric_field(GET$bre[1])
    phg <- parse_numeric_field(GET$phg[1])
    men <- parse_numeric_field(GET$men[1])

    gen <- rep(NA, number)
    phb <- rep(NA, number)
    tv <- rep(NA, number)

    pub.data <- data.frame(id, age, gen, phb, tv, bre, phg, men, sex)
  }

  old_opts <- options(error = dump.frames)
  on.exit(options(old_opts), add = TRUE)

  dir.create(plotdumpdir, showWarnings = FALSE, recursive = TRUE)

  randomnum <- round(runif(1, 0, 100000))
  file <- paste(plotdumpdir, "/.", name, ".", randomnum, ".pdf", sep = "")
  pdf(file = file, paper = "a4r", width = 11.67, height = 8.27)
  plot_stadia(
    data = pub.data,
    persons = 1,
    type = c(TRUE, TRUE, TRUE),
    plotline = refVector,
    title = paste("Puberty Plot", name),
    padid = FALSE
  )
  dev.off()

  # rendered at 3x pixel density (same physical size, sharper on modern/
  # retina displays); the <img> in index.html is fixed at 700x500 CSS px
  file <- paste(plotdumpdir, "/.", name, ".", randomnum, ".png", sep = "")
  png(filename = file, width = 2100, height = 1500, res = 216)
  plot_stadia(
    data = pub.data,
    persons = 1,
    type = c(TRUE, TRUE, TRUE),
    plotline = refVector,
    title = paste("Puberty Plot", name),
    padid = FALSE
  )
  dev.off()

  response <- paste("", name, randomnum, sep = ".")
  cat(response)
  invisible(response)
}

#PLOTTER.RHTML

#' rApache handler for the puberty plot webapp
#'
#' Reads pubertal staging data from the rApache \code{GET} request, builds
#' a puberty plot and writes it to PDF and PNG files in \code{plotdumpdir}.
#' This function is intended to be called from the rApache web frontend
#' shipped in \code{inst/webapps}, not interactively from R.
#'
#' @return Invisibly writes plot files and prints the generated file name
#'   stem to the response.
#' @export
#' @importFrom grDevices pdf png dev.off
#' @importFrom stats runif
#' @importFrom utils dump.frames
plotter <- function() {
  setContentType('text/html')

  gender <- as.character(GET$gender[1])
  name <- as.character(GET$name[1])
  number <- as.integer(GET$number[1])

  reflines <- as.character(GET$reflines[1])
  refVector <- as.logical(strsplit(reflines, ",")[[1]])

  id <- rep(1, number)
  sex <- rep(gender, number)
  pub.data <- "empty"

  if (gender == "M") {
    age <- as.numeric(chartr(
      ",",
      ".",
      strsplit(as.character(GET$age[1]), ":")[[1]]
    ))
    gen <- as.numeric(chartr(
      ",",
      ".",
      strsplit(as.character(GET$gen[1]), ":")[[1]]
    ))
    phb <- as.numeric(chartr(
      ",",
      ".",
      strsplit(as.character(GET$phb[1]), ":")[[1]]
    ))
    # tv is the raw testicular volume in ml (Prader orchidometer or other
    # measurement); calculateSDS()/plot_stadia() interpolate it directly
    tv <- as.numeric(chartr(
      ",",
      ".",
      strsplit(as.character(GET$tv[1]), ":")[[1]]
    ))

    bre <- rep(NA, number)
    phg <- rep(NA, number)
    men <- rep(NA, number)

    pub.data <- data.frame(id, age, gen, phb, tv, bre, phg, men, sex)
  }

  if (gender == "F") {
    age <- as.numeric(chartr(
      ",",
      ".",
      strsplit(as.character(GET$age[1]), ":")[[1]]
    ))
    bre <- as.numeric(chartr(
      ",",
      ".",
      strsplit(as.character(GET$bre[1]), ":")[[1]]
    ))
    phg <- as.numeric(chartr(
      ",",
      ".",
      strsplit(as.character(GET$phg[1]), ":")[[1]]
    ))
    men <- as.numeric(chartr(
      ",",
      ".",
      strsplit(as.character(GET$men[1]), ":")[[1]]
    ))

    gen <- rep(NA, number)
    phb <- rep(NA, number)
    tv <- rep(NA, number)

    pub.data <- data.frame(id, age, gen, phb, tv, bre, phg, men, sex)
  }

  options(error = dump.frames)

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

  cat(paste("", name, randomnum, sep = "."))
}

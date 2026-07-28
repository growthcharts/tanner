#NOTES

#' rApache handler for the professional puberty plot webapp
#'
#' Reads a saved data file (written by \code{\link{upload_tryCatch_pro}})
#' from \code{\link{plotdumpdir}}, as referenced in the rApache \code{POST}
#' request, calculates SDS values for the pubertal stages, and writes the
#' results and a puberty plot to CSV, TXT and PDF files, also in
#' \code{plotdumpdir}. This function is intended to be called from the
#' rApache web frontend shipped in \code{inst/webapps}, not interactively
#' from R.
#'
#' @return Invisibly returns the JSON response string (also written, via
#'   \code{cat()}, to the response -- under rApache, standard output
#'   \emph{is} the HTTP response body).
#' @family webapp-internals
#' @export
plotterpro <- function() {
  setContentType('text/html')
  printSuccess <- function() {
    dataFile <- as.character(POST$dataFile)

    name <- "proplot"
    #name        <- as.character(POST$name);

    dataFileDest <- file.path(plotdumpdir, dataFile)
    load(dataFileDest)

    # tv is the raw testicular volume in ml (Prader orchidometer or other
    # measurement); calculate_sds()/plot_stadia() interpolate it directly
    pub.data <- mydata

    patients <- unique(pub.data$id)

    #create output datafile

    if (sum(mydata$sex == "M") > 0) {
      mydata$SDS_gen <- round(
        calculate_sds(pub.data$age, pub.data$gen, "gen"),
        2
      )
      mydata$SDS_phb <- round(
        calculate_sds(pub.data$age, pub.data$phb, "phb"),
        2
      )
      mydata$SDS_tv <- round(calculate_sds(pub.data$age, pub.data$tv, "tv"), 2)
    }

    if (sum(mydata$sex == "F") > 0) {
      mydata$SDS_bre <- round(
        calculate_sds(pub.data$age, pub.data$bre, "bre"),
        2
      )
      mydata$SDS_phg <- round(
        calculate_sds(pub.data$age, pub.data$phg, "phg"),
        2
      )
      mydata$SDS_men <- round(
        calculate_sds(pub.data$age, pub.data$men, "men"),
        2
      )
    }

    dir.create(plotdumpdir, showWarnings = FALSE, recursive = TRUE)

    randomnum <- round(runif(1, 0, 100000))
    file <- paste(plotdumpdir, "/.", name, ".", randomnum, ".csv", sep = "")
    write.csv(mydata, file, quote = FALSE, na = " ", row.names = FALSE, eol = "\r\n")

    file <- paste(plotdumpdir, "/.", name, ".", randomnum, ".txt", sep = "")
    write.table(
      mydata,
      file,
      sep = "\t",
      quote = FALSE,
      na = " ",
      row.names = FALSE,
      eol = "\r\n"
    )

    #creating PDF
    #options(error=dump.frames);
    file <- paste(plotdumpdir, "/.", name, ".", randomnum, ".pdf", sep = "")
    pdf(file = file, paper = "a4r", width = 11.67, height = 8.27)
    plot_stadia(
      data = pub.data,
      type = c(TRUE, TRUE, TRUE),
      plotline = c(FALSE, FALSE, FALSE),
      padid = TRUE
    )
    dev.off()

    paste0(
      "{success:true, file:\"", paste("", name, randomnum, sep = "."), "\"}"
    )
  }

  printFailure <- function(e) {
    errorString <- toString(e)
    errorString <- gsub("\"", "'", errorString)
    errorString <- gsub("\n", " ", errorString)
    errorString <- paste("R catched an error!", errorString)
    sink()
    paste0("{success:false, error:\"", errorString, "\"}")
  }

  response <- tryCatch(printSuccess(), error = function(e) {
    printFailure(e)
  })
  cat(response)
  invisible(response)
}

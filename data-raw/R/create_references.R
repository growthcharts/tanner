library(tanner)

# pub.ref.1997.txt holds the original S-Plus-fitted percentiles (kept for
# provenance only; superseded below). Its testis-volume (tv) columns were
# found to contain fitting errors - see the 2008 refit's own CHECK section
# in the project history. pub.ref.1997r.txt is the corrected R refit, whose
# genital-stage columns match Table 5 of van Buuren (2014) to the last
# published digit.
pubdatafile <- file.path("data-raw/data/pub.ref.1997r.txt")

# read the pubertal references based on Dutch 1997 study (Fredriks et al, 2000)
z <- read.table(pubdatafile, header = T, sep = '\t')
z[, 2:ncol(z)] <- z[, 2:ncol(z)] / 10000
nl1997 <- list(
  gen = z[, c("gen.age", "gen.G2", "gen.G3", "gen.G4", "gen.G5")],
  phb = z[, c("gen.age", "phb.P2", "phb.P3", "phb.P4", "phb.P5")],
  tv = z[, c(
    "gen.age",
    "tv.T2",
    "tv.T3",
    "tv.T4",
    "tv.T5",
    "tv.T6",
    "tv.T8",
    "tv.T10",
    "tv.T12",
    "tv.T15",
    "tv.T20",
    "tv.T25"
  )],
  bre = z[, c("gen.age", "bre.B2", "bre.B3", "bre.B4", "bre.B5")],
  phg = z[, c("gen.age", "phg.P2", "phg.P3", "phg.P4", "phg.P5")],
  men = z[, c("gen.age", "men.yes")]
)
dimnames(nl1997$gen)[[2]] <- c("age", "G2", "G3", "G4", "G5")
dimnames(nl1997$phb)[[2]] <- c("age", "P2", "P3", "P4", "P5")
dimnames(nl1997$tv)[[2]] <- c(
  "age",
  "T2",
  "T3",
  "T4",
  "T5",
  "T6",
  "T8",
  "T10",
  "T12",
  "T15",
  "T20",
  "T25"
)
dimnames(nl1997$bre)[[2]] <- c("age", "B2", "B3", "B4", "B5")
dimnames(nl1997$phg)[[2]] <- c("age", "P2", "P3", "P4", "P5")
dimnames(nl1997$men)[[2]] <- c("age", "M2")

# calculate the stadia lines from the reference
pts <- expand.grid(nl1997$gen[, "age"], 1:5)
gen <- calculate_sds(pts[, 1], pts[, 2], type = "gen", ref = nl1997)
pts <- expand.grid(nl1997$phb[, "age"], 1:5)
phb <- calculate_sds(pts[, 1], pts[, 2], type = "phb", ref = nl1997)
# the 12 real Prader orchidometer bead volumes, in ml -- NOT 1:12, since
# calculate_sds()'s tv branch takes a raw ml reading, not a bead index
tv_beads <- c(1, 2, 3, 4, 5, 6, 8, 10, 12, 15, 20, 25)
pts <- expand.grid(nl1997$tv[, "age"], tv_beads)
tv <- calculate_sds(pts[, 1], pts[, 2], type = "tv", ref = nl1997)
pts <- expand.grid(nl1997$bre[, "age"], 1:5)
bre <- calculate_sds(pts[, 1], pts[, 2], type = "bre", ref = nl1997)
pts <- expand.grid(nl1997$phg[, "age"], 1:5)
phg <- calculate_sds(pts[, 1], pts[, 2], type = "phg", ref = nl1997)
pts <- expand.grid(nl1997$men[, "age"], 1:2)
men <- calculate_sds(pts[, 1], pts[, 2], type = "men", ref = nl1997)
nl1997_lines <- list(
  gen = matrix(
    c(nl1997$gen[, "age"], gen),
    nrow = nrow(nl1997$gen),
    ncol = 6,
    dimnames = list(NULL, c("age", "G1", "G2", "G3", "G4", "G5"))
  ),
  phb = matrix(
    c(nl1997$phb[, "age"], phb),
    nrow = nrow(nl1997$phb),
    ncol = 6,
    dimnames = list(NULL, c("age", "P1", "P2", "P3", "P4", "P5"))
  ),
  tv = matrix(
    c(nl1997$tv[, "age"], tv),
    nrow = nrow(nl1997$tv),
    ncol = 13,
    dimnames = list(
      NULL,
      c(
        "age",
        "T1",
        "T2",
        "T3",
        "T4",
        "T5",
        "T6",
        "T8",
        "T10",
        "T12",
        "T15",
        "T20",
        "T25"
      )
    )
  ),
  bre = matrix(
    c(nl1997$bre[, "age"], bre),
    nrow = nrow(nl1997$bre),
    ncol = 6,
    dimnames = list(NULL, c("age", "B1", "B2", "B3", "B4", "B5"))
  ),
  phg = matrix(
    c(nl1997$phg[, "age"], phg),
    nrow = nrow(nl1997$phg),
    ncol = 6,
    dimnames = list(NULL, c("age", "P1", "P2", "P3", "P4", "P5"))
  ),
  men = matrix(
    c(nl1997$men[, "age"], men),
    nrow = nrow(nl1997$men),
    ncol = 3,
    dimnames = list(NULL, c("age", "M1", "M2"))
  )
)

usethis::use_data(nl1997, overwrite = TRUE)
usethis::use_data(nl1997_lines, overwrite = TRUE)

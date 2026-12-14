# Data set `us_macro` from the replication files of Barnichon and Brownlees
# (2019), Harvard Dataverse doi:10.7910/DVN/8KQJBJ (version 1.2, 30 June
# 2020), licence CC0 1.0. The file `R/us_macro.tab` of the replication files
# is the R data file that the authors' demo.R loads as us_macro.RData; this
# script stores it unchanged as a data set of the package.
#
# Run from the package root:
#   Rscript data-raw/make_us_macro.R <path>/smooth_lproj

args <- commandArgs(trailingOnly = TRUE)
file <- file.path(args[1], "R", "us_macro.tab")
if (length(args) != 1 || !file.exists(file)) {
  stop("Usage: Rscript data-raw/make_us_macro.R <path to smooth_lproj>")
}

env <- new.env()
load(file, envir = env)
us_macro <- env$us_macro
stopifnot(
  is.data.frame(us_macro),
  identical(names(us_macro), c("date", "yg", "pi", "ir")),
  nrow(us_macro) == 194,
  !anyNA(us_macro)
)
rownames(us_macro) <- NULL

save(us_macro, file = "data/us_macro.rda", compress = "xz", version = 2)

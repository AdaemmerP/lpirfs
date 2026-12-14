# Reference values for the wild cluster bootstrap of lp() in panels from
# fwildclusterboot (Fischer and Roodman 2021), the R implementation of the
# algorithm of Roodman, Nielsen, MacKinnon and Webb (2019): boottest() with
# the null imposed, the classic variant ("fnw11"), equal-tailed p-values and
# confidence sets by test inversion.
#
# fwildclusterboot 0.14.3 (GPL-3) is not on CRAN and not a dependency of
# lpirfs; install it into a separate library and run from the package root:
#
#   R -e 'install.packages("fwildclusterboot", lib = "~/R/scratch-fwcb",
#         repos = c("https://s3alfisc.r-universe.dev",
#                   "https://cloud.r-project.org"))'
#   R_LIBS=~/R/scratch-fwcb Rscript data-raw/make_wild_fwcb.R
#
# The regression samples come from data-raw/make_wild_reference.R. Two
# kinds of cases:
#   - eight clusters with B = 999: both programs use all 2^8 sign vectors,
#     so p-values and confidence sets must agree exactly;
#   - 40 and 20 clusters with B = 9999 random draws: the random numbers
#     differ, so only up to simulation error.
#
# Writes tests/testthat/fixtures/wild_fwcb.rds.

suppressMessages(library(fwildclusterboot))
src <- readLines("data-raw/make_wild_reference.R")
eval(parse(text = src[1:(grep("^# Cases", src) - 1)]))

boot <- function(d, f, target, B, type, alpha, r = 0) {
  m <- lm(f, data = d)
  dqrng::dqset.seed(20261214)
  set.seed(20261214)
  b <- boottest(m, param = target, clustid = ~cluster, B = B, type = type,
                impose_null = TRUE, p_val_type = "equal-tailed",
                sign_level = alpha, conf_int = TRUE, r = r, engine = "R",
                bootstrap_type = "fnw11", tol = 1e-10, maxiter = 100)
  c(p = b$p_val, low = b$conf_int[1], high = b$conf_int[2],
    reps = length(b$t_boot), est = unname(coef(m)[target]))
}

one <- function(name, samples, target, others, fe, B, type,
                levels = c(0.68, 0.90)) {
  out <- lapply(names(samples), function(h) {
    d <- samples[[h]]
    f <- regression(d, target, others, fe)
    r <- t(vapply(levels, function(l) boot(d, f, target, B, type, 1 - l),
                  numeric(5)))
    list(h = as.integer(h), levels = levels, p0 = r[1, "p"],
         ci = unname(r[, c("low", "high")]), reps = r[1, "reps"],
         est = r[1, "est"])
  })
  message(name, " done")
  list(name = name, type = type, B = B, horizons = out)
}

units <- c(1, 2, 3, 6, 10, 12, 14, 20)
small <- sim_did[sim_did$unit %in% units, ]
cases <- list(
  did_enumerated = one(
    "did_enumerated",
    setNames(lapply(c(0, 2), function(h) did_sample(small, h, "time")), c(0, 2)),
    "treat", character(0), "time", 999, "rademacher"
  ),
  did_time = one(
    "did_time",
    setNames(lapply(c(0, 2), function(h) did_sample(sim_did, h, "time")), c(0, 2)),
    "treat", character(0), "time", 9999, "rademacher"
  ),
  panel_individual = one(
    "panel_individual",
    setNames(list(panel_sample(sim_panel, 0, "unit")), 0),
    "x", c("y_l1", "x_l1"), "unit", 9999, "webb"
  )
)
cases$did_enumerated$units <- units
cases$version <- as.character(packageVersion("fwildclusterboot"))
saveRDS(cases, "tests/testthat/fixtures/wild_fwcb.rds")

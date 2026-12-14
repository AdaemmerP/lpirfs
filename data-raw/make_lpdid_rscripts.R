# Reference values from the R example scripts of LP-DiD by Daniele Girardi
# (github.com/danielegirardi/lpdid, GPL-3), which accompany Dube, Girardi,
# Jorda and Taylor (2025, Journal of Applied Econometrics 40(7), 741-758):
#
#   LP_DiD_R_example_VW.R  variance-weighted event study and pooled
#                          estimates, fixest::feols() on the clean samples
#   LP_DiD_R_example_EW.R  equally weighted: reweighted regression and
#                          regression adjustment (marginaleffects)
#
# Both use the simulated data lpdidtestdata1.dta from the SSC archive
# (absorbing staggered treatment, 5 horizons before and after). The scripts
# are downloaded at a fixed commit and run unchanged, each in its own
# process; neither they nor the data are stored with lpirfs. They need
# haven, dplyr, fixest, marginaleffects, tsibble, slider and ggplot2, which
# lpirfs does not depend on; put them in a library on R_LIBS:
#
#   R_LIBS=<library> Rscript data-raw/make_lpdid_rscripts.R
#
# from the package root. Writes tests/testthat/fixtures/lpdid_rscripts.rds,
# a list with
#   vw       event study, variance weights: h, estimate, std.error
#   ew       event study, equal weights: h, reweighted, ra (estimates)
#   pooled   pooled estimates: weights, window, estimate, std.error (the
#            standard errors of the variance-weighted rows only)
# The standard errors of the equally weighted scripts are not stored: the
# weighted regression treats the weights as known and avg_comparisons()
# holds the treated sample fixed, while lp() uses the influence function of
# the regression adjustment, checked against did::att_gt().

commit <- "5d7809c8d818ac2ba4d1d53bf38696763a77544f"
base_url <- paste0("https://raw.githubusercontent.com/danielegirardi/lpdid/",
                   commit, "/R%20example%20files/")

run_script <- function(name, objects) {
  dir <- tempfile("lpdid")
  dir.create(dir)
  script <- file.path(dir, name)
  utils::download.file(paste0(base_url, name), script, quiet = TRUE)
  out <- file.path(dir, "objects.rds")
  code <- sprintf(
    "e <- new.env(); source(%s, local = e); saveRDS(mget(%s, envir = e), %s)",
    deparse(script), deparse(objects), deparse(out)
  )
  status <- system2(file.path(R.home("bin"), "Rscript"), c("-e", shQuote(code)),
                    stdout = FALSE, stderr = FALSE)
  if (status != 0) stop("running ", name, " failed")
  readRDS(out)
}

vw <- run_script("LP_DiD_R_example_VW.R", c("results", "pooled_results"))
ew <- run_script("LP_DiD_R_example_EW.R", c("results", "pooled_results"))

r <- vw$results
ref <- list(
  vw = data.frame(h = r$horizon, estimate = r$b_lpdid_vw,
                  std.error = r$se_lpdid_vw),
  ew = data.frame(h = ew$results$horizon, reweighted = ew$results$b_rw_lpdid,
                  ra = ew$results$b_lpdid_ra)
)
p_vw <- vw$pooled_results["VW_LP-DiD", ]
p_ew <- ew$pooled_results
ref$pooled <- data.frame(
  weights = c("variance", "variance", rep("equal", 4)),
  method = c("ols", "ols", "reweighted", "reweighted", "ra", "ra"),
  window = rep(c("post", "pre"), 3),
  estimate = c(p_vw[["Post-Coef"]], p_vw[["Pre-Coef"]],
               p_ew["RW_LP-DiD", "Post-Coef"], p_ew["RW_LP-DiD", "Pre-Coef"],
               p_ew["RW_LP-DiD_RA", "Post-Coef"],
               p_ew["RW_LP-DiD_RA", "Pre-Coef"]),
  std.error = c(p_vw[["Post-SE"]], p_vw[["Pre-SE"]], rep(NA, 4))
)
ref$commit <- commit
saveRDS(ref, "tests/testthat/fixtures/lpdid_rscripts.rds", version = 2)

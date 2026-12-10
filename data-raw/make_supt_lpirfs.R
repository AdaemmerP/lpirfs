# Sup-t critical values of lpirfs on the covariance matrices of Montiel Olea
# and Plagborg-Moller (2019, Figures 2 and 3), next to those of the authors'
# code, for the article "Replications". Their application is a structural
# VAR, which lp() does not estimate; the comparison uses their estimated
# covariance matrix of the response.
#
# Run from the package root after data-raw/make_supt_reference.R:
#
#   Rscript data-raw/make_supt_lpirfs.R
#
# Adds `lpirfs_supt` to each identification in
# tests/testthat/fixtures/supt_gertler_karadi.rds. The tests check that it
# equals the value of the current code.

pkgload::load_all(quiet = TRUE)

file <- "tests/testthat/fixtures/supt_gertler_karadi.rds"
reference <- readRDS(file)

for (id in c("iv", "recursive")) {
  r <- reference[[id]]
  # Horizons with variance zero do not belong to the family, as in the
  # authors' code.
  keep <- diag(r$sigma) > .Machine$double.eps
  R <- correlation(r$sigma[keep, keep])
  reference[[id]]$lpirfs_supt <- supt_value(R, r$level,
                                            normal_draws(supt_draws, ncol(R)))
  cat(id, ": authors", round(r$critical[["supt"]], 4), " lpirfs",
      round(reference[[id]]$lpirfs_supt, 4), "\n")
}

saveRDS(reference, file, version = 2)

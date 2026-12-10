# Tests that start a fresh R session need the installed package in the
# version under test, as under R CMD check.
skip_if_not_installed_current <- function() {
  skip_on_cran()
  skip_if_not_installed("callr")
  installed <- find.package("lpirfs", lib.loc = .libPaths(), quiet = TRUE)
  skip_if(length(installed) == 0 ||
            utils::packageDescription("lpirfs", lib.loc = dirname(installed[1]))$Version !=
            as.character(utils::packageVersion("lpirfs")) ||
            !file.exists(file.path(installed[1], "R", "lpirfs.rdb")),
          "lpirfs is not installed in this version")
}

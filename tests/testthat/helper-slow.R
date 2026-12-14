# Monte Carlo studies of coverage, bias and mean squared error. They check
# statistical properties rather than code paths, which the other tests
# reach as well, so on continuous integration they run only in the job that
# sets LPIRFS_SLOW_TESTS to "true". Locally they run with the other tests.
skip_slow <- function() {
  skip_on_cran()
  if (identical(Sys.getenv("CI"), "true") &&
      !identical(Sys.getenv("LPIRFS_SLOW_TESTS"), "true")) {
    skip("Monte Carlo study; set LPIRFS_SLOW_TESTS=true to run it on CI")
  }
}

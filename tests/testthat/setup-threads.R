# fixest::demean() runs with one thread in the tests; R CMD check allows at
# most two.
local({
  old <- options(fixest_nthreads = 1L)
  withr::defer(options(old), teardown_env())
})

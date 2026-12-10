# Estimation and inference run in the package's own core: from fixest only
# demean() partials out the fixed effects, and data handling uses base R.
# The calls are read from the functions of the loaded namespace, including
# the S7 methods and the S3 methods it registers for generics of other
# packages, so the test also runs on the installed package.

namespace_calls <- function(pkg) {
  ns <- asNamespace(pkg)
  functions_in <- function(x) {
    if (is.function(x)) {
      methods <- attr(x, "methods")
      return(c(list(x), if (is.environment(methods)) functions_in(methods)))
    }
    if (is.environment(x)) {
      return(unlist(lapply(as.list(x, all.names = TRUE), functions_in),
                    recursive = FALSE))
    }
    list()
  }
  tables <- c(lapply(loadedNamespaces(),
                     function(p) asNamespace(p)[[".__S3MethodsTable__."]]),
              list(baseenv()[[".__S3MethodsTable__."]]))
  s3 <- unlist(lapply(tables, function(t) {
    if (!is.environment(t)) return(NULL)
    Filter(function(f) is.function(f) && identical(environment(f), ns),
           as.list(t, all.names = TRUE))
  }), recursive = FALSE)

  calls <- character()
  walk <- function(e) {
    if (!is.call(e)) return()
    if (identical(e[[1]], as.name("::")) || identical(e[[1]], as.name(":::"))) {
      calls <<- c(calls, paste0(as.character(e[[2]]), "::", as.character(e[[3]])))
    }
    for (a in as.list(e)) if (!missing(a)) walk(a)
  }
  for (f in c(functions_in(ns), s3)) {
    walk(body(f))
    for (a in formals(f)) if (!missing(a)) walk(a)
  }
  unique(calls)
}

test_that("fixest is used only through demean() and dplyr not at all", {
  calls <- namespace_calls("lpirfs")
  pkgs <- sub("::.*", "", calls)
  # Guards against a walk that misses the methods.
  expect_true(all(c("fixest", "ggplot2", "S7") %in% pkgs))
  expect_identical(calls[pkgs == "fixest"], "fixest::demean")
  expect_false(any(pkgs %in% c("dplyr", "plm", "lmtest", "sandwich",
                               "foreach", "doParallel", "gridExtra")))
})

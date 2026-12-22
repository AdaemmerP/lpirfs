#' Local Projection Impulse Response Functions
#'
#' lpirfs estimates impulse responses by local projections (Jordà 2005)
#' \doi{10.1257/0002828053828518}. [lp()] covers time series and panel data,
#' observed shocks, recursive identification and instrumental variables, and
#' responses that depend on the state. [formula()][lp_equation] and
#' [model.frame()][lp_equation] return the regression behind a response. The
#' package is described in Adämmer
#' (2019) \doi{10.32614/RJ-2019-052}; please cite the paper when using the
#' package.
#'
#' `vignette("lpirfs")` gives an introduction, and
#' `vignette("migration", package = "lpirfs")` shows how to write the models
#' of lpirfs 0.2.6 with [lp()].
#'
#' @author Philipp Adämmer
#' @importFrom Rcpp evalCpp
#' @useDynLib lpirfs, .registration = TRUE
#' @name lpirfs-package
"_PACKAGE"

#' @importFrom cli cli_abort
#' @importFrom rlang caller_env %||%
NULL

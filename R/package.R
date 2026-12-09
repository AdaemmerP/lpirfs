#' Local Projection Impulse Response Functions
#'
#' lpirfs provides functions to estimate and plot linear as well as nonlinear impulse
#' responses based on local projections by Jordà (2005) <doi:10.1257/0002828053828518>.
#' The methods and the package are explained in detail in Adämmer (2019) <doi:10.32614/RJ-2019-052>.
#' Please cite the paper when using the package.
#'
#' @author Philipp Adämmer
#' @importFrom Rcpp evalCpp
#' @useDynLib lpirfs, .registration = TRUE
#' @name lpirfs-package
"_PACKAGE"

# The parallel workers of the lp_*() functions attach the package and call
# these helpers from there, so they stay exported as long as those
# functions exist.
#' @rawNamespace export(create_lags, create_lin_data, create_nl_data,
#'   create_panel_data, get_mat_chol, get_resids_ols, get_std_err,
#'   get_std_err_tsls, get_vals_lagcrit, get_vals_switching, get_var_lagcrit,
#'   newey_west, newey_west_pw, newey_west_tsls, ols_diagnost, var_one)
NULL

# The estimation core builds on these packages. One import from each keeps
# them registered in the namespace until the core calls them directly.
#' @importFrom cli cli_abort
#' @importFrom fixest demean
#' @importFrom generics tidy
#' @importFrom lifecycle deprecate_stop
#' @importFrom rlang caller_env %||%
#' @importFrom S7 new_class
#' @importFrom tidyselect eval_select
NULL

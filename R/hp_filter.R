#' Decompose a time series with the Hodrick-Prescott filter
#'
#' Splits a time series into a trend and a cyclical component with the filter
#' by Hodrick and Prescott (1997). The trend solves
#' \eqn{(I + \lambda D'D)\tau = x}, where \eqn{D} is the second-difference
#' matrix. The system is banded, so the filter runs in linear time.
#'
#' @param x A numeric vector or a one-column numeric matrix without missing
#'   values and with at least three observations.
#' @param lambda A single positive number, the smoothing parameter. There is
#'   no default because the value depends on the frequency of the data.
#'   Typical values are 1600 for quarterly data and, following Ravn and
#'   Uhlig (2002), 6.25 for annual and 129600 for monthly data.
#'
#' @return A list with two one-column matrices: `cycle`, the cyclical
#'   component, and `trend`, the trend component. `cycle + trend` equals `x`.
#'
#' @references
#' Hodrick, R.J., and Prescott, E. C. (1997). "Postwar U.S. Business Cycles: An Empirical Investigation."
#' \emph{Journal of Money, Credit and Banking}, 29(1), 1-16.
#'
#' Ravn, M.O., Uhlig, H. (2002). "On Adjusting the Hodrick-Prescott Filter for the Frequency of Observations."
#' \emph{Review of Economics and Statistics}, 84(2), 371-376.
#' @author Philipp Adämmer
#' @export
#' @examples
#' # Decompose the Federal Funds Rate (quarterly data)
#' hp <- hp_filter(interest_rules_var_data$FF, lambda = 1600)
#'
#' plot(interest_rules_var_data$FF, type = "l", col = "grey50",
#'      ylab = "Federal Funds Rate")
#' lines(hp$trend[, 1], lwd = 2)
#'
#' plot(hp$cycle[, 1], type = "l", ylab = "Cyclical component")
hp_filter <- function(x, lambda) {
  check_hp_x(x)
  check_hp_lambda(lambda)

  x <- as.numeric(x)
  trend <- hp_trend_cpp(x, lambda)

  list(cycle = matrix(x - trend, ncol = 1), trend = matrix(trend, ncol = 1))
}

check_hp_x <- function(x, call = caller_env()) {
  if (is.matrix(x) && ncol(x) != 1) {
    cli_abort(
      c("{.arg x} must be a numeric vector or a one-column matrix.",
        "x" = "It is a matrix with {ncol(x)} columns.",
        "i" = "Filter each column separately."),
      call = call
    )
  }
  if (!is.numeric(x)) {
    cli_abort(
      c("{.arg x} must be a numeric vector or a one-column matrix.",
        "x" = "It is {.obj_type_friendly {x}}."),
      call = call
    )
  }
  if (any(!is.finite(x))) {
    cli_abort(
      c("{.arg x} must not contain missing or infinite values.",
        "i" = "Remove them before filtering, e.g. with {.fn stats::na.omit}."),
      call = call
    )
  }
  if (length(x) < 3) {
    cli_abort(
      c("{.arg x} must have at least 3 observations.",
        "x" = "It has {length(x)}."),
      call = call
    )
  }
  invisible(x)
}

check_hp_lambda <- function(lambda, call = caller_env()) {
  typical <- c("i" = paste(
    "Typical values are 1600 for quarterly data and, following Ravn and",
    "Uhlig (2002), 6.25 for annual and 129600 for monthly data."
  ))
  if (missing(lambda)) {
    cli_abort(c("{.arg lambda} is missing, with no default.", typical),
              call = call)
  }
  if (!is.numeric(lambda) || length(lambda) != 1 || !is.finite(lambda) ||
      lambda <= 0) {
    cli_abort(c("{.arg lambda} must be a single positive number.", typical),
              call = call)
  }
  invisible(lambda)
}

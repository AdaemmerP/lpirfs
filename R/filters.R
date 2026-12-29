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
#' Hodrick, R. J. and Prescott, E. C. (1997). Postwar U.S. Business Cycles:
#' An Empirical Investigation. *Journal of Money, Credit and Banking* 29(1),
#' 1-16. \doi{10.2307/2953682}
#'
#' Ravn, M. O. and Uhlig, H. (2002). On Adjusting the Hodrick-Prescott Filter
#' for the Frequency of Observations. *Review of Economics and Statistics*
#' 84(2), 371-376. \doi{10.1162/003465302317411604}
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
  if (missing(lambda)) {
    abort_missing("lambda", hint_lambda(), call = call)
  }
  if (!is.numeric(lambda) || length(lambda) != 1 || !is.finite(lambda) ||
      lambda <= 0) {
    cli_abort(c("{.arg lambda} must be a single positive number.",
                hint_lambda()), call = call)
  }
  invisible(lambda)
}


# Filters for state variables ---------------------------------------------------

#' Cyclical component of the Hodrick-Prescott filter
#'
#' Returns the cyclical component of `x`, for use as a state variable in
#' [state()]. `hp_cycle()` uses the two-sided filter, which draws on future
#' values; `hp_cycle_onesided()` uses only values up to each period.
#'
#' @param x A numeric vector. Missing values at the start and the end are
#'   kept as `NA`; missing values in between are not allowed.
#' @param lambda The smoothing parameter, a positive number. There is no
#'   default because it depends on the frequency of the data.
#'
#' @details `hp_cycle_onesided()` filters the data up to each period `t` and
#'   keeps the cycle at `t`; the first two periods are `NA`.
#'
#' @return A numeric vector of the same length as `x`.
#'
#' @references
#' Hodrick, R. J. and Prescott, E. C. (1997). Postwar U.S. Business Cycles:
#' An Empirical Investigation. *Journal of Money, Credit and Banking* 29(1),
#' 1-16. \doi{10.2307/2953682}
#'
#' Ravn, M. O. and Uhlig, H. (2002). On Adjusting the Hodrick-Prescott Filter
#' for the Frequency of Observations. *Review of Economics and Statistics*
#' 84(2), 371-376. \doi{10.1162/003465302317411604}
#' @seealso [hamilton_cycle()], [hp_filter()]
#' @export
#' @examples
#' cycle <- hp_cycle(ag_data$GDP, lambda = 1600)
#' cycle_rt <- hp_cycle_onesided(ag_data$GDP, lambda = 1600)
#' plot(cycle, type = "l")
#' lines(cycle_rt, lty = 2)
#'
#' # The standardized cycle of inflation as the state variable of lp()
#' lp(
#'   interest_rules_var_data,
#'   outcome = c(GDP_gap, Infl, FF),
#'   shock = FF,
#'   lags = 4,
#'   horizons = 12,
#'   identify = recursive(),
#'   state = state(
#'     as.numeric(scale(hp_cycle(Infl, lambda = 1600))),
#'     transition = "logistic",
#'     gamma = 3
#'   )
#' )
hp_cycle <- function(x, lambda) {
  span <- check_series(x)
  check_hp_lambda(lambda)
  out <- rep(NA_real_, length(x))
  xs  <- as.numeric(x[span])
  out[span] <- xs - hp_trend_cpp(xs, lambda)
  out
}

#' @rdname hp_cycle
#' @export
hp_cycle_onesided <- function(x, lambda) {
  span <- check_series(x)
  check_hp_lambda(lambda)
  out <- rep(NA_real_, length(x))
  xs  <- as.numeric(x[span])
  for (t in seq_along(xs)[-(1:2)]) {
    trend <- hp_trend_cpp(xs[seq_len(t)], lambda)
    out[span[t]] <- xs[t] - trend[t]
  }
  out
}

#' Cyclical component of the Hamilton filter
#'
#' Returns the cyclical component of `x` after Hamilton (2018), for use as a
#' state variable in [state()]: the residual of the regression of
#' \eqn{x_{t+h}} on a constant and \eqn{x_t, \dots, x_{t-p+1}}, dated
#' \eqn{t+h}. It uses only values up to \eqn{t+h}.
#'
#' @param x A numeric vector. Missing values at the start and the end are
#'   kept as `NA`; missing values in between are not allowed.
#' @param h The horizon of the regression, a positive whole number.
#' @param p The number of lags in the regression, a positive whole number.
#'
#' @details There are no defaults for `h` and `p` because they depend on the
#'   frequency of the data. Hamilton (2018) uses `h = 2, p = 1` for annual,
#'   `h = 8, p = 4` for quarterly and `h = 24, p = 12` for monthly data. The
#'   first `h + p - 1` values of the cycle are `NA`.
#'
#' @return A numeric vector of the same length as `x`.
#'
#' @references
#' Hamilton, J. D. (2018). Why You Should Never Use the Hodrick-Prescott
#' Filter. *Review of Economics and Statistics* 100(5), 831-843.
#' \doi{10.1162/rest_a_00706}
#' @seealso [hp_cycle()]
#' @export
#' @examples
#' cycle <- hamilton_cycle(ag_data$GDP, h = 8, p = 4)
#' plot(cycle, type = "l")
hamilton_cycle <- function(x, h, p) {
  span <- check_series(x)
  if (missing(h)) abort_missing("h", hint_hamilton())
  if (missing(p)) abort_missing("p", hint_hamilton())
  h <- check_whole(h, min = 1)
  p <- check_whole(p, min = 1)

  xs <- as.numeric(x[span])
  n  <- length(xs)
  first <- p                       # first t with p values up to t
  last  <- n - h
  if (last - first + 1 <= p + 1) {
    cli_abort(c(
      "{.arg x} is too short for {.code h = {h}} and {.code p = {p}}.",
      "i" = "It needs more than {h + 2 * p} observations; it has {n}."
    ))
  }
  rows <- first:last
  X <- cbind(1, vapply(0:(p - 1), function(l) xs[rows - l], numeric(length(rows))))
  y <- xs[rows + h]
  cycle <- qr.resid(qr(X), y)

  out <- rep(NA_real_, length(x))
  out[span[rows + h]] <- cycle
  out
}

# Positions from the first to the last non-missing value; filters need the
# values in between.
check_series <- function(x, arg = rlang::caller_arg(x),
                         call = rlang::caller_env()) {
  if (!is.numeric(x) || !is.null(dim(x)) && NCOL(x) != 1) {
    cli_abort("{.arg {arg}} must be a numeric vector, not {.obj_type_friendly {x}}.",
              call = call)
  }
  ok <- which(!is.na(x))
  if (length(ok) < 3) {
    cli_abort("{.arg {arg}} must have at least 3 non-missing values.",
              call = call)
  }
  span <- ok[1]:ok[length(ok)]
  if (length(span) != length(ok)) {
    cli_abort(c(
      "{.arg {arg}} has missing values between its first and last value.",
      "i" = "Fill or remove them before filtering."
    ), call = call)
  }
  if (any(!is.finite(x[span]))) {
    cli_abort("{.arg {arg}} must not contain infinite values.", call = call)
  }
  span
}

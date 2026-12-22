# Argument checks shared by lp() and its helpers. Messages name the argument
# and say what to do.

check_whole <- function(x, min = 0, arg = rlang::caller_arg(x),
                        call = rlang::caller_env()) {
  ok <- is.numeric(x) && length(x) == 1 && is.finite(x) && x == round(x) &&
    x >= min
  if (!ok) {
    what <- if (min > 0) "a positive whole number" else "a non-negative whole number"
    if (is.numeric(x) && length(x) == 1) {
      cli_abort("{.arg {arg}} must be {what}, not {x}.", call = call)
    }
    cli_abort("{.arg {arg}} must be {what}, not {.obj_type_friendly {x}}.",
              call = call)
  }
  as.integer(x)
}

# rlang::arg_match() for a single choice. The default, with all choices, and
# a valid value need no call of rlang; every other value gets its message.
check_choice <- function(x, choices, arg = rlang::caller_arg(x),
                         call = rlang::caller_env()) {
  if (identical(x, choices)) return(choices[[1]])
  if (is.character(x) && length(x) == 1 && x %in% choices) return(x)
  rlang::arg_match(x, choices, error_arg = arg, error_call = call)
}

check_positive <- function(x, arg = rlang::caller_arg(x),
                           call = rlang::caller_env()) {
  ok <- is.numeric(x) && length(x) == 1 && is.finite(x) && x > 0
  if (!ok) {
    cli_abort("{.arg {arg}} must be a single positive number.", call = call)
  }
  as.double(x)
}

check_flag <- function(x, arg = rlang::caller_arg(x),
                       call = rlang::caller_env()) {
  if (!rlang::is_bool(x)) {
    cli_abort("{.arg {arg}} must be {.code TRUE} or {.code FALSE}.", call = call)
  }
  x
}

abort_missing <- function(arg, hint = NULL, call = rlang::caller_env()) {
  cli_abort(c("{.arg {arg}} is missing, with no default.", hint), call = call)
}

# Values that depend on the frequency of the data have no default; the
# messages list common choices instead.
hint_lags <- function() {
  c("i" = "Typical values are 2 for annual, 4 for quarterly and 12 for
           monthly data.")
}

hint_max_lags <- function() {
  c("i" = "Typical values are 4 for annual, 8 to 12 for quarterly and 12 to
           24 for monthly data.")
}

hint_lambda <- function() {
  c("i" = "Typical values are 1600 for quarterly data and, following Ravn
           and Uhlig (2002), 6.25 for annual and 129600 for monthly data.")
}

hint_hamilton <- function() {
  c("i" = "Hamilton (2018) uses {.code h = 2, p = 1} for annual,
           {.code h = 8, p = 4} for quarterly and {.code h = 24, p = 12} for
           monthly data.")
}

hint_gamma <- function() {
  c("i" = "For a standardized state variable, values between 1.5 and 5 are
           common; Auerbach and Gorodnichenko (2012) use 1.5.")
}

# The regression behind a response: as a formula in the syntax of fixest,
# shown by print() and summary(), and as a data frame.
#
# Both follow from the lag specification and the designs that the estimation
# uses. The formula is only given where fixest::feols() with it returns the
# estimates of lp() at every horizon; equation_gap() names the other cases.

#' The regression behind a response
#'
#' `print()` and `summary()` of an [lp()] result show the equation of one
#' response. `formula()` returns the equation of any response and
#' `model.frame()` the data of its regression at one horizon, so that you can
#' estimate it with other packages.
#'
#' @section Formula:
#' The formula uses the syntax of [fixest::feols()]: `f(y, 0:8)` is the
#' outcome 0 to 8 periods ahead, which gives one regression per horizon, and
#' `l(x, 1:4)` stands for lags 1 to 4. [stats::lm()] does not know these
#' operators; use `model.frame()` there. `feols()` finds leads and lags
#' through `panel.id`. A time series needs two columns for it, a constant
#' `id` and the period `t = 1, 2, ...`, as in the examples; `t` is also the
#' name of the trend with `lp_options(deterministic = "trend")`. For a time
#' variable of class `Date`, add `panel.time.step = "consecutive"`.
#'
#' The coefficient of the shock is the response to a shock of one unit,
#' before the bias correction with `estimator = "bias_corrected"`. With
#' `asymmetry(response = "conditional")`, the coefficient of the shock is the
#' response to negative shocks, and that of `pmax(shock, 0)` the difference
#' to positive shocks. The standard errors depend on the `vcov` argument of
#' `feols()`.
#'
#' There is no formula if one regression per horizon on the columns of the
#' data does not give the responses: with [state()], [diff_in_diff()],
#' `recursive(method = "jorda")`, unconditional [asymmetry()],
#' `estimator = "smooth"`, `transform = "long_diff"` or `"cumulative"`,
#' `lp_options(sample = "fixed")`, column names that need backticks, and if
#' missing values in another variable of the model shorten the sample.
#'
#' @section Data of the regression:
#' `model.frame()` returns the rows and columns of the regression at horizon
#' `h`: first the outcome, for example `GDP_h4`, then the shock, then the
#' other regressors, with lags such as `GDP_l1`. `lm(GDP_h4 ~ ., data = d)`
#' estimates it, and so does `fixest::feols(GDP_h4 ~ ..("."), data = d)`.
#' Further columns:
#'
#' * With fixed effects, the unit and the period as factors, which `lm()`
#'   turns into dummies.
#' * With [iv()], the instruments in the last columns before the factors.
#' * With [state()], each regressor once per regime, for example `x[low]`.
#' * With [asymmetry()], the positive part of the shock.
#' * With trends, `trend` and its square `trend2`, from 0 to 1.
#'
#' With `transform = "long_diff"`, the lags of the outcome are lags of its
#' first difference. With `estimator = "smooth"`, the regression is the one
#' before the smoothing. `model.frame()` is not available for
#' [diff_in_diff()] and `recursive(method = "jorda")`.
#'
#' @param x,formula The result of [lp()].
#' @param outcome,shock <[`tidy-select`][tidyselect::language]> The outcome
#'   and the shock of the response. By default the response that `print()`
#'   shows: the first outcome and the last shock.
#' @param h The horizon, a whole number.
#' @param ... Not used.
#'
#' @return `formula()` returns a formula, `model.frame()` a data frame with
#'   one row per observation. The row names are the rows of the data, or unit
#'   and period in a panel.
#' @name lp_equation
#' @examples
#' fit <- lp(
#'   interest_rules_var_data,
#'   outcome = c(GDP_gap, Infl, FF),
#'   lags = 4,
#'   horizons = 8,
#'   identify = recursive()
#' )
#' fit
#' formula(fit, outcome = Infl, shock = FF)
#'
#' # All horizons with fixest
#' d <- interest_rules_var_data
#' d$id <- 1
#' d$t <- seq_len(nrow(d))
#' fixest::feols(
#'   formula(fit, outcome = Infl, shock = FF),
#'   data = d,
#'   panel.id = ~ id + t,
#'   vcov = "hetero",
#'   nthreads = 1
#' )
#'
#' # One horizon with lm()
#' d4 <- model.frame(
#'   fit,
#'   outcome = Infl,
#'   shock = FF,
#'   h = 4
#' )
#' coef(lm(Infl_h4 ~ ., data = d4))["FF"]
#' coef(fit)["Infl:FF:h4"]
NULL

S7::`method<-`(formula, lp_result, value = function(x, outcome = NULL,
                                                    shock = NULL, ...) {
  r <- select_response(x@spec, rlang::enquo(outcome), rlang::enquo(shock))
  gap <- equation_gap(x, r$outcome, r$shock)
  if (!is.null(gap)) {
    cli_abort(c(
      "There is no formula for this response.",
      "x" = paste0("Reason: ", gap$reason, "."),
      if (gap$frame) c("i" = "Use {.fn model.frame} for the data of the
                              regression at one horizon.")
    ))
  }
  text <- paste(equation_tokens(x, r$outcome, r$shock), collapse = " ")
  stats::as.formula(text, env = globalenv())
})

S7::`method<-`(model.frame, lp_result, value = function(formula,
                                                        outcome = NULL,
                                                        shock = NULL, h,
                                                        ...) {
  sp <- formula@spec
  r <- select_response(sp, rlang::enquo(outcome), rlang::enquo(shock))
  gap <- equation_gap(formula, r$outcome, r$shock)
  if (!is.null(gap) && !gap$frame) {
    cli_abort(c(
      "{.fn model.frame} is not available for this model.",
      "x" = paste0("Reason: ", gap$reason, ".")
    ))
  }
  if (missing(h)) {
    abort_missing("h", c("i" = paste0("Choose a horizon between 0 and ",
                                      sp@horizons, ".")))
  }
  h <- check_whole(h)
  if (h > sp@horizons) {
    cli_abort("{.arg h} must be at most {sp@horizons}, the largest horizon of
               the model, not {h}.")
  }
  regression_data(sp, formula@lags, r$outcome, r$shock, h)
})

# The response that print() shows: the last shock has the most
# contemporaneous controls with recursive(), and the response of another
# variable is not fixed at h = 0.
default_response <- function(sp) {
  shock <- sp@shock
  if (length(sp@order) > 0) shock <- shock[base::order(match(shock, sp@order))]
  shock <- shock[length(shock)]
  list(outcome = c(setdiff(sp@outcome, shock), sp@outcome)[1], shock = shock)
}

select_response <- function(sp, outcome, shock, call = rlang::caller_env()) {
  out <- default_response(sp)
  pick <- function(quo, choices, arg) {
    v <- select_names(quo, choices, arg, call = call)
    if (length(v) > 1) {
      cli_abort("{.arg {arg}} must select one of {.val {choices}}, not
                 {length(v)}.", call = call)
    }
    v
  }
  if (!rlang::quo_is_null(shock)) {
    out$shock <- pick(shock, sp@shock, "shock")
  }
  if (!rlang::quo_is_null(outcome)) {
    out$outcome <- pick(outcome, sp@outcome, "outcome")
  }
  out
}

# Variables of the ordering after the shock; their values in t are not part
# of its regression (Plagborg-Moller and Wolf 2021).
ordered_after <- function(sp, shock) {
  if (identification_type(sp@identify) != "recursive_controls") {
    return(character(0))
  }
  sp@order[seq_along(sp@order) > match(shock, sp@order)]
}

# Regressors of one response, see lag_spec().
response_regressors <- function(x, outcome, shock) {
  ls <- lag_spec(x@spec, outcome, x@lags)
  ls[!(ls$lag == 0 & ls$var %in% ordered_after(x@spec, shock)), ,
     drop = FALSE]
}

# NULL if the formula gives the estimates. Otherwise the reason and whether
# model.frame() has the regression.
equation_gap <- function(x, outcome, shock) {
  sp <- x@spec
  type <- identification_type(sp@identify)
  gap <- function(reason, frame = TRUE) list(reason = reason, frame = frame)
  if (type == "did") {
    return(gap("the clean controls change with the horizon", FALSE))
  }
  if (type == "recursive_jorda") {
    return(gap("the responses combine coefficients with the shock matrix",
               FALSE))
  }
  if (S7::S7_inherits(sp@estimator, lp_smooth)) {
    return(gap("the responses are smoothed across horizons"))
  }
  if (!is.null(sp@state)) {
    return(gap("the regime weights are not a column of the data"))
  }
  if (unconditional_asymmetry(sp)) {
    return(gap("the responses average over the distribution of the shock"))
  }
  if (sp@transform != "level") {
    return(gap("the outcome combines several periods"))
  }
  if (sp@options@sample == "fixed") {
    return(gap("the sample is fixed across horizons"))
  }
  ls <- response_regressors(x, outcome, shock)
  vars <- setdiff(c(outcome, ls$var, sp@instruments, fixed_effect_names(sp)),
                  sp@shock_positive)
  if (any(make.names(vars) != vars)) {
    return(gap("some column names need backticks"))
  }
  if (!own_sample(x, outcome, shock, ls)) {
    return(gap("missing values in other variables shorten the sample"))
  }
  NULL
}

# Whether the regression of one response uses all rows on which its own
# variables are observed. Outcomes with the same regressors and the shocks of
# an ordering share their rows, so missing values of the others can remove
# further ones. If these are missing only together with the outcome or the
# shock, they cannot; otherwise the number of rows decides.
own_sample <- function(x, outcome, shock, ls) {
  sp <- x@spec
  data <- sp@data
  groups <- design_groups(sp, x@lags)
  shared <- unlist(lapply(groups, function(g) {
    if (outcome %in% g$outcomes) setdiff(g$outcomes, outcome)
  }))
  extra_missing <- function(vars, with) {
    any(vapply(vars, function(v) {
      anyNA(data[[v]]) && any(is.na(data[[v]]) & !is.na(data[[with]]))
    }, logical(1)))
  }
  if (!extra_missing(shared, outcome) &&
      !extra_missing(ordered_after(sp, shock), shock)) {
    return(TRUE)
  }
  if (!is.null(sp@panel)) return(FALSE)

  complete <- stats::complete.cases(regressor_matrix(data, ls, "none"),
                                    as.matrix(data[sp@instruments]))
  irf <- x@irf[x@irf$outcome == outcome & x@irf$shock == shock, ]
  n <- vapply(irf$h, function(h) {
    sum(complete & !is.na(shift(data[[outcome]], -h)))
  }, numeric(1))
  all(n == irf$nobs)
}

fixed_effect_names <- function(sp) {
  if (is.null(sp@panel)) return(character(0))
  switch(sp@panel@fe, individual = sp@id, time = sp@time,
         twoways = c(sp@id, sp@time), none = character(0))
}

# The equation as pieces that end in an operator, except the last, so that
# lines broken between them can be pasted into R.
equation_tokens <- function(x, outcome, shock) {
  sp <- x@spec
  ls <- response_regressors(x, outcome, shock)
  label <- function(v) {
    ifelse(v %in% sp@shock_positive, sprintf("pmax(%s, 0)", sp@shock), v)
  }
  span <- function(k, from) if (k == from) from else paste0(from, ":", k)

  now <- ls$var[ls$lag == 0]
  now <- c(intersect(shock, now), setdiff(now, shock))
  iv <- length(sp@instruments) > 0
  if (iv) now <- setdiff(now, shock)
  lagged <- unique(ls$var[ls$lag > 0])
  lags <- vapply(lagged, function(v) {
    sprintf("l(%s, %s)", label(v), span(max(ls$lag[ls$var == v]), 1))
  }, character(1), USE.NAMES = FALSE)
  terms <- c(
    switch(design_deterministic(sp),
           none = if (length(fixed_effect_names(sp)) == 0) "0"),
    label(now), lags,
    switch(design_deterministic(sp), trend = "t", trend2 = c("t", "I(t^2)"))
  )
  if (length(terms) == 0) terms <- "1"

  parts <- list(
    c(sprintf("f(%s, %s) ~", outcome, span(sp@horizons, 0)), add_plus(terms)),
    add_plus(fixed_effect_names(sp)),
    if (iv) add_plus(c(paste(shock, "~", sp@instruments[1]),
                       sp@instruments[-1]))
  )
  parts <- parts[lengths(parts) > 0]
  for (i in seq_len(length(parts) - 1)) {
    k <- length(parts[[i]])
    parts[[i]][k] <- paste(parts[[i]][k], "|")
  }
  unlist(parts)
}

add_plus <- function(terms) {
  n <- length(terms)
  if (n > 1) terms[-n] <- paste(terms[-n], "+")
  terms
}

# Longer equations are left to formula(), since a shortened one could not be
# copied.
max_equation_lines <- 4

# Lines for print() and summary(), with an empty line before an equation.
equation_lines <- function(x) {
  sp <- x@spec
  r <- default_response(sp)
  gap <- equation_gap(x, r$outcome, r$shock)
  if (!is.null(gap)) {
    return(paste0("Equation: not shown, since ", gap$reason,
                  if (gap$frame) " (see model.frame())"))
  }
  n <- length(sp@outcome) * length(sp@shock)
  title <- paste0("Equation for ", r$outcome, " and ", r$shock,
                  if (n > 1) paste(", 1 of", n))
  lines <- wrap_tokens(equation_tokens(x, r$outcome, r$shock),
                       width = getOption("width"))
  if (length(lines) > max_equation_lines) {
    return(paste0(title, ": see formula()"))
  }
  before <- c(
    if (S7::S7_inherits(sp@estimator, lp_bias_corrected))
      "before the bias correction",
    if (sp@shock_size == "sd") "for a shock of one unit"
  )
  c("", paste0(title, " (fixest syntax, see formula()):"), lines,
    if (length(before) > 0)
      paste0("  Gives the response ", paste(before, collapse = ", "), "."),
    if (!is.null(sp@asymmetry))
      paste0("  The coefficient of ", r$shock,
             " is the response to negative shocks."))
}

wrap_tokens <- function(tokens, width) {
  lines <- character(0)
  line <- paste0("  ", tokens[1])
  for (tok in tokens[-1]) {
    if (nchar(line) + 1 + nchar(tok) > width) {
      lines <- c(lines, line)
      line <- paste0("    ", tok)
    } else {
      line <- paste(line, tok)
    }
  }
  c(lines, line)
}

# Data of the regression of one response at horizon h, from the design that
# lp() estimates.
regression_data <- function(sp, p, outcome, shock, h) {
  frames <- design_frames(sp, p)
  rows <- if (sp@options@sample == "fixed") fixed_rows(sp, p, frames = frames)
  own <- vapply(frames, function(g) outcome %in% g$outcomes, logical(1))
  des <- build_designs(sp, h, p, rows = rows, frames = frames[own])[[1]]

  labels <- if (is.null(sp@state)) NULL else sp@state@labels
  cols <- setdiff(colnames(des$X), "const")
  after <- unlist(lapply(ordered_after(sp, shock), regime_cols, labels))
  first <- unlist(lapply(c(shock, sp@shock_positive), regime_cols, labels))
  cols <- c(first, setdiff(cols, c(first, after)))

  out <- data.frame(des$Y[, outcome], des$X[, cols, drop = FALSE],
                    check.names = FALSE)
  names(out)[1] <- paste0(outcome, "_h", h)
  for (z in setdiff(colnames(des$Z), colnames(des$X))) out[[z]] <- des$Z[, z]
  for (v in fixed_effect_names(sp)) {
    out[[v]] <- factor(sp@data[[v]][des$time])
  }
  rownames(out) <- if (is.null(sp@panel)) des$time else
    paste(sp@data[[sp@id]][des$time], sp@data[[sp@time]][des$time], sep = ":")
  out
}

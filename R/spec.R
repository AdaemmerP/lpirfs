# Resolve the arguments of lp() against the data: select columns, apply the
# rules for combinations of settings and check everything that needs the
# data. Checks without the data live in the helpers and class validators.

vcov_choices_ts    <- c("HC0", "HC1", "NW", "iid")
vcov_choices_panel <- c("HC0", "HC1", "NW", "iid", "cluster", "twoway", "DK")

resolve_spec <- function(data, outcome, shock, lags, controls, contemporaneous,
                         horizons, identify, state, panel, transform,
                         shock_size, vcov, level, options,
                         bands = "pointwise", estimator = "ols",
                         inference = "analytic", asymmetry = NULL,
                         call = rlang::caller_env()) {

  # Arguments without the data -------------------------------------------------

  if (!is.data.frame(data)) {
    cli_abort("{.arg data} must be a data frame, not {.obj_type_friendly {data}}.",
              call = call)
  }
  data <- as.data.frame(data)
  if (nrow(data) == 0) {
    cli_abort("{.arg data} has no rows.", call = call)
  }

  check_object(identify, lp_identification, "identify",
               "{.fn recursive}, {.fn iv} or {.fn diff_in_diff}", call)
  check_object(state, lp_state, "state", "{.fn state}", call)
  check_object(panel, lp_panel, "panel", "{.fn panel}", call)
  check_object(asymmetry, lp_asymmetry, "asymmetry", "{.fn asymmetry}", call)
  if (!S7::S7_inherits(options, lp_options_class)) {
    cli_abort("{.arg options} must be created with {.fn lp_options}.", call = call)
  }

  transform  <- check_choice(transform, c("level", "long_diff", "cumulative"),
                             "transform", call)
  shock_size <- check_choice(shock_size, c("unit", "sd"), "shock_size", call)
  bands      <- check_choice(bands, c("pointwise", "supt"), "bands", call)
  inference  <- check_choice(inference, c("analytic", "bootstrap"),
                             "inference", call)
  estimators <- c("ols", "bias_corrected", "smooth")
  if (is.character(estimator) && length(estimator) > 1 &&
      !identical(estimator, estimators)) {
    cli_abort(c(
      "{.arg estimator} must be a single value, not {length(estimator)}.",
      "i" = "Choose one of {.or {.val {estimators}}}. The bias correction
             and the smoothing are separate estimators and cannot be
             combined."
    ), call = call)
  }
  estimator  <- check_choice(estimator, estimators, "estimator", call)
  horizons   <- check_whole(horizons, call = call)
  level      <- check_level(level, call)

  type <- identification_type(identify)
  if (!is.null(asymmetry)) {
    check_asymmetry_combination(type, panel, state, estimator, inference,
                                call)
  }
  # LP-DiD has no lags in its basic specification (Dube, Girardi, Jorda and
  # Taylor 2025, eq. 4).
  if (missing(lags) && type == "did") lags <- 0L
  if (missing(lags)) {
    abort_missing("lags", c(hint_lags(),
                            "i" = "Or let {.fn select_lags} choose the number."),
                  call = call)
  }
  if (!S7::S7_inherits(lags, lp_lag_select) &&
      !S7::S7_inherits(lags, lp_lag_lengths)) {
    if (!is.numeric(lags)) {
      cli_abort(c(
        "{.arg lags} must be a number, {.fn lag_lengths} or
         {.fn select_lags}, not {.obj_type_friendly {lags}}."
      ), call = call)
    }
    lags <- lag_lengths(check_whole(lags, call = call))
  }
  # Lag length per group, NULL while select_lags() has yet to choose it.
  p_groups <- if (S7::S7_inherits(lags, lp_lag_lengths)) lag_vector(lags)

  if (type == "did") {
    check_did_args(identify, panel, state, transform, shock_size, estimator,
                   inference, p_groups, vcov, call)
    if (S7::S7_inherits(lags, lp_lag_select)) {
      cli_abort(c(
        "{.fn select_lags} is not available with {.fn diff_in_diff}.",
        "i" = "Set {.arg lags} to a number, or leave it out for none."
      ), call = call)
    }
    # The treatment never enters with lags.
    lags@shock <- 0L
    p_groups <- lag_vector(lags)
  }

  # Columns ---------------------------------------------------------------------

  if (rlang::quo_is_missing(outcome)) {
    abort_missing("outcome", c("i" = "Name one or more response variables."),
                  call = call)
  }
  outcome <- select_columns(data, outcome, "outcome", call, min = 1)
  shock   <- select_columns(data, shock, "shock", call)
  controls        <- select_columns(data, controls, "controls", call)
  contemporaneous <- select_columns(data, contemporaneous, "contemporaneous",
                                    call)

  overlap <- intersect(controls, contemporaneous)
  if (length(overlap) > 0) {
    cli::cli_inform(c(
      "i" = "{.var {overlap}} {?is/are} in both {.arg controls} and
             {.arg contemporaneous}; {?it enters/they enter} with the value in
             {.code t} and lags."
    ))
    controls <- setdiff(controls, overlap)
  }

  order <- character(0)
  instruments <- character(0)

  if (type %in% c("observed", "iv", "did")) {
    if (length(shock) == 0) {
      what <- if (type == "did") "treatment indicator" else "shock variable"
      abort_missing("shock", c("i" = paste0("Name the ", what, ".")), call = call)
    }
    if (length(shock) > 1 && type == "did") {
      cli_abort(c(
        "Estimate one treatment per call.",
        "x" = "{.arg shock} selects {length(shock)} variables: {.var {shock}}.",
        "i" = "Control for a second treatment with {.arg other_treatment} of
               {.fn diff_in_diff}."
      ), call = call)
    }
    if (length(shock) > 1) {
      if (type == "observed") {
        cli_abort(c(
          "Estimate one observed shock per call.",
          "x" = "{.arg shock} selects {length(shock)} variables: {.var {shock}}.",
          "i" = "Call {.fn lp} once per shock, or identify several shocks with
                 {.fn recursive}."
        ), call = call)
      }
      cli_abort(c(
        "{.fn iv} instruments one endogenous variable.",
        "x" = "{.arg shock} selects {length(shock)} variables: {.var {shock}}."
      ), call = call)
    }
  }

  if (type == "iv") {
    instruments <- select_columns(data, identify@instruments, "instruments",
                                  call, min = 1)
    if (any(instruments %in% c(shock, outcome))) {
      bad <- intersect(instruments, c(shock, outcome))
      cli_abort(c(
        "The instruments must differ from the shock and the outcomes.",
        "x" = "{.var {bad}} {?is/are} also selected as shock or outcome."
      ), call = call)
    }
    if (shock_size == "sd") {
      cli_abort(c(
        "{.code shock_size = \"sd\"} is not available with {.fn iv}.",
        "i" = "The response is to a unit change in the shock variable."
      ), call = call)
    }
  }

  if (startsWith(type, "recursive")) {
    order <- if (rlang::quo_is_null(identify@order)) {
      outcome
    } else {
      select_columns(data, identify@order, "order", call, min = 1)
    }
    if (length(shock) == 0) {
      shock <- order
    }
    if (!all(shock %in% order)) {
      cli_abort(c(
        "Each shock must be part of the ordering of {.fn recursive}.",
        "x" = "{.var {setdiff(shock, order)}} {?is/are} not in the ordering
               {.var {order}}."
      ), call = call)
    }
    shock <- order[order %in% shock]
    if (type == "recursive_jorda" && !all(outcome %in% order)) {
      outside <- setdiff(outcome, order)
      cli_abort(c(
        "With {.code method = \"jorda\"}, every outcome must be part of the
         ordering.",
        "x" = "{.var {outside}} {?is/are} not in the ordering.",
        "i" = "Add {cli::qty(length(outside))}{?it/them} to {.arg order} or use
               {.code method = \"controls\"}."
      ), call = call)
    }
    if (any(contemporaneous %in% order)) {
      cli_abort(c(
        "Variables in {.arg contemporaneous} are ordered before the system
         variables and cannot be part of the ordering.",
        "x" = "{.var {intersect(contemporaneous, order)}} {?is/are} in both."
      ), call = call)
    }
  }

  bad <- intersect(shock, c(controls, contemporaneous))
  if (length(bad) > 0 && !startsWith(type, "recursive")) {
    cli_abort(c(
      "The shock cannot also be a control.",
      "x" = "{.var {bad}} {?is/are} in {.arg controls} or
             {.arg contemporaneous}.",
      "i" = "Its lags enter every regression already."
    ), call = call)
  }
  if (length(bad) > 0) {
    cli_abort(c(
      "The system variables of {.fn recursive} cannot also be controls.",
      "x" = "{.var {bad}} {?is/are} in {.arg controls} or
             {.arg contemporaneous}.",
      "i" = "Their lags enter every regression already."
    ), call = call)
  }

  # The treatment of diff_in_diff() may be TRUE and FALSE instead of 1 and 0.
  if (type == "did" && is.logical(data[[shock]])) {
    data[[shock]] <- as.numeric(data[[shock]])
  }
  check_numeric_columns(data, unique(c(outcome, shock, controls,
                                       contemporaneous, order, instruments)),
                        call)

  shock_positive <- character(0)
  if (!is.null(asymmetry)) {
    check_asymmetry_shock(data[[shock]], shock, call)
    shock_positive <- positive_part_name(shock, names(data))
    data[[shock_positive]] <- pmax(data[[shock]], 0)
  }

  # Combinations ----------------------------------------------------------------

  is_panel <- !is.null(panel)
  check_recursive_lags(type, p_groups, contemporaneous, call)
  if (is_panel && startsWith(type, "recursive")) {
    cli_abort(c(
      "{.fn recursive} is not available for panels.",
      "i" = "Estimate panels with an observed shock or with {.fn iv}."
    ), call = call)
  }
  if (is_panel && S7::S7_inherits(lags, lp_lag_select)) {
    cli_abort(c(
      "{.fn select_lags} is only available for time series.",
      "i" = "Set {.arg lags} to a number."
    ), call = call)
  }
  check_estimator(estimator, type, is_panel, horizons, options, call)
  if (estimator == "bias_corrected") {
    check_bias_corrected(type, is_panel, state, p_groups, options, call)
  }
  check_bootstrap(inference, estimator, type, is_panel, state, p_groups,
                  options, call, bands = bands, identify = identify)
  if (inference == "bootstrap" && is.null(options@boot_reps)) {
    options@boot_reps <- if (is_panel) 9999L else 1000L
  }
  if (inference == "bootstrap" && !is_panel) {
    check_boot_gaps(data, type, outcome, shock, order, controls,
                    contemporaneous, call)
  }
  if (is_panel && options@deterministic != "constant") {
    cli_abort(c(
      "{.code deterministic = \"{options@deterministic}\"} is only available
       for time series.",
      "i" = "Fixed effects take the place of deterministic terms in a panel."
    ), call = call)
  }

  # Panel structure -------------------------------------------------------------

  id <- time <- character(0)
  time_index <- NULL
  sorted <- seq_len(nrow(data))
  if (is_panel) {
    id   <- select_columns(data, panel@id, "id", call, exactly = 1)
    time <- select_columns(data, panel@time, "time", call, exactly = 1)
    time_index <- panel_time_index(data[[time]], call)
    check_panel_rows(data[[id]], time_index, data[[time]], call)

    sorted <- base::order(data[[id]], time_index)
    data <- data[sorted, , drop = FALSE]
    time_index <- time_index[sorted]
    rownames(data) <- NULL

    if (type == "did") {
      identify <- resolve_did(identify, data, shock, outcome, controls,
                              contemporaneous,
                              match(data[[id]], unique(data[[id]])), call)
    }
    if (panel@fe %in% c("time", "twoways") && type %in% c("observed", "iv") &&
        is_aggregate(data[[shock]], time_index)) {
      cli_abort(c(
        "The shock {.var {shock}} is the same for all units in each period.",
        "x" = "With {.code fe = \"{panel@fe}\"} it is collinear with the time
               fixed effects.",
        "i" = "Estimate aggregate shocks with {.code fe = \"individual\"}."
      ), call = call)
    }
    if (panel@fe %in% c("individual", "twoways") &&
        type %in% c("observed", "iv") &&
        is_aggregate(data[[shock]], data[[id]])) {
      cli_abort(c(
        "The shock {.var {shock}} does not change over time within units.",
        "x" = "With {.code fe = \"{panel@fe}\"} it is collinear with the unit
               fixed effects.",
        "i" = "Use a shock that varies over time, or {.code fe = \"time\"}."
      ), call = call)
    }
  }

  # State weights ---------------------------------------------------------------

  state_weight <- NULL
  if (!is.null(state)) {
    unit <- if (is_panel) data[[id]] else NULL
    state_weight <- state_weights(state, data, unit, sorted, call)
  }

  # Long differences ------------------------------------------------------------

  # The outcome column holds the first difference, so that its lags are
  # differences, as in the long-difference local projection of Jorda and
  # Taylor (2025). The left-hand side y_{t+h} - y_{t-1} comes from the
  # levels, kept in their own columns, and needs only its two end points.
  outcome_level <- character(0)
  if (transform == "long_diff") {
    check_long_diff(type, outcome, shock, controls, contemporaneous, call)
    unit <- if (is_panel) match(data[[id]], unique(data[[id]]))
    outcome_level <- stats::setNames(
      utils::tail(make.unique(c(names(data), paste0(outcome, "_level"))),
                  length(outcome)),
      outcome
    )
    for (k in outcome) {
      data[[outcome_level[[k]]]] <- data[[k]]
      data[[k]] <- data[[k]] - shift(data[[k]], 1, unit)
    }
  }

  # Standard errors -------------------------------------------------------------

  cluster <- if (is_panel) id else character(0)
  if (!rlang::quo_is_null(options@cluster)) {
    if (!is_panel) {
      cli_abort("{.arg cluster} in {.fn lp_options} is only used for panels.",
                call = call)
    }
    cluster <- select_columns(data, options@cluster, "cluster", call,
                              exactly = 1)
  }

  smooth_bands <- if (estimator == "smooth") options@smooth_bands
  vcov <- resolve_vcov(vcov, type, p_groups, state, is_panel, options,
                       cluster, call, smooth_bands = smooth_bands,
                       horizons = horizons)
  if (inference == "bootstrap" && is_panel) {
    check_wild_vcov(vcov, panel, data, id, cluster, call)
  }

  spec <- lp_spec(
    data            = data,
    outcome         = outcome,
    shock           = shock,
    lags            = lags,
    controls        = controls,
    contemporaneous = contemporaneous,
    horizons        = horizons,
    identify        = identify,
    order           = order,
    instruments     = instruments,
    state           = state,
    state_weight    = state_weight,
    asymmetry       = asymmetry,
    shock_positive  = shock_positive,
    outcome_level   = outcome_level,
    panel           = panel,
    id              = id,
    time            = time,
    time_index      = time_index,
    transform       = transform,
    shock_size      = shock_size,
    vcov            = vcov,
    estimator       = make_estimator(estimator, options),
    level           = level,
    bands           = bands,
    inference       = inference,
    options         = options
  )

  check_regressor_names(spec, call)
  if (!is_panel) check_sample_size(spec, call)
  spec
}


# Columns ---------------------------------------------------------------------

# Columns given by their plain names, x or c(x, y). tidyselect always reads
# such names as columns of the data, so they need no evaluation. NULL for
# every other selection.
plain_columns <- function(quo, cols) {
  expr <- rlang::quo_get_expr(quo)
  if (is.call(expr) && identical(expr[[1]], quote(c)) &&
      is.null(names(expr))) {
    expr <- as.list(expr)[-1]
  } else {
    expr <- list(expr)
  }
  if (!all(vapply(expr, is.symbol, logical(1)))) return(NULL)
  out <- unique(vapply(expr, as.character, character(1)))
  if (all(out %in% cols) && !anyDuplicated(cols)) out
}

select_columns <- function(data, quo, arg, call, min = 0, exactly = NULL) {
  if (rlang::quo_is_null(quo)) {
    out <- character(0)
  } else if (length(plain <- plain_columns(quo, names(data))) > 0) {
    out <- plain
  } else {
    pos <- rlang::try_fetch(
      tidyselect::eval_select(quo, data, allow_rename = FALSE,
                              error_call = NULL),
      error = function(cnd) {
        cli_abort("Can't select the columns for {.arg {arg}}.", parent = cnd,
                  call = call)
      }
    )
    out <- names(pos)
  }
  if (!is.null(exactly) && length(out) != exactly) {
    cli_abort("{.arg {arg}} must select exactly one column, not {length(out)}.",
              call = call)
  }
  if (length(out) < min) {
    cli_abort("{.arg {arg}} must select at least one column.", call = call)
  }
  out
}

check_numeric_columns <- function(data, cols, call) {
  bad <- cols[!vapply(data[cols], is.numeric, logical(1))]
  if (length(bad) > 0) {
    cli_abort(c(
      "The selected variables must be numeric.",
      "x" = "{.var {bad}} {?is/are} not numeric."
    ), call = call)
  }
  bad <- cols[vapply(data[cols], function(x) any(is.infinite(x)), logical(1))]
  if (length(bad) > 0) {
    cli_abort(c(
      "The selected variables must be finite.",
      "x" = "{.var {bad}} {?has/have} infinite values.",
      "i" = "Infinite values come from {.code log(0)} or a division by zero,
             for example. Set them to {.code NA} to leave these rows out."
    ), call = call)
  }
}

# The estimators look up regressors by their column names: the constant and
# the trends, the lags `x_l1`, `x_l2`, ... of a variable `x`, and the
# treatment of diff_in_diff() with the changes of the other treatment. A
# column of the data with one of these names would be taken for that
# regressor, so every name must belong to one regressor.
check_regressor_names <- function(spec, call) {
  did <- identification_type(spec@identify) == "did"
  own <- if (did) "treat" else
    colnames(deterministic_terms(design_deterministic(spec), 1))
  if (!did) {
    # Only a column in t can take the name of another regressor, since the
    # lags of different variables have different names.
    now <- c(spec@shock, spec@contemporaneous, spec@order, spec@instruments)
    if (!any(now %in% own) && !any(grepl("_l[0-9]+$", now))) {
      return(invisible())
    }
  }
  lags <- spec@lags
  p <- lag_vector(if (S7::S7_inherits(lags, lp_lag_select)) lags@max else lags)
  for (k in spec@outcome) {
    regs <- if (did) did_regressor_columns(spec, k, p) else {
      ls <- lag_spec(spec, k, p)
      list2DF(list(name   = c(regressor_names(ls), spec@instruments),
                   column = c(ls$var, spec@instruments)))
    }
    regs <- unique(regs)
    name <- c(own, regs$name)
    twice <- unique(name[duplicated(name)])
    if (length(twice) == 0) next
    rename <- unique(regs$column[regs$name %in% twice])
    cli_abort(c(
      "Each regressor needs a name of its own.",
      "x" = "{.var {twice}} would stand for more than one regressor.",
      "i" = if (did) {
        "In {.fn lp}, the treatment indicator is called {.code treat}, lags
         of a variable {.code x} are called {.code x_l1}, {.code x_l2} and so
         on, and changes of the other treatment {.code d_x}, {.code d_x_l1}
         and {.code d_x_f1}."
      } else {
        "In {.fn lp}, the constant is called {.code const}, the trends are
         called {.code trend} and {.code trend2}, and lags of a variable
         {.code x} are called {.code x_l1}, {.code x_l2} and so on."
      },
      "i" = "Rename {cli::qty(length(rename))}{?the column/one of the columns}
             {.or {.var {rename}}} in {.arg data}."
    ), call = call)
  }
}

check_object <- function(x, class, arg, maker, call) {
  if (!is.null(x) && !S7::S7_inherits(x, class)) {
    cli_abort(paste0("{.arg {arg}} must be created with ", maker, "."),
              call = call)
  }
}

check_level <- function(level, call) {
  if (!is.numeric(level) || length(level) == 0 || anyNA(level) ||
      any(level <= 0 | level >= 1)) {
    cli_abort(c(
      "{.arg level} must contain confidence levels between 0 and 1.",
      "i" = "For example {.code level = c(0.68, 0.90)}."
    ), call = call)
  }
  sort(unique(as.double(level)))
}


# Panels ------------------------------------------------------------------------

# fixest also has a function panel(). If fixest is attached after lpirfs,
# `panel = panel(id, year)` calls fixest::panel(), which evaluates the
# unquoted columns outside the data. Checked before `panel` is evaluated.
check_panel_call <- function(expr, env, call) {
  if (!is.call(expr) || !identical(expr[[1]], quote(panel))) {
    return(invisible())
  }
  f <- get0("panel", envir = env, mode = "function")
  if (is.null(f) || identical(f, panel)) {
    return(invisible())
  }
  from <- environmentName(topenv(environment(f)))
  masks <- if (from %in% c("", "R_GlobalEnv")) {
    "Another function named {.fn panel} masks it."
  } else {
    paste0("{.fn ", from, "::panel} masks it.")
  }
  cli_abort(c(
    "{.code panel()} in {.arg panel} is not {.fn lpirfs::panel}.",
    "i" = masks,
    "i" = "Write {.code panel = lpirfs::panel(id, time)}."
  ), call = call)
}


# Periods on a regular calendar, so that a period missing in every unit
# still shows as a gap: whole numbers in steps of their greatest common
# difference (1 for annual data, 5 for five-year averages), dates in
# calendar months (monthly to annual data) or days (daily and weekly data),
# other numbers in steps of their smallest difference. Date-times that all
# fall on midnight stand for dates, as data frames read from a database or
# spreadsheet often hold them.
panel_time_index <- function(time, call) {
  if (anyNA(time)) {
    cli_abort("The time variable has missing values.", call = call)
  }
  if (inherits(time, "POSIXt")) {
    lt <- as.POSIXlt(time)
    if (all(lt$hour == 0 & lt$min == 0 & lt$sec == 0)) time <- as.Date(lt)
  }
  if (inherits(time, "Date")) {
    days <- sort(unique(as.numeric(time)))
    if (length(days) > 1 && min(diff(days)) >= 28) {
      lt <- as.POSIXlt(time)
      months <- lt$year * 12 + lt$mon
      if (length(unique(months)) != length(days)) abort_irregular_time(call)
      return(regular_index(months, call))
    }
    return(regular_index(as.numeric(time), call))
  }
  if (inherits(time, "POSIXt")) {
    return(regular_index(as.numeric(time), call))
  }
  if (!is.numeric(time)) {
    cli_abort(c(
      "The time variable must be numeric or a date.",
      "x" = "It is {.obj_type_friendly {time}}."
    ), call = call)
  }
  regular_index(time, call)
}

regular_index <- function(x, call) {
  u <- sort(unique(x))
  if (length(u) == 1) return(rep(1L, length(x)))
  d <- diff(u)
  if (all(u == round(u))) {
    step <- Reduce(gcd, d)
  } else {
    step <- min(d)
    k <- d / step
    if (any(abs(k - round(k)) > 1e-8)) abort_irregular_time(call)
  }
  as.integer(round((x - u[1]) / step)) + 1L
}

gcd <- function(a, b) if (b == 0) a else gcd(b, a %% b)

abort_irregular_time <- function(call) {
  cli_abort(c(
    "The time variable must have a regular frequency.",
    "x" = "The steps between its values are not whole multiples of one
           period.",
    "i" = "Use a column of whole numbers that count the periods."
  ), call = call)
}

check_panel_rows <- function(unit, time_index, time, call) {
  if (anyNA(unit)) {
    cli_abort("The unit variable has missing values.", call = call)
  }
  # One sort by unit and period shows repeated periods as steps of zero and
  # gaps as steps above one.
  code <- match(unit, unique(unit))
  o <- base::order(code, time_index)
  within <- diff(code[o]) == 0
  step <- diff(time_index[o])
  if (any(within & step == 0)) {
    dup <- duplicated(data.frame(unit, time_index))
    cli_abort(c(
      "Each unit must appear at most once per period.",
      "x" = "Unit {.val {unit[which(dup)[1]]}} has more than one row in a
             period."
    ), call = call)
  }
  # A period without any row is a gap in every unit that spans it.
  absent <- setdiff(seq_len(max(time_index)), time_index)
  if (length(absent) > 0) {
    before <- format(time[match(absent[1] - 1, time_index)])
    which_periods <- if (length(absent) == 1) {
      "No unit has a row for the period after {before}."
    } else {
      "No unit has a row for {length(absent)} periods, the first after
       {before}."
    }
    cli_abort(c(
      "The periods of each unit must be consecutive.",
      "x" = which_periods,
      "i" = "Add rows with missing values for the missing periods, or count
             the periods in a column of whole numbers."
    ), call = call)
  }
  if (any(within & step != 1)) {
    gaps <- tapply(time_index, unit, function(t) any(diff(sort(t)) != 1))
    bad <- names(gaps)[gaps]
    shown <- cli::cli_vec(bad, list("vec-trunc" = 5))
    cli_abort(c(
      "The periods of each unit must be consecutive.",
      "x" = "{cli::qty(length(bad))}Unit{?s} {.val {shown}} {?has/have} gaps.",
      "i" = "Add rows with missing values for the missing periods, or count
             the periods in a column of whole numbers."
    ), call = call)
  }
}

is_aggregate <- function(x, time_index) {
  per_period <- tapply(x, time_index, function(v) {
    v <- v[!is.na(v)]
    length(v) == 0 || all(v == v[1])
  })
  all(per_period)
}


# States ------------------------------------------------------------------------

# F_t from state(): evaluate x in the data (per unit in a panel), apply the
# transition and lag it within each unit. `sorted` maps the rows of `data`
# to the rows the user passed, in which an external vector is given. A
# column of the data has the same values per unit as over all rows, so only
# expressions need the loop over the units.
state_weights <- function(state, data, unit, sorted, call) {
  code <- if (!is.null(unit)) match(unit, unique(unit))
  expr <- rlang::quo_get_expr(state@x)
  column <- is.symbol(expr) && as.character(expr) %in% names(data)
  groups <- if (is.null(unit) || column) list(seq_len(nrow(data))) else
    split(seq_len(nrow(data)), code)

  x <- numeric(nrow(data))
  for (rows in groups) {
    value <- rlang::try_fetch(
      rlang::eval_tidy(state@x, if (length(groups) == 1) data else
        lapply(data, take_rows, rows)),
      error = function(cnd) {
        cli_abort("Can't evaluate {.arg x} of {.fn state} in the data.",
                  parent = cnd, call = call)
      }
    )
    if (!is.numeric(value) && !is.logical(value)) {
      cli_abort(c(
        "{.arg x} of {.fn state} must be numeric.",
        "x" = "It is {.obj_type_friendly {value}}."
      ), call = call)
    }
    # An external vector with one value per row of the whole data set
    if (length(value) == nrow(data) && length(rows) != nrow(data)) {
      value <- value[sorted][rows]
    }
    if (length(value) != length(rows)) {
      cli_abort(c(
        "{.arg x} of {.fn state} must have one value per row.",
        "x" = "It has {length(value)} value{?s} for {length(rows)} row{?s}."
      ), call = call)
    }
    x[rows] <- as.numeric(value)
  }

  if (state@transition == "none") {
    if (any(x < 0 | x > 1, na.rm = TRUE)) {
      cli_abort(c(
        "Without a transition, {.arg x} of {.fn state} is the weight of the
         high regime and must lie between 0 and 1.",
        "x" = "It ranges from {signif(min(x, na.rm = TRUE), 3)} to
               {signif(max(x, na.rm = TRUE), 3)}.",
        "i" = "Use {.code transition = \"logistic\"} for other variables."
      ), call = call)
    }
    w <- x
  } else {
    w <- 1 / (1 + exp(-state@gamma * x))
  }

  if (state@lag > 0) w <- shift(w, state@lag, code)
  w
}

# Rows of a column, which can be a matrix.
take_rows <- function(x, rows) {
  if (is.null(dim(x))) x[rows] else x[rows, , drop = FALSE]
}


# Asymmetry ---------------------------------------------------------------------

# The modified local projection of Goncalves, Herrera, Kilian and Pesavento
# (2021, Section 5) covers one observed shock in a time series. A shock
# estimated with recursive() would need their plug-in estimator, with iv()
# the positive part would have to be instrumented as well (Jorda and Taylor
# 2025, eq. 71), and the theory does not cover panels, states, the bias
# correction, smoothing or the VAR bootstrap, which assume a linear model.
check_asymmetry_combination <- function(type, panel, state, estimator,
                                        inference, call) {
  why <- switch(type,
    recursive_controls = ,
    recursive_jorda = c(
      "{.fn asymmetry} is not available with {.fn recursive}.",
      "i" = "Its responses are derived for an observed shock; a shock
             estimated from a VAR needs a different estimator."
    ),
    iv = c(
      "{.fn asymmetry} is not available with {.fn iv}.",
      "i" = "The positive part of the shock would need an instrument of its
             own."
    ),
    did = c(
      "{.fn asymmetry} is not available with {.fn diff_in_diff}.",
      "i" = "The treatment is binary, so it has no negative values."
    ),
    NULL
  )
  if (is.null(why) && !is.null(panel)) {
    why <- c("{.fn asymmetry} is only available for time series.",
             "i" = "Its responses are derived for a single time series.")
  }
  if (is.null(why) && !is.null(state)) {
    why <- c("{.fn asymmetry} and {.fn state} cannot be combined.",
             "i" = "Estimate the asymmetry and the state dependence in
                    separate calls.")
  }
  if (is.null(why) && estimator != "ols") {
    why <- c("{.fn asymmetry} is only available with
              {.code estimator = \"ols\"}.",
             "x" = "{.arg estimator} is {.val {estimator}}, which assumes a
                    linear model.")
  }
  if (is.null(why) && inference == "bootstrap") {
    why <- c("{.fn asymmetry} is not available with
              {.code inference = \"bootstrap\"}.",
             "i" = "The bootstrap draws from a linear VAR. Use
                    {.code inference = \"analytic\"}.")
  }
  if (!is.null(why)) cli_abort(why, call = call)
}

# The shock needs both signs, since max(x, 0) is otherwise collinear with x
# or zero. The unconditional response rests on an i.i.d. shock (Goncalves
# et al. 2021, Theorem 5.1), so a first-order autocorrelation outside
# +- 2 / sqrt(T) draws a warning.
check_asymmetry_shock <- function(x, shock, call) {
  if (!any(x > 0, na.rm = TRUE) || !any(x < 0, na.rm = TRUE)) {
    sign <- if (any(x > 0, na.rm = TRUE)) "negative" else "positive"
    cli_abort(c(
      "{.fn asymmetry} needs positive and negative values of the shock.",
      "x" = "{.var {shock}} has no {sign} values.",
      "i" = "Use a shock that is centered, such as a surprise or an
             innovation."
    ), call = call)
  }
  ok <- !is.na(x[-1]) & !is.na(x[-length(x)])
  z <- x - mean(x, na.rm = TRUE)
  rho <- sum((z[-1] * z[-length(z)])[ok]) / sum(z^2, na.rm = TRUE)
  bound <- 2 / sqrt(sum(!is.na(x)))
  if (abs(rho) > bound) {
    cli::cli_warn(c(
      "The shock {.var {shock}} looks serially correlated.",
      "x" = "Its first-order autocorrelation is {format(round(rho, 3))},
             outside +-{format(round(bound, 3))}.",
      "i" = "The responses of {.fn asymmetry} assume an i.i.d. shock; with a
             serially correlated shock they are not consistent."
    ), call = call)
  }
  invisible()
}

# Name of the column with max(shock, 0), distinct from the columns of the
# data.
positive_part_name <- function(shock, taken) {
  utils::tail(make.unique(c(taken, paste0(shock, "_positive"))), 1)
}


# Standard errors ---------------------------------------------------------------

# Default: heteroskedasticity-robust errors where lag augmentation makes them
# valid, Newey-West elsewhere, and clustering by unit in panels. With lag
# augmentation, the shock (or the instrument) net of the lags is an
# innovation, so the products with the regression residuals are serially
# uncorrelated (Montiel Olea and Plagborg-Moller 2021). This carries over to
# instruments and to cumulative responses, a sum of level projections on the
# same regressors. With states, the propagation of a shock can depend on
# future states, which makes these products correlated up to lag h - 1.
# The argument needs the lags of the shock; `p` holds the lag length per
# group, NULL with select_lags(), which chooses at least one lag for all.
default_vcov <- function(type, p, state, is_panel) {
  if (is_panel) return("cluster")
  augmented <- is.null(p) || p[["shock"]] >= 1
  if (type %in% c("observed", "recursive_controls", "iv") && augmented &&
      is.null(state)) {
    return("HC1")
  }
  "NW"
}

# Lags of other variables but none of the observed or instrumented shock.
no_shock_lags <- function(type, p) {
  !is.null(p) && type %in% c("observed", "iv") && p[["shock"]] == 0 &&
    any(p[c("outcome", "controls", "contemporaneous")] > 0)
}

resolve_vcov <- function(vcov, type, p, state, is_panel,
                         options, cluster, call, smooth_bands = NULL,
                         horizons = NULL) {
  if (identical(smooth_bands, "smooth")) {
    return(resolve_smooth_vcov(vcov, options, horizons, call))
  }
  if (is.null(vcov)) {
    vcov <- default_vcov(type, p, state, is_panel)
  } else {
    if (!is.character(vcov) || length(vcov) != 1) {
      cli_abort("{.arg vcov} must be a single string or {.code NULL}.",
                call = call)
    }
    if (!is_panel && vcov %in% c("cluster", "twoway", "DK")) {
      cli_abort(c(
        "{.code vcov = \"{vcov}\"} is only available for panels.",
        "i" = "For time series, use {.or {.val {vcov_choices_ts}}}."
      ), call = call)
    }
    choices <- if (is_panel) vcov_choices_panel else vcov_choices_ts
    vcov <- rlang::arg_match(vcov, choices, error_call = call)
    if (!is_panel && no_shock_lags(type, p) &&
        vcov %in% c("HC0", "HC1", "iid")) {
      cli::cli_warn(c(
        "{.code vcov = \"{vcov}\"} assumes serially uncorrelated scores, which
         lag augmentation provides only with the lags of the shock.",
        "i" = "With {.code lag_lengths(shock = 0)}, consider
               {.code vcov = \"NW\"}."
      ), call = call)
    }
  }

  if (!rlang::quo_is_null(options@cluster) && vcov != "cluster") {
    cli_abort(c(
      "{.arg cluster} in {.fn lp_options} is only used with
       {.code vcov = \"cluster\"}.",
      "i" = "The standard errors are {.val {vcov}}."
    ), call = call)
  }

  switch(vcov,
    HC0 = ,
    HC1     = lp_vcov_hc(type = vcov),
    iid     = lp_vcov_iid(),
    NW      = lp_vcov_nw(lag = options@nw_lag),
    DK      = lp_vcov_dk(lag = options@nw_lag),
    cluster = lp_vcov_cluster(type = "one", cluster = cluster),
    twoway  = lp_vcov_cluster(type = "twoway", cluster = cluster)
  )
}


# The smooth estimate at horizon h depends on the scores of all horizons of
# a shock date, so its standard errors need Newey-West with a bandwidth that
# covers the horizons; the default is the largest horizon, as in the Matlab
# code of Barnichon and Brownlees (2019).
resolve_smooth_vcov <- function(vcov, options, horizons, call) {
  if (!is.null(vcov) && !identical(vcov, "NW")) {
    cli_abort(c(
      "{.code smooth_bands = \"smooth\"} needs Newey-West standard errors.",
      "x" = "{.arg vcov} is {.val {vcov}}.",
      "i" = "The smooth response at each horizon combines the scores of all
             horizons of a shock date, which are serially correlated.",
      "i" = "Leave {.arg vcov} at {.code NULL} or use {.code \"NW\"}; set
             the bandwidth with {.code lp_options(nw_lag = )}."
    ), call = call)
  }
  lp_vcov_nw(lag = options@nw_lag %||% horizons)
}


# Estimators --------------------------------------------------------------------

# Unit-free smoothing parameters that cross-validation chooses from by
# default: no smoothing, eight orders of magnitude and the polynomial limit.
# At 1e4, the smooth response lies within 0.3% of the limit in the example
# of Jorda (2005) and in the application of Barnichon and Brownlees (2019).
smooth_default_lambda <- c(0, 10^seq(-4, 4, by = 0.25), Inf)

make_estimator <- function(estimator, options) {
  if (estimator == "ols") return(lp_ols())
  if (estimator == "bias_corrected") return(lp_bias_corrected())
  lp_smooth(order  = options@smooth_order,
            lambda = options@smooth_lambda %||% smooth_default_lambda,
            folds  = options@smooth_folds,
            bands  = options@smooth_bands)
}

# Combinations of estimator = "smooth" (Barnichon and Brownlees 2019). The
# smoothing works on the projection of a single coefficient per horizon, so
# the method of Jorda (2005), whose response combines the coefficients of
# the first lags, is left out; panels would need the smoothing of panel
# scores, which the authors do not cover.
check_estimator <- function(estimator, type, is_panel, horizons, options,
                            call) {
  given <- intersect(options@given, smooth_args)
  if (estimator != "smooth") {
    if (length(given) > 0) {
      cli_abort(c(
        "{.arg {given}} in {.fn lp_options} {?applies/apply} only with
         {.code estimator = \"smooth\"}.",
        "i" = "Set {.code estimator = \"smooth\"} or leave
               {cli::qty(length(given))}{?it/them} out."
      ), call = call)
    }
    return(invisible())
  }
  if (type == "recursive_jorda") {
    cli_abort(c(
      "{.code estimator = \"smooth\"} is not available with
       {.code recursive(method = \"jorda\")}.",
      "i" = "Use {.code recursive(method = \"controls\")}, whose response
             at each horizon is a single coefficient."
    ), call = call)
  }
  if (is_panel) {
    cli_abort(c(
      "{.code estimator = \"smooth\"} is only available for time series.",
      "i" = "Estimate panels with {.code estimator = \"ols\"}."
    ), call = call)
  }
  lambda <- options@smooth_lambda
  if ("smooth_folds" %in% given && length(lambda) == 1) {
    cli_abort(c(
      "{.arg smooth_folds} is only used when cross-validation chooses
       {.arg smooth_lambda}.",
      "x" = "{.arg smooth_lambda} is fixed at {lambda}.",
      "i" = "Give several values of {.arg smooth_lambda}, or leave out
             {.arg smooth_folds}."
    ), call = call)
  }
  # Horizons that are set rather than estimated (the impact response with
  # recursive()) are not smoothed.
  first <- if (startsWith(type, "recursive")) 1L else 0L
  r <- options@smooth_order
  if (horizons - first + 1L < r + 1L) {
    cli_abort(c(
      "{.code smooth_order = {r}} needs at least {r + 1} estimated
       horizons.",
      "x" = "With {.code horizons = {horizons}}, the smoothed responses have
             {max(horizons - first + 1L, 0L)}.",
      "i" = "Any {r} horizons lie on a polynomial of degree {r - 1}, so the
             penalty would not change the estimates. Increase
             {.arg horizons} or reduce {.arg smooth_order}."
    ), call = call)
  }
}


# Lag lengths with recursive(). The variables of the ordering share one lag
# length: the Cholesky interpretation and the equivalence of local
# projections and VARs (Plagborg-Moller and Wolf 2021) rest on it. The
# regressions of Jorda (2005) are dated one period after the shock, so a
# contemporaneous control would enter after the shock it should precede.
check_recursive_lags <- function(type, p, contemporaneous, call) {
  if (type == "recursive_jorda" && length(contemporaneous) > 0) {
    cli_abort(c(
      "{.arg contemporaneous} is not available with
       {.code recursive(method = \"jorda\")}.",
      "i" = "The regressions of Jord\u00e0 (2005) are dated one period after the
             shock, so the contemporaneous controls would enter after it.",
      "i" = "Use {.code recursive(method = \"controls\")}, or name the
             variables in {.arg controls}."
    ), call = call)
  }
  if (is.null(p) || !startsWith(type, "recursive")) return(invisible())
  differ <- c("shock", "outcome")[p[c("shock", "outcome")] != p[["default"]]]
  if (length(differ) > 0) {
    cli_abort(c(
      "With {.fn recursive}, all variables of the ordering share the default
       number of lags.",
      "x" = "{.code {differ}} {?differs/differ} from the default
             {p[['default']]} in {.fn lag_lengths}.",
      "i" = "The Cholesky interpretation rests on a common lag length. Set
             the lags with the first argument of {.fn lag_lengths}; only
             {.arg controls} and {.arg contemporaneous} may differ."
    ), call = call)
  }
  if (type == "recursive_jorda" && p[["default"]] == 0) {
    cli_abort(c(
      "{.code method = \"jorda\"} needs at least one lag.",
      "i" = "The shock matrix comes from a VAR, which needs lags."
    ), call = call)
  }
}

# "4", or "4 (shock 0, controls 1)" with the groups whose length differs
# from the default.
lag_label <- function(p) {
  p <- lag_vector(p)
  differ <- p[-1] != p[["default"]]
  if (!any(differ)) return(as.character(p[["default"]]))
  paste0(p[["default"]], " (",
         paste(names(p)[-1][differ], p[-1][differ], collapse = ", "), ")")
}

# Combinations of estimator = "bias_corrected". Herbst and Johannsen (2024)
# derive the correction for an observed shock and controls that capture the
# information up to t - 1 (their Assumptions 1 and 2), around a constant;
# the code of Montiel Olea, Plagborg-Moller, Qian and Wolf (2026) carries
# it over to recursive identification with controls. The response with the
# method of Jorda (2005) is not a single coefficient, and instruments,
# states and panels are not covered by the derivation.
check_bias_corrected <- function(type, is_panel, state, p, options, call) {
  name <- "{.code estimator = \"bias_corrected\"}"
  if (is_panel) {
    cli_abort(c(
      paste(name, "is only available for time series."),
      "i" = "Estimate panels with {.code estimator = \"ols\"}."
    ), call = call)
  }
  if (type == "recursive_jorda") {
    cli_abort(c(
      paste(name, "is not available with
                   {.code recursive(method = \"jorda\")}."),
      "i" = "Use {.code recursive(method = \"controls\")}, whose response
             at each horizon is a single coefficient."
    ), call = call)
  }
  if (type == "iv") {
    cli_abort(c(
      paste(name, "is not available with {.fn iv}."),
      "i" = "The correction of Herbst and Johannsen (2024) is derived for an
             observed shock. Use {.code estimator = \"ols\"}."
    ), call = call)
  }
  if (!is.null(state)) {
    cli_abort(c(
      paste(name, "is not available with {.fn state}."),
      "i" = "The correction of Herbst and Johannsen (2024) is derived for
             linear responses. Use {.code estimator = \"ols\"}."
    ), call = call)
  }
  if (!is.null(p) && all(p == 0)) {
    cli_abort(c(
      paste(name, "needs {.code lags} of at least 1."),
      "x" = "{.arg lags} is 0.",
      "i" = "The correction assumes controls that capture the information up
             to t - 1 (Herbst and Johannsen 2024, Assumption 2)."
    ), call = call)
  }
  if (options@deterministic != "constant") {
    cli_abort(c(
      paste(name, "needs {.code deterministic = \"constant\"}."),
      "x" = "{.arg deterministic} is {.val {options@deterministic}}.",
      "i" = "The correction assumes stationary controls around a constant
             (Herbst and Johannsen 2024, Assumption 1)."
    ), call = call)
  }
}


# Combinations of inference = "bootstrap". The bootstrap simulates a linear
# VAR in the variables of each equation with a constant and lags: it covers
# an observed shock and recursive identification with OLS or the bias
# correction. Instruments, states, panels and smooth local projections
# need other resampling schemes. The VAR has the same lags of all its
# variables, so it reproduces only designs with equal lag lengths.
check_bootstrap <- function(inference, estimator, type, is_panel, state,
                            p, options, call, bands = "pointwise",
                            identify = NULL) {
  if (inference != "bootstrap") {
    given <- intersect(options@given, boot_args)
    if (length(given) > 0) {
      cli_abort(c(
        "{.arg {given}} in {.fn lp_options} {?applies/apply} only with
         {.code inference = \"bootstrap\"}.",
        "i" = "Set {.code inference = \"bootstrap\"} or leave
               {cli::qty(length(given))}{?it/them} out."
      ), call = call)
    }
    return(invisible())
  }
  name <- "{.code inference = \"bootstrap\"}"
  if (is_panel) return(check_wild(type, state, bands, identify, call))
  if ("boot_weights" %in% options@given) {
    cli_abort(c(
      "{.arg boot_weights} in {.fn lp_options} applies only to the wild
       cluster bootstrap for panels.",
      "i" = "The bootstrap for time series draws whole residual vectors;
             leave out {.arg boot_weights}."
    ), call = call)
  }
  if (type == "iv") {
    cli_abort(c(
      paste(name, "is not available with {.fn iv}."),
      "i" = "The bootstrap simulates a VAR, which does not cover
             instruments. Use {.code inference = \"analytic\"}."
    ), call = call)
  }
  if (!is.null(state)) {
    cli_abort(c(
      paste(name, "is not available with {.fn state}."),
      "i" = "The bootstrap simulates a linear VAR, whose responses do not
             depend on the state. Use {.code inference = \"analytic\"}."
    ), call = call)
  }
  if (estimator == "smooth") {
    cli_abort(c(
      paste(name, "is not available with {.code estimator = \"smooth\"}."),
      "i" = "Use {.code estimator = \"ols\"} or
             {.code estimator = \"bias_corrected\"}."
    ), call = call)
  }
  if (!is.null(p) && all(p == 0)) {
    cli_abort(c(
      paste(name, "needs {.code lags} of at least 1."),
      "x" = "{.arg lags} is 0.",
      "i" = "The bootstrap simulates a VAR, which needs lags."
    ), call = call)
  }
  if (!is.null(p) && any(p != p[["default"]])) {
    cli_abort(c(
      paste(name, "needs the same number of lags for all variables."),
      "x" = "{.arg lags} is {lag_label(p)}.",
      "i" = "The bootstrap simulates a VAR with the same lags of all its
             variables. Use a single number for {.arg lags}, or
             {.code inference = \"analytic\"}."
    ), call = call)
  }
  if (options@deterministic != "constant") {
    cli_abort(c(
      paste(name, "needs {.code deterministic = \"constant\"}."),
      "x" = "{.arg deterministic} is {.val {options@deterministic}}.",
      "i" = "The VAR of the bootstrap has a constant and no trends."
    ), call = call)
  }
}

# Combinations of the wild cluster bootstrap for panels. It resamples the
# residuals of an OLS regression for one coefficient: an observed shock or
# the treatment of diff_in_diff() with variance weights. Instruments need a
# bootstrap that also resamples the first stage (Davidson and MacKinnon
# 2010), and the regression adjustment of equal weights leaves the treated
# units without residuals. Its bands invert a test for each response; no
# published method inverts a joint test into simultaneous bands.
check_wild <- function(type, state, bands, identify, call) {
  name <- "{.code inference = \"bootstrap\"}"
  if (type == "iv") {
    cli_abort(c(
      paste(name, "is not available with {.fn iv} in panels."),
      "i" = "The wild cluster bootstrap covers OLS; instruments need a
             bootstrap that also resamples the first stage. Use
             {.code inference = \"analytic\"}."
    ), call = call)
  }
  if (!is.null(state)) {
    cli_abort(c(
      paste(name, "is not available with {.fn state} in panels."),
      "i" = "Use {.code inference = \"analytic\"}."
    ), call = call)
  }
  if (type == "did" && identify@weights == "equal") {
    cli_abort(c(
      paste(name, "needs {.code weights = \"variance\"} in
            {.fn diff_in_diff}."),
      "x" = "{.arg weights} is {.val equal}.",
      "i" = "The equally weighted effect compares each treated unit with
             its own prediction, so the treated units have no residuals for
             the wild cluster bootstrap to resample.",
      "i" = "Use {.code weights = \"variance\"}, or
             {.code inference = \"analytic\"}."
    ), call = call)
  }
  if (bands == "supt") {
    cli_abort(c(
      "{.code bands = \"supt\"} is not available with the wild cluster
       bootstrap.",
      "i" = "Its bands invert a bootstrap test for each response separately.
             Use {.code bands = \"pointwise\"}, or
             {.code inference = \"analytic\"} for sup-t bands."
    ), call = call)
  }
  invisible()
}

# The wild cluster bootstrap draws one weight per cluster of one-way
# clustered standard errors. With two-way fixed effects, the unit effects
# must lie within the clusters, so that they drop out of the bootstrap
# scores (Roodman et al. 2019, Appendix A.1).
check_wild_vcov <- function(vcov, panel, data, id, cluster, call) {
  if (!S7::S7_inherits(vcov, lp_vcov_cluster) || vcov@type != "one") {
    cli_abort(c(
      "{.code inference = \"bootstrap\"} needs clustered standard errors in
       panels.",
      "x" = "{.arg vcov} is {.val {vcov_name(vcov)}}.",
      "i" = "The wild cluster bootstrap draws one weight per cluster. Leave
             {.arg vcov} at {.code NULL} or use {.code \"cluster\"}."
    ), call = call)
  }
  if (panel@fe == "twoways" && !is_nested(data[[id]], data[[cluster]])) {
    cli_abort(c(
      "{.code inference = \"bootstrap\"} with {.code fe = \"twoways\"} needs
       clusters that contain whole units.",
      "x" = "Some units of {.var {id}} lie in several clusters of
             {.var {cluster}}.",
      "i" = "Cluster by unit or by a variable that groups units, or use
             {.code fe = \"time\"}."
    ), call = call)
  }
  invisible()
}

# The VAR of the bootstrap is simulated without gaps. Missing values before
# the first and after the last complete row of its variables only shorten
# the sample.
check_boot_gaps <- function(data, type, outcome, shock, order, controls,
                            contemporaneous, call) {
  for (k in outcome) {
    vars <- boot_variables(type, k, shock, order, controls, contemporaneous)
    complete <- stats::complete.cases(data[vars])
    rows <- which(complete)
    if (length(rows) == 0) next
    inside <- rows[1]:rows[length(rows)]
    gap <- inside[!complete[inside]]
    if (length(gap) > 0) {
      bad <- vars[vapply(vars, function(v) anyNA(data[[v]][inside]),
                         logical(1))]
      cli_abort(c(
        paste("{.code inference = \"bootstrap\"} needs data without gaps."),
        "x" = "{.var {bad}} {?has/have} missing values between the first and
               the last complete row (row {gap[1]}).",
        "i" = "Fill the gaps or shorten the sample. Missing values at the
               start or the end are fine."
      ), call = call)
    }
  }
}


# Sample size -------------------------------------------------------------------

# The regression at the largest horizon needs more observations than
# regressors. Missing values can reduce the sample further; the designs
# check that again.
check_sample_size <- function(spec, call) {
  p <- if (S7::S7_inherits(spec@lags, lp_lag_select)) {
    spec@lags@max
  } else {
    lag_vector(spec@lags)
  }
  H <- spec@horizons
  lead <- if (identification_type(spec@identify) == "recursive_jorda") max(H - 1, 0) else H
  n_obs <- nrow(spec@data) - max(p) - lead
  regimes <- if (is.null(spec@state)) 1 else 2
  m <- max(vapply(spec@outcome, function(k) {
    regimes * nrow(lag_spec(spec, k, p))
  }, numeric(1)) + deterministic_count(spec@options@deterministic))

  if (n_obs <= m) {
    cli_abort(c(
      "Too few observations for {.code horizons = {H}}.",
      "x" = "The regression at the largest horizon has at most {max(n_obs, 0)}
             observation{?s} for {m} regressors.",
      "i" = "Reduce {.arg horizons} or {.arg lags}."
    ), call = call)
  }
}


# With transform = "long_diff", the outcome is replaced by its first
# difference, so it must not enter the regressions in any other role.
check_long_diff <- function(type, outcome, shock, controls, contemporaneous,
                            call) {
  if (startsWith(type, "recursive")) {
    cli_abort(c(
      "{.code transform = \"long_diff\"} is not available with
       {.fn recursive}.",
      "i" = "The outcomes are part of the ordering, whose lags enter in
             levels. {.code transform = \"level\"} estimates the same response
             with lags in levels."
    ), call = call)
  }
  both <- intersect(outcome, c(shock, controls, contemporaneous))
  if (length(both) > 0) {
    cli_abort(c(
      "With {.code transform = \"long_diff\"}, an outcome cannot also be the
       shock or a control.",
      "x" = "{.var {both}} {?is/are} also selected as shock or control.",
      "i" = "The outcome enters with lags of its first difference. Use
             {.code transform = \"level\"} for lags in levels."
    ), call = call)
  }
}

# The functions of lpirfs 0.2.x stop with an error instead of estimating,
# so that an old script cannot silently give different numbers. The error
# shows an lp() call for the same kind of model; the same calls are the
# examples of the help page and are run by the tests. The calls are written
# with one argument per line for the help page and put on one line in the
# message, where cli wraps them to the width of the console.

removed_functions <- list(
  lp_lin = list(
    code = 'lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  lags = 4,
  horizons = 12,
  identify = recursive(method = "jorda")
)'
  ),
  lp_lin_iv = list(
    code = 'lp(
  ag_data,
  outcome = c(Gov, Tax, GDP),
  shock = Gov_shock_mean,
  lags = 4,
  horizons = 20
)',
    note = "For two-stage least squares, give the endogenous variable as
            `shock` and the instruments in `identify = iv()`."
  ),
  lp_nl = list(
    code = 'lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  lags = 4,
  horizons = 12,
  identify = recursive(method = "jorda"),
  state = state(
    as.numeric(scale(hp_cycle(Infl, lambda = 1600))),
    transition = "logistic",
    gamma = 3
  )
)'
  ),
  lp_nl_iv = list(
    code = 'lp(
  ag_data[-(1:6), ],
  outcome = c(Gov, Tax, GDP),
  shock = Gov_shock_mean,
  lags = 4,
  controls = GDP_MA,
  horizons = 20,
  state = state(
    GDP_MA - 0.8,
    transition = "logistic",
    gamma = 3
  )
)'
  ),
  lp_lin_panel = list(
    code = 'lp(
  sim_panel,
  outcome = y,
  shock = x,
  lags = 2,
  panel = panel(id, year),
  vcov = "DK"
)'
  ),
  lp_nl_panel = list(
    code = 'lp(
  sim_panel,
  outcome = y,
  shock = x,
  lags = 2,
  panel = panel(id, year),
  state = state(
    w,
    transition = "logistic",
    gamma = 3
  ),
  vcov = "DK"
)'
  ),
  plot_lin = list(
    with = "autoplot()",
    code = c(
      'fit <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  lags = 4,
  horizons = 12,
  identify = recursive(method = "jorda")
)',
      "autoplot(fit, outcome = GDP_gap, shock = FF)"
    ),
    note = "`autoplot()` draws all responses in one figure; `outcome` and
            `shock` select the panels."
  ),
  plot_nl = list(
    with = "autoplot()",
    code = c(
      'fit <- lp(
  ag_data[-(1:6), ],
  outcome = c(Gov, Tax, GDP),
  shock = Gov_shock_mean,
  lags = 4,
  controls = GDP_MA,
  horizons = 20,
  state = state(
    GDP_MA - 0.8,
    transition = "logistic",
    gamma = 3
  )
)',
      "autoplot(fit, outcome = GDP)"
    ),
    note = "`autoplot()` draws both regimes in one figure; `outcome`,
            `shock` and `state` select what is shown."
  )
)

migration_url <- "https://adaemmerp.github.io/lpirfs/articles/migration.html"

# A call written over several lines, as one line.
one_line <- function(code) {
  code <- gsub("\\s+", " ", code)
  code <- gsub("( ", "(", code, fixed = TRUE)
  gsub(" )", ")", code, fixed = TRUE)
}

stop_removed <- function(fun) {
  info <- removed_functions[[fun]]
  with <- info$with %||% "lp()"
  code <- one_line(info$code)
  note <- if (is.null(info$note)) NULL else c(i = gsub("\\s+", " ", info$note))
  lifecycle::deprecate_stop(
    "1.0.0", paste0(fun, "()"),
    details = c(
      i = paste0("Please use `", with, "` instead, for example:"),
      stats::setNames(code, rep(" ", length(code))),
      note,
      i = paste0("Migration guide: <", migration_url, ">"),
      i = "To keep using the functions of earlier versions, install lpirfs 0.2.6:",
      " " = 'pak::pak("lpirfs@0.2.6")'
    )
  )
}

# The examples of the help page, one block per function.
removed_examples <- function() {
  blocks <- lapply(names(removed_functions), function(fun) {
    c(paste0("# Instead of ", fun, "()"), removed_functions[[fun]]$code, "")
  })
  c("@examples", utils::head(unlist(blocks), -1))
}

#' Defunct functions in lpirfs
#'
#' @description
#' `lp_lin()`, `lp_lin_iv()`, `lp_nl()`, `lp_nl_iv()`, `lp_lin_panel()`,
#' `lp_nl_panel()`, `plot_lin()` and `plot_nl()` were removed in lpirfs
#' 1.0.0. [lp()] estimates their models and [autoplot()][ggplot2::autoplot]
#' draws the responses. Calling one of these functions stops with an error
#' that shows an `lp()` call for the same kind of model; the examples below
#' are these calls.
#'
#' `vignette("migration", package = "lpirfs")` maps the arguments of each
#' function to those of [lp()] and explains where the results differ. The
#' functions remain available in lpirfs 0.2.6, the last version of the 0.2
#' series: `pak::pak("lpirfs@0.2.6")`.
#'
#' @param ... Not used.
#' @return None; these functions always stop with an error.
#' @name lpirfs-defunct
#' @eval removed_examples()
NULL

#' @rdname lpirfs-defunct
#' @export
lp_lin <- function(...) stop_removed("lp_lin")

#' @rdname lpirfs-defunct
#' @export
lp_lin_iv <- function(...) stop_removed("lp_lin_iv")

#' @rdname lpirfs-defunct
#' @export
lp_nl <- function(...) stop_removed("lp_nl")

#' @rdname lpirfs-defunct
#' @export
lp_nl_iv <- function(...) stop_removed("lp_nl_iv")

#' @rdname lpirfs-defunct
#' @export
lp_lin_panel <- function(...) stop_removed("lp_lin_panel")

#' @rdname lpirfs-defunct
#' @export
lp_nl_panel <- function(...) stop_removed("lp_nl_panel")

#' @rdname lpirfs-defunct
#' @export
plot_lin <- function(...) stop_removed("plot_lin")

#' @rdname lpirfs-defunct
#' @export
plot_nl <- function(...) stop_removed("plot_nl")

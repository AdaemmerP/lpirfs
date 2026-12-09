#' Plot the impulse responses of lp()
#'
#' `autoplot()` draws the responses with one panel per outcome (rows) and
#' shock (columns) and a band for each confidence level, the narrower bands
#' darker. `plot()` draws the same figure.
#'
#' @param object,x The result of [lp()].
#' @param outcome,shock <[`tidy-select`][tidyselect::language]> The outcomes
#'   and shocks to show; all if `NULL`. Useful for large systems.
#' @param ... Not used.
#'
#' @return A ggplot object, which can be changed further with ggplot2.
#'   `plot()` draws it and returns it invisibly.
#' @name lp_plot
#' @examples
#' fit <- lp(interest_rules_var_data, outcome = c(GDP_gap, Infl, FF),
#'           lags = 4, horizons = 12, identify = recursive())
#' autoplot(fit)
#' autoplot(fit, outcome = c(GDP_gap, FF), shock = FF)
NULL

S7::`method<-`(autoplot, lp_result, value = function(object,
                                                     outcome = NULL,
                                                     shock = NULL, ...) {
  sp <- object@spec
  outs <- select_names(rlang::enquo(outcome), sp@outcome, "outcome")
  shks <- select_names(rlang::enquo(shock), sp@shock, "shock")

  levels <- sort(sp@level, decreasing = TRUE)
  d <- tidy(object, conf.level = levels)
  d <- d[d$outcome %in% outs & d$shock %in% shks, , drop = FALSE]
  d$outcome <- factor(d$outcome, levels = outs)
  d$shock   <- factor(d$shock, levels = shks)
  line <- d[d$conf.level == levels[1], , drop = FALSE]

  # Wider bands first and lighter, so that the narrower ones stay visible.
  alpha <- seq(0.15, 0.35, length.out = length(levels))
  ribbons <- lapply(seq_along(levels), function(i) {
    ggplot2::geom_ribbon(
      data = d[d$conf.level == levels[i], , drop = FALSE],
      mapping = ggplot2::aes(ymin = .data$conf.low, ymax = .data$conf.high),
      fill = "#2b6cb0", alpha = alpha[i]
    )
  })

  bands <- paste0(format(100 * sort(levels), trim = TRUE), "%",
                  collapse = ", ")
  ggplot2::ggplot(line, ggplot2::aes(x = .data$h, y = .data$estimate)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.3) +
    ribbons +
    ggplot2::geom_line(colour = "#1a365d", linewidth = 0.6) +
    ggplot2::facet_grid(
      outcome ~ shock, scales = "free_y",
      labeller = ggplot2::labeller(
        shock = function(s) paste("Shock:", s)
      )
    ) +
    ggplot2::scale_x_continuous(breaks = horizon_breaks,
                                expand = ggplot2::expansion(mult = 0.02)) +
    ggplot2::labs(x = "Horizon", y = "Response",
                  caption = paste("Pointwise bands:", bands)) +
    ggplot2::theme_bw() +
    ggplot2::theme(panel.spacing.x = ggplot2::unit(1, "lines"))
})

# Methods for generics of other packages: see the note in methods.R.
S7::`method<-`(plot, lp_result, value = function(x, ...) {
  p <- autoplot(x, ...)
  print(p)
  invisible(p)
})

horizon_breaks <- function(limits) {
  b <- pretty(limits)
  b[b == round(b)]
}

# Names chosen with tidyselect among `choices`; NULL keeps all.
select_names <- function(quo, choices, arg, call = rlang::caller_env()) {
  if (rlang::quo_is_null(quo)) return(choices)
  pos <- rlang::try_fetch(
    tidyselect::eval_select(quo, stats::setNames(as.list(choices), choices),
                            allow_rename = FALSE, error_call = NULL),
    error = function(cnd) {
      cli_abort(c(
        "Can't select {.arg {arg}}.",
        "i" = "Choose among {.val {choices}}."
      ), parent = cnd, call = call)
    }
  )
  if (length(pos) == 0) {
    cli_abort("{.arg {arg}} must select at least one of {.val {choices}}.",
              call = call)
  }
  names(pos)
}

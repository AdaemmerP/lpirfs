#' Plot the impulse responses of lp()
#'
#' `autoplot()` draws the responses with one panel per outcome (rows) and
#' shock (columns) and a band for each confidence level, the narrower bands
#' darker. With [state()], each regime has its own color, named by the
#' `labels` of [state()]: blue for the regime of low values of the state
#' variable, orange for high values and gray for the difference. With
#' [asymmetry()], the responses to positive and negative shocks are blue and
#' orange, their sum or difference gray. The colors
#' carry no meaning such as good or bad times and remain distinguishable with
#' color vision deficiencies (Okabe and Ito 2008); they can be changed with
#' [ggplot2::scale_colour_manual()] as in the examples. The bands are
#' pointwise or simultaneous (sup-t) and analytic or from the bootstrap, as
#' chosen in [lp()]; the caption says which. `plot()` draws the same figure.
#'
#' @param object,x The result of [lp()].
#' @param outcome,shock <[`tidy-select`][tidyselect::language]> The outcomes
#'   and shocks to show; all if `NULL`. Useful for large systems.
#' @param state <[`tidy-select`][tidyselect::language]> For a model with
#'   [state()], the regimes to show, by their `labels`, and `difference` if
#'   it was estimated; all if `NULL`.
#' @param asymmetry <[`tidy-select`][tidyselect::language]> For a model with
#'   [asymmetry()], the responses to show: `positive`, `negative` and `sum`
#'   or `difference` if it was estimated; all if `NULL`.
#' @param significance If `TRUE`, add dashed significance bands around zero
#'   for the largest level, as in Inoue, Jorda and Kuersteiner (2026,
#'   Figure 4); see the section in [lp()].
#' @param ... Not used.
#'
#' @return A ggplot object, which can be changed further with ggplot2.
#'   `plot()` draws it and returns it invisibly.
#' @references
#' Inoue, A., Jorda, O. and Kuersteiner, G. M. (2026). Inference for Local
#' Projections. *Econometrics Journal* 29(1), 2-26.
#' \doi{10.1093/ectj/utaf004}
#'
#' Okabe, M. and Ito, K. (2008). Color Universal Design (CUD): How to Make
#' Figures and Presentations That Are Friendly to Colorblind People.
#' <https://jfly.uni-koeln.de/color/>
#'
#' @name lp_plot
#' @examples
#' fit <- lp(
#'   interest_rules_var_data,
#'   outcome = c(GDP_gap, Infl, FF),
#'   lags = 4,
#'   horizons = 12,
#'   identify = recursive()
#' )
#' autoplot(fit)
#' autoplot(fit, outcome = c(GDP_gap, FF), shock = FF)
#'
#' # Two regimes, after Ramey and Zubairy (2018)
#' fit <- lp(
#'   ag_data[-(1:6), ],
#'   outcome = c(Gov, GDP),
#'   shock = Gov_shock_mean,
#'   lags = 4,
#'   controls = GDP_MA,
#'   horizons = 20,
#'   state = state(
#'     GDP_MA - 0.8,
#'     transition = "logistic",
#'     gamma = 3,
#'     labels = c("recession", "expansion")
#'   )
#' )
#' autoplot(fit)
#' autoplot(fit, outcome = GDP, state = recession)
#'
#' # Own colors for the regimes, for lines and bands
#' autoplot(fit) +
#'   ggplot2::scale_colour_manual(
#'     values = c(recession = "firebrick", expansion = "steelblue"),
#'     aesthetics = c("colour", "fill")
#'   )
NULL

S7::`method<-`(autoplot, lp_result, value = function(object,
                                                     outcome = NULL,
                                                     shock = NULL,
                                                     state = NULL,
                                                     asymmetry = NULL,
                                                     significance = FALSE,
                                                     ...) {
  sp <- object@spec
  check_flag(significance)
  if (significance) check_significance(object)
  outs <- select_names(rlang::enquo(outcome), sp@outcome, "outcome")
  shks <- select_names(rlang::enquo(shock), sp@shock, "shock")
  state <- rlang::enquo(state)
  asymmetry <- rlang::enquo(asymmetry)
  is_asym <- !is.null(sp@asymmetry)
  regimes <- if (is.null(sp@state) && !is_asym) NULL else
    colnames(regime_contrasts(sp))
  if (is.null(sp@state) && !rlang::quo_is_null(state)) {
    cli_abort(c(
      "{.arg state} can only be chosen for a model with {.fn state}.",
      "i" = "Leave {.arg state} as {.code NULL}."
    ))
  }
  if (!is_asym && !rlang::quo_is_null(asymmetry)) {
    cli_abort(c(
      "{.arg asymmetry} can only be chosen for a model with
       {.fn asymmetry}.",
      "i" = "Leave {.arg asymmetry} as {.code NULL}."
    ))
  }

  levels <- sort(sp@level, decreasing = TRUE)
  d <- tidy(object, conf.level = levels, significance = significance)
  d <- d[!is.na(d$h) & d$outcome %in% outs & d$shock %in% shks, ,
         drop = FALSE]
  if (is_asym) d$state <- d$asymmetry
  if (!is.null(regimes)) {
    sts <- if (is_asym) select_names(asymmetry, regimes, "asymmetry") else
      select_names(state, regimes, "state")
    d <- d[d$state %in% sts, , drop = FALSE]
    d$state <- factor(d$state, levels = sts)
  }
  d$outcome <- factor(d$outcome, levels = outs)
  d$shock   <- factor(d$shock, levels = shks)
  line <- d[d$conf.level == levels[1], , drop = FALSE]

  # Wider bands first and lighter, so that the narrower ones stay visible.
  alpha <- seq(0.15, 0.35, length.out = length(levels))
  ribbon <- function(data, alpha) {
    if (is.null(regimes)) {
      ggplot2::geom_ribbon(
        data = data,
        mapping = ggplot2::aes(ymin = .data$conf.low, ymax = .data$conf.high),
        fill = "#2b6cb0", alpha = alpha
      )
    } else {
      ggplot2::geom_ribbon(
        data = data,
        mapping = ggplot2::aes(ymin = .data$conf.low, ymax = .data$conf.high,
                               fill = .data$state),
        alpha = alpha
      )
    }
  }
  ribbons <- lapply(seq_along(levels), function(i) {
    ribbon(d[d$conf.level == levels[i], , drop = FALSE], alpha[i])
  })
  curve <- if (is.null(regimes)) {
    ggplot2::geom_line(colour = "#1a365d", linewidth = 0.6)
  } else {
    ggplot2::geom_line(ggplot2::aes(colour = .data$state), linewidth = 0.6)
  }
  # Colors follow all regimes of the model, so that a regime keeps its
  # color when only some are shown. Blue, orange and gray of Okabe and Ito
  # (2008): neutral and distinguishable with color vision deficiencies.
  colours <- if (!is.null(regimes)) {
    stats::setNames(c("#0072B2", "#E69F00", "#4D4D4D")[seq_along(regimes)],
                    regimes)
  }

  bands <- paste0(format(100 * sort(levels), trim = TRUE), "%",
                  collapse = ", ")
  kind <- if (sp@bands == "supt") "Sup-t bands" else "Pointwise bands"
  if (sp@inference == "bootstrap") {
    # The wild cluster bootstrap of panels inverts a test, the bootstrap of
    # time series studentizes the draws.
    kind <- if (!is.null(sp@panel)) "Wild cluster bootstrap bands" else
      if (sp@bands == "supt") "Bootstrap sup-t bands" else
        "Bootstrap percentile-t bands"
  }
  caption <- paste0(kind, ": ", bands)
  is_did <- identification_type(sp@identify) == "did"
  x_label <- if (is_did) "Periods relative to treatment" else "Horizon"
  shock_label <- if (is_did) "Treatment:" else "Shock:"
  # Significance bands around zero at the largest level, dashed as in Inoue,
  # Jorda and Kuersteiner (2026, Figure 4).
  sig_lines <- NULL
  if (significance) {
    sig_lines <- lapply(c("sig.low", "sig.high"), function(v) {
      ggplot2::geom_line(ggplot2::aes(y = .data[[v]]), colour = "grey20",
                         linetype = "dashed", linewidth = 0.4)
    })
    caption <- paste0(caption, " | Significance bands (Bonferroni): ",
                      format(100 * levels[1], trim = TRUE), "%")
  }
  p <- ggplot2::ggplot(line, ggplot2::aes(x = .data$h, y = .data$estimate)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.3) +
    ribbons +
    sig_lines +
    curve +
    ggplot2::facet_grid(
      outcome ~ shock, scales = "free_y",
      labeller = ggplot2::labeller(
        shock = function(s) paste(shock_label, s)
      )
    ) +
    ggplot2::scale_x_continuous(breaks = horizon_breaks,
                                expand = ggplot2::expansion(mult = 0.02)) +
    ggplot2::labs(x = x_label, y = "Response", caption = caption) +
    ggplot2::theme_bw() +
    # Vertical grid lines at the labeled horizons; across, the zero line is
    # the only reference.
    ggplot2::theme(panel.spacing.x = ggplot2::unit(1, "lines"),
                   panel.grid.major.y = ggplot2::element_blank(),
                   panel.grid.minor = ggplot2::element_blank())
  if (!is.null(regimes)) {
    legend <- if (is_asym) "Asymmetry" else "State"
    p <- p +
      ggplot2::scale_colour_manual(values = colours, aesthetics = c("colour",
                                                                    "fill")) +
      ggplot2::labs(colour = legend, fill = legend) +
      ggplot2::theme(legend.position = "bottom")
  }
  p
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

#' Estimate impulse responses with local projections
#'
#' `lp()` estimates impulse responses by local projections (Jorda 2005): for
#' each horizon `h = 0, ..., horizons`, one regression of the outcome in
#' `t + h` on the shock in `t` and lags of the variables. Standard errors come
#' from the influence functions of the responses.
#'
#' @section Lags:
#' In the equation for an outcome, lags `1, ..., lags` enter of the outcome
#' itself, of the shock (with [recursive()]: of all variables of the
#' ordering), of `controls` and of `contemporaneous`. Together with the shock
#' in `t`, this is the lag-augmented local projection of Montiel Olea and
#' Plagborg-Moller (2021) when `lags` is at least the lag order of the
#' underlying system; choose it generously. The response of an outcome does
#' not depend on the other outcomes in the call. To have the lags of further
#' variables in every equation, name them in `controls`.
#'
#' @section Identification:
#' * `identify = NULL`: the shock is observed and enters in `t`.
#' * [recursive()] with `method = "controls"`: the shock is the orthogonalised
#'   innovation of a variable in a recursive ordering. Its projection
#'   controls for the variables ordered before it in `t` (Plagborg-Moller and
#'   Wolf 2021). Outcomes need not be part of the ordering.
#' * [recursive()] with `method = "jorda"`: the method of Jorda (2005). The
#'   responses are the coefficients on the first lags times the shock matrix
#'   from the Cholesky decomposition of the residual covariance of a VAR
#'   with the same lags. The response at `h = 0` is the shock matrix; its
#'   estimation uncertainty is not part of the standard errors.
#'
#' @section Standard errors:
#' With `vcov = NULL`, `lp()` uses heteroskedasticity-robust standard errors
#' (`"HC1"`) where lag augmentation makes them valid: an observed shock or
#' `recursive()` with `method = "controls"`, `lags >= 1` and `transform`
#' `"level"` or `"long_diff"`. Otherwise it uses Newey-West (`"NW"`) with
#' bandwidth `h` at horizon `h`, which [lp_options()] can change. With
#' `shock_size = "sd"` the estimated standard deviation is treated as known.
#'
#' @param data A data frame with the variables in columns and the periods in
#'   rows, in time order and without gaps. Tibbles and data.tables work as
#'   well.
#' @param outcome <[`tidy-select`][tidyselect::language]> One or more response
#'   variables.
#' @param shock <[`tidy-select`][tidyselect::language]> The shock. Without
#'   `identify`, exactly one observed shock variable. With [recursive()], a
#'   subset of the ordering; `NULL` (default) estimates the responses to all
#'   variables of the ordering.
#' @param lags The number of lags `p` of the variables in each equation, a
#'   whole number `>= 0`, or [select_lags()]. There is no default; typical
#'   values are 2 for annual, 4 for quarterly and 12 for monthly data.
#' @param controls <[`tidy-select`][tidyselect::language]> Further variables
#'   that enter every equation with their lags `1, ..., p`.
#' @param contemporaneous <[`tidy-select`][tidyselect::language]> Control
#'   variables that also enter with their value in `t`. Only for variables
#'   that the shock does not move in the same period. With [recursive()]
#'   they are ordered before all variables of the ordering.
#' @param horizons The largest horizon `H`; responses are estimated for
#'   `h = 0, 1, ..., H`.
#' @param identify `NULL` for an observed shock, or [recursive()].
#' @param state,panel Reserved for state-dependent and panel local
#'   projections; must be `NULL` in this version.
#' @param transform The outcome at horizon `h`: `"level"` is `y[t + h]`,
#'   `"long_diff"` is `y[t + h] - y[t - 1]` and `"cumulative"` is
#'   `y[t] + ... + y[t + h]`.
#' @param shock_size `"unit"` for a shock that moves the shock variable by
#'   one unit, `"sd"` for a shock of one standard deviation: of the shock
#'   variable for an observed shock, of the orthogonalised innovation with
#'   [recursive()].
#' @param vcov `NULL` for the default described below, or one of `"HC0"`,
#'   `"HC1"`, `"NW"` (Newey-West) and `"iid"`.
#' @param level The confidence levels of the bands, numbers between 0 and 1.
#' @param options Further settings from [lp_options()].
#'
#' @return An object with the impulse responses. Use [tidy()][generics::tidy]
#'   for a data frame with estimates, standard errors and bands,
#'   [autoplot()][ggplot2::autoplot] or `plot()` for figures, `summary()`
#'   for tables and [glance()][generics::glance] for the diagnostics of each
#'   regression. `coef()`, `confint()` and `nobs()` work as for other models.
#'
#' @references
#' Jorda, O. (2005). Estimation and Inference of Impulse Responses by Local
#' Projections. *American Economic Review* 95(1), 161-182.
#'
#' Montiel Olea, J. L. and Plagborg-Moller, M. (2021). Local Projection
#' Inference Is Simpler and More Robust Than You Think. *Econometrica* 89(4),
#' 1789-1823.
#'
#' Plagborg-Moller, M. and Wolf, C. K. (2021). Local Projections and VARs
#' Estimate the Same Impulse Responses. *Econometrica* 89(2), 955-980.
#'
#' @export
#' @examples
#' # All shocks, identified recursively in the order of the outcomes
#' fit <- lp(interest_rules_var_data, outcome = c(GDP_gap, Infl, FF),
#'           lags = 4, horizons = 12, identify = recursive())
#' fit
#' tidy(fit)
#' autoplot(fit)
#'
#' # Only the monetary policy shock
#' lp(interest_rules_var_data, outcome = c(GDP_gap, Infl, FF), shock = FF,
#'    lags = 4, horizons = 12, identify = recursive())
#'
#' # The method of Jorda (2005) with the shock matrix of a VAR
#' lp(interest_rules_var_data, outcome = c(GDP_gap, Infl, FF),
#'    lags = 4, horizons = 12, identify = recursive(method = "jorda"))
lp <- function(data, outcome, shock = NULL, lags, controls = NULL,
               contemporaneous = NULL, horizons = 20, identify = NULL,
               state = NULL, panel = NULL,
               transform = c("level", "long_diff", "cumulative"),
               shock_size = c("unit", "sd"), vcov = NULL,
               level = c(0.68, 0.90), options = lp_options()) {
  call <- match.call()
  spec <- resolve_spec(data, rlang::enquo(outcome), rlang::enquo(shock), lags,
                       rlang::enquo(controls), rlang::enquo(contemporaneous),
                       horizons, identify, state, panel, transform,
                       shock_size, vcov, level, options,
                       call = rlang::current_env())
  estimate_lp(spec, call, error_call = rlang::current_env())
}

estimate_lp <- function(spec, call, error_call = rlang::caller_env()) {
  type <- identification_type(spec@identify)
  if (type == "iv" || !is.null(spec@state) || !is.null(spec@panel)) {
    cli_abort(c(
      "Instruments, states and panels are not available in this version of
       {.fn lp}.",
      "i" = "Estimate an observed shock or use {.fn recursive}."
    ), call = error_call)
  }

  p <- if (S7::S7_inherits(spec@lags, lp_lag_select)) choose_lags(spec) else
    spec@lags
  d <- if (type == "recursive_jorda") shock_matrix(spec, p, error_call) else NULL
  frames <- design_frames(spec, p)
  rows <- if (spec@options@sample == "fixed") fixed_rows(spec, p, d, frames)
  size <- shock_scale(spec, p, rows)

  irf <- diag <- list()
  influence <- vector("list", spec@horizons + 1)
  names(influence) <- paste0("h", 0:spec@horizons)

  for (h in 0:spec@horizons) {
    if (type == "recursive_jorda" && h == 0) {
      irf[[length(irf) + 1]] <- impact_rows(d, spec@outcome)
      next
    }
    infl_h <- list()
    for (des in build_designs(spec, h, p, d, rows, frames)) {
      check_design_size(des, error_call)
      fit <- lp_estimate(spec@estimator, des)
      V   <- lp_variance(spec@vcov, fit, des, h)

      s_names <- rownames(fit$estimate)
      scale <- if (type == "recursive_jorda") rep(1, length(s_names)) else
        size[s_names]
      est <- fit$estimate * scale
      se  <- sqrt(apply(V, 3, diag)) * scale
      se  <- matrix(se, nrow(est), ncol(est))

      irf[[length(irf) + 1]] <- list(
        outcome   = rep(colnames(est), each = nrow(est)),
        shock     = rep(s_names, times = ncol(est)),
        state     = rep(NA_character_, length(est)),
        h         = rep(h, length(est)),
        estimate  = as.vector(est),
        std.error = as.vector(se),
        nobs      = rep(fit$n, length(est))
      )
      diag[[length(diag) + 1]] <- diagnostic_rows(fit, des, type, h)
      infl_h[[length(infl_h) + 1]] <- list(
        time = des$time,
        psi  = sweep(fit$psi, 2, scale, "*")
      )
    }
    influence[[h + 1]] <- infl_h
  }

  irf  <- sort_irf(bind_columns(irf), spec)
  diag <- bind_columns(diag)

  attr(d, "nobs") <- NULL
  lp_result(irf = irf, influence = influence, diagnostics = diag,
            shock_matrix = d, lags = as.integer(p), spec = spec, call = call)
}

# Responses at h = 0 for the method of Jorda (2005): the shock matrix, taken
# as known, from the observations of the VAR.
impact_rows <- function(d, outcomes) {
  n <- attr(d, "nobs")
  d <- d[outcomes, , drop = FALSE]
  list(
    outcome   = rep(rownames(d), times = ncol(d)),
    shock     = rep(colnames(d), each = nrow(d)),
    state     = rep(NA_character_, length(d)),
    h         = rep(0, length(d)),
    estimate  = as.vector(d),
    std.error = rep(0, length(d)),
    nobs      = rep(n, length(d))
  )
}

# One row per regression. The projections of the method of Jorda (2005)
# serve all shocks at once, so their shock is NA.
diagnostic_rows <- function(fit, des, type, h) {
  one <- function(stats, shock, fixed = FALSE) {
    k <- nrow(stats)
    r2  <- unname(stats[, "r2"])
    adj <- unname(stats[, "adj_r2"])
    r2[fixed] <- adj[fixed] <- NA_real_
    list(
      outcome       = rownames(stats),
      shock         = rep(shock, length.out = k),
      state         = rep(NA_character_, k),
      h             = rep(h, k),
      r.squared     = r2,
      adj.r.squared = adj,
      first_stage_F = rep(NA_real_, k),
      nobs          = rep(fit$n, k)
    )
  }
  if (type == "recursive_controls") {
    nested <- des$nested
    return(bind_columns(lapply(seq_along(fit$stats), function(i) {
      # At h = 0 the responses of the shock itself and of the variables
      # ordered before it are set, not estimated.
      fixed <- h == 0 & !is.na(nested$outcome_cols) &
        nested$outcome_cols <= nested$shock_cols[i]
      one(fit$stats[[i]], names(fit$stats)[i], fixed)
    }), frame = FALSE))
  }
  shock <- if (type == "recursive_jorda") NA_character_ else
    rownames(fit$estimate)
  one(fit$stats, shock)
}

check_design_size <- function(des, call) {
  if (nrow(des$X) <= ncol(des$X)) {
    cli_abort(c(
      "Too few complete observations at horizon {des$h}.",
      "x" = "The regression for {.var {des$outcomes}} has {nrow(des$X)}
             observation{?s} for {ncol(des$X)} regressors.",
      "i" = "Reduce {.arg horizons} or {.arg lags}, or check the data for
             missing values."
    ), call = call)
  }
}

# Stack pieces given as lists of equally long columns; one data frame at the
# end instead of one per regression.
bind_columns <- function(pieces, frame = TRUE) {
  cols <- names(pieces[[1]])
  out <- lapply(stats::setNames(cols, cols), function(col) {
    unlist(lapply(pieces, `[[`, col), use.names = FALSE)
  })
  if (!frame) return(out)
  out <- as.data.frame(out, stringsAsFactors = FALSE)
  if ("h" %in% cols) out$h <- as.integer(out$h)
  if ("nobs" %in% cols) out$nobs <- as.integer(out$nobs)
  out
}

# Rows by outcome and shock in the order of the call, then by horizon.
sort_irf <- function(irf, spec) {
  o <- base::order(match(irf$outcome, spec@outcome),
                   match(irf$shock, spec@shock), irf$h)
  irf <- irf[o, , drop = FALSE]
  rownames(irf) <- NULL
  irf
}

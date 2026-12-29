# Helpers that bundle settings for lp(). Each returns a small object that
# lp() resolves against the data; column selections are captured unevaluated.

#' Recursive identification
#'
#' Identifies shocks through a recursive (Cholesky) ordering of the system
#' variables. Use it in the `identify` argument of `lp()`.
#'
#' @param order <[`tidy-select`][tidyselect::language]> The system variables in
#'   the order of identification. `NULL` (default) uses the outcomes in the
#'   order given to `lp()`.
#' @param method How the shocks are identified.
#'   * `"controls"` (default): the response to shock `s` is the coefficient on
#'     the shock variable in `t` in a regression that controls for the
#'     variables ordered before it in `t` and for the lags of all system
#'     variables (Plagborg-Møller and Wolf 2021). Outcomes need not be part of
#'     the ordering.
#'   * `"jorda"`: the method of Jordà (2005), with the shock matrix from the
#'     Cholesky decomposition of the residual covariance of a VAR. All
#'     outcomes must be part of the ordering.
#'
#' @return An object describing the identification, for `lp()`.
#'
#' @references
#' Jordà, Ò. (2005). Estimation and Inference of Impulse Responses by Local
#' Projections. *American Economic Review* 95(1), 161-182.
#' \doi{10.1257/0002828053828518}
#'
#' Plagborg-Møller, M. and Wolf, C. K. (2021). Local Projections and VARs
#' Estimate the Same Impulse Responses. *Econometrica* 89(2), 955-980.
#' \doi{10.3982/ECTA17813}
#' @export
#' @examples
#' recursive()
#' recursive(
#'   order = c(GDP_gap, Infl, FF),
#'   method = "jorda"
#' )
#'
#' # The responses of the output gap to all shocks of the ordering
#' lp(
#'   interest_rules_var_data,
#'   outcome = GDP_gap,
#'   lags = 4,
#'   horizons = 12,
#'   identify = recursive(order = c(GDP_gap, Infl, FF))
#' )
recursive <- function(order = NULL, method = c("controls", "jorda")) {
  method <- rlang::arg_match(method)
  lp_recursive(order = rlang::enquo(order), method = method)
}

#' Identification with instruments
#'
#' Estimates the response to the shock variable by two-stage least squares.
#' The shock variable given to `lp()` is the endogenous regressor; `iv()`
#' names its instruments. Use it in the `identify` argument of `lp()`.
#'
#' @param instruments <[`tidy-select`][tidyselect::language]> One or more
#'   instruments for the shock variable.
#'
#' @return An object describing the identification, for `lp()`.
#'
#' @references
#' Stock, J. H. and Watson, M. W. (2018). Identification and Estimation of
#' Dynamic Causal Effects in Macroeconomics Using External Instruments.
#' *Economic Journal* 128(610), 917-948. \doi{10.1111/ecoj.12593}
#' @export
#' @examples
#' iv(Gov_shock_mean)
#'
#' lp(
#'   ag_data,
#'   outcome = GDP,
#'   shock = Gov,
#'   lags = 4,
#'   identify = iv(Gov_shock_mean)
#' )
iv <- function(instruments) {
  quo <- rlang::enquo(instruments)
  if (rlang::quo_is_missing(quo)) {
    abort_missing("instruments",
                  c("i" = "Name the instruments for the shock variable."))
  }
  lp_iv(instruments = quo)
}

#' State-dependent local projections
#'
#' Lets the response differ between two regimes. The weight of the regime
#' with high values of `x` is \eqn{F_t}{F_t}, that of the regime with low values is
#' \eqn{1 - F_t}{1 - F_t}. Use it in the `state` argument of `lp()`.
#'
#' @param x An expression evaluated in the data of `lp()`: a column, a
#'   transformation such as `GDP_MA - 0.8`, a filter such as
#'   `hamilton_cycle(GDP, h = 8, p = 4)`, or a vector with one value per row.
#'   In a panel it is evaluated separately for each unit.
#' @param transition How `x` becomes the weight \eqn{F_t}{F_t}.
#'   * `"none"` (default): \eqn{F_t = x_t}{F_t = x_t}, which must lie in \[0, 1\], e.g. a
#'     recession dummy.
#'   * `"logistic"`: \eqn{F_t = 1 / (1 + \exp(-\gamma x_t))}{F_t = 1 / (1 + exp(-gamma * x_t))}, increasing in `x`.
#'     `x` is not standardized; use `as.numeric(scale(...))` for that.
#' @param gamma The slope of the logistic function, a positive number.
#'   Required for `transition = "logistic"`.
#' @param lag The number of periods by which the weight is lagged, so that the
#'   state is determined before the shock. Default 1.
#' @param labels The names of the regimes with low and with high values of
#'   `x`, in this order.
#' @param difference If `TRUE`, also estimate the difference between the
#'   regimes (high minus low) with its standard error.
#'
#' @details If the state itself responds to the shock, state-dependent local
#'   projections identify the response to small shocks only (Gonçalves,
#'   Herrera, Kilian and Pesavento 2024).
#'
#' @return An object describing the state dependence, for `lp()`.
#'
#' @references
#' Auerbach, A. J. and Gorodnichenko, Y. (2012). Measuring the Output
#' Responses to Fiscal Policy. *American Economic Journal: Economic Policy*
#' 4(2), 1-27. \doi{10.1257/pol.4.2.1}
#'
#' Gonçalves, S., Herrera, A. M., Kilian, L. and Pesavento, E. (2024).
#' State-Dependent Local Projections. *Journal of Econometrics* 244(2),
#' 105702. \doi{10.1016/j.jeconom.2024.105702}
#' @export
#' @examples
#' state(
#'   GDP_MA - 0.8,
#'   transition = "logistic",
#'   gamma = 3
#' )
#'
#' # A dummy, with the difference between the regimes
#' state(
#'   recession,
#'   labels = c("expansion", "recession"),
#'   difference = TRUE
#' )
#'
#' lp(
#'   ag_data[-(1:6), ],
#'   outcome = GDP,
#'   shock = Gov_shock_mean,
#'   lags = 4,
#'   controls = GDP_MA,
#'   horizons = 12,
#'   state = state(
#'     GDP_MA - 0.8,
#'     transition = "logistic",
#'     gamma = 3,
#'     difference = TRUE
#'   )
#' )
state <- function(x, transition = c("none", "logistic"), gamma = NULL,
                  lag = 1, labels = c("low", "high"), difference = FALSE) {
  quo <- rlang::enquo(x)
  if (rlang::quo_is_missing(quo)) {
    abort_missing("x", c("i" = "Give the state variable or an expression for it."))
  }
  transition <- rlang::arg_match(transition)

  if (transition == "logistic") {
    if (is.null(gamma)) {
      abort_missing("gamma", c("x" = "The logistic transition needs a slope.",
                               hint_gamma()))
    }
    gamma <- check_positive(gamma)
  } else if (!is.null(gamma)) {
    cli_abort(c(
      "{.arg gamma} is only used with {.code transition = \"logistic\"}.",
      "i" = "Remove {.arg gamma} or set {.arg transition}."
    ))
  }

  lag <- check_whole(lag)
  if (!is.character(labels) || length(labels) != 2 || anyNA(labels) ||
      labels[1] == labels[2] || "difference" %in% labels) {
    cli_abort(c(
      "{.arg labels} must be two different names, for low and high values.",
      "i" = "{.val difference} is reserved for the difference of the regimes."
    ))
  }
  difference <- check_flag(difference)

  lp_state(x = quo, transition = transition, gamma = gamma, lag = lag,
           labels = labels, difference = difference)
}

#' Asymmetric responses to positive and negative shocks
#'
#' Lets the response to an observed shock differ between positive and
#' negative values of the shock. Use it in the `asymmetry` argument of
#' `lp()`.
#'
#' The regression at horizon h has the shock `x`, its positive part
#' `max(x, 0)` and the lags of both, together with the other regressors:
#' \deqn{y_{t+h} = \alpha_h + \pi_{x,h} x_t + \pi_{f,h} \max(x_t, 0) +
#'   \textrm{lags} + u_{t+h}.}
#' This is the same regression as one with the positive and the negative
#' part of the shock, `max(x, 0)` and `min(x, 0)`, each with its own
#' coefficient.
#'
#' @param response Which response to report.
#'   * `"unconditional"` (default): the response to a shock of +1 and to a
#'     shock of -1 (plus and minus one standard deviation with
#'     `shock_size = "sd"`), averaged over the distribution of the shock:
#'     \eqn{\pi_{x,h} \delta + \pi_{f,h} \hat A(\delta)} with
#'     \eqn{\hat A(\delta)} the sample mean of
#'     \eqn{\max(x_t + \delta, 0) - \max(x_t, 0)} (Gonçalves, Herrera, Kilian
#'     and Pesavento 2021, Section 5). If the response is symmetric, the
#'     response to -1 is the negative of that to +1.
#'   * `"conditional"`: the coefficients of the positive and of the negative
#'     part of the shock, per unit, as in Tenreyro and Thwaites (2016).
#'     With an i.i.d. shock, the first is the response to an increase of 1
#'     when the shock is positive, the second the response to an increase
#'     of 1 when it is negative (Gonçalves et al. 2021, Remark 2). If the
#'     response is symmetric, both are equal.
#' @param difference If `TRUE`, also estimate the check of symmetry with its
#'   standard error: the sum of the responses to +1 and -1 for
#'   `"unconditional"`, the coefficient of the positive part minus that of
#'   the negative part for `"conditional"`. Both are zero if the response is
#'   symmetric.
#'
#' @details The unconditional response is consistent when the shock is
#'   i.i.d. and the lag order is correct (Gonçalves et al. 2021, Proposition
#'   5.1); with a serially correlated shock no local projection recovers it.
#'   `lp()` warns when the first-order autocorrelation of the shock lies
#'   outside \eqn{\pm 2 / \sqrt{T}}. Unlike a linear response, the
#'   unconditional response depends on the size of the shock (Kilian and
#'   Vigfusson 2011): a shock of one unit far outside the range of the data
#'   says little, so consider `shock_size = "sd"`. The conditional
#'   coefficients describe the response given the sign of the shock, not
#'   the response to a shock of a given size averaged over the history
#'   (Gonçalves et al. 2021, Remark 1).
#'
#'   The standard errors of the unconditional response include the
#'   estimation of \eqn{\hat A(\delta)}, which is averaged over the dates of
#'   the regression at horizon 0. With an i.i.d. shock, the influence
#'   functions of the regression and of \eqn{\hat A(\delta)} are serially
#'   uncorrelated, so the default heteroskedasticity-robust standard errors
#'   remain valid, as with lag augmentation (Montiel Olea and
#'   Plagborg-Møller 2021). With `shock_size = "sd"`, the standard deviation
#'   is taken as known.
#'
#'   `asymmetry()` is available for time series with an observed shock and
#'   ordinary least squares; not with [recursive()], [iv()],
#'   [diff_in_diff()], [state()], panels, `estimator = "bias_corrected"` or
#'   `"smooth"`, or `inference = "bootstrap"`. The shock needs positive and
#'   negative values.
#'
#' @return An object describing the asymmetry, for `lp()`.
#'
#' @references
#' Gonçalves, S., Herrera, A. M., Kilian, L. and Pesavento, E. (2021).
#' Impulse Response Analysis for Structural Dynamic Models with Nonlinear
#' Regressors. *Journal of Econometrics* 225(1), 107-130.
#' \doi{10.1016/j.jeconom.2021.06.009}
#'
#' Kilian, L. and Vigfusson, R. J. (2011). Are the Responses of the U.S.
#' Economy Asymmetric in Energy Price Increases and Decreases? *Quantitative
#' Economics* 2(3), 419-453. \doi{10.3982/QE99}
#'
#' Montiel Olea, J. L. and Plagborg-Møller, M. (2021). Local Projection
#' Inference Is Simpler and More Robust Than You Think. *Econometrica* 89(4),
#' 1789-1823. \doi{10.3982/ECTA18756}
#'
#' Tenreyro, S. and Thwaites, G. (2016). Pushing on a String: US Monetary
#' Policy Is Less Powerful in Recessions. *American Economic Journal:
#' Macroeconomics* 8(4), 43-74. \doi{10.1257/mac.20150016}
#' @export
#' @examples
#' asymmetry()
#'
#' asymmetry(
#'   response = "conditional",
#'   difference = TRUE
#' )
#'
#' # Spending shocks of plus and minus one standard deviation
#' fit <- lp(
#'   ag_data[-(1:6), ],
#'   outcome = c(Gov, GDP),
#'   shock = Gov_shock_mean,
#'   lags = 4,
#'   horizons = 12,
#'   shock_size = "sd",
#'   asymmetry = asymmetry(difference = TRUE)
#' )
#' fit
#' autoplot(fit, asymmetry = c(positive, negative))
asymmetry <- function(response = c("unconditional", "conditional"),
                      difference = FALSE) {
  response <- rlang::arg_match(response)
  difference <- check_flag(difference)
  lp_asymmetry(response = response, difference = difference)
}

#' Panel structure
#'
#' Declares the unit and time variables and the fixed effects for panel local
#' projections. Use it in the `panel` argument of `lp()`.
#'
#' @param id <[`tidy-select`][tidyselect::language]> The column that
#'   identifies the units.
#' @param time <[`tidy-select`][tidyselect::language]> The column that
#'   identifies the periods: whole numbers (such as years), other numbers in
#'   regular steps, or dates. Each unit needs a row for every period between
#'   its first and last.
#' @param fe The fixed effects: `"individual"` (default, one per unit),
#'   `"time"` (one per period), `"twoways"` (both) or `"none"`.
#'
#' @details The fixed effects are partialed out with [fixest::demean()],
#'   which uses several threads by default; [fixest::setFixest_nthreads()]
#'   sets their number.
#'
#'   fixest also has a function `panel()`. If fixest is attached after
#'   lpirfs, its `panel()` masks this one; write `lpirfs::panel()` then.
#'
#' @return An object describing the panel, for `lp()`.
#' @export
#' @examples
#' panel(id, year)
#' panel(id, year, fe = "twoways")
#'
#' lp(
#'   sim_panel,
#'   outcome = y,
#'   shock = x,
#'   lags = 2,
#'   panel = panel(id, year, fe = "twoways")
#' )
panel <- function(id, time, fe = c("individual", "time", "twoways", "none")) {
  id_quo   <- rlang::enquo(id)
  time_quo <- rlang::enquo(time)
  if (rlang::quo_is_missing(id_quo)) {
    abort_missing("id", c("i" = "Name the column that identifies the units."))
  }
  if (rlang::quo_is_missing(time_quo)) {
    abort_missing("time", c("i" = "Name the column that identifies the periods."))
  }
  fe <- rlang::arg_match(fe)
  lp_panel(id = id_quo, time = time_quo, fe = fe)
}

#' Choose the number of lags by an information criterion
#'
#' Chooses the lag length once, from a VAR of all variables that enter with
#' lags, and uses it for all horizons. Use it in the `lags` argument of
#' `lp()`; for time series only.
#'
#' @param criterion `"AIC"` (default), `"BIC"` or `"AICc"` (Hurvich and Tsai
#'   1989).
#' @param max The largest number of lags to consider. There is no default
#'   because it depends on the frequency of the data.
#'
#' @details Inference after choosing the lag length from the data is not
#'   robust to that choice (Montiel Olea and Plagborg-Møller 2021, Section 6).
#'   A generous fixed number of lags is the safer choice.
#'
#'   The chosen length applies to all groups of variables, and the VAR
#'   always includes the shock. For different lengths per group, choose `p`
#'   first and then use [lag_lengths()] with that number.
#'
#' @return An object describing the lag selection, for `lp()`.
#'
#' @references
#' Hurvich, C. M. and Tsai, C.-L. (1989). Regression and Time Series Model
#' Selection in Small Samples. *Biometrika* 76(2), 297-307.
#' \doi{10.1093/biomet/76.2.297}
#'
#' Montiel Olea, J. L. and Plagborg-Møller, M. (2021). Local Projection
#' Inference Is Simpler and More Robust Than You Think. *Econometrica* 89(4),
#' 1789-1823. \doi{10.3982/ECTA18756}
#' @export
#' @examples
#' select_lags("BIC", max = 8)
#'
#' lp(
#'   interest_rules_var_data,
#'   outcome = c(GDP_gap, Infl, FF),
#'   lags = select_lags("BIC", max = 8),
#'   horizons = 12,
#'   identify = recursive()
#' )
select_lags <- function(criterion = c("AIC", "BIC", "AICc"), max) {
  criterion <- rlang::arg_match(criterion)
  if (missing(max)) {
    abort_missing("max", hint_max_lags())
  }
  max <- check_whole(max, min = 1)
  lp_lag_select(criterion = criterion, max = max)
}

#' Lag lengths per group of variables
#'
#' Sets the number of lags separately for the outcome, the shock, the
#' controls and the contemporaneous controls. Use it in the `lags` argument
#' of `lp()`; `lags = p` is the same as `lags = lag_lengths(p)`.
#'
#' @param default The number of lags of every group that is not named.
#' @param outcome The lags of the outcome in its own equation.
#' @param shock The lags of the observed or instrumented shock. With
#'   [recursive()], the lags of the variables of the ordering, which must
#'   equal `default`.
#' @param controls The lags of `controls`.
#' @param contemporaneous The lags of `contemporaneous`, which enter in `t`
#'   in any case: `0` gives only the value in `t`.
#'
#' @details Each value is a whole number of at least 0. The instruments of
#'   [iv()] take `default`. A variable in two groups gets the lags of the
#'   first in the order outcome, shock, controls, contemporaneous.
#'
#'   Heteroskedasticity-robust standard errors are valid with the same
#'   number of lags of all variables (Montiel Olea and Plagborg-Møller 2021),
#'   and Montiel Olea, Plagborg-Møller, Qian and Wolf (2026, Section VII)
#'   advise several lags of the outcome and the shock. Shorter lags of the
#'   controls save degrees of freedom.
#'
#'   With [recursive()], the variables of the ordering share `default`, on
#'   which the equivalence of local projections and VARs rests
#'   (Plagborg-Møller and Wolf 2021); only `controls` and `contemporaneous`
#'   may differ. `inference = "bootstrap"` needs equal lengths. To combine
#'   with [select_lags()], choose `p` first, then write
#'   `lag_lengths(p, ...)`.
#'
#' @section Lags of the shock:
#' `shock = 0` leaves out the lags of the shock, as is common with
#' high-frequency shocks (Inoue, Jordà and Kuersteiner 2026, Section 6.2).
#' This is reasonable when the other lags cannot predict the shock. The
#' regression is then no longer lag-augmented, so `lp()` uses Newey-West
#' standard errors by default in time series and warns for `"HC0"`, `"HC1"`
#' and `"iid"`.
#'
#' @return An object with the lag lengths, for the `lags` argument of
#'   `lp()`.
#'
#' @references
#' Inoue, A., Jordà, Ò. and Kuersteiner, G. M. (2026). Inference for Local
#' Projections. *Econometrics Journal* 29(1), 2-26.
#' \doi{10.1093/ectj/utaf004}
#'
#' Montiel Olea, J. L. and Plagborg-Møller, M. (2021). Local Projection
#' Inference Is Simpler and More Robust Than You Think. *Econometrica* 89(4),
#' 1789-1823. \doi{10.3982/ECTA18756}
#'
#' Montiel Olea, J. L., Plagborg-Møller, M., Qian, E. and Wolf, C. K. (2026).
#' Local Projections or Vector Autoregressions? A Primer for Macroeconomists.
#' *NBER Macroeconomics Annual* 40, 111-152. \doi{10.1086/738945}
#'
#' Plagborg-Møller, M. and Wolf, C. K. (2021). Local Projections and VARs
#' Estimate the Same Impulse Responses. *Econometrica* 89(2), 955-980.
#' \doi{10.3982/ECTA17813}
#' @export
#' @examples
#' lag_lengths(4, controls = 2)
#'
#' # Without the lags of the shock
#' lp(
#'   interest_rules_var_data,
#'   outcome = GDP_gap,
#'   shock = FF,
#'   lags = lag_lengths(4, shock = 0),
#'   horizons = 12
#' )
#'
#' # Two lags of a control, a contemporaneous control only in t
#' lp(
#'   ag_data,
#'   outcome = GDP,
#'   shock = Gov_shock_mean,
#'   controls = Tax,
#'   contemporaneous = GDP_MA,
#'   lags = lag_lengths(
#'     4,
#'     controls = 2,
#'     contemporaneous = 0
#'   ),
#'   horizons = 12
#' )
lag_lengths <- function(default, outcome = default, shock = default,
                        controls = default, contemporaneous = default) {
  if (missing(default)) {
    abort_missing("default", hint_lags())
  }
  call <- rlang::current_env()
  groups <- c("default", "outcome", "shock", "controls", "contemporaneous")
  values <- list()
  for (g in groups) {
    x <- get(g, inherits = FALSE)
    if (S7::S7_inherits(x, lp_lag_select)) {
      cli_abort(c(
        "{.fn select_lags} cannot be used inside {.fn lag_lengths}.",
        "x" = "{.arg {g}} is a lag selection.",
        "i" = "Choose the number of lags with {.fn select_lags} first, then
               write {.code lag_lengths(p, ...)} with that number."
      ), call = call)
    }
    values[[g]] <- check_whole(x, arg = g, call = call)
  }
  do.call(lp_lag_lengths, values)
}

#' Further options for lp()
#'
#' Settings that most estimations leave at their defaults.
#'
#' @param deterministic Deterministic terms in every regression:
#'   `"constant"` (default), `"trend"` (constant and linear trend), `"trend2"`
#'   (constant, linear and quadratic trend) or `"none"`. Time series only.
#' @param sample `"varying"` (default) uses all observations available at
#'   each horizon; `"fixed"` uses the same observations at all horizons, those
#'   available at the largest horizon.
#' @param nw_lag The bandwidth of the Newey-West and Driscoll-Kraay
#'   estimators. `NULL` (default) uses the horizon `h`. Lag `l` pairs
#'   observations `l` periods apart; in a panel, Newey-West pairs them within
#'   units.
#' @param cluster <[`tidy-select`][tidyselect::language]> A column with the
#'   clusters for `vcov = "cluster"` in a panel. `NULL` (default) clusters by
#'   unit.
#' @param smooth_order The order of the differences that the penalty of
#'   `estimator = "smooth"` shrinks: a large `lambda` pulls the response
#'   towards a polynomial of degree `smooth_order - 1` in the horizon, a
#'   line for `smooth_order = 2` and a parabola for the default
#'   `smooth_order = 3`.
#' @param smooth_lambda The amount of smoothing of `estimator = "smooth"`,
#'   unit-free and at least 0. `NULL` (default) chooses it by
#'   cross-validation from `0`, 33 values from `1e-4` to `1e4`, evenly
#'   spaced on the log scale, and `Inf`; a vector chooses among its values;
#'   a single number fixes it. `0` gives the ordinary local projection,
#'   `Inf` the polynomial of degree `smooth_order - 1` closest to it (Almon
#'   1965).
#' @param smooth_folds The number of blocks of consecutive shock dates for
#'   the cross-validation of `smooth_lambda`, at least 2 (default 5).
#' @param smooth_bands The bands of `estimator = "smooth"`: `"ols"`
#'   (default) uses the standard errors of the ordinary local projection,
#'   `"smooth"` those of the smooth estimate, with Newey-West and
#'   bandwidth `horizons`, taking `lambda` as fixed. Bands around the smooth
#'   estimate have no guarantee of coverage; see [lp()].
#' @param boot_reps The number of bootstrap replications of
#'   `inference = "bootstrap"`. `NULL` (default) uses 1000 for time series
#'   and 9999 for panels, where each replication is cheap and MacKinnon,
#'   Nielsen and Webb (2023) recommend at least 9999.
#' @param boot_weights The weights of the wild cluster bootstrap for panels:
#'   `"rademacher"` (default), +1 or -1 with equal probability, or `"webb"`,
#'   the six values plus or minus sqrt(3/2), 1 and sqrt(1/2) of Webb (2023),
#'   which give
#'   more distinct replications when there are few clusters. With
#'   Rademacher weights and at most `log2(boot_reps)` clusters, all sign
#'   vectors are used once instead of random draws.
#' @param threads The number of threads for the bootstrap replications
#'   (default 1). The results do not depend on it.
#'
#' @section Smoothing parameter:
#' The penalty is `lambda * s * TS * P`, with `s` the mean square of the
#' shock net of the controls and `TS` the number of observations summed over
#' the horizons, so `lambda` does not depend on the units of the shock. A
#' value of the R code of Barnichon and Brownlees (2019) corresponds to
#' `lambda / s` here. Cross-validation chooses the value with the smallest
#' mean squared prediction error over `smooth_folds` blocks of consecutive
#' shock dates (Section II.A of the paper); `lp()` warns if it is at the
#' edge of the grid, unless it is `0` or `Inf`.
#'
#' @references
#' Almon, S. (1965). The Distributed Lag Between Capital Appropriations and
#' Expenditures. *Econometrica* 33(1), 178-196. \doi{10.2307/1911894}
#'
#' Barnichon, R. and Brownlees, C. (2019). Impulse Response Estimation by
#' Smooth Local Projections. *Review of Economics and Statistics* 101(3),
#' 522-530. \doi{10.1162/rest_a_00778}
#'
#' MacKinnon, J. G., Nielsen, M. Ø. and Webb, M. D. (2023). Cluster-Robust
#' Inference: A Guide to Empirical Practice. *Journal of Econometrics*
#' 232(2), 272-299. \doi{10.1016/j.jeconom.2022.04.001}
#'
#' Webb, M. D. (2023). Reworking Wild Bootstrap-Based Inference for Clustered
#' Errors. *Canadian Journal of Economics* 56(3), 839-858.
#' \doi{10.1111/caje.12661}
#' @return An object with the options, for the `options` argument of `lp()`.
#' @export
#' @examples
#' lp_options(
#'   deterministic = "trend",
#'   sample = "fixed"
#' )
#'
#' lp(
#'   interest_rules_var_data,
#'   outcome = GDP_gap,
#'   shock = FF,
#'   lags = 4,
#'   horizons = 12,
#'   options = lp_options(
#'     deterministic = "trend",
#'     sample = "fixed"
#'   )
#' )
#'
#' # Smooth local projection with a line as the limit and a fixed lambda
#' lp(
#'   interest_rules_var_data,
#'   outcome = GDP_gap,
#'   shock = FF,
#'   lags = 4,
#'   horizons = 12,
#'   identify = recursive(order = c(GDP_gap, Infl, FF)),
#'   estimator = "smooth",
#'   options = lp_options(
#'     smooth_order = 2,
#'     smooth_lambda = 0.05
#'   )
#' )
lp_options <- function(deterministic = c("constant", "trend", "trend2", "none"),
                       sample = c("varying", "fixed"), nw_lag = NULL,
                       cluster = NULL, smooth_order = 3, smooth_lambda = NULL,
                       smooth_folds = 5,
                       smooth_bands = c("ols", "smooth"), boot_reps = NULL,
                       boot_weights = c("rademacher", "webb"), threads = 1) {
  given <- intersect(as.character(names(match.call())[-1]),
                     c(smooth_args, boot_args))
  call <- rlang::current_env()
  deterministic <- check_choice(deterministic,
                                c("constant", "trend", "trend2", "none"),
                                "deterministic", call)
  sample <- check_choice(sample, c("varying", "fixed"), "sample", call)
  if (!is.null(nw_lag)) nw_lag <- check_whole(nw_lag)
  smooth_order <- check_whole(smooth_order, min = 1)
  if (!is.null(smooth_lambda)) smooth_lambda <- check_lambda(smooth_lambda)
  if (!(is.numeric(smooth_folds) && length(smooth_folds) == 1 &&
        is.finite(smooth_folds) && smooth_folds == round(smooth_folds) &&
        smooth_folds >= 2)) {
    cli_abort(c(
      "{.arg smooth_folds} must be a whole number of at least 2.",
      "i" = "Cross-validation predicts each block of shock dates from the
             others."
    ))
  }
  smooth_folds <- as.integer(smooth_folds)
  smooth_bands <- check_choice(smooth_bands, c("ols", "smooth"),
                               "smooth_bands", call)
  if (!is.null(boot_reps)) boot_reps <- check_whole(boot_reps, min = 1)
  boot_weights <- check_choice(boot_weights, c("rademacher", "webb"),
                               "boot_weights", call)
  threads <- check_whole(threads, min = 1)
  lp_options_class(deterministic = deterministic, sample = sample,
                   nw_lag = nw_lag, cluster = rlang::enquo(cluster),
                   smooth_order = smooth_order,
                   smooth_lambda = smooth_lambda, smooth_folds = smooth_folds,
                   smooth_bands = smooth_bands, boot_reps = boot_reps,
                   boot_weights = boot_weights, threads = threads,
                   given = given)
}

# Settings that belong to estimator = "smooth" and inference = "bootstrap";
# lp() stops if they are set without it.
smooth_args <- c("smooth_order", "smooth_lambda", "smooth_folds",
                 "smooth_bands")
boot_args <- c("boot_reps", "boot_weights", "threads")

check_lambda <- function(x, arg = rlang::caller_arg(x),
                         call = rlang::caller_env()) {
  if (!is.numeric(x) || length(x) == 0 || anyNA(x) || any(x < 0)) {
    cli_abort(c(
      "{.arg {arg}} must contain non-negative numbers.",
      "i" = "Use a single value to fix the smoothing, or several values for
             cross-validation to choose from."
    ), call = call)
  }
  sort(unique(as.double(x)))
}


# Printing ----------------------------------------------------------------------

# Methods for generics of other packages: see the note in methods.R.

quo_label <- function(quo) {
  if (rlang::quo_is_null(quo)) NULL else rlang::as_label(quo)
}

print_fields <- function(title, fields) {
  fields <- fields[!vapply(fields, is.null, logical(1))]
  cat("<", title, ">\n", sep = "")
  width <- max(nchar(names(fields)))
  for (nm in names(fields)) {
    cat("  ", formatC(paste0(nm, ":"), width = -(width + 1)), " ",
        fields[[nm]], "\n", sep = "")
  }
}

S7::`method<-`(print, lp_recursive, value = function(x, ...) {
  print_fields("recursive identification", list(
    order  = quo_label(x@order) %||% "the outcomes, in the order given",
    method = x@method
  ))
  invisible(x)
})

S7::`method<-`(print, lp_iv, value = function(x, ...) {
  print_fields("identification with instruments",
               list(instruments = quo_label(x@instruments)))
  invisible(x)
})

S7::`method<-`(print, lp_state, value = function(x, ...) {
  print_fields("state dependence", list(
    x          = quo_label(x@x),
    transition = if (x@transition == "logistic") {
      paste0("logistic, gamma = ", format(x@gamma))
    } else {
      "none (x is the weight of the high regime)"
    },
    lag        = as.character(x@lag),
    labels     = paste0(x@labels[1], " (low x), ", x@labels[2], " (high x)"),
    difference = if (x@difference) "estimated" else NULL
  ))
  invisible(x)
})

S7::`method<-`(print, lp_asymmetry, value = function(x, ...) {
  print_fields("asymmetric responses", asymmetry_fields(x))
  invisible(x)
})

asymmetry_fields <- function(x) {
  unconditional <- x@response == "unconditional"
  list(
    response   = if (unconditional) {
      "unconditional, to shocks of +1 and -1"
    } else {
      "conditional, per unit of the positive and the negative part"
    },
    difference = if (x@difference) {
      if (unconditional) "sum of both responses" else "positive minus negative"
    }
  )
}

S7::`method<-`(print, lp_panel, value = function(x, ...) {
  print_fields("panel", list(
    id   = quo_label(x@id),
    time = quo_label(x@time),
    fixed_effects = x@fe
  ))
  invisible(x)
})

S7::`method<-`(print, lp_lag_select, value = function(x, ...) {
  print_fields("lag selection", list(
    criterion = x@criterion,
    max       = as.character(x@max)
  ))
  invisible(x)
})

S7::`method<-`(print, lp_lag_lengths, value = function(x, ...) {
  print_fields("lag lengths", list(
    default         = as.character(x@default),
    outcome         = as.character(x@outcome),
    shock           = as.character(x@shock),
    controls        = as.character(x@controls),
    contemporaneous = paste(x@contemporaneous, "and the value in t")
  ))
  invisible(x)
})

S7::`method<-`(print, lp_options_class, value = function(x, ...) {
  print_fields("lp options", list(
    deterministic = x@deterministic,
    sample        = x@sample,
    nw_lag        = if (is.null(x@nw_lag)) "horizon h" else as.character(x@nw_lag),
    cluster       = quo_label(x@cluster) %||% "unit",
    smooth_order  = if ("smooth_order" %in% x@given) {
      as.character(x@smooth_order)
    },
    smooth_lambda = if ("smooth_lambda" %in% x@given) {
      paste(format(x@smooth_lambda, digits = 3), collapse = ", ")
    },
    smooth_folds  = if ("smooth_folds" %in% x@given) {
      as.character(x@smooth_folds)
    },
    smooth_bands  = if ("smooth_bands" %in% x@given) x@smooth_bands,
    boot_reps     = if ("boot_reps" %in% x@given && !is.null(x@boot_reps)) {
      as.character(x@boot_reps)
    },
    boot_weights  = if ("boot_weights" %in% x@given) x@boot_weights,
    threads       = if ("threads" %in% x@given) as.character(x@threads)
  ))
  invisible(x)
})

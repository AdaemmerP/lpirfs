#' Estimate impulse responses with local projections
#'
#' `lp()` estimates impulse responses by local projections (Jordà 2005): for
#' each horizon \eqn{h = 0, \dots, H}{h = 0, ..., horizons}, one regression of the outcome in
#' \eqn{t + h}{t + h} on the shock in \eqn{t}{t} and lags of the variables. Standard errors come
#' from the influence functions of the responses. The article
#' [Methods](https://adaemmerp.github.io/lpirfs/articles/methods.html)
#' explains each option in detail.
#'
#' @section Lags:
#' The equation of each outcome contains lags `1, ..., lags` of the outcome,
#' the shock (with [recursive()]: all variables of the ordering), `controls`,
#' `contemporaneous` and the instruments of [iv()]. With the shock in `t`,
#' this is the lag-augmented local projection of Montiel Olea and
#' Plagborg-Møller (2021) if `lags` is at least the lag order of the system,
#' so choose it generously. The response of an outcome does not depend on
#' the other outcomes; variables in `controls` enter every equation.
#' [lag_lengths()] sets the number of lags per group, [select_lags()]
#' chooses it by an information criterion.
#'
#' @section Identification:
#' * `identify = NULL`: an observed shock.
#' * [recursive()]: the orthogonalized innovation of a variable in a
#'   recursive ordering. The projection controls for the variables ordered
#'   before it in `t` (Plagborg-Møller and Wolf 2021). With
#'   `method = "jorda"`, the responses are the coefficients on the first lags
#'   times the Cholesky shock matrix of a VAR (Jordà 2005); the uncertainty
#'   of the shock matrix is not in the standard errors.
#' * [iv()]: two-stage least squares with external instruments (Stock and
#'   Watson 2018). [glance()][generics::glance] reports the first-stage F
#'   statistic.
#' * [diff_in_diff()]: a binary treatment in a panel (Dube, Girardi, Jordà
#'   and Taylor 2025).
#'
#' @section States:
#' With [state()], the shock and all regressors except the constant are
#' interacted with the regime weights \eqn{1 - F_t}{1 - F_t} and \eqn{F_t}{F_t}. The result has
#' one row per regime and, with `difference = TRUE`, one for their
#' difference. If the state itself responds to the shock, the responses are
#' those to small shocks (Gonçalves, Herrera, Kilian and Pesavento 2024).
#'
#' @section Asymmetry:
#' With [asymmetry()], the shock enters together with its positive part
#' `max(x, 0)`, both in `t` and with their lags (Gonçalves, Herrera, Kilian
#' and Pesavento 2021, Section 5). By default the result has the responses to
#' shocks of +1 and -1, averaged over the distribution of the shock, and
#' with `difference = TRUE` their sum, which is zero if the response is
#' symmetric. These responses assume an i.i.d. shock and the right lag
#' order; `lp()` warns if the shock looks serially correlated. Unlike a
#' linear response, they depend on the size of the shock, so choose a size
#' within the range of the shock, for instance with `shock_size = "sd"`.
#' `response = "conditional"` gives the coefficients of the positive and the
#' negative part of the shock per unit, as in Tenreyro and Thwaites (2016).
#' For time series with an observed shock only.
#'
#' @section Panels:
#' With [panel()], the data are in long format, one row per unit and period.
#' Lags and leads stay within units, and the fixed effects are partialed
#' out, which gives the responses of a regression with dummies. Each unit
#' needs a row for every period between its first and last; use `NA` for
#' missing values. As in fixest, rows alone in their fixed-effect group are
#' left out. A shock that is the same for all units in a period cannot be
#' estimated with time fixed effects; use `fe = "individual"`, possibly with
#' `vcov = "DK"`. With few periods, unit fixed effects and lags of the
#' outcome bias the estimates (Nickell 1981).
#'
#' @section Difference-in-differences:
#' With `identify = diff_in_diff(pre = ...)`, `shock` is a binary treatment
#' and [panel()] needs `fe = "time"`. For \eqn{h = -\mathrm{pre}, \dots, H}{h = -pre, ..., horizons}, `lp()`
#' regresses \eqn{y_{t+h} - y_{t-1}}{y[t + h] - y[t - 1]} on the indicator of units entering
#' treatment in \eqn{t}{t}, among newly treated units and clean controls. `lags` may
#' be left out. [diff_in_diff()] describes the samples, weights and
#' baselines.
#'
#' @section Transformations:
#' `"long_diff"` is the long-difference local projection of Jordà and Taylor
#' (2025): \eqn{y_{t+h} - y_{t-1}}{y[t + h] - y[t - 1]} on the shock and the
#' lags of the first difference of the outcome; the shock and the controls
#' enter as given. It is not available with [recursive()], and the outcome
#' cannot also be the shock or a control. With `"level"` and `lags >= 1`,
#' \eqn{y_{t-1}}{y[t - 1]} is a regressor, so the response is that of the long
#' difference with lags in levels.
#'
#' @section Standard errors:
#' With `vcov = NULL`, time series use `"HC1"` where lag augmentation makes
#' it valid (Montiel Olea and Plagborg-Møller 2021): an observed shock,
#' `recursive(method = "controls")` or [iv()], with at least one lag of the
#' shock and without `state`; with [asymmetry()], the standard errors of
#' the unconditional responses include the estimation of the mean effect
#' of the shock on its positive part. Otherwise they use Newey-West
#' (`"NW"`) with bandwidth `h` at horizon `h`. Panels cluster by unit;
#' `"twoway"` clusters by unit and period (Cameron, Gelbach and Miller 2011)
#' and `"DK"` is Driscoll and Kraay (1998). Small-sample corrections follow
#' [fixest::feols()]. With `shock_size = "sd"`, the standard deviation is
#' treated as known.
#'
#' @section Estimators, bands and bootstrap:
#' * `estimator = "bias_corrected"` removes the small-sample bias of order
#'   \eqn{1/T}{1/T} (Herbst and Johannsen 2024). Standard errors stay those of least
#'   squares; `glance()` keeps the uncorrected responses in `ols.estimate`.
#'   For time series with an observed shock or
#'   `recursive(method = "controls")`, `lags >= 1` and no `state`.
#' * `estimator = "smooth"` smooths each response across horizons with
#'   penalized B-splines, the penalty chosen by cross-validation (Barnichon
#'   and Brownlees 2019); see [lp_options()]. It is a tool for point
#'   estimates: bands around the smooth estimate have no guarantee of
#'   coverage (Montiel Olea, Plagborg-Møller, Qian and Wolf 2026), so by
#'   default the bands are those of the ordinary local projection. Not for
#'   panels or `recursive(method = "jorda")`.
#' * `bands = "supt"` gives simultaneous bands that cover the whole response
#'   with probability `level` (Montiel Olea and Plagborg-Møller 2019). They
#'   use the correlation of the estimates across horizons, which `vcov()`
#'   returns.
#' * `inference = "bootstrap"`: for time series, percentile-t bands from a
#'   bias-corrected recursive VAR bootstrap (Montiel Olea and
#'   Plagborg-Møller 2021), for an observed shock or [recursive()] with the
#'   same number of lags for all variables. For panels, the wild cluster
#'   bootstrap-t with the null imposed (Cameron, Gelbach and Miller 2008;
#'   Roodman, Nielsen, MacKinnon and Webb 2019), which stays reliable with
#'   few clusters or few treated clusters; for an observed shock or
#'   `diff_in_diff(weights = "variance")`. Call [set.seed()] first for
#'   reproducible bands. Estimates, standard errors and `vcov()` stay
#'   analytic.
#' * `tidy(fit, significance = TRUE)` adds significance bands around zero
#'   (Inoue, Jordà and Kuersteiner 2026): if the response leaves its band at
#'   any horizon, the hypothesis of no effect at all horizons is rejected.
#'
#' For time series, Montiel Olea, Plagborg-Møller, Qian and Wolf (2026,
#' Section VII) recommend bias-corrected estimates with bootstrap bands.
#' They are not the default because they cover fewer models and depend on
#' random numbers. Combinations that are not available stop with a message.
#'
#' @section Coefficients and binary outcomes:
#' The result holds the responses, not the coefficients of the lags and
#' controls. To see them, estimate one horizon with [lm()][stats::lm] and
#' the data from [model.frame()][lp_equation], as in the examples. A binary
#' outcome gives a linear probability model.
#'
#' @section Functions with the same name:
#' lpSolve and mgcv also have `lp()`, and fixest has `panel()`. If another
#' package masks them, call `lpirfs::lp()` and `lpirfs::panel()`; `lp()`
#' stops if `panel()` in its call comes from another package.
#'
#' @param data A data frame with the variables in columns and the periods in
#'   rows, in time order and without gaps. Tibbles and data.tables work as
#'   well. For [panel()], one row per unit and period, in any order.
#' @param outcome <[`tidy-select`][tidyselect::language]> One or more response
#'   variables.
#' @param shock <[`tidy-select`][tidyselect::language]> The shock. Without
#'   `identify`, exactly one observed shock variable. With [recursive()], a
#'   subset of the ordering; `NULL` (default) estimates the responses to all
#'   variables of the ordering. With [diff_in_diff()], the binary treatment
#'   indicator.
#' @param lags The number of lags `p` of the variables in each equation: a
#'   whole number `>= 0`, [lag_lengths()] for a number per group of
#'   variables, or [select_lags()]. There is no default; typical values are
#'   2 for annual, 4 for quarterly and 12 for monthly data. With
#'   [diff_in_diff()] it may be left out, for no lags.
#' @param controls <[`tidy-select`][tidyselect::language]> Further variables
#'   that enter every equation with their lags `1, ..., p`.
#' @param contemporaneous <[`tidy-select`][tidyselect::language]> Control
#'   variables that also enter with their value in `t`. Only for variables
#'   that the shock does not move in the same period. With [recursive()]
#'   they are ordered before all variables of the ordering; not available
#'   with `recursive(method = "jorda")`, whose regressions are dated one
#'   period after the shock.
#' @param horizons The largest horizon \eqn{H}{H}; responses are estimated for
#'   \eqn{h = 0, 1, \dots, H}{h = 0, 1, ..., H}, with [diff_in_diff()] also for the horizons before
#'   the treatment.
#' @param identify `NULL` for an observed shock, [recursive()], [iv()] or
#'   [diff_in_diff()].
#' @param state `NULL`, or [state()] for responses that differ between two
#'   regimes.
#' @param asymmetry `NULL`, or [asymmetry()] for responses that differ
#'   between positive and negative shocks.
#' @param panel `NULL` for a time series, or [panel()] for panel data with
#'   fixed effects.
#' @param transform The outcome at horizon \eqn{h}{h}: `"level"` is \eqn{y_{t+h}}{y[t + h]},
#'   `"long_diff"` is \eqn{y_{t+h} - y_{t-1}}{y[t + h] - y[t - 1]}, with lags of the first
#'   difference of the outcome, and `"cumulative"` is
#'   \eqn{y_t + \dots + y_{t+h}}{y[t] + ... + y[t + h]}; see the section on transformations.
#' @param shock_size `"unit"` for a shock that moves the shock variable by
#'   one unit, `"sd"` for a shock of one standard deviation: of the shock
#'   variable for an observed shock, of the orthogonalized innovation with
#'   [recursive()].
#' @param vcov `NULL` for the default described below, or one of `"HC0"`,
#'   `"HC1"`, `"NW"` (Newey-West) and `"iid"`; for panels also `"cluster"`,
#'   `"twoway"` and `"DK"` (Driscoll-Kraay).
#' @param level The confidence levels of the bands, numbers between 0 and 1.
#' @param estimator `"ols"` for least squares (two-stage with [iv()]) at
#'   each horizon, `"bias_corrected"` for least squares with the bias
#'   correction of Herbst and Johannsen (2024) and `"smooth"` for smooth
#'   local projections; see the section on estimators.
#' @param bands `"pointwise"` for bands that hold at each horizon, `"supt"`
#'   for simultaneous bands that hold at all horizons of a response
#'   together.
#' @param inference `"analytic"` for bands from the standard errors,
#'   `"bootstrap"` for bands from a recursive VAR bootstrap (time series)
#'   or a wild cluster bootstrap (panels).
#' @param options Further settings from [lp_options()].
#'
#' @return An object with the impulse responses. Use [tidy()][generics::tidy]
#'   for a data frame with estimates, standard errors and bands,
#'   [autoplot()][ggplot2::autoplot] or `plot()` for figures, `summary()`
#'   for tables and [glance()][generics::glance] for the diagnostics of each
#'   regression. `coef()`, `confint()`, `vcov()` and `nobs()` work as for
#'   other models.
#'
#' @references
#' Barnichon, R. and Brownlees, C. (2019). Impulse Response Estimation by
#' Smooth Local Projections. *Review of Economics and Statistics* 101(3),
#' 522-530. \doi{10.1162/rest_a_00778}
#'
#' Cameron, A. C., Gelbach, J. B. and Miller, D. L. (2008). Bootstrap-Based
#' Improvements for Inference with Clustered Errors. *Review of Economics and
#' Statistics* 90(3), 414-427. \doi{10.1162/rest.90.3.414}
#'
#' Cameron, A. C., Gelbach, J. B. and Miller, D. L. (2011). Robust Inference
#' With Multiway Clustering. *Journal of Business & Economic Statistics*
#' 29(2), 238-249. \doi{10.1198/jbes.2010.07136}
#'
#' Driscoll, J. C. and Kraay, A. C. (1998). Consistent Covariance Matrix
#' Estimation With Spatially Dependent Panel Data. *Review of Economics and
#' Statistics* 80(4), 549-560. \doi{10.1162/003465398557825}
#'
#' Dube, A., Girardi, D., Jordà, Ò. and Taylor, A. M. (2025). A Local
#' Projections Approach to Difference-in-Differences. *Journal of Applied
#' Econometrics* 40(7), 741-758. \doi{10.1002/jae.70000}
#'
#' Gonçalves, S., Herrera, A. M., Kilian, L. and Pesavento, E. (2021).
#' Impulse Response Analysis for Structural Dynamic Models with Nonlinear
#' Regressors. *Journal of Econometrics* 225(1), 107-130.
#' \doi{10.1016/j.jeconom.2021.06.009}
#'
#' Gonçalves, S., Herrera, A. M., Kilian, L. and Pesavento, E. (2024).
#' State-Dependent Local Projections. *Journal of Econometrics* 244(2),
#' 105702. \doi{10.1016/j.jeconom.2024.105702}
#'
#' Herbst, E. P. and Johannsen, B. K. (2024). Bias in Local Projections.
#' *Journal of Econometrics* 240(1), 105655.
#' \doi{10.1016/j.jeconom.2024.105655}
#'
#' Inoue, A., Jordà, Ò. and Kuersteiner, G. M. (2026). Inference for Local
#' Projections. *Econometrics Journal* 29(1), 2-26.
#' \doi{10.1093/ectj/utaf004}
#'
#' Jordà, Ò. (2005). Estimation and Inference of Impulse Responses by Local
#' Projections. *American Economic Review* 95(1), 161-182.
#' \doi{10.1257/0002828053828518}
#'
#' Jordà, Ò. and Taylor, A. M. (2025). Local Projections. *Journal of
#' Economic Literature* 63(1), 59-110. \doi{10.1257/jel.20241521}
#'
#' Montiel Olea, J. L. and Plagborg-Møller, M. (2019). Simultaneous
#' Confidence Bands: Theory, Implementation, and an Application to SVARs.
#' *Journal of Applied Econometrics* 34(1), 1-17. \doi{10.1002/jae.2656}
#'
#' Montiel Olea, J. L. and Plagborg-Møller, M. (2021). Local Projection
#' Inference Is Simpler and More Robust Than You Think. *Econometrica* 89(4),
#' 1789-1823. \doi{10.3982/ECTA18756}
#'
#' Montiel Olea, J. L., Plagborg-Møller, M., Qian, E. and Wolf, C. K. (2026).
#' Local Projections or Vector Autoregressions? A Primer for Macroeconomists.
#' *NBER Macroeconomics Annual* 40, 111-152. \doi{10.1086/738945}
#'
#' Nickell, S. (1981). Biases in Dynamic Models with Fixed Effects.
#' *Econometrica* 49(6), 1417-1426. \doi{10.2307/1911408}
#'
#' Plagborg-Møller, M. and Wolf, C. K. (2021). Local Projections and VARs
#' Estimate the Same Impulse Responses. *Econometrica* 89(2), 955-980.
#' \doi{10.3982/ECTA17813}
#'
#' Ramey, V. A. and Zubairy, S. (2018). Government Spending Multipliers in
#' Good Times and in Bad: Evidence from US Historical Data. *Journal of
#' Political Economy* 126(2), 850-901. \doi{10.1086/696277}
#'
#' Roodman, D., Nielsen, M. Ø., MacKinnon, J. G. and Webb, M. D. (2019). Fast
#' and Wild: Bootstrap Inference in Stata Using boottest. *Stata Journal*
#' 19(1), 4-60. \doi{10.1177/1536867X19830877}
#'
#' Stock, J. H. and Watson, M. W. (2018). Identification and Estimation of
#' Dynamic Causal Effects in Macroeconomics Using External Instruments.
#' *Economic Journal* 128(610), 917-948. \doi{10.1111/ecoj.12593}
#'
#' Tenreyro, S. and Thwaites, G. (2016). Pushing on a String: US Monetary
#' Policy Is Less Powerful in Recessions. *American Economic Journal:
#' Macroeconomics* 8(4), 43-74. \doi{10.1257/mac.20150016}
#' @export
#' @examples
#' # All shocks, identified recursively in the order of the outcomes
#' fit <- lp(
#'   interest_rules_var_data,
#'   outcome = c(GDP_gap, Infl, FF),
#'   lags = 4,
#'   horizons = 12,
#'   identify = recursive()
#' )
#' fit
#' tidy(fit)
#' autoplot(fit)
#'
#' # Simultaneous bands, with significance bands around zero
#' fit <- lp(
#'   interest_rules_var_data,
#'   outcome = c(GDP_gap, Infl, FF),
#'   shock = FF,
#'   lags = 4,
#'   horizons = 12,
#'   identify = recursive(),
#'   bands = "supt"
#' )
#' autoplot(fit, significance = TRUE)
#'
#' # The method of Jordà (2005) with the shock matrix of a VAR
#' lp(
#'   interest_rules_var_data,
#'   outcome = c(GDP_gap, Infl, FF),
#'   lags = 4,
#'   horizons = 12,
#'   identify = recursive(method = "jorda")
#' )
#'
#' # Observed shock with two states, after Ramey and Zubairy (2018)
#' rz <- ag_data[-(1:6), ]
#' lp(
#'   rz,
#'   outcome = c(Gov, Tax, GDP),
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
#'
#' # Responses to positive and negative spending shocks of one standard
#' # deviation, with their sum as a check of symmetry
#' lp(
#'   rz,
#'   outcome = c(Gov, GDP),
#'   shock = Gov_shock_mean,
#'   lags = 4,
#'   horizons = 12,
#'   shock_size = "sd",
#'   asymmetry = asymmetry(difference = TRUE)
#' )
#'
#' # Smooth local projection of output growth on a monetary policy shock
#' # (Barnichon and Brownlees 2019), with a line as the limit
#' fit <- lp(
#'   us_macro,
#'   outcome = yg,
#'   shock = ir,
#'   lags = 4,
#'   horizons = 20,
#'   identify = recursive(order = c(yg, pi, ir)),
#'   estimator = "smooth",
#'   options = lp_options(smooth_order = 2)
#' )
#' fit
#' autoplot(fit)
#'
#' # Bias-corrected responses to a monetary policy shock
#' # (Herbst and Johannsen 2024)
#' fit <- lp(
#'   interest_rules_var_data,
#'   outcome = c(GDP_gap, Infl, FF),
#'   shock = FF,
#'   lags = 4,
#'   horizons = 12,
#'   identify = recursive(),
#'   estimator = "bias_corrected"
#' )
#' fit
#' head(glance(fit)[c("outcome", "h", "ols.estimate")])
#'
#' # Bootstrap bands for the bias-corrected responses, as recommended by
#' # Montiel Olea, Plagborg-Møller, Qian and Wolf (2026); 200 samples to
#' # keep the example short
#' set.seed(1)
#' fit <- lp(
#'   interest_rules_var_data,
#'   outcome = c(GDP_gap, Infl, FF),
#'   shock = FF,
#'   lags = 4,
#'   horizons = 12,
#'   identify = recursive(),
#'   estimator = "bias_corrected",
#'   inference = "bootstrap",
#'   options = lp_options(boot_reps = 200)
#' )
#' fit
#' autoplot(fit)
#'
#' # Government spending, instrumented by the identified shock
#' lp(
#'   ag_data,
#'   outcome = GDP,
#'   shock = Gov,
#'   lags = 4,
#'   identify = iv(Gov_shock_mean)
#' )
#'
#' # Panel with unit and time fixed effects and Driscoll-Kraay standard
#' # errors
#' lp(
#'   sim_panel,
#'   outcome = y,
#'   shock = x,
#'   lags = 2,
#'   panel = panel(id, year, fe = "twoways"),
#'   vcov = "DK"
#' )
#'
#' # The coefficients of all regressors at horizon 4, with lm(); the
#' # coefficient of FF is the response at h = 4
#' fit <- lp(
#'   interest_rules_var_data,
#'   outcome = GDP_gap,
#'   shock = FF,
#'   lags = 2,
#'   horizons = 4
#' )
#' coef(fit)
#' d <- model.frame(fit, h = 4)
#' coef(lm(GDP_gap_h4 ~ ., data = d))
lp <- function(data, outcome, shock = NULL, lags, controls = NULL,
               contemporaneous = NULL, horizons = 20, identify = NULL,
               state = NULL, asymmetry = NULL, panel = NULL,
               transform = c("level", "long_diff", "cumulative"),
               shock_size = c("unit", "sd"), vcov = NULL,
               level = c(0.68, 0.90),
               estimator = c("ols", "bias_corrected", "smooth"),
               bands = c("pointwise", "supt"),
               inference = c("analytic", "bootstrap"),
               options = lp_options()) {
  call <- match.call()
  check_panel_call(substitute(panel), parent.frame(), rlang::current_env())
  spec <- resolve_spec(data, rlang::enquo(outcome), rlang::enquo(shock), lags,
                       rlang::enquo(controls), rlang::enquo(contemporaneous),
                       horizons, identify, state, panel, transform,
                       shock_size, vcov, level, options, bands = bands,
                       estimator = estimator, inference = inference,
                       asymmetry = asymmetry, call = rlang::current_env())
  estimate_lp(spec, call, error_call = rlang::current_env())
}

estimate_lp <- function(spec, call, error_call = rlang::caller_env()) {
  type <- identification_type(spec@identify)
  if (type == "did") return(estimate_did(spec, call, error_call))
  is_panel <- !is.null(spec@panel)

  # Lag length per group; select_lags() chooses one for all.
  p <- lag_vector(if (S7::S7_inherits(spec@lags, lp_lag_select)) {
    choose_lags(spec)
  } else {
    spec@lags
  })
  d <- if (type == "recursive_jorda") shock_matrix(spec, p, error_call) else NULL
  if (spec@bands == "supt") check_supt_storage(spec, p, error_call)
  frames <- design_frames(spec, p)
  rows <- if (spec@options@sample == "fixed") fixed_rows(spec, p, d, frames)
  size <- shock_scale(spec, p, rows)
  # The unconditional response of asymmetry() averages over the shocks of
  # the sample at h = 0 and sets the size of the shock itself.
  A <- if (unconditional_asymmetry(spec)) {
    asymmetry_mean(spec, p, rows, frames, size)
  }
  for (g in seq_along(frames)) {
    frames[[g]]$loadings <- design_loadings(frames[[g]], spec, d, A)
  }
  significance <- significance_available(spec)
  # Estimators that combine the horizons afterwards keep the fits.
  keep <- keeps_fits(spec@estimator)
  kept <- if (keep) vector("list", spec@horizons + 1)

  irf <- diag <- null_pieces <- list()
  influence <- vector("list", spec@horizons + 1)
  names(influence) <- paste0("h", 0:spec@horizons)
  # With a fixed sample the demeaned regressors are the same at every horizon.
  cache <- if (is_panel && !is.null(rows)) new.env() else NULL
  stored_bytes <- 0
  wild <- is_panel && spec@inference == "bootstrap"
  wild_regs <- list()
  estimator <- spec@estimator
  vcov <- spec@vcov
  unit_scale <- type == "recursive_jorda" || !is.null(A)

  for (h in 0:spec@horizons) {
    if (type == "recursive_jorda" && h == 0) {
      irf[[length(irf) + 1]] <- impact_rows(d, spec@outcome,
                                            regime_contrasts(spec))
      null_pieces[[length(irf)]] <- list(
        rows = length(irf[[length(irf)]]$estimate)
      )
      next
    }
    infl_h <- list()
    designs <- build_designs(spec, h, p, d, rows, frames, A)
    for (g in seq_along(designs)) {
      des <- designs[[g]]
      if (is_panel) des <- count_fixed_effects(des, spec)
      check_design_size(des, error_call)
      if (is_panel) {
        des <- absorb_fixed_effects(des, spec, cache, key = as.character(g))
      }
      fit <- lp_estimate(estimator, des)
      if (!is.null(A)) {
        aug <- add_asymmetry_influence(fit, des, A, spec@shock_positive)
        fit <- aug$fit
        des <- aug$des
      }
      V   <- lp_variance(vcov, fit, des, h)

      tg <- des$targets
      scale <- if (unit_scale) {
        rep(1, nrow(tg))
      } else {
        unname(size[tg$shock])
      }
      est <- fit$estimate * scale
      se  <- se_targets(V) * scale

      irf[[length(irf) + 1]] <- list(
        outcome   = rep(colnames(est), each = nrow(est)),
        shock     = rep(tg$shock, times = ncol(est)),
        state     = rep(tg$state, times = ncol(est)),
        h         = rep(h, length(est)),
        estimate  = as.vector(est),
        std.error = as.vector(se),
        nobs      = rep(fit$n, length(est))
      )
      null_pieces[[length(irf)]] <- if (significance) {
        null_piece(fit, des$time, scale)
      } else {
        list(rows = length(est))
      }
      diag[[length(diag) + 1]] <- diagnostic_rows(fit, des, type, h, spec)
      if (wild) {
        wild_regs[[length(wild_regs) + 1]] <- wild_regression(
          des, fit, V, spec, wild_key(colnames(est), h), unname(scale[1])
        )
      }
      # psi is n x targets x outcomes; scale runs along the targets.
      psi <- fit$psi
      if (any(scale != 1)) psi <- psi * rep(scale, each = dim(psi)[1])
      if (is_panel) {
        infl <- panel_influence(psi, des, vcov)
        if (infl$level == "observation") stored_bytes <- stored_bytes + 8 * length(psi)
      } else {
        infl <- list(time = des$time, psi = psi)
      }
      infl_h[[length(infl_h) + 1]] <- infl
      if (keep && keeps_fits(estimator, h)) {
        kept[[h + 1]][[g]] <- list(des = des, fit = fit, scale = scale)
      }
    }
    influence[[h + 1]] <- infl_h
  }
  if (stored_bytes > influence_max_bytes) influence <- drop_influence(influence)

  irf <- bind_columns(irf, frame = FALSE)
  warn_negative_variance(irf$estimate, irf$std.error, vcov, irf$h)
  # The bandwidth of the significance bands is the largest horizon, as in the
  # replication code of Inoue, Jorda and Kuersteiner (2026), whatever `vcov`.
  sig <- null_se(null_pieces, spec@horizons)
  irf$sig.se <- ifelse(!is.na(sig) & !is.na(irf$std.error) &
                         irf$std.error == 0, 0, sig)
  irf  <- sort_irf(irf[c(setdiff(names(irf), c("sig.se", "nobs")),
                         "sig.se", "nobs")], spec)
  diag <- bind_columns(diag)
  if (isTRUE(attr(frames, "merged"))) diag <- sort_diagnostics(diag, spec, p)

  attr(d, "nobs") <- NULL
  critical <- list2DF(list(outcome = character(0), shock = character(0),
                           state = character(0), level = numeric(0),
                           critical = numeric(0)))
  fit <- lp_result(irf = irf, influence = influence, diagnostics = diag,
                   shock_matrix = d, critical = critical,
                   lags = p, bootstrap = NULL, spec = spec,
                   call = call)
  fit <- lp_combine(spec@estimator, fit, kept, error_call)
  if (wild) {
    fit <- wild_inference(fit, wild_regs, call = error_call)
  } else if (spec@inference == "bootstrap") {
    fit <- boot_inference(fit, p, error_call)
  } else if (spec@bands == "supt") {
    fit@critical <- supt_critical(fit, spec@level, error_call)
  }
  fit
}

unconditional_asymmetry <- function(spec) {
  !is.null(spec@asymmetry) && spec@asymmetry@response == "unconditional"
}

# A(delta) = mean of f(x_t + delta) - f(x_t), f(x) = max(x, 0), over the
# shock dates of the regressions at h = 0, for delta = +size and -size
# (Goncalves, Herrera, Kilian and Pesavento 2021, Algorithm, step ii).
# Returns the sizes, the means, the dates and the terms a_t.
asymmetry_mean <- function(spec, p, rows, frames, size) {
  time <- sort(unique(unlist(lapply(
    build_designs(spec, 0, p, rows = rows, frames = frames), `[[`, "time"
  ))))
  x <- spec@data[[spec@shock]][time]
  delta <- c(1, -1) * unname(size[spec@shock])
  a <- vapply(delta, function(dl) pmax(x + dl, 0) - pmax(x, 0),
              numeric(length(x)))
  a <- matrix(a, length(x))
  list(delta = delta, mean = colMeans(a), time = time, a = a)
}

# Influence functions of the unconditional response with the estimation of
# A(delta). With theta = pi_x delta + pi_f A(delta), theta_hat - theta is
# approximately c' (beta_hat - beta) + pi_f (A_hat - A), and
# A_hat - A = sum_t (a_t - A) / n_A, so each date of the sample of A_hat
# adds pi_f (a_t - A_hat) / n_A. The rows become the union of the dates of
# the regression and of A_hat, which may reach beyond the regression at
# horizon h; the small-sample factors keep the regression's n and m.
add_asymmetry_influence <- function(fit, des, A, positive) {
  target <- sub(".*:", "", colnames(des$C))
  w <- cbind(positive = A$a[, 1] - A$mean[1],
             negative = A$a[, 2] - A$mean[2],
             sum      = rowSums(A$a) - sum(A$mean))
  dev <- w[, target, drop = FALSE] / length(A$time)
  pf <- fit$coef[match(positive, rownames(fit$coef)), ]
  fit$vcov_iid <- iid_variance(fit)

  time <- sort(union(des$time, A$time))
  d <- dim(fit$psi)
  psi <- array(0, c(length(time), d[2], d[3]), dimnames = dimnames(fit$psi))
  r_fit <- match(des$time, time)
  r_A <- match(A$time, time)
  for (k in seq_len(d[3])) {
    psi[r_fit, , k] <- fit$psi[, , k]
    psi[r_A, , k] <- psi[r_A, , k] + dev * pf[k]
    fit$vcov_iid[, , k] <- fit$vcov_iid[, , k] + crossprod(dev) * pf[k]^2
  }
  fit$psi <- psi
  des$time <- time
  list(fit = fit, des = des)
}

vcov_name <- function(vcov) {
  if (S7::S7_inherits(vcov, lp_vcov_hc)) return(vcov@type)
  if (S7::S7_inherits(vcov, lp_vcov_iid)) return("iid")
  if (S7::S7_inherits(vcov, lp_vcov_nw)) return("NW")
  if (S7::S7_inherits(vcov, lp_vcov_dk)) return("DK")
  if (vcov@type == "one") "cluster" else "twoway"
}

# Sup-t bands need the influence functions of all horizons. In a panel with
# standard errors that sum them per observation, they are kept only up to
# influence_max_bytes; the bound counts the rows of complete data.
check_supt_storage <- function(spec, p, call) {
  if (is.null(spec@panel) || S7::S7_inherits(spec@vcov, lp_vcov_dk) ||
      (S7::S7_inherits(spec@vcov, lp_vcov_cluster) && spec@vcov@type == "one")) {
    return(invisible())
  }
  periods <- tabulate(unit_codes(spec))
  rows <- sum(vapply(0:spec@horizons, function(h) {
    sum(pmax(periods - max(p) - h, 0))
  }, numeric(1)))
  targets <- length(spec@shock) * ncol(regime_contrasts(spec))
  bytes <- 8 * rows * targets * length(spec@outcome)
  if (bytes > influence_max_bytes) {
    cli_abort(c(
      "{.code bands = \"supt\"} needs the influence functions of all
       horizons, which would take more than 50 MB with
       {.code vcov = \"{vcov_name(spec@vcov)}\"}.",
      "i" = "Use {.code vcov = \"cluster\"} or {.code vcov = \"DK\"}, which
             store them per cluster or period, or reduce {.arg horizons}."
    ), call = call)
  }
}

# Responses at h = 0 for the method of Jorda (2005): the shock matrix, taken
# as known, from the observations of the VAR, the same in every regime.
impact_rows <- function(d, outcomes, K) {
  n <- attr(d, "nobs")
  d <- d[outcomes, , drop = FALSE]
  bind_columns(lapply(seq_len(ncol(K)), function(r) {
    list(
      outcome   = rep(rownames(d), times = ncol(d)),
      shock     = rep(colnames(d), each = nrow(d)),
      state     = rep(colnames(K)[r], length(d)),
      h         = rep(0, length(d)),
      estimate  = as.vector(d) * sum(K[, r]),
      std.error = rep(0, length(d)),
      nobs      = rep(n, length(d))
    )
  }), frame = FALSE)
}

# One row per regression. The projections of the method of Jorda (2005)
# serve all shocks at once, so their shock is NA; a regression with states
# serves both regimes, so its state is NA. With iv() the first-stage F
# statistic of the excluded instruments is reported, per regime with states.
diagnostic_rows <- function(fit, des, type, h, spec) {
  one <- function(stats, shock, fixed = FALSE, state = NA_character_,
                  f = NA_real_) {
    k <- nrow(stats)
    r2  <- unname(stats[, "r2"])
    adj <- unname(stats[, "adj_r2"])
    r2[fixed] <- adj[fixed] <- NA_real_
    list(
      outcome       = rownames(stats),
      shock         = rep(shock, length.out = k),
      state         = rep(state, length.out = k),
      h             = rep(h, k),
      r.squared     = r2,
      adj.r.squared = adj,
      first_stage_F = rep(f, length.out = k),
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
  if (type == "recursive_jorda") return(one(fit$stats, NA_character_))
  if (type == "iv") {
    f <- first_stage_f(des, fit)
    if (is.null(spec@state)) return(one(fit$stats, spec@shock, f = f))
    return(bind_columns(lapply(seq_along(f), function(a) {
      one(fit$stats, spec@shock, state = spec@state@labels[a], f = f[a])
    }), frame = FALSE))
  }
  one(fit$stats, spec@shock)
}

# F statistic of the excluded instruments in the first stage of each
# endogenous regressor, with the exogenous regressors partialed out. In a
# panel the parameters absorbed by the fixed effects count in the degrees of
# freedom. The sums of squared residuals come from the fit when it has them.
first_stage_f <- function(des, fit = NULL) {
  X <- des$X
  Z <- des$Z
  endo <- setdiff(colnames(X), colnames(Z))
  exo  <- intersect(colnames(X), colnames(Z))
  q  <- ncol(Z) - length(exo)
  k_fe <- des$k_fe %||% 0
  fs <- fit$first_stage
  if (!is.null(fs)) {
    return(unname((fs$ssr_excluded / q) /
                    (fs$ssr_all / (nrow(Z) - fs$rank_z - k_fe))))
  }
  Xe <- X[, endo, drop = FALSE]
  ssr <- function(M) {
    if (ncol(M) == 0) return(colSums(Xe^2))
    colSums(qr.resid(qr(M), Xe)^2)
  }
  qz <- qr(Z)
  ssr_u <- ssr(Z)
  unname(((ssr(Z[, exo, drop = FALSE]) - ssr_u) / q) /
           (ssr_u / (nrow(Z) - qz$rank - k_fe)))
}

check_design_size <- function(des, call) {
  k_fe <- des$k_fe %||% 0
  if (nrow(des$X) <= ncol(des$X) + k_fe) {
    absorbed <- if (k_fe > 0) " and {k_fe} fixed effect{?s}" else ""
    cli_abort(c(
      "Too few complete observations at horizon {des$h}.",
      "x" = paste0("The regression for {.var {des$outcomes}} has {nrow(des$X)}
             observation{?s} for {ncol(des$X)} regressors", absorbed, "."),
      "i" = if (isTRUE(des$singletons > 0)) {
        "{des$singletons} row{?s} alone in {?its/their} fixed-effect group
         {?was/were} left out; {?it does/they do} not identify the
         coefficients."
      },
      "i" = "Reduce {.arg horizons} or {.arg lags}, or check the data for
             missing values."
    ), call = call)
  }
}

# Per-observation influence functions of panels are kept up to this size.
influence_max_bytes <- 50e6

# Above the size limit, the influence functions per observation are not kept;
# print() says so.
drop_influence <- function(influence) {
  out <- lapply(influence, function(infl_h) {
    lapply(infl_h, function(x) if (x$level == "observation") NULL else x)
  })
  attr(out, "dropped") <- TRUE
  out
}

# Influence functions of a panel design at the level at which the variance
# estimator sums them: per period for Driscoll-Kraay, per cluster for
# clustered errors, otherwise per observation.
panel_influence <- function(psi, des, vcov) {
  sum_by <- function(by) {
    d <- dim(psi)
    S <- rowsum(matrix(psi, d[1]), by, reorder = TRUE)
    array(S, c(nrow(S), d[2], d[3]),
          dimnames = c(list(rownames(S)), dimnames(psi)[2:3]))
  }
  if (S7::S7_inherits(vcov, lp_vcov_dk)) {
    return(list(level = "period", psi = sum_by(des$period)))
  }
  if (S7::S7_inherits(vcov, lp_vcov_cluster) && vcov@type == "one") {
    return(list(level = "cluster", psi = sum_by(des$cluster)))
  }
  list(level = "observation", unit = des$unit, period = des$period, psi = psi)
}

# Stack pieces given as lists of equally long columns; one data frame at the
# end instead of one per regression.
bind_columns <- function(pieces, frame = TRUE) {
  cols <- names(pieces[[1]])
  out <- lapply(stats::setNames(cols, cols), function(col) {
    unlist(lapply(pieces, `[[`, col), use.names = FALSE)
  })
  if ("h" %in% cols) out$h <- as.integer(out$h)
  if ("nobs" %in% cols) out$nobs <- as.integer(out$nobs)
  if (frame) list2DF(out) else out
}

# Diagnostics of each horizon in the order of the groups of outcomes before
# design_groups() merged those that share their regressors.
sort_diagnostics <- function(diag, spec, p) {
  groups <- design_groups(spec, p, merge = FALSE)
  group_of <- rep(seq_along(groups), lengths(lapply(groups, `[[`, "outcomes")))
  names(group_of) <- unlist(lapply(groups, `[[`, "outcomes"))
  diag <- diag[base::order(diag$h, group_of[diag$outcome]), , drop = FALSE]
  rownames(diag) <- NULL
  diag
}

# Rows by outcome, shock and state in the order of the call, then by
# horizon.
sort_irf <- function(irf, spec) {
  states <- colnames(regime_contrasts(spec))
  o <- base::order(match(irf$outcome, spec@outcome),
                   match(irf$shock, spec@shock),
                   match(irf$state, states), irf$h)
  list2DF(lapply(irf, `[`, o))
}

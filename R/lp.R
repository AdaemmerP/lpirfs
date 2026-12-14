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
#' ordering), of `controls`, of `contemporaneous` and of the instruments of
#' [iv()]. Together with the shock in `t`, this is the lag-augmented local
#' projection of Montiel Olea and Plagborg-Moller (2021) when `lags` is at
#' least the lag order of the underlying system; choose it generously. The
#' response of an outcome does not depend on the other outcomes in the call.
#' To have the lags of further variables in every equation, name them in
#' `controls`.
#'
#' [lag_lengths()] sets the number of lags per group: for the outcome, the
#' shock, the controls and the contemporaneous controls, e.g.
#' `lag_lengths(4, controls = 2)`. `lag_lengths(4, shock = 0)` leaves out
#' the lags of an observed or instrumented shock; see [lag_lengths()] for
#' when this is reasonable and for the combinations that need equal
#' lengths. With [recursive()], the variables of the ordering share one
#' length. [select_lags()] chooses one length for all groups.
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
#'   with the same regressors. The response at `h = 0` is the shock matrix; its
#'   estimation uncertainty is not part of the standard errors.
#' * [iv()]: the shock variable is endogenous and instrumented by two-stage
#'   least squares (Stock and Watson 2018). The instruments enter the first
#'   stage in `t` and every equation with their lags. [glance()][generics::glance]
#'   reports the first-stage F statistic of the excluded instruments.
#' * [diff_in_diff()]: the shock is a binary treatment in a panel, and the
#'   responses are the difference-in-differences estimates of Dube, Girardi,
#'   Jorda and Taylor (2025); see the section on difference-in-differences.
#'
#' @section States:
#' With [state()], the response differs between two regimes with weights
#' `1 - F_t` and `F_t`. The shock and all lagged and contemporaneous
#' regressors are interacted with both weights; the constant is shared. The
#' responses come in one row per regime and, with `difference = TRUE`, a
#' row for the difference between them. If the state itself responds to the
#' shock, the responses are those to small shocks (Gonçalves, Herrera, Kilian
#' and Pesavento 2024).
#'
#' @section Panels:
#' With [panel()], the data are in long format, one row per unit and period.
#' Lags and leads stay within units. The fixed effects are partialled out of
#' the outcome, the regressors and the instruments of each regression, by
#' subtracting the means of each unit or period for one dimension and with
#' [fixest::demean()] for two, so the responses equal those of a regression
#' with dummies. In a state-dependent model the fixed effects are shared by the
#' regimes and `x` of [state()] is evaluated separately for each unit.
#'
#' Each unit needs a row for every period between its first and last; use
#' `NA` for missing values. Units may start and end in different periods.
#' The time variable is mapped to consecutive periods on a regular calendar:
#' whole numbers in steps of their greatest common difference (1 for annual
#' data), dates in months or days. A period that is missing for all units is
#' a gap as well.
#'
#' A shock that is the same for all units in a period (an aggregate shock)
#' cannot be estimated with time fixed effects; use `fe = "individual"` and
#' consider Driscoll-Kraay standard errors (`vcov = "DK"`), which allow for
#' correlation across units within a period.
#'
#' With few periods, unit fixed effects together with lags of the outcome
#' bias the estimates (Nickell 1981).
#'
#' @section Difference-in-differences:
#' With `identify = diff_in_diff(pre = ...)`, `shock` is a binary treatment
#' indicator and [panel()] needs `fe = "time"`. At each horizon, `lp()`
#' regresses `y[t + h] - y[t - 1]` on the indicator of units entering
#' treatment in `t`, on a sample of newly treated units and clean controls,
#' for `h = -pre, ..., horizons`. `lags` may be left out (no lags); the
#' treatment never enters with lags. The default standard errors cluster by
#' unit. [diff_in_diff()] describes the samples, the weights, the baseline
#' and the relation to other estimators. `state()`, `transform`,
#' `shock_size = "sd"`, `estimator` other than `"ols"` and the bootstrap
#' are not available.
#'
#' @section Transformations:
#' With `lags >= 1`, `transform = "long_diff"` gives the same responses and
#' standard errors as `"level"`: `y[t - 1]` is one of the regressors, so
#' subtracting it from the outcome changes only its own coefficient. The two
#' differ only with `lags = 0`. For the long difference regressed on lags of
#' the first difference (Jorda and Taylor 2025), use the first difference
#' `dy` as outcome with `transform = "cumulative"`: the outcome
#' `dy[t] + ... + dy[t + h]` is `y[t + h] - y[t - 1]`, and the lags of the
#' outcome are lags of `dy`.
#'
#' @section Coefficients and binary outcomes:
#' The result contains the responses, not the coefficients of the lags and
#' controls. To see these for one horizon, estimate the regression of that
#' horizon with [lm()][stats::lm], as in the examples. With a binary outcome,
#' `lp()` estimates a linear probability model.
#'
#' @section Standard errors:
#' With `vcov = NULL`, `lp()` uses heteroskedasticity-robust standard errors
#' (`"HC1"`) where lag augmentation makes them valid (Montiel Olea and
#' Plagborg-Moller 2021): an observed shock, [recursive()] with
#' `method = "controls"` or [iv()], with at least one lag of the shock and
#' without `state`. Montiel Olea and Plagborg-Moller (2021) prove this for
#' the same number of lags of all variables.
#' For [iv()] this requires that the instruments cannot be predicted from the
#' lags in the regression. Otherwise `lp()` uses Newey-West (`"NW"`) with
#' bandwidth `h` at horizon `h`, which [lp_options()] can change. With
#' `shock_size = "sd"` the estimated standard deviation is treated as known.
#'
#' In a panel the default clusters by unit (`"cluster"`, or by another
#' variable set in [lp_options()]). `"twoway"` clusters by unit and period
#' (Cameron, Gelbach and Miller 2011), `"DK"` is Driscoll and Kraay (1998)
#' and `"NW"` sums the autocovariances within units. Small-sample corrections
#' follow [fixest::feols()]: `"HC1"` and `"iid"` count the absorbed fixed
#' effects as parameters; clustered errors use the factor `G / (G - 1)` with
#' the number of clusters `G` (for `"twoway"` the smaller of the two) and
#' count fixed effects nested in a cluster as one parameter. `"NW"` and `"DK"` have no correction.
#' As in fixest, a row alone in its fixed-effect group (a unit or period
#' with one complete observation) is left out: its own fixed effect fits it
#' exactly, so it does not change the estimates, but it would count in the
#' small-sample factors. [nobs()][lp_methods] counts the rows used.
#'
#' @section Estimator and inference:
#' The defaults are least squares at each horizon (`estimator = "ols"`)
#' with bands from the standard errors (`inference = "analytic"`). For
#' time series with an observed shock or `recursive(method = "controls")`,
#' Montiel Olea, Plagborg-Moller, Qian and Wolf (2026, Section VII,
#' recommendation h) recommend the bias-corrected local projection with
#' heteroskedasticity-robust standard errors, or better with bootstrap
#' bands: `estimator = "bias_corrected"` and `inference = "bootstrap"`. They
#' are not the default because they cover fewer models, the correction adds
#' variance and the bootstrap depends on random numbers. Each has limits,
#' described in its section below: the bias correction removes only the
#' small-sample bias of order `1/T`, the bootstrap takes the lag length as
#' fixed and uses a VAR only to generate data, and bands around smooth
#' local projections have no frequentist guarantee of coverage.
#'
#' @section Bands:
#' With `bands = "pointwise"`, the band at each horizon covers the response
#' at that horizon with probability `level`: estimate +- z * std.error. With
#' `bands = "supt"`, the bands are simultaneous: for each outcome, shock and
#' state, the band covers the response at all horizons together with
#' probability `level` (Montiel Olea and Plagborg-Moller 2019). They use one
#' critical value for all horizons, the quantile of the largest absolute
#' value of a normal vector with the correlation of the estimates across
#' horizons, from 10,000 draws. The draws use a fixed seed of their own, so
#' the bands are reproducible and the random numbers of the session are left
#' unchanged. Responses that are set rather than estimated, such as the
#' impact response of a shock on itself with [recursive()], do not count.
#' With `inference = "bootstrap"`, both kinds of bands come from bootstrap
#' t statistics instead; see the section on the bootstrap.
#'
#' The correlation comes from the influence functions of all horizons,
#' aligned by the date of the shock: the covariance of the stacked system of
#' all horizons (Inoue, Jorda and Kuersteiner 2026, Section 5.1), with
#' Newey-West and bandwidth `horizons`, since the estimates of different
#' horizons share the shocks between their dates. In a panel the
#' influence functions are summed per cluster for `"cluster"`, per period
#' with Newey-West for `"DK"`, and per unit with Newey-West for the others;
#' `"twoway"` clusters them by unit and period. `vcov()` returns the joint
#' covariance of all responses: this correlation, scaled by the standard
#' errors, so that its diagonal is `std.error^2`.
#'
#' @section Significance bands:
#' `tidy(fit, significance = TRUE)` and `autoplot(fit, significance = TRUE)`
#' add significance bands around zero (Inoue, Jorda and Kuersteiner 2026,
#' Section 6).
#' They show how far the estimates would spread if the shock had no effect
#' at any horizon; if the response lies outside its band at one or more
#' horizons, this hypothesis is rejected at level `1 - level`. Their standard
#' error `sig.se` is that of the estimate under the hypothesis, with
#' Newey-West and bandwidth `horizons`, and the critical value divides
#' `1 - level` among the horizons (Bonferroni; Dunn 1961). In short samples
#' Newey-West with this bandwidth understates the standard error, and the
#' test rejects too often: with 100 observations and horizons 0 to 8, about
#' 10% of the time at a nominal 5% in the simulations of Inoue, Jorda and
#' Kuersteiner (2026, Section 6.3 and Figure 5), and below 5% with 500
#' observations. They are available for time series with an observed shock,
#' [recursive()] with `method = "controls"` or [iv()], without `state`.
#'
#' @section Smooth local projections:
#' With `estimator = "smooth"`, the responses of each outcome to each shock
#' are smoothed across horizons (Barnichon and Brownlees 2019). The response
#' is a combination of cubic B-splines in the horizon whose coefficients are
#' estimated by generalised ridge regression: the penalty shrinks their
#' differences of order `smooth_order` (in [lp_options()], default 3), so
#' that a large `lambda` pulls the response towards a polynomial of degree
#' `smooth_order - 1`. `lambda = 0` gives the ordinary local projection. Only
#' the response is smoothed; the controls keep a coefficient of their own at
#' each horizon, as in the simulations and the code of Barnichon and
#' Brownlees. By default, cross-validation over blocks of shock dates
#' chooses `lambda` for each outcome and shock; see [lp_options()]. With
#' [state()], each regime has its own response, with one `lambda` for both;
#' with [iv()], the first-stage fitted value takes the place of the shock.
#' Responses that are set rather than estimated, the impact response with
#' [recursive()] of the shock itself and of the variables ordered before
#' it, are not smoothed.
#'
#' Smoothing trades variance for bias: it can reduce the mean squared error
#' of the estimated response considerably when the true response is smooth
#' (Barnichon and Brownlees 2019, Section III), but bands around the smooth
#' estimate have no guarantee of coverage, and in simulations they cover
#' less often than their level says (Montiel Olea, Plagborg-Moller, Qian
#' and Wolf 2026, Sections VI.B and VI.D). `estimator = "smooth"` is
#' therefore a tool for point estimates. By default
#' (`smooth_bands = "ols"`), the standard errors, bands, `vcov()` and sup-t
#' bands are those of the ordinary local projection, which the estimate
#' need not lie in the middle of. With `smooth_bands = "smooth"`, they
#' come from the influence functions of the smooth response, with
#' Newey-West and bandwidth `horizons` (as in the code of Barnichon and
#' Brownlees), taking `lambda` as fixed. The paper computes its bands with a
#' tenth of the chosen `lambda` to reduce their bias; `lp()` uses the same
#' `lambda` as for the estimate. Significance bands are not available, and
#' neither are `recursive(method = "jorda")` and panels.
#'
#' @section Bias correction:
#' In small samples, the responses of local projections are biased, mostly
#' towards less persistent effects. With `estimator = "bias_corrected"`,
#' `lp()` removes the part of order `1/T` that Herbst and Johannsen (2024,
#' eq. 11) derive for an observed shock: the response at horizon `h` is
#' corrected with the corrected responses at the horizons before it and the
#' autocovariances of the controls, that is, of every regressor except the
#' shock and the constant. With [recursive()] the controls include the
#' variables ordered before the shock in `t`, as in the code of Montiel
#' Olea, Plagborg-Moller, Qian and Wolf (2026), who recommend the
#' correction (Section VII, recommendation h). The impact response stays
#' as it is. With `transform = "cumulative"` the responses in levels are
#' corrected and cumulated again; `"long_diff"` gives the same responses as
#' `"level"`, since the outcome in `t - 1` is among the lags.
#'
#' The correction is of order `1/T` and leaves the asymptotic distribution
#' unchanged, so the standard errors, bands, `vcov()`, sup-t and
#' significance bands are those of the ordinary local projection, as in
#' the code of Montiel Olea, Plagborg-Moller, Qian and Wolf (2026). With
#' `inference = "bootstrap"`, each bootstrap sample is corrected as well.
#' The correction does not remove bias from a misspecified dynamic model
#' (Montiel Olea, Plagborg-Moller, Qian and Wolf 2026, Section IV.B), and it
#' adds variance; Herbst and Johannsen (2024, Section 3.3) find that neither
#' estimator has the lower mean squared error throughout.
#' It needs `lags` of at least 1 and `deterministic = "constant"`, and is
#' available for time series with an observed shock or
#' `recursive(method = "controls")`, without `state`. `glance()` shows the
#' uncorrected responses in `ols.estimate`.
#'
#' @section Bootstrap:
#' With `inference = "bootstrap"`, the bands of a time series come from a
#' recursive VAR
#' bootstrap with percentile-t intervals (Montiel Olea and Plagborg-Moller
#' 2021, Section 5; Montiel Olea, Plagborg-Moller, Qian and Wolf 2026,
#' Section VI.A). For each outcome, or with [recursive()] for the variables
#' of the ordering together, `lp()` estimates a VAR with a constant and
#' `lags` lags on the variables of the equation and corrects its
#' coefficients for their small-sample bias (Pope 1990, eq. 9). If the
#' estimated VAR is not stationary it is not corrected, and the correction
#' is reduced in steps of 0.01 until the corrected VAR is stationary
#' (Kilian 1998, p. 220). Each bootstrap sample starts with a block of
#' `lags` periods drawn from the data and continues with this VAR and
#' residual vectors drawn with replacement from its residuals (Kilian 1998).
#' On every sample `lp()` repeats the same estimation, including the bias
#' correction, the shock matrix of `recursive(method = "jorda")` and the
#' standard deviation of the shock for `shock_size = "sd"`, and computes
#' the t statistic of each response around the response of the bootstrap
#' VAR, which is the true value in the bootstrap. The band is estimate -
#' std.error * q(1 - alpha / 2) to estimate - std.error * q(alpha / 2), with
#' the quantiles `q` of these t statistics and `alpha = 1 - level`. It need
#' not be symmetric around the estimate, and it corrects for part of the
#' small-sample bias of the local projection. With `bands = "supt"`, the
#' pointwise level is lowered until the bands contain the bootstrap t
#' statistics of a response at all horizons together in a share `level` of
#' the samples (Montiel Olea and Plagborg-Moller 2019, Algorithm 2, applied
#' to the t statistics).
#'
#' The number of samples is `boot_reps` in [lp_options()] (default 1000
#' for time series, 9999 for panels), and `threads` runs them in parallel. Use [set.seed()] before `lp()` for
#' reproducible bands; they do not depend on the number of threads.
#' `glance()` shows the response of the bootstrap VAR in `boot.truth`. The
#' estimates, standard errors, `vcov()` and significance bands are those
#' of the analytic inference. As in the analytic bands, the impact
#' responses with `recursive(method = "jorda")` are the shock matrix and
#' have a band of width zero.
#'
#' The bootstrap takes the lag length as fixed, also with [select_lags()].
#' The VAR only generates the bootstrap samples: the bands describe the bias
#' and spread of the local projection in a world in which this VAR is the
#' true model. Drawing whole residual vectors keeps their correlation across
#' equations, on which the responses to recursive and observed shocks
#' depend; the wild bootstrap of Montiel Olea and Plagborg-Moller (2021)
#' covers responses to reduced-form innovations only (Montiel Olea,
#' Plagborg-Moller, Qian and Wolf 2026, p. 140). Drawing with replacement
#' treats the residuals as independent over time; when volatile periods
#' cluster (conditional heteroskedasticity), the bands can be too narrow
#' (Gonçalves and Kilian 2004, Tables 2 and 3). Samples in which a
#' regression is rank deficient are left out, with a warning from 1% of
#' `boot_reps`.
#'
#' The bootstrap is available for time series with an observed shock or
#' [recursive()], with `lags >= 1`, the same number of lags for all
#' variables (no [lag_lengths()] with different lengths) and
#' `deterministic = "constant"`, without `state`, [iv()] and
#' `estimator = "smooth"`. The variables of each VAR must not have gaps;
#' missing values at the start and the end are left out.
#'
#' In a panel, the bands come from the wild cluster bootstrap-t with the
#' null hypothesis imposed (Cameron, Gelbach and Miller 2008, Section
#' III.B). Clustered standard errors rely on many clusters; with few
#' clusters, or with few treated clusters in [diff_in_diff()], they can be
#' far too small (MacKinnon and Webb 2017; MacKinnon, Nielsen and Webb
#' 2023). To test whether the response equals a value `b`, the bootstrap
#' re-estimates the regression without the shock, adds `b` times the shock
#' and multiplies the residuals of each cluster by the same random sign,
#' +1 or -1, which keeps the dependence within clusters. On each sample it
#' computes the clustered t statistic for `b`, and `b` is rejected when the
#' t statistic of the data lies in the outer `1 - level` of these
#' statistics, half in each tail (equal-tailed p-value with ties counted on
#' neither side, Roodman, Nielsen, MacKinnon and Webb 2019, eq. 19). The
#' band contains the values that are not rejected; `lp()` finds its ends by
#' search and bisection (Roodman, Nielsen, MacKinnon and Webb 2019, Section
#' 3.5). It need not be symmetric around the estimate. The same signs serve
#' all horizons and outcomes. With `G` clusters and `2^G <= boot_reps`,
#' `lp()` uses all `2^G` sign vectors instead of random draws, so the result
#' does not depend on the seed. `boot_weights = "webb"` in [lp_options()]
#' draws from six values instead of two, which helps with very few
#' clusters, where two signs give only `2^G` distinct samples (Webb 2023,
#' p. 853). MacKinnon, Nielsen and Webb
#' (2023, p. 288) recommend `boot_reps` of at least 9999.
#'
#' With few treated (or few control) clusters, the bootstrap is cautious: its
#' bands tend to be too wide (MacKinnon and Webb 2017, p. 248, find it
#' reliable with at least 7 treated and 7 control clusters and seriously
#' misleading below 4), and with one treated cluster no method is reliable.
#' `lp()` notes horizons with fewer than 4 treated or 4 control clusters. A
#' band that cannot rule out any value far from the estimate is infinite on
#' that side; if a value inside the band is rejected, the band covers the
#' values not rejected and `lp()` says so. The estimates, standard errors,
#' `vcov()`, significance bands and simultaneous inference across horizons
#' stay analytic; `bands = "supt"` is not available with the bootstrap in a
#' panel. The panel bootstrap needs an observed shock or [diff_in_diff()]
#' with `weights = "variance"`, `vcov = "cluster"` (by unit or by a variable
#' that groups units) and least squares, without `state` and [iv()]. With
#' two-way fixed effects, the clusters must contain whole units.
#'
#' @section Functions with the same name:
#' lpSolve and mgcv have a function `lp()` for linear programming, and
#' fixest has a function `panel()`. The package attached last masks the
#' function of the other; `lpirfs::lp()` and `lpirfs::panel()` always call
#' those of lpirfs. `lp()` stops with a message if `panel()` in its call
#' comes from another package.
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
#' @param horizons The largest horizon `H`; responses are estimated for
#'   `h = 0, 1, ..., H`, with [diff_in_diff()] also for the horizons before
#'   the treatment.
#' @param identify `NULL` for an observed shock, [recursive()], [iv()] or
#'   [diff_in_diff()].
#' @param state `NULL`, or [state()] for responses that differ between two
#'   regimes.
#' @param panel `NULL` for a time series, or [panel()] for panel data with
#'   fixed effects.
#' @param transform The outcome at horizon `h`: `"level"` is `y[t + h]`,
#'   `"long_diff"` is `y[t + h] - y[t - 1]` and `"cumulative"` is
#'   `y[t] + ... + y[t + h]`; see the section on transformations.
#' @param shock_size `"unit"` for a shock that moves the shock variable by
#'   one unit, `"sd"` for a shock of one standard deviation: of the shock
#'   variable for an observed shock, of the orthogonalised innovation with
#'   [recursive()].
#' @param vcov `NULL` for the default described below, or one of `"HC0"`,
#'   `"HC1"`, `"NW"` (Newey-West) and `"iid"`; for panels also `"cluster"`,
#'   `"twoway"` and `"DK"` (Driscoll-Kraay).
#' @param level The confidence levels of the bands, numbers between 0 and 1.
#' @param estimator `"ols"` for least squares (two-stage with [iv()]) at
#'   each horizon, `"bias_corrected"` for least squares with the bias
#'   correction of Herbst and Johannsen (2024) and `"smooth"` for smooth
#'   local projections; see the sections on bias correction and smooth
#'   local projections.
#' @param bands `"pointwise"` for bands that hold at each horizon, `"supt"`
#'   for simultaneous bands that hold at all horizons of a response
#'   together; see the section on bands.
#' @param inference `"analytic"` for bands from the standard errors,
#'   `"bootstrap"` for bands from a recursive VAR bootstrap (time series)
#'   or a wild cluster bootstrap (panels); see the section on the bootstrap.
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
#' Improvements for Inference with Clustered Errors. *Review of Economics
#' and Statistics* 90(3), 414-427. \doi{10.1162/rest.90.3.414}
#'
#' Cameron, A. C., Gelbach, J. B. and Miller, D. L. (2011). Robust Inference
#' With Multiway Clustering. *Journal of Business & Economic Statistics*
#' 29(2), 238-249.
#'
#' Driscoll, J. C. and Kraay, A. C. (1998). Consistent Covariance Matrix
#' Estimation With Spatially Dependent Panel Data. *Review of Economics and
#' Statistics* 80(4), 549-560.
#'
#' Dube, A., Girardi, D., Jorda, O. and Taylor, A. M. (2025). A Local
#' Projections Approach to Difference-in-Differences. *Journal of Applied
#' Econometrics* 40(7), 741-758. \doi{10.1002/jae.70000}
#'
#' Jorda, O. (2005). Estimation and Inference of Impulse Responses by Local
#' Projections. *American Economic Review* 95(1), 161-182.
#'
#' Dunn, O. J. (1961). Multiple Comparisons Among Means. *Journal of the
#' American Statistical Association* 56(293), 52-64.
#'
#' Herbst, E. P. and Johannsen, B. K. (2024). Bias in Local Projections.
#' *Journal of Econometrics* 240(1), 105655.
#' \doi{10.1016/j.jeconom.2024.105655}
#'
#' Inoue, A., Jorda, O. and Kuersteiner, G. M. (2026). Inference for Local
#' Projections. *Econometrics Journal* 29(1), 2-26.
#' \doi{10.1093/ectj/utaf004}
#'
#' Jorda, O. and Taylor, A. M. (2025). Local Projections. *Journal of
#' Economic Literature* 63(1), 59-110.
#'
#' Kilian, L. (1998). Small-Sample Confidence Intervals for Impulse Response
#' Functions. *Review of Economics and Statistics* 80(2), 218-230.
#'
#' MacKinnon, J. G., Nielsen, M. O. and Webb, M. D. (2023). Cluster-Robust
#' Inference: A Guide to Empirical Practice. *Journal of Econometrics*
#' 232(2), 272-299. \doi{10.1016/j.jeconom.2022.04.001}
#'
#' MacKinnon, J. G. and Webb, M. D. (2017). Wild Bootstrap Inference for
#' Wildly Different Cluster Sizes. *Journal of Applied Econometrics* 32(2),
#' 233-254. \doi{10.1002/jae.2508}
#'
#' Montiel Olea, J. L. and Plagborg-Moller, M. (2019). Simultaneous
#' Confidence Bands: Theory, Implementation, and an Application to SVARs.
#' *Journal of Applied Econometrics* 34(1), 1-17. \doi{10.1002/jae.2656}
#'
#' Montiel Olea, J. L. and Plagborg-Moller, M. (2021). Local Projection
#' Inference Is Simpler and More Robust Than You Think. *Econometrica* 89(4),
#' 1789-1823. \doi{10.3982/ECTA18756}
#'
#' Montiel Olea, J. L., Plagborg-Moller, M., Qian, E. and Wolf, C. K. (2026).
#' Local Projections or Vector Autoregressions? A Primer for
#' Macroeconomists. *NBER Macroeconomics Annual* 40, 111-152.
#' \doi{10.1086/738945}
#'
#' Gonçalves, S. and Kilian, L. (2004). Bootstrapping Autoregressions with
#' Conditional Heteroskedasticity of Unknown Form. *Journal of
#' Econometrics* 123(1), 89-120. \doi{10.1016/j.jeconom.2003.10.030}
#'
#' Gonçalves, S., Herrera, A. M., Kilian, L. and Pesavento, E. (2024).
#' State-Dependent Local Projections. *Journal of Econometrics* 244(2),
#' 105702.
#'
#' Nickell, S. (1981). Biases in Dynamic Models with Fixed Effects.
#' *Econometrica* 49(6), 1417-1426.
#'
#' Plagborg-Moller, M. and Wolf, C. K. (2021). Local Projections and VARs
#' Estimate the Same Impulse Responses. *Econometrica* 89(2), 955-980.
#'
#' Pope, A. L. (1990). Biases of Estimators in Multivariate Non-Gaussian
#' Autoregressions. *Journal of Time Series Analysis* 11(3), 249-258.
#' \doi{10.1111/j.1467-9892.1990.tb00056.x}
#'
#' Ramey, V. A. and Zubairy, S. (2018). Government Spending Multipliers in
#' Good Times and in Bad. *Journal of Political Economy* 126(2), 850-901.
#'
#' Roodman, D., Nielsen, M. O., MacKinnon, J. G. and Webb, M. D. (2019).
#' Fast and Wild: Bootstrap Inference in Stata Using boottest. *Stata
#' Journal* 19(1), 4-60. \doi{10.1177/1536867X19830877}
#'
#' Stock, J. H. and Watson, M. W. (2018). Identification and Estimation of
#' Dynamic Causal Effects in Macroeconomics Using External Instruments.
#' *Economic Journal* 128(610), 917-948.
#'
#' Webb, M. D. (2023). Reworking Wild Bootstrap-Based Inference for
#' Clustered Errors. *Canadian Journal of Economics* 56(3), 839-858.
#' \doi{10.1111/caje.12661}
#'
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
#' # Only the monetary policy shock
#' lp(
#'   interest_rules_var_data,
#'   outcome = c(GDP_gap, Infl, FF),
#'   shock = FF,
#'   lags = 4,
#'   horizons = 12,
#'   identify = recursive()
#' )
#'
#' # The method of Jorda (2005) with the shock matrix of a VAR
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
#' # Montiel Olea, Plagborg-Moller, Qian and Wolf (2026); 200 samples to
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
#' ir <- interest_rules_var_data
#' t <- 3:(nrow(ir) - 4)
#' reg <- data.frame(
#'   GDP_gap_h4 = ir$GDP_gap[t + 4],
#'   FF = ir$FF[t],
#'   GDP_gap_1 = ir$GDP_gap[t - 1],
#'   FF_1 = ir$FF[t - 1],
#'   GDP_gap_2 = ir$GDP_gap[t - 2],
#'   FF_2 = ir$FF[t - 2]
#' )
#' coef(lm(GDP_gap_h4 ~ ., data = reg))
lp <- function(data, outcome, shock = NULL, lags, controls = NULL,
               contemporaneous = NULL, horizons = 20, identify = NULL,
               state = NULL, panel = NULL,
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
                       call = rlang::current_env())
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
    designs <- build_designs(spec, h, p, d, rows, frames)
    for (g in seq_along(designs)) {
      des <- designs[[g]]
      if (is_panel) des <- count_fixed_effects(des, spec)
      check_design_size(des, error_call)
      if (is_panel) {
        des <- absorb_fixed_effects(des, spec, cache, key = as.character(g))
      }
      fit <- lp_estimate(spec@estimator, des)
      V   <- lp_variance(spec@vcov, fit, des, h)

      tg <- des$targets
      scale <- if (type == "recursive_jorda") rep(1, nrow(tg)) else
        unname(size[tg$shock])
      est <- fit$estimate * scale
      se  <- sqrt(apply(V, 3, diag)) * scale
      se  <- matrix(se, nrow(est), ncol(est))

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
      psi <- fit$psi * rep(scale, each = dim(fit$psi)[1])
      if (is_panel) {
        infl <- panel_influence(psi, des, spec@vcov)
        if (infl$level == "observation") stored_bytes <- stored_bytes + 8 * length(psi)
      } else {
        infl <- list(time = des$time, psi = psi)
      }
      infl_h[[length(infl_h) + 1]] <- infl
      if (keep && keeps_fits(spec@estimator, h)) {
        kept[[h + 1]][[g]] <- list(des = des, fit = fit, scale = scale)
      }
    }
    influence[[h + 1]] <- infl_h
  }
  if (stored_bytes > influence_max_bytes) influence <- drop_influence(influence)

  irf <- bind_columns(irf)
  # The bandwidth of the significance bands is the largest horizon, as in the
  # replication code of Inoue, Jorda and Kuersteiner (2026), whatever `vcov`.
  sig <- null_se(null_pieces, spec@horizons)
  irf$sig.se <- ifelse(!is.na(sig) & !is.na(irf$std.error) &
                         irf$std.error == 0, 0, sig)
  irf  <- sort_irf(irf[c(setdiff(names(irf), c("sig.se", "nobs")),
                         "sig.se", "nobs")], spec)
  diag <- bind_columns(diag)

  attr(d, "nobs") <- NULL
  critical <- data.frame(outcome = character(0), shock = character(0),
                         state = character(0), level = numeric(0),
                         critical = numeric(0))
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
    f <- first_stage_f(des)
    if (is.null(spec@state)) return(one(fit$stats, spec@shock, f = f))
    return(bind_columns(lapply(seq_along(f), function(a) {
      one(fit$stats, spec@shock, state = spec@state@labels[a], f = f[a])
    }), frame = FALSE))
  }
  one(fit$stats, spec@shock)
}

# F statistic of the excluded instruments in the first stage of each
# endogenous regressor, with the exogenous regressors partialled out. In a
# panel the parameters absorbed by the fixed effects count in the degrees of
# freedom.
first_stage_f <- function(des) {
  X <- des$X
  Z <- des$Z
  endo <- setdiff(colnames(X), colnames(Z))
  exo  <- intersect(colnames(X), colnames(Z))
  Xe <- X[, endo, drop = FALSE]
  ssr <- function(M) {
    if (ncol(M) == 0) return(colSums(Xe^2))
    colSums(qr.resid(qr(M), Xe)^2)
  }
  q  <- ncol(Z) - length(exo)
  qz <- qr(Z)
  ssr_u <- ssr(Z)
  unname(((ssr(Z[, exo, drop = FALSE]) - ssr_u) / q) /
           (ssr_u / (nrow(Z) - qz$rank - (des$k_fe %||% 0))))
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
  if (!frame) return(out)
  out <- list2DF(out)
  if ("h" %in% cols) out$h <- as.integer(out$h)
  if ("nobs" %in% cols) out$nobs <- as.integer(out$nobs)
  out
}

# Rows by outcome, shock and state in the order of the call, then by
# horizon.
sort_irf <- function(irf, spec) {
  states <- colnames(regime_contrasts(spec))
  o <- base::order(match(irf$outcome, spec@outcome),
                   match(irf$shock, spec@shock),
                   match(irf$state, states), irf$h)
  irf <- irf[o, , drop = FALSE]
  rownames(irf) <- NULL
  irf
}

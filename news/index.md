# Changelog

## lpirfs 1.0.0

### Breaking changes

- [`lp_lin()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
  [`lp_lin_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
  [`lp_nl()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
  [`lp_nl_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
  [`lp_lin_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
  [`lp_nl_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
  [`plot_lin()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  and
  [`plot_nl()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  have been removed and replaced by
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) and
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html).
  Calling them gives an error that shows the equivalent
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) call. See
  [`vignette("migration", package = "lpirfs")`](https://adaemmerp.github.io/lpirfs/articles/migration.md).
  To keep using these functions, install lpirfs 0.2.6 with
  `pak::pak("lpirfs@0.2.6")`. In 1.0.x, a startup message points to
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) and the
  migration guide.
- No longer available: prewhitening, a different lag length for each
  variable
  ([`lag_lengths()`](https://adaemmerp.github.io/lpirfs/reference/lag_lengths.md)
  sets them per group of variables), lag selection per regression, GMM,
  random effects and other panel models besides fixed effects, `vcovBK`
  and `vcovG`.
- Internal helper functions are no longer exported.
  `get_robust_cov_panel()` and `get_robust_vcxt_panel()` have been
  removed.
- [`hp_filter()`](https://adaemmerp.github.io/lpirfs/reference/hp_filter.md)
  returns a named list with the elements `cycle` and `trend` and also
  accepts a numeric vector.
- dplyr, foreach, doParallel, gridExtra, plm, lmtest and sandwich are no
  longer imported. lpirfs now imports cli, fixest, generics, lifecycle,
  rlang, S7, tidyselect and withr.

### Bug fixes

- [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) computes
  the bands of `recursive(method = "jorda")` as lpirfs 0.2.6 does for
  [`lp_lin()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  and
  [`lp_nl()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
  from the variance of the linear combination d' V d (Jordà 2005). We
  recommend recomputing results of
  [`lp_lin()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  and
  [`lp_nl()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  from versions before 0.2.6.
- In versions up to 0.2.6,
  [`lp_lin_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  and
  [`lp_nl_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  formed leads and lags by row position within each unit. If periods
  were missing as rows (rather than present with `NA`), leads and lags
  were misaligned. Results are unaffected for data with one row per unit
  and period, which includes the documented examples and samples
  restricted via `data_sample`. For a time variable in whole numbers,
  `any(tapply(data$year, data$id, function(t) any(diff(sort(t)) != 1)))`
  returns `FALSE` if the data were not affected.
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) matches
  observations on the time variable and stops if a unit has missing
  periods.
- In versions up to 0.2.6,
  [`lp_nl_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  did not pass `robust_cluster`, `robust_type`, `robust_method` and
  `robust_maxlag` on to plm, so plm’s defaults were used (for `vcovHC`,
  clustering by unit). Point estimates were not affected.

### New features

- New unified interface
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) for time
  series and panel data, linear and state-dependent models, observed
  shocks, recursive identification (`identify = recursive()`) and
  instrumental variables (`identify = iv()`). A typical call needs only
  the data, the outcome(s), the shock and the number of lags.
  [`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md),
  [`panel()`](https://adaemmerp.github.io/lpirfs/reference/panel.md),
  [`select_lags()`](https://adaemmerp.github.io/lpirfs/reference/select_lags.md)
  and
  [`lp_options()`](https://adaemmerp.github.io/lpirfs/reference/lp_options.md)
  set the remaining parts of the model.
- New estimation core: milliseconds instead of seconds for typical time
  series applications. Inference is based on influence functions, for
  time series and panel data alike.
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) starts no
  worker processes.
- Lag-augmented local projections with heteroskedasticity-robust
  standard errors (Montiel Olea and Plagborg-Møller, 2021) are the
  default in
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) where the
  theory covers them; Newey-West standard errors otherwise.
- Recursive identification controls for the variables ordered before the
  shock (Plagborg-Møller and Wolf, 2021); `recursive(method = "jorda")`
  uses the shock matrix of a VAR as in Jordà (2005).
- [`lag_lengths()`](https://adaemmerp.github.io/lpirfs/reference/lag_lengths.md)
  sets the number of lags per group of variables: outcome, shock,
  controls and contemporaneous controls. `lag_lengths(p, shock = 0)`
  leaves out the lags of an observed or instrumented shock, as is common
  with high-frequency shocks; the default standard errors are then
  Newey-West.
- [`print()`](https://rdrr.io/r/base/print.html) and
  [`summary()`](https://rdrr.io/r/base/summary.html) show the equation
  of a response in the formula syntax of fixest, for example
  `f(GDP_gap, 0:8) ~ FF + l(GDP_gap, 1:4) + l(FF, 1:4)`.
  [`formula()`](https://rdrr.io/r/stats/formula.html) returns the
  equation of any response, ready for
  [`fixest::feols()`](https://lrberge.github.io/fixest/reference/feols.html),
  and [`model.frame()`](https://rdrr.io/r/stats/model.frame.html) the
  data of the regression at one horizon, for
  [`lm()`](https://rdrr.io/r/stats/lm.html) and other functions.
- [`vcov()`](https://rdrr.io/r/stats/vcov.html) returns the joint
  covariance of the responses across horizons, from the influence
  functions aligned by the date of the shock (Inoue, Jordà and
  Kuersteiner, 2026, Section 5.1). With `bands = "supt"`,
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) reports
  simultaneous bands that cover all horizons of a response together
  (Montiel Olea and Plagborg-Møller, 2019).
- `tidy(significance = TRUE)` and `autoplot(significance = TRUE)` add
  the significance bands of Inoue, Jordà and Kuersteiner (2026): bands
  around zero that test whether the shock has an effect at any horizon.
- `estimator = "bias_corrected"` applies the bias correction of Herbst
  and Johannsen (2024) for an observed shock and
  `recursive(method = "controls")`, with the standard errors of the
  ordinary local projection.
- `inference = "bootstrap"` computes percentile-t bands from a recursive
  VAR bootstrap (Montiel Olea and Plagborg-Møller, 2021; Montiel Olea,
  Plagborg-Møller, Qian and Wolf, 2026), with a bias-corrected VAR
  (Pope,
  1990. and residual vectors drawn with replacement. It works with the
        bias correction and with `bands = "supt"`.
        `lp_options(boot_reps, threads)` set the number of samples and
        threads; [`set.seed()`](https://rdrr.io/r/base/Random.html)
        makes the bands reproducible, whatever the number of threads.
- In panels, `inference = "bootstrap"` computes bands from the wild
  cluster bootstrap-t with the null hypothesis imposed (Cameron, Gelbach
  and Miller, 2008), inverted to confidence sets as in boottest
  (Roodman, Nielsen, MacKinnon and Webb, 2019). It is meant for few
  clusters, and for few treated clusters in
  [`diff_in_diff()`](https://adaemmerp.github.io/lpirfs/reference/diff_in_diff.md)
  (MacKinnon and Webb, 2017). Rademacher weights are enumerated when
  there are few clusters; `lp_options(boot_weights = "webb")` selects
  the six-point weights of Webb (2023). The default number of
  replications is 9999 for panels.
  [`glance()`](https://generics.r-lib.org/reference/glance.html) of
  [`diff_in_diff()`](https://adaemmerp.github.io/lpirfs/reference/diff_in_diff.md)
  shows the number of clusters with treated and with control rows, and
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) notes
  horizons where either is below 4.
- `estimator = "smooth"` estimates smooth local projections (Barnichon
  and Brownlees, 2019), with the smoothing parameter chosen by
  cross-validation. By default the bands are those of the ordinary local
  projection, since bands around a shrunk estimate have no guarantee of
  coverage;
  [`lp_options()`](https://adaemmerp.github.io/lpirfs/reference/lp_options.md)
  sets the order of the penalty, the smoothing parameter, the number of
  blocks and the bands.
- `identify = diff_in_diff()` estimates the dynamic effect of a binary
  treatment in a panel by local projections difference-in-differences
  (Dube, Girardi, Jordà and Taylor, 2025): one regression per horizon on
  newly treated units and clean controls, before and after the
  treatment. It covers absorbing treatment and treatment that switches
  on and off, variance-weighted and equally weighted effects (regression
  adjustment), the baseline y\_{t-1} or a pre-treatment mean, controls,
  a second treatment as a control and pooled effects, with
  [`vcov()`](https://rdrr.io/r/stats/vcov.html) and sup-t bands. New
  data set `sim_did`.
- [`asymmetry()`](https://adaemmerp.github.io/lpirfs/reference/asymmetry.md)
  lets the response to an observed shock in a time series differ between
  positive and negative shocks. By default
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) reports
  the responses to shocks of +1 and -1, averaged over the distribution
  of an i.i.d. shock (Gonçalves, Herrera, Kilian and Pesavento, 2021),
  with standard errors that include the estimation of this average and,
  with `difference = TRUE`, their sum as a check of symmetry;
  `response = "conditional"` gives the coefficients of the positive and
  the negative part of the shock, as in Tenreyro and Thwaites (2016).
- The defaults stay `estimator = "ols"`, `bands = "pointwise"` and
  `inference = "analytic"`.
  [`?lp`](https://adaemmerp.github.io/lpirfs/reference/lp.md) and the
  methods article describe the limits of each option and the
  recommendations of Montiel Olea, Plagborg-Møller, Qian and Wolf
  (2026).
- Panel models with fixed effects, partialed out with
  [`fixest::demean()`](https://lrberge.github.io/fixest/reference/demean.html),
  and clustered, two-way clustered and Driscoll-Kraay standard errors.
- `transform = "long_diff"` estimates the long-difference local
  projection of Jordà and Taylor (2025), with lags of the first
  difference of the outcome; `transform = "cumulative"` estimates
  responses of cumulative sums.
- [`hp_cycle()`](https://adaemmerp.github.io/lpirfs/reference/hp_cycle.md),
  [`hp_cycle_onesided()`](https://adaemmerp.github.io/lpirfs/reference/hp_cycle.md)
  and
  [`hamilton_cycle()`](https://adaemmerp.github.io/lpirfs/reference/hamilton_cycle.md)
  compute state variables from a series.
- [`tidy()`](https://generics.r-lib.org/reference/tidy.html),
  [`glance()`](https://generics.r-lib.org/reference/glance.html) and
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  are available directly after
  [`library(lpirfs)`](https://adaemmerp.github.io/lpirfs/);
  [`summary()`](https://rdrr.io/r/base/summary.html),
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html),
  [`coef()`](https://rdrr.io/r/stats/coef.html),
  [`confint()`](https://rdrr.io/r/stats/confint.html) and
  [`nobs()`](https://rdrr.io/r/stats/nobs.html) work on the result of
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).
- New pkgdown site with a guide to get started and articles on the
  motivation for 1.0.0, migrating from earlier versions, the methods,
  replications and performance. The replications compare each new method
  with the authors’ code or published results.
- New simulated panel data set `sim_panel` for examples, and `us_macro`,
  the quarterly US data of Barnichon and Brownlees (2019).

## lpirfs 0.2.6

CRAN release: 2026-12-10

- Fixed the confidence bands of
  [`lp_lin()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  and
  [`lp_nl()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
  which ignored the covariances between the coefficients. Depending on
  the signs in the Cholesky shock matrix, the bands could be too wide or
  too narrow. They now use the variance of the linear combination, as in
  Jordà (2005). All point estimates and the bands of the last variable
  in the ordering are unchanged.

## lpirfs 0.2.5

CRAN release: 2025-10-01

- Fixed bug [\#50](https://github.com/AdaemmerP/lpirfs/issues/50) for
  computing the confidence intervals with 2SLS in
  [`lp_lin_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md).

## lpirfs 0.2.4

CRAN release: 2025-03-18

- Fixed bug [\#48](https://github.com/AdaemmerP/lpirfs/issues/48) for
  computing the standard errors for
  [`lp_lin_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  when using 2SLS.
- Improved documentation.

## lpirfs 0.2.3

CRAN release: 2023-07-06

- Fixed bug
  [\#27](https://github.com/AdaemmerP/lpirfs/issues/27#issue-1656283271).
- Added additional output for panel functions. Now, the full plm-objects
  are returned in addition to summary statistics.
- Updated mail address.

## lpirfs 0.2.2

CRAN release: 2022-11-12

- Disabled the possibility *lags_exog* = 0 for functions
  [`lp_lin()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
  [`lp_nl()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
  [`lp_lin_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  and
  [`lp_nl_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md).
  Solely *contemp_data* should be used for exogenous data with
  contemporaneous impact.

- Updated documentation for functions
  [`lp_lin()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
  [`lp_nl()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
  [`lp_lin_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  and
  [`lp_nl_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  regardings *exog_data* and *lags_exog*.

## lpirfs 0.2.1

CRAN release: 2022-05-30

- Added the options *cumul_mult = FALSE/TRUE* for the functions
  *lp_lin_iv* and *lp_nl_iv*. The default is FALSE.

- Updated CITATION to use the paper by Adämmer (2019) published in The R
  Journal.

- Updated documentation.

## lpirfs 0.2.0

CRAN release: 2021-03-23

- The dependency on the external JST data set has been removed by
  commenting out the examples for the panel functions. Now, the JST data
  set has to be downloaded by the user first, before running the
  examples for the panel functions.

## lpirfs 0.1.9

CRAN release: 2020-06-14

- Removed a dependency in the vignette so that it can be build again.

## lpirfs 0.1.8

CRAN release: 2020-06-05

- Fixed tests and deprecated functions to be compatible with new dplyr
  1.0.0.

- Fixed an issue to correctly show summary statistics

## lpirfs 0.1.7

CRAN release: 2019-11-25

- Resolved an integer/double issue with an Rcpp function so that the
  package can also be installed on Oracle Solaris.

- Added an option to show how many lags were chosen when an information
  criterion has been used.

## lpirfs 0.1.6

CRAN release: 2019-10-11

- New S3 methods for all main functions to use
  [`summary()`](https://rdrr.io/r/base/summary.html) and
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html)

- More flexible options for the HAC estimators, such as pre-whitening,
  sample size adjustment, etc.

- New vignette

- Updated documentation

## lpirfs 0.1.5

CRAN release: 2019-04-11

- Fixed a bug for
  [`lp_lin_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  and
  [`lp_nl_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  regarding the construction of the endogenous and exogenous variables.

- Fixed a bug for
  [`lp_nl_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  when using the switching variable.

- Fixed a bug for
  [`lp_lin_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  and
  [`lp_nl_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  when a pooling model is specified.

- New checks for
  [`lp_lin_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  and
  [`lp_nl_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  to see whether shock variable has been dropped during estimation,
  potentially because of co-linearity or identification issues.

- [`lp_nl_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  now returns the (transformed) switching variable as a tibble along
  with the original data for comparabaility.

- Updated documentation.

- Updated examples.

## lpirfs 0.1.4

CRAN release: 2018-12-11

- Added two functions to estimate linear and nonlinear irfs for panel
  data.

- Added an option to choose whether to use lagged values of the
  switching variable in nonlinear models.

- Added an option to use a dummy approach for the nonlinear models.

- Deleted messages about how models are estimated (e.g. with or without
  exogenous data).

- Changed input name in
  [`lp_lin_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  for consistency:

| function | old input name | new input name |
|:---|:---|:---|
| [`lp_lin_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md) | `twosls` | `use_twosls` |

## lpirfs 0.1.3

CRAN release: 2018-09-29

- Included an option to conduct 2SLS with
  [`lp_lin_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md).

- Included an option to set the lag length of the endogenous variables
  in
  [`lp_lin_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  and
  [`lp_nl_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  to zero.

- Deleted the deprecated plot functions `plot_lin_irfs()` and
  `plot_nl_irfs()`.

- Improved documentation.

- Changed input names in
  [`lp_lin_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  and
  [`lp_nl_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  for consistency:

| function | old input name | new input name |
|:---|:---|:---|
| [`lp_lin_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md) | `instr` | `shock` |
| [`lp_nl_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md) | `instr` | `shock` |

## lpirfs 0.1.2

CRAN release: 2018-08-17

- Fixed an error in
  [`lp_nl()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  when lags are chosen by a lag length criterion. Version 0.1.1 chooses
  lags based on linear instead of nonlinear data.

- Removed the dependency on the *vars* package.

- [`lp_lin()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  and
  [`lp_nl()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  now allow to include exogenous variables and exogenous variables with
  contemporaneous impact.

- `plot_lin_irfs()` and `plot_nl_irfs()` are deprecated and have been
  replaced by
  [`plot_lin()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  and
  [`plot_nl()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md).

- Two new functions named
  [`lp_lin_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  and
  [`lp_nl_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  allow to estimate linear and nonlinear impulse responses with
  identified shocks (instrument variables).

- Input names in
  [`lp_lin()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  and
  [`lp_nl()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  have been changed for consistency:

| function | old input name | new input name |
|:---|:---|:---|
| [`lp_lin()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md) | `lags_lin` | `lags_endog_lin` |
| [`lp_nl()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md) | `lags_lin` | `lags_endog_lin` |
| [`lp_nl()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md) | `lags_nl` | `lags_endog_nl` |
| [`lp_nl()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md) | `hp_filter` | `use_hp` |

## lpirfs 0.1.1

CRAN release: 2018-07-11

- The dependency on the *mFilter* package is removed.
  [`hp_filter()`](https://adaemmerp.github.io/lpirfs/reference/hp_filter.md)
  is now written in C++ to improve efficiency.

- A problem with a C++ function is resolved so that the package can also
  be installed on Oracle Solaris.

- Renamed functions:

| original name      | new name             |
|:-------------------|:---------------------|
| `lm_function`      | `get_resids_ols`     |
| `reduced_var`      | `get_mat_chol`       |
| `find_lag_c`       | `get_vals_lagcrit`   |
| `newey_west_c`     | `newey_west`         |
| `switching_series` | `get_vals_switching` |

## lpirfs 0.1.0

CRAN release: 2018-07-05

- First CRAN release.

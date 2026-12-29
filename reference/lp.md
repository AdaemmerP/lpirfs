# Estimate impulse responses with local projections

`lp()` estimates impulse responses by local projections (Jordà 2005):
for each horizon \\h = 0, \dots, H\\, one regression of the outcome in
\\t + h\\ on the shock in \\t\\ and lags of the variables. Standard
errors come from the influence functions of the responses. The article
[Methods](https://adaemmerp.github.io/lpirfs/articles/methods.html)
explains each option in detail.

## Usage

``` r
lp(
  data,
  outcome,
  shock = NULL,
  lags,
  controls = NULL,
  contemporaneous = NULL,
  horizons = 20,
  identify = NULL,
  state = NULL,
  asymmetry = NULL,
  panel = NULL,
  transform = c("level", "long_diff", "cumulative"),
  shock_size = c("unit", "sd"),
  vcov = NULL,
  level = c(0.68, 0.9),
  estimator = c("ols", "bias_corrected", "smooth"),
  bands = c("pointwise", "supt"),
  inference = c("analytic", "bootstrap"),
  options = lp_options()
)
```

## Arguments

- data:

  A data frame with the variables in columns and the periods in rows, in
  time order and without gaps. Tibbles and data.tables work as well. For
  [`panel()`](https://adaemmerp.github.io/lpirfs/reference/panel.md),
  one row per unit and period, in any order.

- outcome:

  \<[`tidy-select`](https://tidyselect.r-lib.org/reference/language.html)\>
  One or more response variables.

- shock:

  \<[`tidy-select`](https://tidyselect.r-lib.org/reference/language.html)\>
  The shock. Without `identify`, exactly one observed shock variable.
  With
  [`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md),
  a subset of the ordering; `NULL` (default) estimates the responses to
  all variables of the ordering. With
  [`diff_in_diff()`](https://adaemmerp.github.io/lpirfs/reference/diff_in_diff.md),
  the binary treatment indicator.

- lags:

  The number of lags `p` of the variables in each equation: a whole
  number `>= 0`,
  [`lag_lengths()`](https://adaemmerp.github.io/lpirfs/reference/lag_lengths.md)
  for a number per group of variables, or
  [`select_lags()`](https://adaemmerp.github.io/lpirfs/reference/select_lags.md).
  There is no default; typical values are 2 for annual, 4 for quarterly
  and 12 for monthly data. With
  [`diff_in_diff()`](https://adaemmerp.github.io/lpirfs/reference/diff_in_diff.md)
  it may be left out, for no lags.

- controls:

  \<[`tidy-select`](https://tidyselect.r-lib.org/reference/language.html)\>
  Further variables that enter every equation with their lags
  `1, ..., p`.

- contemporaneous:

  \<[`tidy-select`](https://tidyselect.r-lib.org/reference/language.html)\>
  Control variables that also enter with their value in `t`. Only for
  variables that the shock does not move in the same period. With
  [`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md)
  they are ordered before all variables of the ordering; not available
  with `recursive(method = "jorda")`, whose regressions are dated one
  period after the shock.

- horizons:

  The largest horizon \\H\\; responses are estimated for \\h = 0, 1,
  \dots, H\\, with
  [`diff_in_diff()`](https://adaemmerp.github.io/lpirfs/reference/diff_in_diff.md)
  also for the horizons before the treatment.

- identify:

  `NULL` for an observed shock,
  [`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md),
  [`iv()`](https://adaemmerp.github.io/lpirfs/reference/iv.md) or
  [`diff_in_diff()`](https://adaemmerp.github.io/lpirfs/reference/diff_in_diff.md).

- state:

  `NULL`, or
  [`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md) for
  responses that differ between two regimes.

- asymmetry:

  `NULL`, or
  [`asymmetry()`](https://adaemmerp.github.io/lpirfs/reference/asymmetry.md)
  for responses that differ between positive and negative shocks.

- panel:

  `NULL` for a time series, or
  [`panel()`](https://adaemmerp.github.io/lpirfs/reference/panel.md) for
  panel data with fixed effects.

- transform:

  The outcome at horizon \\h\\: `"level"` is \\y\_{t+h}\\, `"long_diff"`
  is \\y\_{t+h} - y\_{t-1}\\, with lags of the first difference of the
  outcome, and `"cumulative"` is \\y_t + \dots + y\_{t+h}\\; see the
  section on transformations.

- shock_size:

  `"unit"` for a shock that moves the shock variable by one unit, `"sd"`
  for a shock of one standard deviation: of the shock variable for an
  observed shock, of the orthogonalized innovation with
  [`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md).

- vcov:

  `NULL` for the default described below, or one of `"HC0"`, `"HC1"`,
  `"NW"` (Newey-West) and `"iid"`; for panels also `"cluster"`,
  `"twoway"` and `"DK"` (Driscoll-Kraay).

- level:

  The confidence levels of the bands, numbers between 0 and 1.

- estimator:

  `"ols"` for least squares (two-stage with
  [`iv()`](https://adaemmerp.github.io/lpirfs/reference/iv.md)) at each
  horizon, `"bias_corrected"` for least squares with the bias correction
  of Herbst and Johannsen (2024) and `"smooth"` for smooth local
  projections; see the section on estimators.

- bands:

  `"pointwise"` for bands that hold at each horizon, `"supt"` for
  simultaneous bands that hold at all horizons of a response together.

- inference:

  `"analytic"` for bands from the standard errors, `"bootstrap"` for
  bands from a recursive VAR bootstrap (time series) or a wild cluster
  bootstrap (panels).

- options:

  Further settings from
  [`lp_options()`](https://adaemmerp.github.io/lpirfs/reference/lp_options.md).

## Value

An object with the impulse responses. Use
[tidy()](https://generics.r-lib.org/reference/tidy.html) for a data
frame with estimates, standard errors and bands,
[autoplot()](https://ggplot2.tidyverse.org/reference/autoplot.html) or
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) for figures,
[`summary()`](https://rdrr.io/r/base/summary.html) for tables and
[glance()](https://generics.r-lib.org/reference/glance.html) for the
diagnostics of each regression.
[`coef()`](https://rdrr.io/r/stats/coef.html),
[`confint()`](https://rdrr.io/r/stats/confint.html),
[`vcov()`](https://rdrr.io/r/stats/vcov.html) and
[`nobs()`](https://rdrr.io/r/stats/nobs.html) work as for other models.

## Lags

The equation of each outcome contains lags `1, ..., lags` of the
outcome, the shock (with
[`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md):
all variables of the ordering), `controls`, `contemporaneous` and the
instruments of
[`iv()`](https://adaemmerp.github.io/lpirfs/reference/iv.md). With the
shock in `t`, this is the lag-augmented local projection of Montiel Olea
and Plagborg-Møller (2021) if `lags` is at least the lag order of the
system, so choose it generously. The response of an outcome does not
depend on the other outcomes; variables in `controls` enter every
equation.
[`lag_lengths()`](https://adaemmerp.github.io/lpirfs/reference/lag_lengths.md)
sets the number of lags per group,
[`select_lags()`](https://adaemmerp.github.io/lpirfs/reference/select_lags.md)
chooses it by an information criterion.

## Identification

- `identify = NULL`: an observed shock.

- [`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md):
  the orthogonalized innovation of a variable in a recursive ordering.
  The projection controls for the variables ordered before it in `t`
  (Plagborg-Møller and Wolf 2021). With `method = "jorda"`, the
  responses are the coefficients on the first lags times the Cholesky
  shock matrix of a VAR (Jordà 2005); the uncertainty of the shock
  matrix is not in the standard errors.

- [`iv()`](https://adaemmerp.github.io/lpirfs/reference/iv.md):
  two-stage least squares with external instruments (Stock and Watson
  2018). [glance()](https://generics.r-lib.org/reference/glance.html)
  reports the first-stage F statistic.

- [`diff_in_diff()`](https://adaemmerp.github.io/lpirfs/reference/diff_in_diff.md):
  a binary treatment in a panel (Dube, Girardi, Jordà and Taylor 2025).

## States

With [`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md),
the shock and all regressors except the constant are interacted with the
regime weights \\1 - F_t\\ and \\F_t\\. The result has one row per
regime and, with `difference = TRUE`, one for their difference. If the
state itself responds to the shock, the responses are those to small
shocks (Gonçalves, Herrera, Kilian and Pesavento 2024).

## Asymmetry

With
[`asymmetry()`](https://adaemmerp.github.io/lpirfs/reference/asymmetry.md),
the shock enters together with its positive part `max(x, 0)`, both in
`t` and with their lags (Gonçalves, Herrera, Kilian and Pesavento 2021,
Section 5). By default the result has the responses to shocks of +1 and
-1, averaged over the distribution of the shock, and with
`difference = TRUE` their sum, which is zero if the response is
symmetric. These responses assume an i.i.d. shock and the right lag
order; `lp()` warns if the shock looks serially correlated. Unlike a
linear response, they depend on the size of the shock, so choose a size
within the range of the shock, for instance with `shock_size = "sd"`.
`response = "conditional"` gives the coefficients of the positive and
the negative part of the shock per unit, as in Tenreyro and Thwaites
(2016). For time series with an observed shock only.

## Panels

With [`panel()`](https://adaemmerp.github.io/lpirfs/reference/panel.md),
the data are in long format, one row per unit and period. Lags and leads
stay within units, and the fixed effects are partialed out, which gives
the responses of a regression with dummies. Each unit needs a row for
every period between its first and last; use `NA` for missing values. As
in fixest, rows alone in their fixed-effect group are left out. A shock
that is the same for all units in a period cannot be estimated with time
fixed effects; use `fe = "individual"`, possibly with `vcov = "DK"`.
With few periods, unit fixed effects and lags of the outcome bias the
estimates (Nickell 1981).

## Difference-in-differences

With `identify = diff_in_diff(pre = ...)`, `shock` is a binary treatment
and [`panel()`](https://adaemmerp.github.io/lpirfs/reference/panel.md)
needs `fe = "time"`. For \\h = -\mathrm{pre}, \dots, H\\, `lp()`
regresses \\y\_{t+h} - y\_{t-1}\\ on the indicator of units entering
treatment in \\t\\, among newly treated units and clean controls. `lags`
may be left out.
[`diff_in_diff()`](https://adaemmerp.github.io/lpirfs/reference/diff_in_diff.md)
describes the samples, weights and baselines.

## Transformations

`"long_diff"` is the long-difference local projection of Jordà and
Taylor (2025): \\y\_{t+h} - y\_{t-1}\\ on the shock and the lags of the
first difference of the outcome; the shock and the controls enter as
given. It is not available with
[`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md),
and the outcome cannot also be the shock or a control. With `"level"`
and `lags >= 1`, \\y\_{t-1}\\ is a regressor, so the response is that of
the long difference with lags in levels.

## Standard errors

With `vcov = NULL`, time series use `"HC1"` where lag augmentation makes
it valid (Montiel Olea and Plagborg-Møller 2021): an observed shock,
`recursive(method = "controls")` or
[`iv()`](https://adaemmerp.github.io/lpirfs/reference/iv.md), with at
least one lag of the shock and without `state`; with
[`asymmetry()`](https://adaemmerp.github.io/lpirfs/reference/asymmetry.md),
the standard errors of the unconditional responses include the
estimation of the mean effect of the shock on its positive part.
Otherwise they use Newey-West (`"NW"`) with bandwidth `h` at horizon
`h`. Panels cluster by unit; `"twoway"` clusters by unit and period
(Cameron, Gelbach and Miller 2011) and `"DK"` is Driscoll and Kraay
(1998). Small-sample corrections follow
[`fixest::feols()`](https://lrberge.github.io/fixest/reference/feols.html).
With `shock_size = "sd"`, the standard deviation is treated as known.

## Estimators, bands and bootstrap

- `estimator = "bias_corrected"` removes the small-sample bias of order
  \\1/T\\ (Herbst and Johannsen 2024). Standard errors stay those of
  least squares;
  [`glance()`](https://generics.r-lib.org/reference/glance.html) keeps
  the uncorrected responses in `ols.estimate`. For time series with an
  observed shock or `recursive(method = "controls")`, `lags >= 1` and no
  `state`.

- `estimator = "smooth"` smooths each response across horizons with
  penalized B-splines, the penalty chosen by cross-validation (Barnichon
  and Brownlees 2019); see
  [`lp_options()`](https://adaemmerp.github.io/lpirfs/reference/lp_options.md).
  It is a tool for point estimates: bands around the smooth estimate
  have no guarantee of coverage (Montiel Olea, Plagborg-Møller, Qian and
  Wolf 2026), so by default the bands are those of the ordinary local
  projection. Not for panels or `recursive(method = "jorda")`.

- `bands = "supt"` gives simultaneous bands that cover the whole
  response with probability `level` (Montiel Olea and Plagborg-Møller
  2019). They use the correlation of the estimates across horizons,
  which [`vcov()`](https://rdrr.io/r/stats/vcov.html) returns.

- `inference = "bootstrap"`: for time series, percentile-t bands from a
  bias-corrected recursive VAR bootstrap (Montiel Olea and
  Plagborg-Møller 2021), for an observed shock or
  [`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md)
  with the same number of lags for all variables. For panels, the wild
  cluster bootstrap-t with the null imposed (Cameron, Gelbach and Miller
  2008; Roodman, Nielsen, MacKinnon and Webb 2019), which stays reliable
  with few clusters or few treated clusters; for an observed shock or
  `diff_in_diff(weights = "variance")`. Call
  [`set.seed()`](https://rdrr.io/r/base/Random.html) first for
  reproducible bands. Estimates, standard errors and
  [`vcov()`](https://rdrr.io/r/stats/vcov.html) stay analytic.

- `tidy(fit, significance = TRUE)` adds significance bands around zero
  (Inoue, Jordà and Kuersteiner 2026): if the response leaves its band
  at any horizon, the hypothesis of no effect at all horizons is
  rejected.

For time series, Montiel Olea, Plagborg-Møller, Qian and Wolf (2026,
Section VII) recommend bias-corrected estimates with bootstrap bands.
They are not the default because they cover fewer models and depend on
random numbers. Combinations that are not available stop with a message.

## Coefficients and binary outcomes

The result holds the responses, not the coefficients of the lags and
controls. To see them, estimate one horizon with
[lm()](https://rdrr.io/r/stats/lm.html) and the data from
[model.frame()](https://adaemmerp.github.io/lpirfs/reference/lp_equation.md),
as in the examples. A binary outcome gives a linear probability model.

## Functions with the same name

lpSolve and mgcv also have `lp()`, and fixest has
[`panel()`](https://adaemmerp.github.io/lpirfs/reference/panel.md). If
another package masks them, call `lpirfs::lp()` and
[`lpirfs::panel()`](https://adaemmerp.github.io/lpirfs/reference/panel.md);
`lp()` stops if
[`panel()`](https://adaemmerp.github.io/lpirfs/reference/panel.md) in
its call comes from another package.

## References

Barnichon, R. and Brownlees, C. (2019). Impulse Response Estimation by
Smooth Local Projections. *Review of Economics and Statistics* 101(3),
522-530.
[doi:10.1162/rest_a_00778](https://doi.org/10.1162/rest_a_00778)

Cameron, A. C., Gelbach, J. B. and Miller, D. L. (2008). Bootstrap-Based
Improvements for Inference with Clustered Errors. *Review of Economics
and Statistics* 90(3), 414-427.
[doi:10.1162/rest.90.3.414](https://doi.org/10.1162/rest.90.3.414)

Cameron, A. C., Gelbach, J. B. and Miller, D. L. (2011). Robust
Inference With Multiway Clustering. *Journal of Business & Economic
Statistics* 29(2), 238-249.
[doi:10.1198/jbes.2010.07136](https://doi.org/10.1198/jbes.2010.07136)

Driscoll, J. C. and Kraay, A. C. (1998). Consistent Covariance Matrix
Estimation With Spatially Dependent Panel Data. *Review of Economics and
Statistics* 80(4), 549-560.
[doi:10.1162/003465398557825](https://doi.org/10.1162/003465398557825)

Dube, A., Girardi, D., Jordà, Ò. and Taylor, A. M. (2025). A Local
Projections Approach to Difference-in-Differences. *Journal of Applied
Econometrics* 40(7), 741-758.
[doi:10.1002/jae.70000](https://doi.org/10.1002/jae.70000)

Gonçalves, S., Herrera, A. M., Kilian, L. and Pesavento, E. (2021).
Impulse Response Analysis for Structural Dynamic Models with Nonlinear
Regressors. *Journal of Econometrics* 225(1), 107-130.
[doi:10.1016/j.jeconom.2021.06.009](https://doi.org/10.1016/j.jeconom.2021.06.009)

Gonçalves, S., Herrera, A. M., Kilian, L. and Pesavento, E. (2024).
State-Dependent Local Projections. *Journal of Econometrics* 244(2),
105702.
[doi:10.1016/j.jeconom.2024.105702](https://doi.org/10.1016/j.jeconom.2024.105702)

Herbst, E. P. and Johannsen, B. K. (2024). Bias in Local Projections.
*Journal of Econometrics* 240(1), 105655.
[doi:10.1016/j.jeconom.2024.105655](https://doi.org/10.1016/j.jeconom.2024.105655)

Inoue, A., Jordà, Ò. and Kuersteiner, G. M. (2026). Inference for Local
Projections. *Econometrics Journal* 29(1), 2-26.
[doi:10.1093/ectj/utaf004](https://doi.org/10.1093/ectj/utaf004)

Jordà, Ò. (2005). Estimation and Inference of Impulse Responses by Local
Projections. *American Economic Review* 95(1), 161-182.
[doi:10.1257/0002828053828518](https://doi.org/10.1257/0002828053828518)

Jordà, Ò. and Taylor, A. M. (2025). Local Projections. *Journal of
Economic Literature* 63(1), 59-110.
[doi:10.1257/jel.20241521](https://doi.org/10.1257/jel.20241521)

Montiel Olea, J. L. and Plagborg-Møller, M. (2019). Simultaneous
Confidence Bands: Theory, Implementation, and an Application to SVARs.
*Journal of Applied Econometrics* 34(1), 1-17.
[doi:10.1002/jae.2656](https://doi.org/10.1002/jae.2656)

Montiel Olea, J. L. and Plagborg-Møller, M. (2021). Local Projection
Inference Is Simpler and More Robust Than You Think. *Econometrica*
89(4), 1789-1823.
[doi:10.3982/ECTA18756](https://doi.org/10.3982/ECTA18756)

Montiel Olea, J. L., Plagborg-Møller, M., Qian, E. and Wolf, C. K.
(2026). Local Projections or Vector Autoregressions? A Primer for
Macroeconomists. *NBER Macroeconomics Annual* 40, 111-152.
[doi:10.1086/738945](https://doi.org/10.1086/738945)

Nickell, S. (1981). Biases in Dynamic Models with Fixed Effects.
*Econometrica* 49(6), 1417-1426.
[doi:10.2307/1911408](https://doi.org/10.2307/1911408)

Plagborg-Møller, M. and Wolf, C. K. (2021). Local Projections and VARs
Estimate the Same Impulse Responses. *Econometrica* 89(2), 955-980.
[doi:10.3982/ECTA17813](https://doi.org/10.3982/ECTA17813)

Ramey, V. A. and Zubairy, S. (2018). Government Spending Multipliers in
Good Times and in Bad: Evidence from US Historical Data. *Journal of
Political Economy* 126(2), 850-901.
[doi:10.1086/696277](https://doi.org/10.1086/696277)

Roodman, D., Nielsen, M. Ø., MacKinnon, J. G. and Webb, M. D. (2019).
Fast and Wild: Bootstrap Inference in Stata Using boottest. *Stata
Journal* 19(1), 4-60.
[doi:10.1177/1536867X19830877](https://doi.org/10.1177/1536867X19830877)

Stock, J. H. and Watson, M. W. (2018). Identification and Estimation of
Dynamic Causal Effects in Macroeconomics Using External Instruments.
*Economic Journal* 128(610), 917-948.
[doi:10.1111/ecoj.12593](https://doi.org/10.1111/ecoj.12593)

Tenreyro, S. and Thwaites, G. (2016). Pushing on a String: US Monetary
Policy Is Less Powerful in Recessions. *American Economic Journal:
Macroeconomics* 8(4), 43-74.
[doi:10.1257/mac.20150016](https://doi.org/10.1257/mac.20150016)

## Examples

``` r
# All shocks, identified recursively in the order of the outcomes
fit <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  lags = 4,
  horizons = 12,
  identify = recursive()
)
fit
#> Local projections: 3 outcomes x 3 shocks, horizons 0-12
#> Identification: recursive (contemporaneous controls), GDP_gap -> Infl -> FF
#> Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
#> Observations: 189 (h = 0) to 177 (h = 12)
#> 
#> Equation for GDP_gap and FF, 1 of 9 (fixest syntax, see formula()):
#>   f(GDP_gap, 0:12) ~ FF + GDP_gap + Infl + l(GDP_gap, 1:4) + l(Infl, 1:4) +
#>     l(FF, 1:4)
#> 
#> Use summary(), tidy() or autoplot() to inspect the results.
tidy(fit)
#>     outcome   shock state  h     estimate  std.error     conf.low    conf.high
#> 1   GDP_gap GDP_gap  <NA>  0  1.000000000 0.00000000  1.000000000  1.000000000
#> 2   GDP_gap GDP_gap  <NA>  1  1.144511803 0.08930975  0.997610338  1.291413267
#> 3   GDP_gap GDP_gap  <NA>  2  1.136663929 0.13509493  0.914452543  1.358875315
#> 4   GDP_gap GDP_gap  <NA>  3  1.007069626 0.17568076  0.718100492  1.296038759
#> 5   GDP_gap GDP_gap  <NA>  4  0.863357437 0.19555554  0.541697191  1.185017682
#> 6   GDP_gap GDP_gap  <NA>  5  0.588227894 0.21644318  0.232210544  0.944245243
#> 7   GDP_gap GDP_gap  <NA>  6  0.426862887 0.20250864  0.093765824  0.759959951
#> 8   GDP_gap GDP_gap  <NA>  7  0.258261828 0.19363388 -0.060237570  0.576761226
#> 9   GDP_gap GDP_gap  <NA>  8  0.028461396 0.21530027 -0.325676037  0.382598830
#> 10  GDP_gap GDP_gap  <NA>  9  0.008792235 0.22665496 -0.364021994  0.381606464
#> 11  GDP_gap GDP_gap  <NA> 10  0.049936704 0.21500580 -0.303716369  0.403589778
#> 12  GDP_gap GDP_gap  <NA> 11  0.095630383 0.22682920 -0.277470447  0.468731213
#> 13  GDP_gap GDP_gap  <NA> 12  0.050368984 0.23956126 -0.343674222  0.444412190
#> 14  GDP_gap    Infl  <NA>  0  0.000000000 0.00000000  0.000000000  0.000000000
#> 15  GDP_gap    Infl  <NA>  1  0.121966892 0.06116247  0.021363587  0.222570198
#> 16  GDP_gap    Infl  <NA>  2  0.074571721 0.08838464 -0.070808082  0.219951524
#> 17  GDP_gap    Infl  <NA>  3  0.055570664 0.12026309 -0.142244517  0.253385845
#> 18  GDP_gap    Infl  <NA>  4  0.004107540 0.14762534 -0.238714541  0.246929622
#> 19  GDP_gap    Infl  <NA>  5 -0.031265746 0.17686668 -0.322185538  0.259654047
#> 20  GDP_gap    Infl  <NA>  6 -0.066346238 0.18176577 -0.365324321  0.232631845
#> 21  GDP_gap    Infl  <NA>  7 -0.112812211 0.18710472 -0.420572081  0.194947659
#> 22  GDP_gap    Infl  <NA>  8 -0.247988515 0.18626506 -0.554367272  0.058390242
#> 23  GDP_gap    Infl  <NA>  9 -0.257739105 0.18917222 -0.568899721  0.053421511
#> 24  GDP_gap    Infl  <NA> 10 -0.354855017 0.18338860 -0.656502416 -0.053207618
#> 25  GDP_gap    Infl  <NA> 11 -0.260012103 0.19724235 -0.584446902  0.064422696
#> 26  GDP_gap    Infl  <NA> 12 -0.276704673 0.20278108 -0.610249870  0.056840524
#> 27  GDP_gap      FF  <NA>  0  0.000000000 0.00000000  0.000000000  0.000000000
#> 28  GDP_gap      FF  <NA>  1  0.054839336 0.07194388 -0.063497815  0.173176487
#> 29  GDP_gap      FF  <NA>  2 -0.241622469 0.10481235 -0.414023439 -0.069221500
#> 30  GDP_gap      FF  <NA>  3 -0.327764079 0.13807572 -0.554878435 -0.100649724
#> 31  GDP_gap      FF  <NA>  4 -0.432204169 0.13541040 -0.654934461 -0.209473876
#> 32  GDP_gap      FF  <NA>  5 -0.570687695 0.14686087 -0.812252322 -0.329123068
#> 33  GDP_gap      FF  <NA>  6 -0.621613489 0.15023724 -0.868731755 -0.374495222
#> 34  GDP_gap      FF  <NA>  7 -0.645098631 0.16024436 -0.908677153 -0.381520109
#> 35  GDP_gap      FF  <NA>  8 -0.692326412 0.16553752 -0.964611403 -0.420041420
#> 36  GDP_gap      FF  <NA>  9 -0.773239793 0.17188977 -1.055973304 -0.490506282
#> 37  GDP_gap      FF  <NA> 10 -0.709255580 0.18805480 -1.018578198 -0.399932962
#> 38  GDP_gap      FF  <NA> 11 -0.573497669 0.20550024 -0.911515480 -0.235479858
#> 39  GDP_gap      FF  <NA> 12 -0.411042590 0.21657710 -0.767280221 -0.054804960
#> 40     Infl GDP_gap  <NA>  0 -0.082041689 0.11667975 -0.273962796  0.109879418
#> 41     Infl GDP_gap  <NA>  1  0.101721525 0.11623799 -0.089472950  0.292916000
#> 42     Infl GDP_gap  <NA>  2  0.168504955 0.11972355 -0.028422761  0.365432670
#> 43     Infl GDP_gap  <NA>  3  0.300093811 0.11201342  0.115848136  0.484339485
#> 44     Infl GDP_gap  <NA>  4  0.448700719 0.14287678  0.213689330  0.683712109
#> 45     Infl GDP_gap  <NA>  5  0.387866440 0.15345834  0.135449930  0.640282951
#> 46     Infl GDP_gap  <NA>  6  0.417362724 0.15517324  0.162125461  0.672599987
#> 47     Infl GDP_gap  <NA>  7  0.468556179 0.15897555  0.207064662  0.730047696
#> 48     Infl GDP_gap  <NA>  8  0.427669668 0.14701515  0.185851269  0.669488067
#> 49     Infl GDP_gap  <NA>  9  0.359690061 0.16335700  0.090991706  0.628388416
#> 50     Infl GDP_gap  <NA> 10  0.465821097 0.21088669  0.118943366  0.812698829
#> 51     Infl GDP_gap  <NA> 11  0.538653116 0.19474841  0.218320495  0.858985737
#> 52     Infl GDP_gap  <NA> 12  0.313649328 0.16517918  0.041953762  0.585344894
#> 53     Infl    Infl  <NA>  0  1.000000000 0.00000000  1.000000000  1.000000000
#> 54     Infl    Infl  <NA>  1  0.554422695 0.10186554  0.386868790  0.721976599
#> 55     Infl    Infl  <NA>  2  0.426898248 0.10744122  0.250173160  0.603623336
#> 56     Infl    Infl  <NA>  3  0.376916242 0.11169078  0.193201262  0.560631222
#> 57     Infl    Infl  <NA>  4  0.575074671 0.11305921  0.389108812  0.761040529
#> 58     Infl    Infl  <NA>  5  0.378597278 0.14149196  0.145863720  0.611330835
#> 59     Infl    Infl  <NA>  6  0.396077213 0.16310001  0.127801564  0.664352862
#> 60     Infl    Infl  <NA>  7  0.338824212 0.14823131  0.095005407  0.582643017
#> 61     Infl    Infl  <NA>  8  0.389140540 0.15776755  0.129636017  0.648645064
#> 62     Infl    Infl  <NA>  9  0.224150199 0.18455187 -0.079410616  0.527711014
#> 63     Infl    Infl  <NA> 10  0.317955515 0.21671757 -0.038513165  0.674424195
#> 64     Infl    Infl  <NA> 11  0.209399694 0.19104694 -0.104844555  0.523643944
#> 65     Infl    Infl  <NA> 12  0.157771435 0.17588202 -0.131528738  0.447071609
#> 66     Infl      FF  <NA>  0  0.000000000 0.00000000  0.000000000  0.000000000
#> 67     Infl      FF  <NA>  1  0.205755583 0.12386971  0.002008047  0.409503118
#> 68     Infl      FF  <NA>  2  0.097313583 0.16308424 -0.170936117  0.365563283
#> 69     Infl      FF  <NA>  3  0.078920036 0.15811032 -0.181148295  0.338988367
#> 70     Infl      FF  <NA>  4  0.067659792 0.19694639 -0.256288190  0.391607774
#> 71     Infl      FF  <NA>  5  0.176685129 0.23502848 -0.209902322  0.563272580
#> 72     Infl      FF  <NA>  6 -0.021650392 0.20046325 -0.351383101  0.308082318
#> 73     Infl      FF  <NA>  7 -0.179902768 0.15346954 -0.432337699  0.072532163
#> 74     Infl      FF  <NA>  8 -0.356705986 0.16976662 -0.635947229 -0.077464743
#> 75     Infl      FF  <NA>  9 -0.467664108 0.15298107 -0.719295578 -0.216032639
#> 76     Infl      FF  <NA> 10 -0.617175555 0.16910280 -0.895324913 -0.339026197
#> 77     Infl      FF  <NA> 11 -0.387975935 0.15318433 -0.639941729 -0.136010140
#> 78     Infl      FF  <NA> 12 -0.591120194 0.14378087 -0.827618686 -0.354621703
#> 79       FF GDP_gap  <NA>  0  0.249662812 0.09508132  0.093267953  0.406057672
#> 80       FF GDP_gap  <NA>  1  0.611111247 0.12996707  0.397334440  0.824888055
#> 81       FF GDP_gap  <NA>  2  0.790981206 0.15598906  0.534402029  1.047560383
#> 82       FF GDP_gap  <NA>  3  0.855126613 0.18935888  0.543658979  1.166594247
#> 83       FF GDP_gap  <NA>  4  0.761063800 0.20787450  0.419140679  1.102986921
#> 84       FF GDP_gap  <NA>  5  0.842154135 0.23993634  0.447493972  1.236814298
#> 85       FF GDP_gap  <NA>  6  0.916411111 0.25168888  0.502419743  1.330402478
#> 86       FF GDP_gap  <NA>  7  0.706015793 0.26075689  0.277108883  1.134922704
#> 87       FF GDP_gap  <NA>  8  0.417455715 0.23578084  0.029630749  0.805280681
#> 88       FF GDP_gap  <NA>  9  0.297706982 0.20955771 -0.046984773  0.642398737
#> 89       FF GDP_gap  <NA> 10  0.598680662 0.26670518  0.159989684  1.037371639
#> 90       FF GDP_gap  <NA> 11  0.503651156 0.27267778  0.055136121  0.952166190
#> 91       FF GDP_gap  <NA> 12  0.338177415 0.31183186 -0.174740346  0.851095176
#> 92       FF    Infl  <NA>  0  0.153610524 0.12868183 -0.058052256  0.365273304
#> 93       FF    Infl  <NA>  1  0.290012964 0.15150639  0.040807121  0.539218808
#> 94       FF    Infl  <NA>  2  0.441307111 0.18908201  0.130294872  0.752319349
#> 95       FF    Infl  <NA>  3  0.510569952 0.20890221  0.166956395  0.854183509
#> 96       FF    Infl  <NA>  4  0.413988652 0.19232950  0.097634782  0.730342523
#> 97       FF    Infl  <NA>  5  0.374236256 0.20350462  0.039500947  0.708971565
#> 98       FF    Infl  <NA>  6  0.550920944 0.22044876  0.188315008  0.913526880
#> 99       FF    Infl  <NA>  7  0.396342299 0.22080388  0.033152237  0.759532361
#> 100      FF    Infl  <NA>  8  0.334087470 0.23427326 -0.051257745  0.719432685
#> 101      FF    Infl  <NA>  9  0.255333525 0.24482428 -0.147366575  0.658033625
#> 102      FF    Infl  <NA> 10  0.225780334 0.22996234 -0.152474057  0.604034725
#> 103      FF    Infl  <NA> 11  0.253869534 0.21660251 -0.102409895  0.610148962
#> 104      FF    Infl  <NA> 12  0.225068247 0.21824895 -0.133919332  0.584055825
#> 105      FF      FF  <NA>  0  1.000000000 0.00000000  1.000000000  1.000000000
#> 106      FF      FF  <NA>  1  1.046412863 0.14653121  0.805390478  1.287435247
#> 107      FF      FF  <NA>  2  0.659400962 0.18854411  0.349273505  0.969528419
#> 108      FF      FF  <NA>  3  0.671467092 0.22237981  0.305684851  1.037249332
#> 109      FF      FF  <NA>  4  0.645626658 0.24332157  0.245398287  1.045855028
#> 110      FF      FF  <NA>  5  0.667351724 0.24765361  0.259997780  1.074705668
#> 111      FF      FF  <NA>  6  0.556942206 0.28569664  0.087013053  1.026871359
#> 112      FF      FF  <NA>  7  0.253839799 0.31387062 -0.262431423  0.770111020
#> 113      FF      FF  <NA>  8  0.144113502 0.26891411 -0.298210842  0.586437847
#> 114      FF      FF  <NA>  9  0.092194955 0.26807211 -0.348744419  0.533134330
#> 115      FF      FF  <NA> 10 -0.109497351 0.26340911 -0.542766777  0.323772076
#> 116      FF      FF  <NA> 11 -0.312590434 0.20989109 -0.657830556  0.032649688
#> 117      FF      FF  <NA> 12 -0.325986103 0.19541195 -0.647410155 -0.004562051
#>     conf.level
#> 1          0.9
#> 2          0.9
#> 3          0.9
#> 4          0.9
#> 5          0.9
#> 6          0.9
#> 7          0.9
#> 8          0.9
#> 9          0.9
#> 10         0.9
#> 11         0.9
#> 12         0.9
#> 13         0.9
#> 14         0.9
#> 15         0.9
#> 16         0.9
#> 17         0.9
#> 18         0.9
#> 19         0.9
#> 20         0.9
#> 21         0.9
#> 22         0.9
#> 23         0.9
#> 24         0.9
#> 25         0.9
#> 26         0.9
#> 27         0.9
#> 28         0.9
#> 29         0.9
#> 30         0.9
#> 31         0.9
#> 32         0.9
#> 33         0.9
#> 34         0.9
#> 35         0.9
#> 36         0.9
#> 37         0.9
#> 38         0.9
#> 39         0.9
#> 40         0.9
#> 41         0.9
#> 42         0.9
#> 43         0.9
#> 44         0.9
#> 45         0.9
#> 46         0.9
#> 47         0.9
#> 48         0.9
#> 49         0.9
#> 50         0.9
#> 51         0.9
#> 52         0.9
#> 53         0.9
#> 54         0.9
#> 55         0.9
#> 56         0.9
#> 57         0.9
#> 58         0.9
#> 59         0.9
#> 60         0.9
#> 61         0.9
#> 62         0.9
#> 63         0.9
#> 64         0.9
#> 65         0.9
#> 66         0.9
#> 67         0.9
#> 68         0.9
#> 69         0.9
#> 70         0.9
#> 71         0.9
#> 72         0.9
#> 73         0.9
#> 74         0.9
#> 75         0.9
#> 76         0.9
#> 77         0.9
#> 78         0.9
#> 79         0.9
#> 80         0.9
#> 81         0.9
#> 82         0.9
#> 83         0.9
#> 84         0.9
#> 85         0.9
#> 86         0.9
#> 87         0.9
#> 88         0.9
#> 89         0.9
#> 90         0.9
#> 91         0.9
#> 92         0.9
#> 93         0.9
#> 94         0.9
#> 95         0.9
#> 96         0.9
#> 97         0.9
#> 98         0.9
#> 99         0.9
#> 100        0.9
#> 101        0.9
#> 102        0.9
#> 103        0.9
#> 104        0.9
#> 105        0.9
#> 106        0.9
#> 107        0.9
#> 108        0.9
#> 109        0.9
#> 110        0.9
#> 111        0.9
#> 112        0.9
#> 113        0.9
#> 114        0.9
#> 115        0.9
#> 116        0.9
#> 117        0.9
autoplot(fit)


# Simultaneous bands, with significance bands around zero
fit <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  shock = FF,
  lags = 4,
  horizons = 12,
  identify = recursive(),
  bands = "supt"
)
autoplot(fit, significance = TRUE)


# The method of Jordà (2005) with the shock matrix of a VAR
lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  lags = 4,
  horizons = 12,
  identify = recursive(method = "jorda")
)
#> Local projections: 3 outcomes x 3 shocks, horizons 0-12
#> Identification: recursive (Jordà 2005), GDP_gap -> Infl -> FF
#> Lags: 4 | Standard errors: Newey-West (bandwidth h) | Bands: 68%, 90%
#> Observations: 189 (h = 0) to 178 (h = 12)
#> Equation: not shown, since the responses combine coefficients with the shock matrix
#> Use summary(), tidy() or autoplot() to inspect the results.

# Observed shock with two states, after Ramey and Zubairy (2018)
rz <- ag_data[-(1:6), ]
lp(
  rz,
  outcome = c(Gov, Tax, GDP),
  shock = Gov_shock_mean,
  lags = 4,
  controls = GDP_MA,
  horizons = 20,
  state = state(
    GDP_MA - 0.8,
    transition = "logistic",
    gamma = 3,
    labels = c("recession", "expansion")
  )
)
#> Local projections: 3 outcomes x 1 shock, horizons 0-20
#> Identification: observed shock Gov_shock_mean
#> Lags: 4 | Standard errors: Newey-West (bandwidth h) | Bands: 68%, 90%
#> States: recession / expansion; weight of expansion = 1 / (1 + exp(-3 x)), x = GDP_MA - 0.8, lagged 1 period
#> Observations: 234 (h = 0) to 214 (h = 20)
#> Equation: not shown, since the regime weights are not a column of the data (see model.frame())
#> Use summary(), tidy() or autoplot() to inspect the results.

# Responses to positive and negative spending shocks of one standard
# deviation, with their sum as a check of symmetry
lp(
  rz,
  outcome = c(Gov, GDP),
  shock = Gov_shock_mean,
  lags = 4,
  horizons = 12,
  shock_size = "sd",
  asymmetry = asymmetry(difference = TRUE)
)
#> Local projections: 2 outcomes x 1 shock, horizons 0-12
#> Identification: observed shock Gov_shock_mean
#> Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
#> Asymmetry: unconditional responses to shocks of +1 sd and -1 sd | sum of both
#> Shock size: one standard deviation
#> Observations: 234 (h = 0) to 222 (h = 12)
#> Equation: not shown, since the responses average over the distribution of the shock (see model.frame())
#> Use summary(), tidy() or autoplot() to inspect the results.

# Smooth local projection of output growth on a monetary policy shock
# (Barnichon and Brownlees 2019), with a line as the limit
fit <- lp(
  us_macro,
  outcome = yg,
  shock = ir,
  lags = 4,
  horizons = 20,
  identify = recursive(order = c(yg, pi, ir)),
  estimator = "smooth",
  options = lp_options(smooth_order = 2)
)
fit
#> Local projections: 1 outcome x 1 shock, horizons 0-20
#> Identification: recursive (contemporaneous controls), yg -> pi -> ir; shock: ir
#> Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
#> Estimator: smooth local projections, order 2 | lambda 0.01 (5-fold cross-validation over 35 values)
#> Bands and standard errors: ordinary local projections
#> Observations: 190 (h = 0) to 170 (h = 20)
#> Equation: not shown, since the responses are smoothed across horizons (see model.frame())
#> Use summary(), tidy() or autoplot() to inspect the results.
autoplot(fit)


# Bias-corrected responses to a monetary policy shock
# (Herbst and Johannsen 2024)
fit <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  shock = FF,
  lags = 4,
  horizons = 12,
  identify = recursive(),
  estimator = "bias_corrected"
)
fit
#> Local projections: 3 outcomes x 1 shock, horizons 0-12
#> Identification: recursive (contemporaneous controls), GDP_gap -> Infl -> FF; shock: FF
#> Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
#> Estimator: bias-corrected local projections (Herbst and Johannsen 2024)
#> Bands and standard errors: ordinary local projections
#> Observations: 189 (h = 0) to 177 (h = 12)
#> 
#> Equation for GDP_gap and FF, 1 of 3 (fixest syntax, see formula()):
#>   f(GDP_gap, 0:12) ~ FF + GDP_gap + Infl + l(GDP_gap, 1:4) + l(Infl, 1:4) +
#>     l(FF, 1:4)
#>   Gives the response before the bias correction.
#> 
#> Use summary(), tidy() or autoplot() to inspect the results.
head(glance(fit)[c("outcome", "h", "ols.estimate")])
#>   outcome h ols.estimate
#> 1 GDP_gap 0   0.00000000
#> 2    Infl 0   0.00000000
#> 3      FF 0   1.00000000
#> 4 GDP_gap 1   0.05483934
#> 5    Infl 1   0.20575558
#> 6      FF 1   1.04641286

# Bootstrap bands for the bias-corrected responses, as recommended by
# Montiel Olea, Plagborg-Møller, Qian and Wolf (2026); 200 samples to
# keep the example short
set.seed(1)
fit <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  shock = FF,
  lags = 4,
  horizons = 12,
  identify = recursive(),
  estimator = "bias_corrected",
  inference = "bootstrap",
  options = lp_options(boot_reps = 200)
)
fit
#> Local projections: 3 outcomes x 1 shock, horizons 0-12
#> Identification: recursive (contemporaneous controls), GDP_gap -> Infl -> FF; shock: FF
#> Lags: 4 | Standard errors: HC1 | Bands: 68%, 90% (bootstrap percentile-t)
#> Estimator: bias-corrected local projections (Herbst and Johannsen 2024)
#> Bands and standard errors: ordinary local projections
#> Bootstrap: 200 replications, VAR(4) with Pope correction, residuals drawn i.i.d.
#> Observations: 189 (h = 0) to 177 (h = 12)
#> 
#> Equation for GDP_gap and FF, 1 of 3 (fixest syntax, see formula()):
#>   f(GDP_gap, 0:12) ~ FF + GDP_gap + Infl + l(GDP_gap, 1:4) + l(Infl, 1:4) +
#>     l(FF, 1:4)
#>   Gives the response before the bias correction.
#> 
#> Use summary(), tidy() or autoplot() to inspect the results.
autoplot(fit)


# Government spending, instrumented by the identified shock
lp(
  ag_data,
  outcome = GDP,
  shock = Gov,
  lags = 4,
  identify = iv(Gov_shock_mean)
)
#> Local projections: 1 outcome x 1 shock, horizons 0-20
#> Identification: instrumental variables, Gov instrumented by Gov_shock_mean
#> Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
#> Observations: 234 (h = 0) to 214 (h = 20)
#> 
#> Equation for GDP and Gov (fixest syntax, see formula()):
#>   f(GDP, 0:20) ~ l(GDP, 1:4) + l(Gov, 1:4) + l(Gov_shock_mean, 1:4) |
#>     Gov ~ Gov_shock_mean
#> 
#> Use summary(), tidy() or autoplot() to inspect the results.

# Panel with unit and time fixed effects and Driscoll-Kraay standard
# errors
lp(
  sim_panel,
  outcome = y,
  shock = x,
  lags = 2,
  panel = panel(id, year, fe = "twoways"),
  vcov = "DK"
)
#> Local projections: 1 outcome x 1 shock, horizons 0-20
#> Identification: observed shock x
#> Panel: 20 units, 1961 to 2020 | Fixed effects: unit and time
#> Lags: 2 | Standard errors: Driscoll-Kraay (bandwidth h) | Bands: 68%, 90%
#> Observations: 1160 (h = 0) to 760 (h = 20)
#> 
#> Equation for y and x (fixest syntax, see formula()):
#>   f(y, 0:20) ~ x + l(y, 1:2) + l(x, 1:2) | id + year
#> 
#> Use summary(), tidy() or autoplot() to inspect the results.

# The coefficients of all regressors at horizon 4, with lm(); the
# coefficient of FF is the response at h = 4
fit <- lp(
  interest_rules_var_data,
  outcome = GDP_gap,
  shock = FF,
  lags = 2,
  horizons = 4
)
coef(fit)
#> GDP_gap:FF:h0 GDP_gap:FF:h1 GDP_gap:FF:h2 GDP_gap:FF:h3 GDP_gap:FF:h4 
#>    0.25357579    0.32915699    0.07826812   -0.01877374   -0.14794003 
d <- model.frame(fit, h = 4)
coef(lm(GDP_gap_h4 ~ ., data = d))
#> (Intercept)          FF  GDP_gap_l1       FF_l1  GDP_gap_l2       FF_l2 
#>   1.9062237  -0.1479400   0.8311968  -0.3410575  -0.4285430   0.1426014 
```

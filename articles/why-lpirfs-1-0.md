# Why lpirfs 1.0?

A local projection is one regression per horizon. An instrument, a state
variable, panel data or another kind of inference change that
regression, not the task. lpirfs 1.0 therefore has one estimation
function, [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md),
and a new estimation core, in place of the six functions of the 0.2
series.

## One function

In the 0.2 series, the kind of model was part of the function name:
[`lp_lin()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
[`lp_lin_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
[`lp_nl()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
[`lp_nl_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
[`lp_lin_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
and
[`lp_nl_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
each with its own arguments. In
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md), each
choice is an argument:

| Choice | Argument |
|----|----|
| Identification | `identify = recursive()`, [`iv()`](https://adaemmerp.github.io/lpirfs/reference/iv.md) or [`diff_in_diff()`](https://adaemmerp.github.io/lpirfs/reference/diff_in_diff.md) |
| Responses that depend on the state | `state = state()` |
| Panel data with fixed effects | `panel = panel()` |
| Estimator, bands and inference | `estimator`, `bands`, `inference` |
| Further settings | `options = lp_options()` |

This has two advantages:

- **Composability.** The arguments combine. Instruments, two states and
  a panel are three arguments of the same call, not a function of their
  own. Where a method does not cover a combination,
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) stops and
  says what to use instead.
- **Scalability.** A new method is one more argument or value, and it
  works with the existing data handling, result object and figures. With
  separate functions, each new choice multiplies their number.

``` r

fit <- lp(
  sim_panel,
  outcome = y,
  shock = x,
  lags = 2,
  horizons = 8,
  panel = panel(id, year),
  identify = iv(z),
  state = state(w > 0)
)
autoplot(fit)
```

Every model returns the same kind of result, which works with
[`tidy()`](https://generics.r-lib.org/reference/tidy.html),
[`glance()`](https://generics.r-lib.org/reference/glance.html),
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html),
[`summary()`](https://rdrr.io/r/base/summary.html),
[`coef()`](https://rdrr.io/r/stats/coef.html),
[`confint()`](https://rdrr.io/r/stats/confint.html),
[`vcov()`](https://rdrr.io/r/stats/vcov.html) and
[`nobs()`](https://rdrr.io/r/stats/nobs.html).

## What has changed since 2018

The first versions of lpirfs followed Jordà ([2005](#ref-jorda2005)) and
the applications of that time: Newey-West standard errors, recursive
identification through the shock matrix of a VAR, and state-dependent
responses as in Auerbach and Gorodnichenko ([2012](#ref-auerbach2012))
and Ramey and Zubairy ([2018](#ref-ramey2018)). Since then:

- Local projections and VARs estimate the same impulse responses in
  population, and a recursive shock can be identified within the local
  projection ([Plagborg-Møller and Wolf 2021](#ref-plagborgmoller2021)).
- With enough lags (lag augmentation), heteroskedasticity-robust
  standard errors are valid at all horizons, even with persistent data
  ([Montiel Olea and Plagborg-Møller 2021](#ref-montielolea2021)).
- Stock and Watson ([2018](#ref-stock2018)) set out the conditions for
  external instruments; Gonçalves et al. ([2024](#ref-goncalves2024))
  show what state-dependent local projections identify when the state
  responds to the shock.
- Herbst and Johannsen ([2024](#ref-herbst2024)) and Li et al.
  ([2024](#ref-li2024)) study bias and variance in small samples; Herbst
  and Johannsen correct the bias.
- Montiel Olea and Plagborg-Møller ([2019](#ref-montielolea2019)) and
  Inoue et al. ([2026](#ref-inoue2026)) develop bands across horizons;
  Barnichon and Brownlees ([2019](#ref-barnichon2019)) smooth the
  response.
- Dube et al. ([2025](#ref-dube2025)) use local projections for
  difference-in-differences.
- Jordà and Taylor ([2025](#ref-jorda2025)) survey the methods, and
  Montiel Olea et al. ([2026](#ref-montielolea2026)) compare local
  projections with VARs and give recommendations for applied work.

lpirfs 1.0 builds these results into its defaults: recursive
identification controls for the variables ordered before the shock, and
lag-augmented local projections use heteroskedasticity-robust standard
errors. The method of Jordà ([2005](#ref-jorda2005)) remains as
`recursive(method = "jorda")`. The Methods article describes each option
and its limits; the Replications article compares them with the authors’
code.

## How the code is organised

The core is written in R with base linear algebra. Every model runs
through the same steps, shown in the figure with the file of each
function:

[![Call graph of lp(): the specification is resolved once, one
regression and its variance are computed per horizon, and the horizons
are then
combined.](lpirfs-lp-call-graph.svg)](https://adaemmerp.github.io/lpirfs/articles/lpirfs-lp-call-graph.svg)

([High-resolution
PNG](https://adaemmerp.github.io/lpirfs/articles/lpirfs-lp-call-graph.png))

- **Before the loop**, `resolve_spec()` checks the arguments and turns
  them into a complete description of the model. The regressors do not
  depend on the horizon, so they are built once.
- **For each horizon**, the outcome is added, the regression is run and
  its variance computed. With recursive identification, one QR
  decomposition gives the responses to all shocks; panels partial out
  the fixed effects first.
- **After the loop**, the horizons are combined if the estimator needs
  it, and sup-t or bootstrap bands are added on request.

Standard errors come from the influence functions of the responses, for
time series and panels alike. Aligned by the date of the shock, the
influence functions also give the covariance across horizons, on which
[`vcov()`](https://rdrr.io/r/stats/vcov.html), sup-t bands and smooth
local projections build.

| To see how … | look in |
|----|----|
| arguments are checked and defaults chosen | `R/spec.R` |
| lags, leads and the sample are built | `R/design.R` |
| the regressions are estimated | `R/estimate.R` |
| fixed effects are partialled out | `R/demean.R` |
| standard errors are computed | `R/inference.R` |
| [`vcov()`](https://rdrr.io/r/stats/vcov.html) and sup-t bands work | `R/joint.R` |
| difference-in-differences works | `R/did.R` |
| the bootstraps work | `R/bootstrap.R`, `R/wild.R` and `src/` |

The bootstraps run in C++. The one for time series repeats the
estimation there, and the tests compare it with the R code.
[Methods](https://adaemmerp.github.io/lpirfs/articles/methods.md)
describes the options and
[Performance](https://adaemmerp.github.io/lpirfs/articles/performance.md)
has the run times.

## Moving from 0.2.6

Calling a function of the 0.2 series stops with an error that shows the
corresponding
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) call.
[`vignette("migration", package = "lpirfs")`](https://adaemmerp.github.io/lpirfs/articles/migration.md)
maps the old arguments to the new ones and explains where results
differ. The old functions remain available in lpirfs 0.2.6:

``` r

pak::pak("lpirfs@0.2.6")
```

## References

Auerbach, A. J., and Y. Gorodnichenko. 2012. “Measuring the Output
Responses to Fiscal Policy.” *American Economic Journal: Economic
Policy* 4 (2): 1–27. <https://doi.org/10.1257/pol.4.2.1>.

Barnichon, R., and C. Brownlees. 2019. “Impulse Response Estimation by
Smooth Local Projections.” *Review of Economics and Statistics* 101 (3):
522–30. <https://doi.org/10.1162/rest_a_00778>.

Dube, A., D. Girardi, Ò. Jordà, and A. M. Taylor. 2025. “A Local
Projections Approach to Difference-in-Differences.” *Journal of Applied
Econometrics* 40 (7): 741–58. <https://doi.org/10.1002/jae.70000>.

Gonçalves, S., A. M. Herrera, L. Kilian, and E. Pesavento. 2024.
“State-Dependent Local Projections.” *Journal of Econometrics* 244 (2):
105702.

Herbst, E. P., and B. K. Johannsen. 2024. “Bias in Local Projections.”
*Journal of Econometrics* 240 (1): 105655.
<https://doi.org/10.1016/j.jeconom.2024.105655>.

Inoue, A., Ò. Jordà, and G. M. Kuersteiner. 2026. “Inference for Local
Projections.” *Econometrics Journal* 29 (1): 2–26.
<https://doi.org/10.1093/ectj/utaf004>.

Jordà, Ò. 2005. “Estimation and Inference of Impulse Responses by Local
Projections.” *American Economic Review* 95 (1): 161–82.
<https://doi.org/10.1257/0002828053828518>.

Jordà, Ò., and A. M. Taylor. 2025. “Local Projections.” *Journal of
Economic Literature* 63 (1): 59–110.

Li, D., M. Plagborg-Møller, and C. K. Wolf. 2024. “Local Projections Vs.
VARs: Lessons from Thousands of DGPs.” *Journal of Econometrics* 244
(2): 105722.

Montiel Olea, J. L., and M. Plagborg-Møller. 2019. “Simultaneous
Confidence Bands: Theory, Implementation, and an Application to SVARs.”
*Journal of Applied Econometrics* 34 (1): 1–17.
<https://doi.org/10.1002/jae.2656>.

Montiel Olea, J. L., and M. Plagborg-Møller. 2021. “Local Projection
Inference Is Simpler and More Robust Than You Think.” *Econometrica* 89
(4): 1789–823. <https://doi.org/10.3982/ECTA18756>.

Montiel Olea, J. L., M. Plagborg-Møller, E. Qian, and C. K. Wolf. 2026.
“Local Projections or Vector Autoregressions? A Primer for
Macroeconomists.” *NBER Macroeconomics Annual* 40: 111–52.
<https://doi.org/10.1086/738945>.

Plagborg-Møller, M., and C. K. Wolf. 2021. “Local Projections and VARs
Estimate the Same Impulse Responses.” *Econometrica* 89 (2): 955–80.

Ramey, V. A., and S. Zubairy. 2018. “Government Spending Multipliers in
Good Times and in Bad: Evidence from US Historical Data.” *Journal of
Political Economy* 126 (2): 850–901. <https://doi.org/10.1086/696277>.

Stock, J. H., and M. W. Watson. 2018. “Identification and Estimation of
Dynamic Causal Effects in Macroeconomics Using External Instruments.”
*Economic Journal* 128 (610): 917–48.

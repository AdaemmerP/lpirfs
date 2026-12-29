# Design

A local projection is one regression per horizon ([Jordà
2005](#ref-jorda2005)). The models of the literature differ in the
shock, the regressors, the sample, and the standard errors, but they all
share this structure. lpirfs is built around it: one function describes
the model, runs the regressions, and shows which regressions it ran.

## One function

Each modeling choice is an argument of
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md):

| Choice | Argument |
|----|----|
| Identification | `identify = recursive()`, [`iv()`](https://adaemmerp.github.io/lpirfs/reference/iv.md), or [`diff_in_diff()`](https://adaemmerp.github.io/lpirfs/reference/diff_in_diff.md) |
| Responses that depend on the state | `state = state()` |
| Responses that differ between positive and negative shocks | `asymmetry = asymmetry()` |
| Panel data with fixed effects | `panel = panel()` |
| Estimator, bands, and inference | `estimator`, `bands`, `inference` |
| Further settings | `options = lp_options()` |

This has two advantages:

- **The arguments combine.** Instruments, two states, and a panel are
  three arguments of the same call. Where a method does not cover a
  combination,
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) stops and
  says what to use instead.
- **The package can grow.** A new method is one more argument or value.
  It works with the existing data handling, result, and figures, and
  existing calls stay as they are.

For example, a panel with an instrumented shock and two states:

``` r

library(lpirfs)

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
fit
#> Local projections: 1 outcome x 1 shock, horizons 0-8
#> Identification: instrumental variables, x instrumented by z
#> Panel: 20 units, 1961 to 2020 | Fixed effects: unit
#> Lags: 2 | Standard errors: cluster (id) | Bands: 68%, 90%
#> States: low / high; weight of high = x, x = w > 0, lagged 1 period
#> Observations: 1160 (h = 0) to 1000 (h = 8)
#> Equation: not shown, since the regime weights are not a column of the data (see model.frame())
#> Use summary(), tidy() or autoplot() to inspect the results.
```

Every model returns the same kind of result, which works with
[`tidy()`](https://generics.r-lib.org/reference/tidy.html),
[`glance()`](https://generics.r-lib.org/reference/glance.html),
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html),
[`summary()`](https://rdrr.io/r/base/summary.html),
[`coef()`](https://rdrr.io/r/stats/coef.html),
[`confint()`](https://rdrr.io/r/stats/confint.html),
[`vcov()`](https://rdrr.io/r/stats/vcov.html), and
[`nobs()`](https://rdrr.io/r/stats/nobs.html).

## Results that can be checked

Few arguments make a model easy to write, but they also hide the
regression behind it.
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) therefore
shows it. [`print()`](https://rdrr.io/r/base/print.html) gives the
equation of one response,
[`formula()`](https://rdrr.io/r/stats/formula.html) that of any other,
and [`model.frame()`](https://rdrr.io/r/stats/model.frame.html) the data
of the regression. If one equation cannot give the response, as with the
two states above, the printout says why.

[Check the
results](https://adaemmerp.github.io/lpirfs/articles/verify.md) uses
this to estimate the same responses with
[`lm()`](https://rdrr.io/r/stats/lm.html) and fixest. The
[tests](https://github.com/AdaemmerP/lpirfs/tree/master/tests/testthat)
of lpirfs make such comparisons for many models, and
[Replications](https://adaemmerp.github.io/lpirfs/articles/replications.md)
compares the methods with the authors’ code and published results.

## Defaults with a reason

The defaults follow the literature. Recursive identification controls
for the variables ordered before the shock ([Plagborg-Møller and Wolf
2021](#ref-plagborgmoller2021)), and lag-augmented local projections use
heteroskedasticity-robust standard errors ([Montiel Olea and
Plagborg-Møller 2021](#ref-montielolea2021)).
[Methods](https://adaemmerp.github.io/lpirfs/articles/methods.html#where-the-defaults-come-from)
lists the results behind each choice.

Where no default can be right for all data, there is none. The number of
lags, for example, depends on the frequency of the data, so
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) asks for it
and names typical values.

## How the code is organized

About 90% of the code is written in R, and the core uses base linear
algebra. Every model runs through the same steps, shown in the figure
with the file of each function:

[![Call graph of lp(): the specification is resolved once, one
regression and its variance are computed per horizon, and the horizons
are then
combined.](lpirfs-lp-call-graph.svg)](https://adaemmerp.github.io/lpirfs/articles/lpirfs-lp-call-graph.svg)

([High-resolution
PNG](https://adaemmerp.github.io/lpirfs/articles/lpirfs-lp-call-graph.png))

- **Before the loop**, `resolve_spec()` checks the arguments and turns
  them into a complete description of the model. The regressors do not
  depend on the horizon, so they are built once.
- **For each horizon**, the outcome is added, the regression is run, and
  its variance is computed. With recursive identification, one QR
  decomposition gives the responses to all shocks. Panels partial out
  the fixed effects first.
- **After the loop**, the horizons are combined if the estimator needs
  it, and sup-t or bootstrap bands are added on request.

Standard errors come from the influence functions of the responses, for
time series and panels alike. Aligned by the date of the shock, the
influence functions also give the covariance across horizons, on which
[`vcov()`](https://rdrr.io/r/stats/vcov.html), sup-t bands, and smooth
local projections build.

| To see how … | look in |
|----|----|
| arguments are checked and defaults chosen | `R/spec.R` |
| lags, leads, and the sample are built | `R/design.R` |
| the regressions are estimated | `R/estimate.R` |
| fixed effects are partialed out | `R/demean.R` |
| standard errors are computed | `R/inference.R` |
| [`vcov()`](https://rdrr.io/r/stats/vcov.html) and sup-t bands work | `R/joint.R` |
| the printed equation is built | `R/equation.R` |
| difference-in-differences works | `R/did.R` |
| state variables are filtered | `R/filters.R` |
| the bootstraps work | `R/bootstrap.R`, `R/wild.R`, and `src/` |

## Fast through a lean design

The same structure makes lpirfs fast, although most of it is written in
R. What does not depend on the horizon is computed once, whole matrices
go to compiled linear algebra, and
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) starts no
worker processes. C++ takes over only where R would be a bottleneck:

| In C++ | Why | File |
|----|----|----|
| Bootstrap for time series | repeats the whole estimation for each sample | `src/lp_boot.cpp` |
| Wild cluster bootstrap for panels | thousands of test statistics per response | `src/wild_boot.cpp` |
| Newey-West sums | running sums over the periods, at every horizon | `src/nw_meat.cpp` |
| HP filter | a loop over the periods | `src/hp_filter.cpp` |

[Performance](https://adaemmerp.github.io/lpirfs/articles/performance.md)
reports the run times.

## Coming from lpirfs 0.2.6

In 0.2.6, each kind of model had its own function, such as
[`lp_lin()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
or
[`lp_nl_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md).
[Migrating to lpirfs
1.0](https://adaemmerp.github.io/lpirfs/articles/migration.md) shows how
to write each of them with
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) and
explains where results differ.

## References

Jordà, Ò. 2005. “Estimation and Inference of Impulse Responses by Local
Projections.” *American Economic Review* 95 (1): 161–82.
<https://doi.org/10.1257/0002828053828518>.

Montiel Olea, J. L., and M. Plagborg-Møller. 2021. “Local Projection
Inference Is Simpler and More Robust Than You Think.” *Econometrica* 89
(4): 1789–823. <https://doi.org/10.3982/ECTA18756>.

Plagborg-Møller, M., and C. K. Wolf. 2021. “Local Projections and VARs
Estimate the Same Impulse Responses.” *Econometrica* 89 (2): 955–80.
<https://doi.org/10.3982/ECTA17813>.

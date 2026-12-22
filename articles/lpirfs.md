# Get started with lpirfs

A local projection regresses y\_{t+h} on a shock s_t and lags of the
variables, once for each horizon h = 0, 1, \dots, H ([Jordà
2005](#ref-jorda2005)). The coefficients on s_t form the impulse
response. [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md)
estimates all of these regressions.

``` r

library(lpirfs)
#> lpirfs 1.0.0 replaces lp_lin() and related functions with lp(). See vignette("migration", package = "lpirfs").
```

## A first local projection

`interest_rules_var_data` holds the quarterly output gap (`GDP_gap`),
inflation (`Infl`) and the federal funds rate (`FF`) from 1955 to 2003,
the data of Jordà ([2005](#ref-jorda2005)). The responses to a monetary
policy shock, identified recursively in the order of the outcomes:

``` r

fit <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  shock = FF,
  lags = 4,
  horizons = 12,
  identify = recursive()
)
fit
#> Local projections: 3 outcomes x 1 shock, horizons 0-12
#> Identification: recursive (contemporaneous controls), GDP_gap -> Infl -> FF; shock: FF
#> Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
#> Observations: 189 (h = 0) to 177 (h = 12)
#> 
#> Equation for GDP_gap and FF, 1 of 3 (fixest syntax, see formula()):
#>   f(GDP_gap, 0:12) ~ FF + GDP_gap + Infl + l(GDP_gap, 1:4) + l(Infl, 1:4) +
#>     l(FF, 1:4)
#> 
#> Use summary(), tidy() or autoplot() to inspect the results.
```

The printout shows the identification, the lags, the standard errors,
the levels of the bands, and the equation of one response.
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws the responses with 68% and 90% bands:

``` r

autoplot(fit)
```

![](lpirfs_files/figure-html/unnamed-chunk-4-1.png)

[`tidy()`](https://generics.r-lib.org/reference/tidy.html) returns one
row per outcome, shock, and horizon:

``` r

head(tidy(fit))
#>   outcome shock state h    estimate  std.error    conf.low  conf.high
#> 1 GDP_gap    FF  <NA> 0  0.00000000 0.00000000  0.00000000  0.0000000
#> 2 GDP_gap    FF  <NA> 1  0.05483934 0.07194388 -0.06349781  0.1731765
#> 3 GDP_gap    FF  <NA> 2 -0.24162247 0.10481235 -0.41402344 -0.0692215
#> 4 GDP_gap    FF  <NA> 3 -0.32776408 0.13807572 -0.55487843 -0.1006497
#> 5 GDP_gap    FF  <NA> 4 -0.43220417 0.13541040 -0.65493446 -0.2094739
#> 6 GDP_gap    FF  <NA> 5 -0.57068770 0.14686087 -0.81225232 -0.3291231
#>   conf.level
#> 1        0.9
#> 2        0.9
#> 3        0.9
#> 4        0.9
#> 5        0.9
#> 6        0.9
```

[`glance()`](https://generics.r-lib.org/reference/glance.html) returns
the diagnostics of each regression.

## See and check the regression

The equation in the printout is the regression that
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) runs for
the output gap. `f(GDP_gap, 0:12)` is the output gap 0 to 12 quarters
ahead, and `l(FF, 1:4)` are four lags of the funds rate. The coefficient
of `FF` is the response. `GDP_gap` and `Infl` enter without a lag
because they come before `FF` in the ordering.

[`model.frame()`](https://rdrr.io/r/stats/model.frame.html) returns the
data of this regression at one horizon, so
[`lm()`](https://rdrr.io/r/stats/lm.html) can estimate it:

``` r

d <- model.frame(fit, h = 4)
coef(lm(GDP_gap_h4 ~ ., data = d))["FF"]
#>         FF 
#> -0.4322042
coef(fit)["GDP_gap:FF:h4"]
#> GDP_gap:FF:h4 
#>    -0.4322042
```

[`formula()`](https://rdrr.io/r/stats/formula.html) returns the equation
of any other response. [Check the
results](https://adaemmerp.github.io/lpirfs/articles/verify.html)
estimates all horizons with fixest and covers instruments and panels.

## Which call do I need?

Every call names the data, the `outcome`, and the `lags`. The question
decides what to add:

| Question | Add to the call |
|----|----|
| How does the outcome respond to a shock that I observe? | `shock = x` |
| How does it respond to a shock identified by the order of the variables? | `identify = recursive()` |
| What if `x` is endogenous and I have an instrument `z`? | `shock = x, identify = iv(z)` |
| Does the response differ between recessions and expansions? | `state = state(recession)` |
| Do positive and negative shocks have different effects? | `asymmetry = asymmetry()` |
| What is the response across many countries or firms? | `panel = panel(id, year)` |
| What is the effect of a policy that units adopt at different times? | `shock = policy, identify = diff_in_diff(pre = 4), panel = panel(id, year, fe = "time")` |
| What is the cumulative response? | `transform = "cumulative"` |
| Which bands cover the whole response, not each horizon alone? | `bands = "supt"` |
| What if my sample is short? | `estimator = "bias_corrected", inference = "bootstrap"` |

Many of these combine, for example an instrument with a panel. Where
they do not,
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) says so.

## The arguments of `lp()`

- **`outcome`** and **`shock`** are columns of `data`, named without
  quotes. Tidyselect helpers such as `starts_with("GDP")` work as well.
- **`lags`** has no default: typically 2 for annual, 4 for quarterly,
  and 12 for monthly data. `select_lags("BIC", max = 8)` chooses it from
  the data, `lag_lengths(4, shock = 0)` sets it per group of variables.
- **`horizons`** is the largest horizon, 20 by default.
- **`controls`** enter with their lags, **`contemporaneous`** controls
  also in `t`.
- **`identify`**: an observed shock (the default),
  [`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md),
  [`iv()`](https://adaemmerp.github.io/lpirfs/reference/iv.md) or
  [`diff_in_diff()`](https://adaemmerp.github.io/lpirfs/reference/diff_in_diff.md).
- **`vcov`** sets the standard errors. The default depends on the model.
- **`level`** sets the levels of the bands.

Adding an outcome never changes the responses of the others.

## Identifying the shock

**Observed shock.** Name a measured shock in `shock` and leave
`identify` out. `ag_data` contains the government spending shock of
Ramey and Zubairy ([2018](#ref-ramey2018)):

``` r

rz <- ag_data[-(1:6), ]
fit_obs <- lp(
  rz,
  outcome = c(Gov, GDP),
  shock = Gov_shock_mean,
  lags = 4,
  horizons = 12
)
```

**Recursive identification.**
[`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md)
orders the variables as the outcomes, or as `order`. Without `shock`,
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) estimates
the responses to every variable of the ordering:

``` r

fit_all <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  lags = 4,
  horizons = 12,
  identify = recursive()
)
autoplot(fit_all)
```

![](lpirfs_files/figure-html/unnamed-chunk-8-1.png)

`recursive(method = "jorda")` uses the shock matrix of a VAR, as in
Jordà ([2005](#ref-jorda2005)).

**Instrumental variables.**
[`iv()`](https://adaemmerp.github.io/lpirfs/reference/iv.md) instruments
the shock, here government spending, by two-stage least squares:

``` r

fit_iv <- lp(
  ag_data,
  outcome = GDP,
  shock = Gov,
  lags = 4,
  horizons = 12,
  identify = iv(Gov_shock_mean)
)
head(glance(fit_iv))
#>   outcome shock state h r.squared adj.r.squared first_stage_F nobs lags.outcome
#> 1     GDP   Gov  <NA> 0 0.9997763     0.9997631      744.8543  234            4
#> 2     GDP   Gov  <NA> 1 0.9993513     0.9993128      739.8771  233            4
#> 3     GDP   Gov  <NA> 2 0.9988287     0.9987589      737.2471  232            4
#> 4     GDP   Gov  <NA> 3 0.9982655     0.9981616      729.6921  231            4
#> 5     GDP   Gov  <NA> 4 0.9977438     0.9976080      723.9409  230            4
#> 6     GDP   Gov  <NA> 5 0.9973638     0.9972044      720.7126  229            4
#>   lags.shock lags.controls lags.contemporaneous
#> 1          4             4                    4
#> 2          4             4                    4
#> 3          4             4                    4
#> 4          4             4                    4
#> 5          4             4                    4
#> 6          4             4                    4
```

[`glance()`](https://generics.r-lib.org/reference/glance.html) reports
the first-stage F statistic for each horizon.

## Responses that depend on the state

[`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md) lets
the response differ between two regimes. With `transition = "logistic"`,
the weight of the second regime rises smoothly with the expression:

``` r

fit_state <- lp(
  rz,
  outcome = GDP,
  shock = Gov_shock_mean,
  lags = 4,
  controls = GDP_MA,
  horizons = 12,
  state = state(
    GDP_MA - 0.8,
    transition = "logistic",
    gamma = 3,
    labels = c("recession", "expansion")
  )
)
autoplot(fit_state)
```

![](lpirfs_files/figure-html/unnamed-chunk-10-1.png)

A logical condition such as `state(Infl > 4.75)` splits the sample with
a dummy. `difference = TRUE` adds the difference between the regimes.

`asymmetry = asymmetry()` lets the response differ between positive and
negative shocks instead ([Gonçalves et al. 2021](#ref-goncalves2021)).

## Panel data

[`panel()`](https://adaemmerp.github.io/lpirfs/reference/panel.md) names
the unit and time variables and the fixed effects. The data are in long
format. In the simulated `sim_panel`, the true response is 0.5^h:

``` r

fit_panel <- lp(
  sim_panel,
  outcome = y,
  shock = x,
  lags = 2,
  horizons = 8,
  panel = panel(id, year, fe = "twoways")
)
fit_panel
#> Local projections: 1 outcome x 1 shock, horizons 0-8
#> Identification: observed shock x
#> Panel: 20 units, 1961 to 2020 | Fixed effects: unit and time
#> Lags: 2 | Standard errors: cluster (id) | Bands: 68%, 90%
#> Observations: 1160 (h = 0) to 1000 (h = 8)
#> 
#> Equation for y and x (fixest syntax, see formula()):
#>   f(y, 0:8) ~ x + l(y, 1:2) + l(x, 1:2) | id + year
#> 
#> Use summary(), tidy() or autoplot() to inspect the results.
```

Standard errors are clustered by unit. `vcov = "DK"` gives
Driscoll-Kraay, and `vcov = "twoway"` clusters by unit and period. For
staggered treatments, `identify = diff_in_diff()` estimates LP-DiD
([Dube et al. 2025](#ref-dube2025)).

## Beyond the defaults

`bands = "supt"` gives bands that cover all horizons together,
`estimator = "bias_corrected"` corrects the small-sample bias, and
`inference = "bootstrap"` computes the bands from a VAR bootstrap.
Montiel Olea et al. ([2026](#ref-montielolea2026)) recommend the last
two. Call [`set.seed()`](https://rdrr.io/r/base/Random.html) first. 200
samples keep this example short, and the default is 1000:

``` r

set.seed(1)
fit_boot <- lp(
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
autoplot(fit_boot, significance = TRUE)
```

![](lpirfs_files/figure-html/unnamed-chunk-12-1.png)

`significance = TRUE` adds significance bands around zero ([Inoue et al.
2026](#ref-inoue2026)). `estimator = "smooth"` smooths the response
across horizons ([Barnichon and Brownlees 2019](#ref-barnichon2019)).

## Where to go next

- [Design](https://adaemmerp.github.io/lpirfs/articles/design.html)
  explains the choices behind
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) and how
  the code is organized.
- [Check the
  results](https://adaemmerp.github.io/lpirfs/articles/verify.html) runs
  the regressions of
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) with
  [`lm()`](https://rdrr.io/r/stats/lm.html) and fixest.
- [`vignette("migration", package = "lpirfs")`](https://adaemmerp.github.io/lpirfs/articles/migration.md)
  writes the functions of lpirfs 0.2.6 with
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).
- [Methods](https://adaemmerp.github.io/lpirfs/articles/methods.html)
  explains each option and its limits.
- [Replications](https://adaemmerp.github.io/lpirfs/articles/replications.html)
  reproduces published results with
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).
- [Performance](https://adaemmerp.github.io/lpirfs/articles/performance.html)
  reports run times, and [Parallel
  computing](https://adaemmerp.github.io/lpirfs/articles/parallel.html)
  shows how to run many calls of
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).
- [`?lp`](https://adaemmerp.github.io/lpirfs/reference/lp.md) documents
  every argument.

## References

Barnichon, R., and C. Brownlees. 2019. “Impulse Response Estimation by
Smooth Local Projections.” *Review of Economics and Statistics* 101 (3):
522–30. <https://doi.org/10.1162/rest_a_00778>.

Dube, A., D. Girardi, Ò. Jordà, and A. M. Taylor. 2025. “A Local
Projections Approach to Difference-in-Differences.” *Journal of Applied
Econometrics* 40 (7): 741–58. <https://doi.org/10.1002/jae.70000>.

Gonçalves, S., A. M. Herrera, L. Kilian, and E. Pesavento. 2021.
“Impulse Response Analysis for Structural Dynamic Models with Nonlinear
Regressors.” *Journal of Econometrics* 225 (1): 107–30.
<https://doi.org/10.1016/j.jeconom.2021.06.009>.

Inoue, A., Ò. Jordà, and G. M. Kuersteiner. 2026. “Inference for Local
Projections.” *Econometrics Journal* 29 (1): 2–26.
<https://doi.org/10.1093/ectj/utaf004>.

Jordà, Ò. 2005. “Estimation and Inference of Impulse Responses by Local
Projections.” *American Economic Review* 95 (1): 161–82.
<https://doi.org/10.1257/0002828053828518>.

Montiel Olea, J. L., M. Plagborg-Møller, E. Qian, and C. K. Wolf. 2026.
“Local Projections or Vector Autoregressions? A Primer for
Macroeconomists.” *NBER Macroeconomics Annual* 40: 111–52.
<https://doi.org/10.1086/738945>.

Ramey, V. A., and S. Zubairy. 2018. “Government Spending Multipliers in
Good Times and in Bad: Evidence from US Historical Data.” *Journal of
Political Economy* 126 (2): 850–901. <https://doi.org/10.1086/696277>.

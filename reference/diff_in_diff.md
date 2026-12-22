# Difference-in-differences with local projections

Estimates the dynamic effect of a binary treatment in a panel with the
local projections difference-in-differences estimator (LP-DiD) of Dube,
Girardi, Jorda and Taylor (2025). Use it in the `identify` argument of
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md), with
`shock` the treatment indicator and
[`panel()`](https://adaemmerp.github.io/lpirfs/reference/panel.md) with
`fe = "time"`.

## Usage

``` r
diff_in_diff(
  pre,
  weights = c("variance", "equal"),
  baseline = 1,
  control = c("clean", "untreated", "never"),
  stable_after = NULL,
  future = c("both", "controls", "none"),
  unknown_history = c("exclude", "clean"),
  pooled = FALSE,
  other_treatment = NULL,
  other_lags = NULL
)
```

## Arguments

- pre:

  The number of horizons before the treatment: `-pre, ..., -1`. There is
  no default; `pre = 5` is common, `0` estimates none.

- weights:

  `"variance"` for the variance-weighted effect (the regression
  coefficient) or `"equal"` for the average effect on the treated, each
  treated unit weighted equally.

- baseline:

  The period subtracted from the outcome: `1` for \\y\_{t-1}\\, a whole
  number `k >= 2` for the mean of \\y\_{t-k}, \dots, y\_{t-1}\\, or
  `"all"` for the mean of all periods before \\t\\.

- control:

  The controls: `"clean"` (default) for all units that meet the
  conditions above, `"untreated"` for those among them that are
  untreated throughout, `"never"` for units that are never treated in
  the data.

- stable_after:

  `NULL` (default) for absorbing treatment, or the number of periods `L`
  after which the effect of a change in the treatment is assumed to be
  stable, for treatment that switches on and off.

- future:

  Which units must have no change in the treatment between `t + 1` and
  `t + h`: `"both"` (default), only the `"controls"`, or `"none"`. With
  absorbing treatment, `"both"` and `"controls"` are the same.

- unknown_history:

  How a treatment status that is missing or lies before the first period
  of a unit counts in the windows of `stable_after`: `"exclude"`
  (default, not clean) or `"clean"`.

- pooled:

  If `TRUE`, also estimate the effect pooled over the horizons after and
  before the treatment.

- other_treatment:

  \<[`tidy-select`](https://tidyselect.r-lib.org/reference/language.html)\>
  A second binary treatment whose changes enter as controls.

- other_lags:

  The number of lags of the changes of `other_treatment`, required with
  it. Dube et al. (2025) use 4 with annual data.

## Value

An object describing the identification, for
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).

## How it works

For each horizon \\h\\,
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) regresses
\\y\_{t+h} - y\_{t-1}\\ on an indicator of units entering treatment in
\\t\\, with time fixed effects, on a sample of newly treated units and
*clean controls*, whose outcome from \\t - 1\\ to \\t + h\\ no treatment
moves. Units treated earlier never serve as controls, which avoids the
bias of two-way fixed effects under staggered treatment with
heterogeneous effects. The horizons \\-\mathrm{pre}, \dots, -2\\ show
whether treated and controls moved in parallel before the treatment.

## Which rows are clean

With absorbing treatment (`stable_after = NULL`), the controls at
horizon \\h\\ are the units not yet treated in \\t + h\\ (Dube et al.
2025, eq. 8), or never treated with `control = "never"`.

With treatment that switches on and off, `stable_after = L` assumes that
the effect of a switch stops changing after `L` periods. A unit is then
clean if its status did not change in \\t - L, \dots, t - 1\\ and, by
default, does not change in \\t + 1, \dots, t + h\\ (eq. 13); `future`
relaxes the second condition, which can bias the estimate when units
select into treatment (Acemoglu, Naidu, Restrepo and Robinson 2019).
`stable_after = 0` requires only "untreated in \\t - 1\\", which the
paper calls a window of one year. `control = "untreated"` keeps only
controls that are untreated throughout. A status that is missing or
before the first period of a unit is not clean by default
(`unknown_history = "exclude"`).

## Weights and baseline

`weights = "variance"` gives the regression coefficient: a weighted
average of the effects of the treatment cohorts with positive weights
(eq. 10). `weights = "equal"` gives the average effect on the treated,
by regression adjustment on the clean controls (Sections 3.3 and 4.1.1);
treated units in a period without a clean control are left out, with a
message.

`baseline = 1` compares with \\y\_{t-1}\\, so \\h = -1\\ is zero by
definition. `baseline = k` uses the mean of \\y\_{t-k}, \dots,
y\_{t-1}\\ and `"all"` the mean of all earlier periods (Section 3.4);
then \\h = -1\\ is estimated too. Choose the baseline before looking at
the results.

## Controls

`lags`, `controls` and `contemporaneous` work as in
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md); without
`lags` there are none, and the treatment never enters with lags. Control
variables must not respond to the treatment. `other_treatment` controls
for the changes of a second treatment from `other_lags` periods before
\\t\\ to \\t + h\\, as in Dube et al. (2025, Figure 3).

## Standard errors and few treated clusters

Standard errors cluster by unit. With `weights = "variance"` they match
`reghdfe` and `fixest`, which drop rows alone in their fixed-effect
group; with `"equal"` they come from the influence function of the
regression adjustment, as `teffects ra` in Stata and the `did` package
(Callaway and Sant'Anna 2021).

With few treated or few control clusters, clustered standard errors can
be far too small (MacKinnon and Webb 2017; 2018).
[`glance()`](https://generics.r-lib.org/reference/glance.html) reports
`clusters.treated` and `clusters.control`, and
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) notes
horizons where either is below 4. With `weights = "variance"`,
`inference = "bootstrap"` gives wild cluster bootstrap bands, which hold
their level better but tend to be too wide below about 7 treated
clusters; with one treated cluster no method is reliable.

## Pooled estimates and other estimators

With `pooled = TRUE`,
[tidy()](https://generics.r-lib.org/reference/tidy.html) adds rows with
`h = NA` for the average effect over \\0, \dots, H\\ (`window = "post"`)
and over \\-\mathrm{pre}, \dots, -2\\ (`window = "pre"`).

Without controls, the equally weighted estimate equals that of Callaway
and Sant'Anna (2021) with not-yet-treated controls, aggregated by event
time, and the variance-weighted one a stacked regression in the spirit
of Cengiz, Dube, Lindner and Zipperer (2019) (Dube et al. 2025, Section
3.7).

## References

Acemoglu, D., Naidu, S., Restrepo, P. and Robinson, J. A. (2019).
Democracy Does Cause Growth. *Journal of Political Economy* 127(1),
47-100. [doi:10.1086/700936](https://doi.org/10.1086/700936)

Callaway, B. and Sant'Anna, P. H. C. (2021). Difference-in-Differences
with Multiple Time Periods. *Journal of Econometrics* 225(2), 200-230.
[doi:10.1016/j.jeconom.2020.12.001](https://doi.org/10.1016/j.jeconom.2020.12.001)

Cengiz, D., Dube, A., Lindner, A. and Zipperer, B. (2019). The Effect of
Minimum Wages on Low-Wage Jobs. *Quarterly Journal of Economics* 134(3),
1405-1454. [doi:10.1093/qje/qjz014](https://doi.org/10.1093/qje/qjz014)

Dube, A., Girardi, D., Jorda, O. and Taylor, A. M. (2025). A Local
Projections Approach to Difference-in-Differences. *Journal of Applied
Econometrics* 40(7), 741-758.
[doi:10.1002/jae.70000](https://doi.org/10.1002/jae.70000)

MacKinnon, J. G. and Webb, M. D. (2017). Wild Bootstrap Inference for
Wildly Different Cluster Sizes. *Journal of Applied Econometrics* 32(2),
233-254. [doi:10.1002/jae.2508](https://doi.org/10.1002/jae.2508)

MacKinnon, J. G. and Webb, M. D. (2018). The Wild Bootstrap for Few
(Treated) Clusters. *Econometrics Journal* 21(2), 114-135.
[doi:10.1111/ectj.12107](https://doi.org/10.1111/ectj.12107)

## Examples

``` r
diff_in_diff(pre = 5)
#> <difference-in-differences (LP-DiD)>
#>   pre:       5
#>   weights:   variance-weighted ATT (OLS)
#>   baseline:  y(t-1)
#>   treatment: absorbing
#>   control:   clean
#>   future:    both

# Variance-weighted effect of a staggered, absorbing treatment
fit <- lp(
  sim_did,
  outcome = y,
  shock = treat,
  horizons = 5,
  panel = panel(unit, time, fe = "time"),
  identify = diff_in_diff(pre = 5)
)
fit
#> Local projections difference-in-differences: 1 outcome, horizons -5 to 5
#> Treatment: treat (absorbing)
#> Estimand: variance-weighted ATT (OLS) | Baseline: y(t-1)
#> Controls: not yet treated | clean through t+h
#> Panel: 40 units, 1 to 30 | Fixed effects: time
#> Lags: 0 | Standard errors: cluster (unit) | Bands: 68%, 90%
#> Treated: 32 | Clean controls: 416 to 616 per horizon
#> Clusters with treated: 32 | with controls: 40 per horizon
#> Equation: not shown, since the clean controls change with the horizon
#> Use summary(), tidy() or autoplot() to inspect the results.
autoplot(fit)


# Equally weighted effect, with the pooled estimates
fit <- lp(
  sim_did,
  outcome = y,
  shock = treat,
  horizons = 5,
  panel = panel(unit, time, fe = "time"),
  identify = diff_in_diff(
    pre = 5,
    weights = "equal",
    pooled = TRUE
  )
)
tidy(fit)
#>    outcome shock state  h    estimate std.error   conf.low   conf.high
#> 1        y treat  <NA> -5 -0.03198385 0.3532421 -0.6130154  0.54904766
#> 2        y treat  <NA> -4 -0.20983307 0.3313703 -0.7548887  0.33522251
#> 3        y treat  <NA> -3 -0.23573359 0.2804953 -0.6971074  0.22564018
#> 4        y treat  <NA> -2  0.17660255 0.2859014 -0.2936634  0.64686845
#> 5        y treat  <NA> -1  0.00000000 0.0000000  0.0000000  0.00000000
#> 6        y treat  <NA>  0 -0.37334552 0.1943876 -0.6930846 -0.05360645
#> 7        y treat  <NA>  1 -0.66934583 0.3247434 -1.2035012 -0.13519047
#> 8        y treat  <NA>  2 -1.28630976 0.3743733 -1.9020990 -0.67052049
#> 9        y treat  <NA>  3 -1.79466322 0.3292461 -2.3362248 -1.25310164
#> 10       y treat  <NA>  4 -1.72963359 0.3071474 -2.2348460 -1.22442115
#> 11       y treat  <NA>  5 -1.54513407 0.3906346 -2.1876708 -0.90259737
#> 12       y treat  <NA> NA -1.29937540 0.2497375 -1.7101570 -0.88859384
#> 13       y treat  <NA> NA -0.07523699 0.2612845 -0.5050117  0.35453776
#>    conf.level window
#> 1         0.9   <NA>
#> 2         0.9   <NA>
#> 3         0.9   <NA>
#> 4         0.9   <NA>
#> 5         0.9   <NA>
#> 6         0.9   <NA>
#> 7         0.9   <NA>
#> 8         0.9   <NA>
#> 9         0.9   <NA>
#> 10        0.9   <NA>
#> 11        0.9   <NA>
#> 12        0.9   post
#> 13        0.9    pre

# Treatment that switches on and off, effects stable after two periods
lp(
  sim_did,
  outcome = z,
  shock = policy,
  horizons = 5,
  panel = panel(unit, time, fe = "time"),
  identify = diff_in_diff(
    pre = 3,
    stable_after = 2
  )
)
#> Local projections difference-in-differences: 1 outcome, horizons -3 to 5
#> Treatment: policy (switches on and off, effects stable after 2 periods)
#> Estimand: variance-weighted ATT (OLS) | Baseline: y(t-1)
#> Controls: no change in treatment | treated and controls clean through t+h
#> Panel: 40 units, 1 to 30 | Fixed effects: time
#> Lags: 0 | Standard errors: cluster (unit) | Bands: 68%, 90%
#> Treated: 22 to 47 | Clean controls: 354 to 763 per horizon
#> Clusters with treated: 22 to 35 | with controls: 38 to 40 per horizon
#> Equation: not shown, since the clean controls change with the horizon
#> Use summary(), tidy() or autoplot() to inspect the results.

# Wild cluster bootstrap bands
set.seed(1)
fit <- lp(
  sim_did,
  outcome = y,
  shock = treat,
  horizons = 5,
  panel = panel(unit, time, fe = "time"),
  identify = diff_in_diff(pre = 5),
  inference = "bootstrap",
  options = lp_options(boot_reps = 999)
)
glance(fit)[, c("h", "clusters.treated", "clusters.control")]
#>     h clusters.treated clusters.control
#> 1  -5               32               40
#> 2  -4               32               40
#> 3  -3               32               40
#> 4  -2               32               40
#> 5   0               32               40
#> 6   1               32               40
#> 7   2               32               40
#> 8   3               32               40
#> 9   4               32               40
#> 10  5               32               40
tidy(fit)
#>    outcome shock state  h   estimate std.error   conf.low  conf.high conf.level
#> 1        y treat  <NA> -5 -0.1626308 0.3333433 -0.7418796  0.3884337        0.9
#> 2        y treat  <NA> -4 -0.3335367 0.3070018 -0.8440311  0.1550552        0.9
#> 3        y treat  <NA> -3 -0.2784640 0.2714527 -0.7386318  0.2110174        0.9
#> 4        y treat  <NA> -2  0.1531817 0.2793521 -0.3054429  0.6215893        0.9
#> 5        y treat  <NA> -1  0.0000000 0.0000000  0.0000000  0.0000000        0.9
#> 6        y treat  <NA>  0 -0.4390250 0.1885850 -0.7678410 -0.1302089        0.9
#> 7        y treat  <NA>  1 -0.7408391 0.3141599 -1.3210743 -0.2058744        0.9
#> 8        y treat  <NA>  2 -1.3732198 0.3615350 -2.0219815 -0.7755556        0.9
#> 9        y treat  <NA>  3 -1.7980296 0.3048378 -2.2952142 -1.2598622        0.9
#> 10       y treat  <NA>  4 -1.7289971 0.3083346 -2.2297577 -1.1811211        0.9
#> 11       y treat  <NA>  5 -1.6231303 0.3756138 -2.3073998 -0.9746728        0.9
```

# Methods

This article describes what
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) estimates
and how it computes standard errors and bands, with the limits of each
option. Where one regression gives the response, the equation in the
text is followed by the regression that
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) runs.

``` r

library(lpirfs)
#> lpirfs 1.0 replaces lp_lin() and related functions with lp(). See vignette("migration", package = "lpirfs").
```

## Where the defaults come from

Since the first version of lpirfs in 2018, the literature has answered
many questions that applied work faces.
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) builds on
these results:

| Question | Result | In [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) |
|----|----|----|
| How to identify a recursive shock? | Local projections and VARs estimate the same responses in population, and the shock can be identified within the projection ([Plagborg-Møller and Wolf 2021](#ref-plagborgmoller2021)). | [`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md) controls for the variables ordered before the shock. |
| Which standard errors? | With enough lags, heteroskedasticity-robust standard errors are valid at all horizons, even with persistent data ([Montiel Olea and Plagborg-Møller 2021](#ref-montielolea2021)). | `"HC1"` is the default where this result applies. |
| When are external instruments valid? | Stock and Watson ([2018](#ref-stock2018)) state the conditions. | [`iv()`](https://adaemmerp.github.io/lpirfs/reference/iv.md), with the first-stage F statistic in [`glance()`](https://generics.r-lib.org/reference/glance.html) |
| What do nonlinear responses measure? | If the state reacts to the shock, the responses are those to small shocks ([Gonçalves et al. 2024](#ref-goncalves2024)). Responses to positive and negative shocks need their own estimator ([Gonçalves et al. 2021](#ref-goncalves2021)). | [`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md) and [`asymmetry()`](https://adaemmerp.github.io/lpirfs/reference/asymmetry.md) |
| How large is the small-sample bias? | Herbst and Johannsen ([2024](#ref-herbst2024)) derive and correct it. Li et al. ([2024](#ref-li2024)) study how it trades off against variance. | `estimator = "bias_corrected"` |
| Which bands for the whole response? | Sup-t bands cover all horizons together ([Montiel Olea and Plagborg-Møller 2019](#ref-montielolea2019)). Significance bands test whether the shock has an effect at any horizon ([Inoue et al. 2026](#ref-inoue2026)). | `bands = "supt"` and `significance = TRUE` |
| How to treat staggered treatments? | Clean controls avoid the bias of two-way fixed effects ([Dube et al. 2025](#ref-dube2025)). | [`diff_in_diff()`](https://adaemmerp.github.io/lpirfs/reference/diff_in_diff.md) |

Jordà and Taylor ([2025](#ref-jorda2025)) survey the methods. Montiel
Olea et al. ([2026](#ref-montielolea2026)) compare local projections
with VARs, and [Recommendations for applied
work](#recommendations-for-applied-work) translates their advice into
calls of [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).

## One regression per horizon

For an observed shock s and an outcome y,
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) estimates
for each horizon h = 0, 1, \dots, H

y\_{t+h} = \alpha_h + \beta_h s_t + \text{lags } 1, \dots, p \text{ of }
y, s \text{ and the controls} + e\_{h,t+h}

and reports \beta_h as the response ([Jordà 2005](#ref-jorda2005)). Each
horizon uses all observations available to it. With
`lp_options(sample = "fixed")`, all horizons use those of the largest
one.

[`formula()`](https://rdrr.io/r/stats/formula.html) returns the
regression in the notation of fixest, where `f(y, 0:8)` is y\_{t+h} for
h = 0, \dots, 8 and `l(y, 1:4)` are four lags:

``` r

alone <- lp(
  interest_rules_var_data,
  outcome = GDP_gap,
  shock = FF,
  lags = 4,
  horizons = 8
)
formula(alone)
#> f(GDP_gap, 0:8) ~ FF + l(GDP_gap, 1:4) + l(FF, 1:4)
```

[`print()`](https://rdrr.io/r/base/print.html) shows it as well, and
[Check the
results](https://adaemmerp.github.io/lpirfs/articles/verify.md) runs it
with other packages.

The equation of an outcome contains its own lags, the lags of the shock
(with
[`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md):
of all variables of the ordering), and those of `controls` and
`contemporaneous`, but not the lags of the other outcomes. A response
therefore does not depend on which other outcomes are in the call:

``` r

together <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl),
  shock = FF,
  lags = 4,
  horizons = 8
)
gdp <- startsWith(names(coef(together)), "GDP_gap")
all.equal(coef(alone), coef(together)[gdp])
#> [1] TRUE
```

To put the lags of further variables in every equation, as in a VAR,
name them in `controls`.

## Lags and lag augmentation

With the shock in t, the lags 1, \dots, p make the regression a
lag-augmented local projection ([Montiel Olea and Plagborg-Møller
2021](#ref-montielolea2021)) if p is at least the lag order of the data.
Heteroskedasticity-robust standard errors are then valid at all
horizons, without a correction for serial correlation.
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) adds no lag
beyond `lags`, so choose it generously.
[`select_lags()`](https://adaemmerp.github.io/lpirfs/reference/select_lags.md)
chooses it from a VAR by an information criterion, a choice that
inference does not account for.

[`lag_lengths()`](https://adaemmerp.github.io/lpirfs/reference/lag_lengths.md)
sets the number per group: outcome, shock, controls, and contemporaneous
controls. A common case is a high-frequency shock entered without its
lags:

``` r

lp(
  interest_rules_var_data,
  outcome = GDP_gap,
  shock = FF,
  lags = lag_lengths(4, shock = 0),
  horizons = 8
)
#> Local projections: 1 outcome x 1 shock, horizons 0-8
#> Identification: observed shock FF
#> Lags: 4 (shock 0) | Standard errors: Newey-West (bandwidth h) | Bands: 68%, 90%
#> Observations: 189 (h = 0) to 181 (h = 8)
#> 
#> Equation for GDP_gap and FF (fixest syntax, see formula()):
#>   f(GDP_gap, 0:8) ~ FF + l(GDP_gap, 1:4)
#> 
#> Use summary(), tidy() or autoplot() to inspect the results.
```

Without lags of the shock, the regression is not lag-augmented, so
Newey-West is the default. With
[`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md),
the variables of the ordering share one length.

## Identification

**Observed shocks.** Without `identify`, `shock` is a measured shock,
such as a narrative series or a high-frequency surprise.

**Recursive identification.**
[`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md)
orders the variables as the outcomes, or as `order`. With
`method = "controls"`, the default, the projection for the shock to x_s
controls for the variables ordered before it in t:

y\_{t+h} = \alpha_h + \beta_h x\_{s,t} + \sum\_{j \< s} \gamma\_{h,j}
x\_{j,t} + \text{lags} + e\_{h,t+h}

\beta_h is the response to a shock that moves x_s by one unit on impact.
In population it equals that of a VAR with the same ordering
([Plagborg-Møller and Wolf 2021](#ref-plagborgmoller2021)). For the
third variable of an ordering, the regression includes the first two in
t:

``` r

controls <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  lags = 4,
  horizons = 12,
  identify = recursive()
)
formula(controls, outcome = GDP_gap, shock = FF)
#> f(GDP_gap, 0:12) ~ FF + GDP_gap + Infl + l(GDP_gap, 1:4) + l(Infl, 
#>     1:4) + l(FF, 1:4)
```

With `method = "jorda"`, the responses are the coefficients on the first
lags times the Cholesky shock matrix of a VAR with the same lags ([Jordà
2005](#ref-jorda2005)). The uncertainty of the shock matrix is not in
the standard errors. In a sample the two methods differ little relative
to the standard errors:

``` r

jorda <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  lags = 4,
  horizons = 12,
  identify = recursive(method = "jorda")
)
# Differences in units of the standard errors, after impact
a <- tidy(controls)
b <- tidy(jorda)
after <- a$h > 0
summary(abs(a$estimate - b$estimate)[after] / a$std.error[after])
#>      Min.   1st Qu.    Median      Mean   3rd Qu.      Max. 
#> 0.0008363 0.0360200 0.1127307 0.1344389 0.1805742 0.4182922
```

**Instrumental variables.**
[`iv()`](https://adaemmerp.github.io/lpirfs/reference/iv.md) instruments
`shock` by two-stage least squares ([Stock and Watson
2018](#ref-stock2018)). The regression has a second part for the first
stage:

``` r

fit <- lp(
  ag_data,
  outcome = GDP,
  shock = Gov,
  lags = 4,
  horizons = 12,
  identify = iv(Gov_shock_mean)
)
formula(fit)
#> f(GDP, 0:12) ~ l(GDP, 1:4) + l(Gov, 1:4) + l(Gov_shock_mean, 
#>     1:4) | Gov ~ Gov_shock_mean
```

[`glance()`](https://generics.r-lib.org/reference/glance.html) reports
the first-stage F statistic for each horizon. A small value signals weak
instruments.

## Transformations of the outcome

`transform` sets the left-hand side: `"level"` is y\_{t+h},
`"long_diff"` is y\_{t+h} - y\_{t-1}, and `"cumulative"` is y_t +
\dots + y\_{t+h}.

`"long_diff"` is the long-difference local projection of Jordà and
Taylor ([2025](#ref-jorda2025)): the lags of the outcome enter as first
differences, \Delta y\_{t-1}, \dots, \Delta y\_{t-p}, while the shock
and the controls enter as given. In panels the differences are taken
within units. With `"level"`, y\_{t-1} is a regressor, so its response
is that of the long difference with lags in levels. The two differ in
the conditioning set, not in what they estimate.

``` r

fit <- lp(
  interest_rules_var_data,
  outcome = GDP_gap,
  shock = FF,
  lags = 2,
  horizons = 8,
  transform = "long_diff"
)
```

Because the outcome is differenced, it cannot also be the shock or a
control, and `"long_diff"` is not available with
[`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md),
whose outcomes are part of the ordering.

## Standard errors

With `vcov = NULL`,
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) chooses the
standard errors from the model, and
[`print()`](https://rdrr.io/r/base/print.html) shows which:

| Model | Default |
|----|----|
| Time series with an observed shock, [`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md) or [`iv()`](https://adaemmerp.github.io/lpirfs/reference/iv.md), at least one lag of the shock, without [`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md) | `"HC1"`, heteroskedasticity-robust |
| Time series with [`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md), without lags of the shock, or with `recursive(method = "jorda")` | `"NW"`, Newey-West with bandwidth h |
| Panel | `"cluster"`, by unit |

The first row is the lag-augmented local projection. For
[`iv()`](https://adaemmerp.github.io/lpirfs/reference/iv.md) it also
needs instruments that the lags cannot predict. With
[`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md), the
effect of the shock can depend on future states, so Newey-West is the
default. `lp_options(nw_lag = ...)` fixes the bandwidth.

Panels also offer `"twoway"`, by unit and period ([Cameron et al.
2011](#ref-cameron2011)), `"DK"` ([Driscoll and Kraay
1998](#ref-driscoll1998)), and `"NW"` within units.
`lp_options(cluster = ...)` clusters by another variable. Small-sample
corrections follow
[`fixest::feols()`](https://lrberge.github.io/fixest/reference/feols.html).
With `shock_size = "sd"`, the estimated standard deviation is treated as
known.

## States

[`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md) lets
the response differ between two regimes. Without `transition`, its
expression is the weight F_t of the second regime, for example a logical
condition. With `transition = "logistic"`, the weight is F_t = 1 / (1 +
\exp(-\gamma x_t)), so high values of `x` belong to the second regime,
`labels[2]`. `x` is not standardized. The weight is lagged by one period
by default. The shock and all regressors except the constant are
interacted with 1 - F_t and F_t, so the regression has each regressor
once per regime:

``` r

fit <- lp(
  ag_data,
  outcome = GDP,
  shock = Gov_shock_mean,
  lags = 1,
  horizons = 8,
  state = state(GDP_MA > 0.8)
)
names(model.frame(fit, h = 4))
#> [1] "GDP_h4"                  "Gov_shock_mean[low]"    
#> [3] "Gov_shock_mean[high]"    "GDP_l1[low]"            
#> [5] "GDP_l1[high]"            "Gov_shock_mean_l1[low]" 
#> [7] "Gov_shock_mean_l1[high]"
```

`difference = TRUE` adds the difference between the regimes.

If the state itself responds to the shock, the responses are those to
small shocks only ([Gonçalves et al. 2024](#ref-goncalves2024)). The
filters
[`hp_cycle()`](https://adaemmerp.github.io/lpirfs/reference/hp_cycle.md),
[`hp_cycle_onesided()`](https://adaemmerp.github.io/lpirfs/reference/hp_cycle.md),
and
[`hamilton_cycle()`](https://adaemmerp.github.io/lpirfs/reference/hamilton_cycle.md)
build state variables. The last two use only current and past values.

## Asymmetric responses

[`asymmetry()`](https://adaemmerp.github.io/lpirfs/reference/asymmetry.md)
lets the response to an observed shock x differ between positive and
negative shocks. Each regression has x_t, its positive part \max(x_t,
0), and the lags of both ([Gonçalves et al. 2021](#ref-goncalves2021),
Proposition 5.1):

y\_{t+h} = a_h + p_h x_t + q_h \max(x_t, 0) + \text{lags} + u\_{t+h}.

``` r

fit <- lp(
  ag_data,
  outcome = GDP,
  shock = Gov_shock_mean,
  lags = 2,
  horizons = 8,
  asymmetry = asymmetry(response = "conditional")
)
formula(fit)
#> f(GDP, 0:8) ~ Gov_shock_mean + pmax(Gov_shock_mean, 0) + l(GDP, 
#>     1:2) + l(Gov_shock_mean, 1:2) + l(pmax(Gov_shock_mean, 0), 
#>     1:2)
```

The same regression with the positive and the negative part of the shock
gives two coefficients, p_h + q_h and p_h. Tenreyro and Thwaites
([2016](#ref-tenreyro2016)) report these, and so does
`response = "conditional"`. With an i.i.d. shock they are the responses
to an increase of 1 given that the shock is positive or negative
([Gonçalves et al. 2021](#ref-goncalves2021), Remark 2), not the effect
of a positive or a negative shock averaged over the history.

The default, `response = "unconditional"`, is that average effect of a
shock of size \delta, p_h \delta + q_h A(\delta), with A(\delta) the
mean of \max(x_t + \delta, 0) - \max(x_t, 0) over the dates of the
regression at h = 0 ([Gonçalves et al. 2021, sec.
5](#ref-goncalves2021)).
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) reports it
for \delta = 1 and -1 (or plus and minus one standard deviation) and,
with `difference = TRUE`, their sum, which is zero if the response is
symmetric ([Kilian and Vigfusson 2011](#ref-kilian2011)). Unlike a
linear response, it depends on the size of the shock, so \delta should
lie within the range of the data.

The standard errors include the estimation of A(\delta). Without it,
they would be too small at short horizons when the positive part has a
large effect. Heteroskedasticity-robust standard errors remain valid, as
with lag augmentation: the shock net of the other regressors depends on
x_t alone and has mean zero, so the scores of the regression are
uncorrelated over time. In 5000 samples of the first design of Gonçalves
et al. ([2021, sec. 6.1](#ref-goncalves2021)), they cover more often
than Newey-West with bandwidth h, whose coverage falls at long horizons
([data-raw/sim_asymmetry.R](https://github.com/adaemmerp/lpirfs/blob/master/data-raw/sim_asymmetry.R)):

|   T | HC1 (default) | Newey-West, bandwidth h |
|----:|--------------:|------------------------:|
| 120 |         0.885 |                   0.854 |
| 240 |         0.891 |                   0.875 |
| 480 |         0.894 |                   0.886 |

Coverage of 90% bands, mean over horizons 0 to 12 and the three
responses {.table}

The unconditional response is consistent only for an i.i.d. shock with
the right lag order. For a serially correlated shock, no local
projection recovers it ([Gonçalves et al. 2021, sec.
5](#ref-goncalves2021)).
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) warns when
the first-order autocorrelation of the shock lies outside \pm
2/\sqrt{T}, a test at about 5%.
[`asymmetry()`](https://adaemmerp.github.io/lpirfs/reference/asymmetry.md)
is available for time series with an observed shock and least squares.
[Replications](https://adaemmerp.github.io/lpirfs/articles/replications.md)
compares it with the code of Tenreyro and Thwaites
([2016](#ref-tenreyro2016)).

## Panels

With [`panel()`](https://adaemmerp.github.io/lpirfs/reference/panel.md),
the data are in long format, one row per unit and period, and leads and
lags are formed on the time variable within units. Each unit needs a row
for every period between its first and last, with `NA` for missing
values.

The fixed effects are partialed out of the outcome, the regressors, and
the instruments, with group means for one dimension and
[`fixest::demean()`](https://lrberge.github.io/fixest/reference/demean.html)
([Bergé 2018](#ref-berge2018)) for two, so the responses equal those of
a regression with dummies. As in fixest, rows alone in their
fixed-effect group are left out: they do not change the coefficients but
would count in the small-sample factors.

A shock that is the same for all units in a period cannot be separated
from time fixed effects. Use `fe = "individual"`, possibly with
Driscoll-Kraay standard errors, which allow for correlation across
units:

``` r

fit <- lp(
  sim_panel,
  outcome = y,
  shock = a,
  lags = 2,
  horizons = 8,
  panel = panel(id, year, fe = "individual"),
  vcov = "DK"
)
formula(fit)
#> f(y, 0:8) ~ a + l(y, 1:2) + l(a, 1:2) | id
```

With few periods, unit fixed effects and lags of the outcome bias the
estimates ([Nickell 1981](#ref-nickell1981)).

## Difference-in-differences

For a binary treatment that units adopt at different times,
`identify = diff_in_diff()` estimates the dynamic effect by LP-DiD
([Dube et al. 2025](#ref-dube2025)). The regression at horizon h is

y\_{i,t+h} - y\_{i,t-1} = \delta^h_t + \beta^h \Delta D\_{it} +
e^h\_{it},

where \Delta D\_{it} = 1 marks units entering treatment in t. The sample
holds only the newly treated and the *clean controls*, units whose
outcome from t - 1 to t + h no treatment moves. Units treated earlier
never serve as controls, which avoids the negative weights of two-way
fixed effects under staggered treatment ([Dube et al. 2025, sec.
2](#ref-dube2025)).

``` r

fit <- lp(
  sim_did,
  outcome = y,
  shock = treat,
  horizons = 5,
  panel = panel(unit, time, fe = "time"),
  identify = diff_in_diff(pre = 5)
)
```

``` r

autoplot(fit)
```

![](methods_files/figure-html/unnamed-chunk-15-1.png)

The horizons -\text{pre}, \dots, -2 are consistent with parallel trends
if they are near zero, but do not prove them. The estimates are causal
under no anticipation and parallel trends between treated and clean
controls, conditional on any controls (Assumptions 1 and 2, Section
4.1).

**Weights.** `weights = "variance"` (default) gives a weighted average
of the effects of the treatment cohorts with positive weights (eq. 10).
`weights = "equal"` gives the average effect on the treated, by
regression adjustment on the clean controls (Sections 3.3 and 4.1.1).
The two agree when all cohorts have the same effect. Otherwise equal
weights cost precision.

**Baseline.** `baseline = 1` compares with y\_{t-1}, and `baseline = k`
or `"all"` with the mean of the last `k` or all earlier periods (Section
3.4). This can be more precise with a less persistent outcome but needs
parallel trends over a longer period. Choose it before looking at the
estimates.

**Controls.** `lags`, `controls`, and `contemporaneous` work as in other
models. Controls must not respond to the treatment.

**Treatment that switches on and off.** With `stable_after = L`, the
effect of a change is assumed constant after L periods. A unit is clean
if its treatment did not change in the L periods before t and, by
default, does not change up to t + h. `future` and `control` relax these
conditions (see
[`?diff_in_diff`](https://adaemmerp.github.io/lpirfs/reference/diff_in_diff.md)).
Acemoglu et al. ([2019](#ref-acemoglu2019)) argue that conditioning on
treatment after t can bias the estimate when units select into
treatment, and Dube et al. ([2025, fig. 4](#ref-dube2025)) show both
versions.

``` r

fit <- lp(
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
```

**Standard errors.** They cluster by unit. With equal weights they come
from the influence function of the regression adjustment, derived below.
[`vcov()`](https://rdrr.io/r/stats/vcov.html) and `bands = "supt"` work
as for other models, and `pooled = TRUE` adds the average effects before
and after the treatment (Section 3.5).

**Regression adjustment.** The estimator with `weights = "equal"` is
that of Dube et al. ([2025, sec. 3.3](#ref-dube2025) and 4.1.1, pp. 746
and 748). The form below is derived for lpirfs and is not in the paper.
Let y_i be the long difference in row i, T the N_T rows of the newly
treated, and C the rows of the clean controls. The outcome model, period
effects and controls w_i, is estimated on C and gives the prediction
\hat y_i. The effect is the mean over T of y_i - \hat y_i. Since \hat
y_i is linear in the outcomes of the clean controls, so is the effect,

\hat\tau_h = \frac{1}{N_T} \sum\_{i \in T} y_i - \sum\_{i \in C}
\lambda_i y_i, \qquad \lambda_i = \frac{\pi\_{t(i)}}{N\_{C,t(i)}} +
d^\prime (\tilde W^\prime \tilde W)^{-1} \tilde w_i,

where t(i) is the period of row i, \pi_t the share of the treated rows
in period t, and N\_{C,t} the number of clean controls in t. The vector
\tilde w_i holds the controls minus their mean over the clean controls
of the period, \bar w\_{C,t}, and \tilde W stacks these vectors. The
vector d = \bar w_T - \sum_t \pi_t \bar w\_{C,t} is the difference in
the controls between the treated and the clean controls of the same
periods. Without controls, only the first term of \lambda_i remains.
Treated rows in periods without clean controls are left out.

The influence function is

\psi_i = \frac{y_i - \hat y_i - \hat\tau_h}{N_T} \quad (i \in T), \qquad
\psi_i = -\lambda_i \hat e_i \quad (i \in C),

with \hat e_i the residuals of the outcome model. The second part
accounts for the estimation of that model. The clustered variance is the
sum over clusters of the squared sums of \psi_i, times G/(G-1) with G
clusters.

**Few treated clusters.** Clustered standard errors rest on the clusters
with treated units and those with controls. When either number is small,
they can be far too small ([MacKinnon and Webb
2017](#ref-mackinnon2017), [2018](#ref-mackinnon2018)).
[`glance()`](https://generics.r-lib.org/reference/glance.html) shows
both counts per horizon, and
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) notes
horizons below 4. With `weights = "variance"`, `inference = "bootstrap"`
uses the wild cluster bootstrap (see below). Here only three units of
`sim_did` are treated:

``` r

treated <- tapply(sim_did$treat, sim_did$unit, max)
few <- sim_did[sim_did$unit %in% c(1:3, names(treated)[treated == 0]), ]
analytic <- lp(
  few,
  outcome = y,
  shock = treat,
  horizons = 5,
  panel = panel(unit, time, fe = "time"),
  identify = diff_in_diff(pre = 3)
)
#> ℹ Fewer than 4 treated or 4 control clusters at horizons -3, -2, 0, 1, 2, 3, 4,
#>   and 5.
#>   Clustered standard errors can then be far too small; consider `inference =
#>   "bootstrap"`.
set.seed(1)
fit <- lp(
  few,
  outcome = y,
  shock = treat,
  horizons = 5,
  panel = panel(unit, time, fe = "time"),
  identify = diff_in_diff(pre = 3),
  inference = "bootstrap"
)
#> ℹ Fewer than 4 treated or 4 control clusters at horizons -3, -2, 0, 1, 2, 3, 4,
#>   and 5.
#>   The wild cluster bootstrap then tends to give bands that are too wide, and
#>   with one treated cluster no method is reliable.
cbind(
  tidy(analytic)[, c("h", "estimate", "conf.low", "conf.high")],
  boot = tidy(fit)[, c("conf.low", "conf.high")]
)
#>    h    estimate   conf.low conf.high boot.conf.low boot.conf.high
#> 1 -3 -0.12281738 -1.5701950 1.3245602    -11.904207       1.636283
#> 2 -2  1.01699873 -0.3264526 2.3604500     -8.938763       2.838231
#> 3 -1  0.00000000  0.0000000 0.0000000      0.000000       0.000000
#> 4  0  0.32550566 -0.2987389 0.9497502     -1.842220       1.487152
#> 5  1  1.04080451 -0.3437850 2.4253940     -6.977652       9.842876
#> 6  2  0.06006599 -2.1065738 2.2267058    -10.877046      13.214361
#> 7  3 -1.09978791 -2.4340980 0.2345221     -6.425080       3.459936
#> 8  4  0.29985926 -1.4418666 2.0415851     -9.512122       8.107083
#> 9  5  0.88014806 -1.2982815 3.0585776    -14.303897       8.003448
```

The bootstrap bands are much wider and not symmetric.

**Relation to other estimators.** Without controls, the equally weighted
estimate equals Callaway and Sant’Anna ([2021](#ref-callaway2021)) with
not-yet-treated controls, aggregated by event time, and the
variance-weighted one a stacked regression as in Cengiz et al.
([2019](#ref-cengiz2019)), as Dube et al. ([2025, sec.
3.7](#ref-dube2025)) show. The tests of lpirfs check both.

## Choosing the estimator and the inference

| Argument | Default | Alternatives |
|----|----|----|
| `estimator` | `"ols"` (two-stage with [`iv()`](https://adaemmerp.github.io/lpirfs/reference/iv.md)) | `"bias_corrected"` ([Herbst and Johannsen 2024](#ref-herbst2024)), `"smooth"` ([Barnichon and Brownlees 2019](#ref-barnichon2019)) |
| `bands` | `"pointwise"`: each band holds at its horizon | `"supt"`: the bands hold at all horizons together ([Montiel Olea and Plagborg-Møller 2019](#ref-montielolea2019)) |
| `inference` | `"analytic"` | `"bootstrap"`: recursive VAR bootstrap (time series), wild cluster bootstrap (panels) |

[`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
add significance bands with `significance = TRUE`.

[Recommendations for applied work](#recommendations-for-applied-work)
says when to change the defaults.

## Bands across horizons

A pointwise 90% band covers the response at each horizon with
probability 90%, but the whole path less often. To judge its shape, for
example whether it returns to zero, the bands must cover all horizons
together.

**The covariance across horizons.** The estimates of different horizons
share shocks and are correlated.
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) aligns the
influence functions of all horizons by the date of the shock and
estimates their covariance with Newey-West and bandwidth `horizons`
([Inoue et al. 2026, sec. 5.1](#ref-inoue2026)).
[`vcov()`](https://rdrr.io/r/stats/vcov.html) returns it, scaled so that
its diagonal is `std.error^2`:

``` r

fit <- lp(
  interest_rules_var_data,
  outcome = GDP_gap,
  shock = FF,
  lags = 4,
  horizons = 8
)
round(cov2cor(vcov(fit))[1:4, 1:4], 2)
#>               GDP_gap:FF:h0 GDP_gap:FF:h1 GDP_gap:FF:h2 GDP_gap:FF:h3
#> GDP_gap:FF:h0          1.00          0.79          0.71          0.61
#> GDP_gap:FF:h1          0.79          1.00          0.90          0.85
#> GDP_gap:FF:h2          0.71          0.90          1.00          0.92
#> GDP_gap:FF:h3          0.61          0.85          0.92          1.00
```

In panels, the influence functions are summed per cluster, per period
(`"DK"`) or per unit with Newey-West.

**Simultaneous bands.** With `bands = "supt"`, the bands of each
response cover all its horizons together with probability `level`
([Montiel Olea and Plagborg-Møller 2019](#ref-montielolea2019)). They
use one critical value for all horizons, from 10,000 normal draws with
this correlation and a fixed seed of their own, so they are reproducible
and leave the session’s random numbers alone. The critical value lies
between the pointwise one and Bonferroni’s.

``` r

fit <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  shock = FF,
  lags = 4,
  horizons = 12,
  identify = recursive(),
  bands = "supt"
)
autoplot(fit)
```

![](methods_files/figure-html/unnamed-chunk-19-1.png)

**Significance bands** ([Inoue et al. 2026, sec. 6](#ref-inoue2026)) ask
whether the shock could have had no effect at any horizon. They are
drawn around zero. If the response leaves its band at any horizon, this
hypothesis is rejected at level 1 - `level`. Their standard error is
that under the hypothesis, with Newey-West and bandwidth `horizons`, and
the critical value is Bonferroni’s over the horizons.

``` r

autoplot(fit, significance = TRUE)
```

![](methods_files/figure-html/unnamed-chunk-20-1.png)

In short samples the test rejects too often: about 10% at a nominal 5%
with 100 observations in the authors’ simulations (Section 6.3). The
bands are available for time series with an observed shock,
`recursive(method = "controls")` or
[`iv()`](https://adaemmerp.github.io/lpirfs/reference/iv.md), without
[`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md) and
`estimator = "smooth"`.

## Bias correction

In small samples, local projections are biased, mostly towards less
persistent effects. Herbst and Johannsen ([2024, sec.
3](#ref-herbst2024)) derive the part of order 1/T for an observed shock:
it depends on the responses at earlier horizons and the autocovariances
of the controls. Their correction (eq. 11) removes it horizon by
horizon, leaving the impact response as it is.
`estimator = "bias_corrected"` applies it. With
[`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md)
the controls include the variables ordered before the shock, as in the
code of Montiel Olea et al. ([2026](#ref-montielolea2026)). Standard
errors, [`vcov()`](https://rdrr.io/r/stats/vcov.html), and all bands
stay those of the ordinary local projection, and
[`glance()`](https://generics.r-lib.org/reference/glance.html) keeps the
uncorrected responses:

``` r

fit <- lp(
  interest_rules_var_data,
  outcome = GDP_gap,
  shock = FF,
  lags = 4,
  horizons = 12,
  identify = recursive(order = c(GDP_gap, Infl, FF)),
  estimator = "bias_corrected"
)
g <- glance(fit)
data.frame(
  h = g$h,
  ols = g$ols.estimate,
  bias_corrected = tidy(fit)$estimate
)[c(1, 5, 9, 13), ]
#>     h        ols bias_corrected
#> 1   0  0.0000000      0.0000000
#> 5   4 -0.4322042     -0.4415298
#> 9   8 -0.6923264     -0.7457333
#> 13 12 -0.4110426     -0.5111577
```

Limits:

- Bias from a misspecified model, such as too few lags, remains
  ([Montiel Olea et al. 2026, sec. IV.B](#ref-montielolea2026)).
- It adds variance, and neither estimate has the lower mean squared
  error throughout ([Herbst and Johannsen 2024, sec.
  3.3](#ref-herbst2024)).
- It needs `lags >= 1` and `deterministic = "constant"`, and is
  available for time series with an observed shock or
  `recursive(method = "controls")`, without
  [`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md).
  With `transform = "cumulative"`, the responses in levels are corrected
  and cumulated again.

## Bootstrap

With `inference = "bootstrap"`, time series get percentile-t bands from
a recursive VAR bootstrap ([Montiel Olea and Plagborg-Møller 2021, sec.
5](#ref-montielolea2021); [Montiel Olea et al. 2026, sec.
VI.A](#ref-montielolea2026)):

1.  For each equation (with
    [`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md),
    for the ordering together),
    [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md)
    estimates a VAR with `lags` lags and corrects it for small-sample
    bias ([Pope 1990](#ref-pope1990)), shrinking the correction if
    needed to keep the VAR stationary ([Kilian 1998](#ref-kilian1998)).
2.  Each bootstrap sample starts with `lags` periods drawn from the data
    and continues with this VAR and residual vectors drawn with
    replacement.
3.  On each sample,
    [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) repeats
    the whole estimation and computes the t statistic of each response
    around the response of the VAR.
4.  The band is \hat\beta_h - \widehat{\text{se}}\_h\\ q_h(1 - \alpha/2)
    to \hat\beta_h - \widehat{\text{se}}\_h\\ q_h(\alpha/2), with the
    quantiles q_h of these t statistics and \alpha = 1 - `level`. It
    need not be symmetric and corrects part of the small-sample bias.

With `bands = "supt"`, the pointwise level is lowered until the bands
contain the t statistics of a response at all horizons together in a
share `level` of the samples ([Montiel Olea and Plagborg-Møller
2019](#ref-montielolea2019), Algorithm 2). Estimates, standard errors,
and [`vcov()`](https://rdrr.io/r/stats/vcov.html) stay analytic. Call
[`set.seed()`](https://rdrr.io/r/base/Random.html) first. `threads` runs
the samples in parallel without changing the result:

``` r

set.seed(1)
fit <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  shock = FF,
  lags = 4,
  horizons = 12,
  identify = recursive(),
  inference = "bootstrap",
  options = lp_options(
    boot_reps = 200,
    threads = 2
  )
)
autoplot(fit)
```

![](methods_files/figure-html/unnamed-chunk-22-1.png)

Limits:

- The lag length is taken as fixed, also with
  [`select_lags()`](https://adaemmerp.github.io/lpirfs/reference/select_lags.md).
- The VAR only generates the samples: the bands describe the local
  projection in a world in which this VAR is true.
- Drawing whole residual vectors keeps their correlation across
  equations, which the responses to recursive and observed shocks need.
  It treats the residuals as independent over time, so with clustered
  volatility the bands can be too narrow ([Gonçalves and Kilian
  2004](#ref-goncalves2004)).
- It needs an observed shock or
  [`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md),
  the same number of lags (at least one) for all variables,
  `deterministic = "constant"`, no gaps, and no
  [`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md),
  [`iv()`](https://adaemmerp.github.io/lpirfs/reference/iv.md), or
  `estimator = "smooth"`.

In the simulations of Montiel Olea et al. ([2026, sec.
VI.D](#ref-montielolea2026)), bootstrap bands of the local projection
have the most reliable coverage of all methods they consider.

### Wild cluster bootstrap in panels

Clustered standard errors can be far too small with few clusters, or
when few clusters carry the identifying variation, such as few treated
units ([MacKinnon and Webb 2017](#ref-mackinnon2017); [MacKinnon et al.
2023](#ref-mackinnon2023)). In a panel, `inference = "bootstrap"`
therefore uses the wild cluster bootstrap-t with the null imposed
([Cameron et al. 2008](#ref-cameron2008)):

1.  To test whether the response equals b,
    [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md)
    estimates the regression under this null.
2.  Each sample rebuilds the outcome from its fitted values and
    residuals, with all residuals of a cluster multiplied by the same
    random sign, which keeps the dependence within clusters.
3.  On each sample,
    [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md)
    computes the clustered t statistic for b.
4.  b is rejected if the t statistic of the data lies in the outer 1 -
    `level` of these statistics, half in each tail ([Roodman et al.
    2019](#ref-roodman2019), eq. 19).

The band is the set of values not rejected, found by search and
bisection as in boottest ([Roodman et al. 2019, sec.
3.5](#ref-roodman2019)). The same signs serve all horizons, outcomes,
and pooled windows.

- With G clusters and 2^G at most `boot_reps`,
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) uses all
  sign vectors, so the bands do not depend on the seed. With very few
  clusters, `lp_options(boot_weights = "webb")` gives more distinct
  samples ([Webb 2023](#ref-webb2023)).
- The default `boot_reps` in panels is 9999 ([MacKinnon et al. 2023,
  288](#ref-mackinnon2023)).
- With few treated clusters the bootstrap is cautious: reliable with at
  least 7 treated and 7 control clusters, too wide below that and
  misleading below 4 ([MacKinnon and Webb 2017,
  248](#ref-mackinnon2017)). Bands can be infinite, and
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) says so.
  With one treated cluster no method is reliable.
- Estimates, standard errors, and
  [`vcov()`](https://rdrr.io/r/stats/vcov.html) stay analytic.
  `bands = "supt"` is not available.
- It needs an observed shock or `diff_in_diff(weights = "variance")`,
  `vcov = "cluster"` by unit or by a variable grouping units, and least
  squares, without
  [`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md) and
  [`iv()`](https://adaemmerp.github.io/lpirfs/reference/iv.md).

## Smooth local projections

Each horizon has its own regression, so responses can look jagged. With
`estimator = "smooth"`, each response is a combination of cubic
B-splines in the horizon, estimated by generalized ridge regression
([Barnichon and Brownlees 2019](#ref-barnichon2019)). The penalty on
differences of order `smooth_order` (default 3) pulls the response
towards a polynomial of degree `smooth_order` - 1. `lambda = 0` gives
the ordinary local projection. Only the response is smoothed, not the
controls. Cross-validation over blocks of shock dates chooses `lambda`,
and
[`lp_options()`](https://adaemmerp.github.io/lpirfs/reference/lp_options.md)
sets the grid, the blocks, and the order.

The estimator is the generalized ridge regression of Barnichon and
Brownlees ([2019](#ref-barnichon2019), eqs. 2, 5 and 6). They stack all
horizons in one regression.
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) uses a form
that is derived for lpirfs and is not in the paper. Write the response
as \beta_h = b_h^\prime \vartheta, with b_h the B-spline basis at
horizon h. The controls have free coefficients at each horizon, so they
can be partialed out horizon by horizon (Frisch-Waugh-Lovell). Let
\tilde s\_{h,t} and \tilde y\_{h,t} be the shock and the outcome h
periods later, net of the controls. The problem is then

\min\_\vartheta \\ \sum_h \sum_t \left(\tilde y\_{h,t} - \tilde s\_{h,t}
\\ b_h^\prime \vartheta\right)^2 + \lambda \kappa \\ \vartheta^\prime P
\vartheta,

and its solution needs only two numbers per horizon, S_h = \sum_t \tilde
s\_{h,t}^2 and g_h = \sum_t \tilde s\_{h,t} \tilde y\_{h,t}:

\hat\vartheta = \Big( \sum_h S_h b_h b_h^\prime + \lambda \kappa P
\Big)^{-1} \sum_h g_h b_h .

Here P = D_r^\prime D_r penalizes the differences of order r of the
spline coefficients. The ordinary response is g_h / S_h, so everything
follows from the fits of the horizons. The factor \kappa = \sum_h S_h
makes \lambda independent of the units of the shock. The penalty
parameter of the paper is \lambda \kappa, and the argument `lambda` of
the R code of the authors is \lambda \kappa / \sum_h n_h, with n_h the
observations at horizon h. With two regimes, each regime has its own
spline coefficients.

``` r

fit <- lp(
  us_macro,
  outcome = yg,
  shock = ir,
  lags = 4,
  horizons = 20,
  identify = recursive(order = c(yg, pi, ir)),
  estimator = "smooth"
)
fit
#> Local projections: 1 outcome x 1 shock, horizons 0-20
#> Identification: recursive (contemporaneous controls), yg -> pi -> ir; shock: ir
#> Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
#> Estimator: smooth local projections, order 3 | lambda 0.0178 (5-fold cross-validation over 35 values)
#> Bands and standard errors: ordinary local projections
#> Observations: 190 (h = 0) to 170 (h = 20)
#> Equation: not shown, since the responses are smoothed across horizons (see model.frame())
#> Use summary(), tidy() or autoplot() to inspect the results.
autoplot(fit)
```

![](methods_files/figure-html/unnamed-chunk-23-1.png)

Smoothing trades variance for bias. It can lower the mean squared error
considerably when the true response is smooth ([Barnichon and Brownlees
2019, sec. III](#ref-barnichon2019)), but bands around a shrunk estimate
have no guarantee of coverage and in simulations cover far too rarely
([Montiel Olea et al. 2026, sec. VI.B](#ref-montielolea2026) and VI.D).
It is therefore a tool for point estimates: by default
(`smooth_bands = "ols"`) the bands are those of the ordinary local
projection, as in recommendation f of that paper.
`smooth_bands = "smooth"` gives bands from the smooth estimate with
Newey-West, taking `lambda` as fixed. Smooth local projections are not
available with `recursive(method = "jorda")`, in panels, with the
bootstrap or with significance bands.

## Recommendations for applied work

Montiel Olea et al. ([2026, sec. VII](#ref-montielolea2026)) close with
recommendations. In terms of
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md):

- Local projections have low bias and high variance, VARs with few lags
  the opposite. Only local projections, or VARs with very many lags,
  give intervals with accurate coverage across many data generating
  processes (recommendations b and d).
- Control for the variables central to the identification, several lags
  of the outcome and the shock, and strong predictors of either
  (recommendation g): generous `lags`, `controls` for further
  predictors, `contemporaneous` for variables the shock does not move
  within the period.
- For a point estimate, a restrictive estimator with the interval of the
  local projection can be attractive (recommendation f):
  `estimator = "smooth"` with the default `smooth_bands = "ols"`.
- Correct for bias and use heteroskedasticity-robust standard errors, or
  better bootstrap bands (recommendation h):
  `estimator = "bias_corrected"` and `inference = "bootstrap"`.

The last recommendation as a call:

``` r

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
```

The bias correction and the bootstrap are not the default: for time
series, they cover only observed shocks and recursive identification,
the correction adds variance, and the bootstrap takes longer and depends
on random numbers. (The default is 1000 samples. 200 keep this article
quick.)

## What `lp()` does not return

The result holds the responses, not the coefficients of the lags and
controls. To see them, estimate one horizon with
[`lm()`](https://rdrr.io/r/stats/lm.html) and the data from
[`model.frame()`](https://rdrr.io/r/stats/model.frame.html), as in
[Check the
results](https://adaemmerp.github.io/lpirfs/articles/verify.md). With a
binary outcome,
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) estimates a
linear probability model.

## References

Acemoglu, D., S. Naidu, P. Restrepo, and J. A. Robinson. 2019.
“Democracy Does Cause Growth.” *Journal of Political Economy* 127 (1):
47–100. <https://doi.org/10.1086/700936>.

Barnichon, R., and C. Brownlees. 2019. “Impulse Response Estimation by
Smooth Local Projections.” *Review of Economics and Statistics* 101 (3):
522–30. <https://doi.org/10.1162/rest_a_00778>.

Bergé, L. 2018. *Efficient Estimation of Maximum Likelihood Models with
Multiple Fixed-Effects: The R Package FENmlm*. CREA Discussion Papers
No. 13. CREA, University of Luxembourg.

Callaway, B., and P. H. C. Sant’Anna. 2021. “Difference-in-Differences
with Multiple Time Periods.” *Journal of Econometrics* 225 (2): 200–230.
<https://doi.org/10.1016/j.jeconom.2020.12.001>.

Cameron, A. C., J. B. Gelbach, and D. L. Miller. 2008. “Bootstrap-Based
Improvements for Inference with Clustered Errors.” *Review of Economics
and Statistics* 90 (3): 414–27. <https://doi.org/10.1162/rest.90.3.414>.

Cameron, A. C., J. B. Gelbach, and D. L. Miller. 2011. “Robust Inference
with Multiway Clustering.” *Journal of Business & Economic Statistics*
29 (2): 238–49. <https://doi.org/10.1198/jbes.2010.07136>.

Cengiz, D., A. Dube, A. Lindner, and B. Zipperer. 2019. “The Effect of
Minimum Wages on Low-Wage Jobs.” *Quarterly Journal of Economics* 134
(3): 1405–54. <https://doi.org/10.1093/qje/qjz014>.

Driscoll, J. C., and A. C. Kraay. 1998. “Consistent Covariance Matrix
Estimation with Spatially Dependent Panel Data.” *Review of Economics
and Statistics* 80 (4): 549–60.
<https://doi.org/10.1162/003465398557825>.

Dube, A., D. Girardi, Ò. Jordà, and A. M. Taylor. 2025. “A Local
Projections Approach to Difference-in-Differences.” *Journal of Applied
Econometrics* 40 (7): 741–58. <https://doi.org/10.1002/jae.70000>.

Gonçalves, S., A. M. Herrera, L. Kilian, and E. Pesavento. 2021.
“Impulse Response Analysis for Structural Dynamic Models with Nonlinear
Regressors.” *Journal of Econometrics* 225 (1): 107–30.
<https://doi.org/10.1016/j.jeconom.2021.06.009>.

Gonçalves, S., A. M. Herrera, L. Kilian, and E. Pesavento. 2024.
“State-Dependent Local Projections.” *Journal of Econometrics* 244 (2):
105702. <https://doi.org/10.1016/j.jeconom.2024.105702>.

Gonçalves, S., and L. Kilian. 2004. “Bootstrapping Autoregressions with
Conditional Heteroskedasticity of Unknown Form.” *Journal of
Econometrics* 123 (1): 89–120.
<https://doi.org/10.1016/j.jeconom.2003.10.030>.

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
<https://doi.org/10.1257/jel.20241521>.

Kilian, L. 1998. “Small-Sample Confidence Intervals for Impulse Response
Functions.” *Review of Economics and Statistics* 80 (2): 218–30.
<https://doi.org/10.1162/003465398557465>.

Kilian, L., and R. J. Vigfusson. 2011. “Are the Responses of the U.S.
Economy Asymmetric in Energy Price Increases and Decreases?”
*Quantitative Economics* 2 (3): 419–53. <https://doi.org/10.3982/QE99>.

Li, D., M. Plagborg-Møller, and C. K. Wolf. 2024. “Local Projections Vs.
VARs: Lessons from Thousands of DGPs.” *Journal of Econometrics* 244
(2): 105722. <https://doi.org/10.1016/j.jeconom.2024.105722>.

MacKinnon, J. G., M. Ø. Nielsen, and M. D. Webb. 2023. “Cluster-Robust
Inference: A Guide to Empirical Practice.” *Journal of Econometrics* 232
(2): 272–99. <https://doi.org/10.1016/j.jeconom.2022.04.001>.

MacKinnon, J. G., and M. D. Webb. 2017. “Wild Bootstrap Inference for
Wildly Different Cluster Sizes.” *Journal of Applied Econometrics* 32
(2): 233–54. <https://doi.org/10.1002/jae.2508>.

MacKinnon, J. G., and M. D. Webb. 2018. “The Wild Bootstrap for Few
(Treated) Clusters.” *Econometrics Journal* 21 (2): 114–35.
<https://doi.org/10.1111/ectj.12107>.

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

Nickell, S. 1981. “Biases in Dynamic Models with Fixed Effects.”
*Econometrica* 49 (6): 1417–26. <https://doi.org/10.2307/1911408>.

Plagborg-Møller, M., and C. K. Wolf. 2021. “Local Projections and VARs
Estimate the Same Impulse Responses.” *Econometrica* 89 (2): 955–80.
<https://doi.org/10.3982/ECTA17813>.

Pope, A. L. 1990. “Biases of Estimators in Multivariate Non-Gaussian
Autoregressions.” *Journal of Time Series Analysis* 11 (3): 249–58.
<https://doi.org/10.1111/j.1467-9892.1990.tb00056.x>.

Roodman, D., M. Ø. Nielsen, J. G. MacKinnon, and M. D. Webb. 2019. “Fast
and Wild: Bootstrap Inference in Stata Using Boottest.” *Stata Journal*
19 (1): 4–60. <https://doi.org/10.1177/1536867X19830877>.

Stock, J. H., and M. W. Watson. 2018. “Identification and Estimation of
Dynamic Causal Effects in Macroeconomics Using External Instruments.”
*Economic Journal* 128 (610): 917–48.
<https://doi.org/10.1111/ecoj.12593>.

Tenreyro, S., and G. Thwaites. 2016. “Pushing on a String: US Monetary
Policy Is Less Powerful in Recessions.” *American Economic Journal:
Macroeconomics* 8 (4): 43–74. <https://doi.org/10.1257/mac.20150016>.

Webb, M. D. 2023. “Reworking Wild Bootstrap-Based Inference for
Clustered Errors.” *Canadian Journal of Economics* 56 (3): 839–58.
<https://doi.org/10.1111/caje.12661>.

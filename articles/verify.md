# Check the results

A local projection is one regression per horizon.
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) runs these
regressions for you, and this article runs them again with
[`lm()`](https://rdrr.io/r/stats/lm.html) and fixest. The numbers agree,
and along the way you see what a response consists of.

``` r

library(lpirfs)
#> lpirfs 1.0.0 replaces lp_lin() and related functions with lp(). See vignette("migration", package = "lpirfs").
```

## Read the equation

We estimate the responses of the output gap, inflation, and the federal
funds rate, identified recursively in this order:

``` r

fit <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  lags = 4,
  horizons = 8,
  identify = recursive()
)
fit
#> Local projections: 3 outcomes x 3 shocks, horizons 0-8
#> Identification: recursive (contemporaneous controls), GDP_gap -> Infl -> FF
#> Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
#> Observations: 189 (h = 0) to 181 (h = 8)
#> 
#> Equation for GDP_gap and FF, 1 of 9 (fixest syntax, see formula()):
#>   f(GDP_gap, 0:8) ~ FF + GDP_gap + Infl + l(GDP_gap, 1:4) + l(Infl, 1:4) +
#>     l(FF, 1:4)
#> 
#> Use summary(), tidy() or autoplot() to inspect the results.
```

The printout shows the equation for the response of the output gap to a
shock in the funds rate. In mathematical notation, with x for the output
gap, \pi for inflation, and r for the funds rate, it is

x\_{t+h} = \alpha_h + \beta_h r_t + \gamma\_{1,h} x_t + \gamma\_{2,h}
\pi_t + \sum\_{j=1}^{4} \left( a\_{j,h} x\_{t-j} + b\_{j,h} \pi\_{t-j} +
c\_{j,h} r\_{t-j} \right) + e\_{h,t+h}.

| In the equation | Meaning |
|----|----|
| `f(GDP_gap, 0:8)` | x\_{t+h} for h = 0, \dots, 8, one regression per horizon |
| `FF` | r_t, whose coefficient \beta_h is the response |
| `GDP_gap + Infl` | x_t and \pi_t, the variables ordered before the funds rate |
| `l(FF, 1:4)` | the lags r\_{t-1}, \dots, r\_{t-4} |

The notation is that of fixest ([Bergé 2018](#ref-berge2018)).
[`formula()`](https://rdrr.io/r/stats/formula.html) returns the equation
of any other response of this model:

``` r

formula(fit, outcome = Infl, shock = GDP_gap)
#> f(Infl, 0:8) ~ GDP_gap + l(GDP_gap, 1:4) + l(Infl, 1:4) + l(FF, 
#>     1:4)
```

The output gap comes first in the ordering, so its shock needs no
controls in t.

## One horizon with `lm()`

[`model.frame()`](https://rdrr.io/r/stats/model.frame.html) returns the
data of the regression at one horizon: the outcome h periods ahead, the
shock, and all other regressors.

``` r

d <- model.frame(
  fit,
  outcome = GDP_gap,
  shock = FF,
  h = 4
)
names(d)
#>  [1] "GDP_gap_h4" "FF"         "GDP_gap_l1" "Infl_l1"    "FF_l1"     
#>  [6] "GDP_gap_l2" "Infl_l2"    "FF_l2"      "GDP_gap_l3" "Infl_l3"   
#> [11] "FF_l3"      "GDP_gap_l4" "Infl_l4"    "FF_l4"      "GDP_gap"   
#> [16] "Infl"
```

The response after four quarters is the coefficient of `FF`. The default
standard error here is robust to heteroskedasticity (HC1), which the
sandwich package computes for [`lm()`](https://rdrr.io/r/stats/lm.html):

``` r

ols <- lm(GDP_gap_h4 ~ ., data = d)
irf <- subset(tidy(fit), outcome == "GDP_gap" & shock == "FF")

rbind(
  lp = unlist(irf[irf$h == 4, c("estimate", "std.error")]),
  lm = c(coef(ols)["FF"], sqrt(sandwich::vcovHC(ols, type = "HC1")["FF", "FF"]))
)
#>      estimate std.error
#> lp -0.4322042 0.1354104
#> lm -0.4322042 0.1354104
```

`summary(ols)` shows the coefficients of all regressors, and
`resid(ols)` the residuals.
[`fixest::feols()`](https://lrberge.github.io/fixest/reference/feols.html)
runs the same regression if you write the dot as `..(".")`.

## What the ordering does

The recursive ordering says that the funds rate reacts to the output gap
and to inflation within the quarter. The regression therefore holds both
fixed in t. Without them, the response is only about half as large:

``` r

without <- lm(GDP_gap_h4 ~ . - GDP_gap - Infl, data = d)
c(with = coef(ols)[["FF"]], without = coef(without)[["FF"]])
#>       with    without 
#> -0.4322042 -0.2083587
```

The difference is the part of the coefficient that would mix the shock
with the reaction of monetary policy to the economy. Whether the
ordering is right is an economic question that the regression cannot
answer.

## All horizons with fixest

[`fixest::feols()`](https://lrberge.github.io/fixest/reference/feols.html)
works like [`lm()`](https://rdrr.io/r/stats/lm.html), but its formulas
also take leads and lags. It runs the printed equation for all horizons
at once. A time series needs a constant `id` and the period `t`:

``` r

ts <- interest_rules_var_data
ts$id <- 1
ts$t <- seq_len(nrow(ts))

ols_all <- fixest::feols(
  formula(fit, outcome = GDP_gap, shock = FF),
  data = ts,
  panel.id = ~ id + t,
  vcov = "hetero",
  notes = FALSE
)

compare <- function(irf, models, name) {
  data.frame(
    h = irf$h,
    lp = irf$estimate,
    feols = sapply(models, function(m) coef(m)[[name]]),
    se_lp = irf$std.error,
    se_feols = sapply(models, function(m) fixest::se(m)[[name]]),
    row.names = NULL
  )
}
knitr::kable(compare(irf, ols_all, "FF"), digits = 4)
```

|   h |      lp |   feols |  se_lp | se_feols |
|----:|--------:|--------:|-------:|---------:|
|   0 |  0.0000 |  0.0000 | 0.0000 |   0.0000 |
|   1 |  0.0548 |  0.0548 | 0.0719 |   0.0719 |
|   2 | -0.2416 | -0.2416 | 0.1048 |   0.1048 |
|   3 | -0.3278 | -0.3278 | 0.1381 |   0.1381 |
|   4 | -0.4322 | -0.4322 | 0.1354 |   0.1354 |
|   5 | -0.5707 | -0.5707 | 0.1469 |   0.1469 |
|   6 | -0.6216 | -0.6216 | 0.1502 |   0.1502 |
|   7 | -0.6451 | -0.6451 | 0.1602 |   0.1602 |
|   8 | -0.6923 | -0.6923 | 0.1655 |   0.1655 |

At h = 0 the response is zero by construction: the output gap is ordered
before the funds rate and cannot react to it within the quarter.

## Instrumental variables

With [`iv()`](https://adaemmerp.github.io/lpirfs/reference/iv.md), the
equation has a second part for the first stage. Here government spending
is instrumented by the spending shock of Ramey and Zubairy
([2018](#ref-ramey2018)):

``` r

fit_iv <- lp(
  ag_data,
  outcome = GDP,
  shock = Gov,
  lags = 4,
  horizons = 4,
  identify = iv(Gov_shock_mean)
)
formula(fit_iv)
#> f(GDP, 0:4) ~ l(GDP, 1:4) + l(Gov, 1:4) + l(Gov_shock_mean, 1:4) | 
#>     Gov ~ Gov_shock_mean
```

fixest calls the coefficient of the instrumented variable `fit_Gov`:

``` r

ts <- ag_data
ts$id <- 1
ts$t <- seq_len(nrow(ts))

iv_all <- fixest::feols(
  formula(fit_iv),
  data = ts,
  panel.id = ~ id + t,
  vcov = "hetero",
  notes = FALSE
)
knitr::kable(compare(tidy(fit_iv), iv_all, "fit_Gov"), digits = 4)
```

|   h |     lp |  feols |  se_lp | se_feols |
|----:|-------:|-------:|-------:|---------:|
|   0 | 0.1064 | 0.1064 | 0.0450 |   0.0450 |
|   1 | 0.0697 | 0.0697 | 0.0836 |   0.0836 |
|   2 | 0.0844 | 0.0844 | 0.1115 |   0.1115 |
|   3 | 0.0418 | 0.0418 | 0.1315 |   0.1315 |
|   4 | 0.0348 | 0.0348 | 0.1528 |   0.1528 |

## Panels

In a panel, the fixed effects follow after the bar. The data already
have a unit and a time variable, and the default standard errors are
clustered by unit:

``` r

fit_panel <- lp(
  sim_panel,
  outcome = y,
  shock = x,
  lags = 2,
  horizons = 4,
  panel = panel(id, year, fe = "twoways")
)
formula(fit_panel)
#> f(y, 0:4) ~ x + l(y, 1:2) + l(x, 1:2) | id + year

panel_all <- fixest::feols(
  formula(fit_panel),
  data = sim_panel,
  panel.id = ~ id + year,
  vcov = ~ id,
  notes = FALSE
)
knitr::kable(compare(tidy(fit_panel), panel_all, "x"), digits = 4)
```

|   h |     lp |  feols |  se_lp | se_feols |
|----:|-------:|-------:|-------:|---------:|
|   0 | 1.0144 | 1.0144 | 0.0402 |   0.0402 |
|   1 | 0.4665 | 0.4665 | 0.0613 |   0.0613 |
|   2 | 0.2274 | 0.2274 | 0.0647 |   0.0647 |
|   3 | 0.0773 | 0.0773 | 0.0682 |   0.0682 |
|   4 | 0.0031 | 0.0031 | 0.0524 |   0.0524 |

## Models without an equation

[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) prints an
equation only if `feols()` returns the same responses with it. For the
other models, the printout gives the reason. Many of them are still one
regression per horizon, whose data
[`model.frame()`](https://rdrr.io/r/stats/model.frame.html) returns.
With two states, for example, each regressor appears once per state:

``` r

fit_state <- lp(
  ag_data,
  outcome = GDP,
  shock = Gov_shock_mean,
  lags = 4,
  horizons = 4,
  state = state(GDP_MA > 0.8)
)
d <- model.frame(fit_state, h = 4)
coef(lm(GDP_h4 ~ ., data = d))[2:3]
#>  `Gov_shock_mean[low]` `Gov_shock_mean[high]` 
#>             -0.3378387              0.1776687
coef(fit_state)[c("GDP:Gov_shock_mean:low:h4", "GDP:Gov_shock_mean:high:h4")]
#>  GDP:Gov_shock_mean:low:h4 GDP:Gov_shock_mean:high:h4 
#>                 -0.3378387                  0.1776687
```

Other responses are more than one coefficient:

| Model | What goes beyond one coefficient | How it is checked |
|----|----|----|
| `recursive(method = "jorda")` | the shock matrix of a VAR | lpirfs 0.2.6 and [figures of the paper](https://adaemmerp.github.io/lpirfs/articles/replications.html#jord%C3%A0-2005) |
| `estimator = "bias_corrected"` | the bias correction | [code of Montiel Olea et al. (2026)](https://adaemmerp.github.io/lpirfs/articles/replications.html#herbst-and-johannsen-2024) |
| `estimator = "smooth"` | smoothing across horizons | [authors’ code](https://adaemmerp.github.io/lpirfs/articles/replications.html#barnichon-and-brownlees-2019) |
| [`asymmetry()`](https://adaemmerp.github.io/lpirfs/reference/asymmetry.md) with its default response | the [average over the shocks](https://adaemmerp.github.io/lpirfs/articles/methods.html#asymmetric-responses) in the sample | [`lm()`](https://rdrr.io/r/stats/lm.html) and simulations |
| [`diff_in_diff()`](https://adaemmerp.github.io/lpirfs/reference/diff_in_diff.md) | a sample of clean controls that changes with the horizon | [authors’ code](https://adaemmerp.github.io/lpirfs/articles/replications.html#dube-girardi-jord%C3%A0-and-taylor-2025) |

With `estimator = "bias_corrected"`, the printed equation gives the
response before the correction.

The [tests of the
package](https://github.com/AdaemmerP/lpirfs/tree/master/tests/testthat)
repeat the comparisons of this article for many models, and run again
with every change of the code.

## References

Bergé, L. 2018. *Efficient Estimation of Maximum Likelihood Models with
Multiple Fixed-Effects: The R Package FENmlm*. CREA Discussion Papers
No. 13. CREA, University of Luxembourg.

Montiel Olea, J. L., M. Plagborg-Møller, E. Qian, and C. K. Wolf. 2026.
“Local Projections or Vector Autoregressions? A Primer for
Macroeconomists.” *NBER Macroeconomics Annual* 40: 111–52.
<https://doi.org/10.1086/738945>.

Ramey, V. A., and S. Zubairy. 2018. “Government Spending Multipliers in
Good Times and in Bad: Evidence from US Historical Data.” *Journal of
Political Economy* 126 (2): 850–901. <https://doi.org/10.1086/696277>.

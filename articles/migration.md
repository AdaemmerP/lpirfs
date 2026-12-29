# Migrating to lpirfs 1.0

lpirfs 1.0 replaces
[`lp_lin()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
[`lp_lin_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
[`lp_nl()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
[`lp_nl_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
[`lp_lin_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
[`lp_nl_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
[`plot_lin()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
and
[`plot_nl()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
with one function,
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md). Calling an
old function stops with an error that shows the corresponding
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) call. This
article writes each model of lpirfs 0.2.6 with
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md), maps the
arguments and explains where results differ. To keep the old functions,
see [the last section](#using-lpirfs-0-2-6).

``` r

library(lpirfs)
#> lpirfs 1.0 replaces lp_lin() and related functions with lp(). See vignette("migration", package = "lpirfs").
```

## Overview

| lpirfs 0.2.6 | lpirfs 1.0 |
|----|----|
| [`lp_lin()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md) | `lp(..., identify = recursive(method = "jorda"))` |
| [`lp_nl()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md) | `lp(..., identify = recursive(method = "jorda"), state = state(...))` |
| [`lp_lin_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md) | `lp(..., shock = x)`, or `lp(..., shock = x, identify = iv(z))` for two-stage least squares |
| [`lp_nl_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md) | `lp(..., shock = x, state = state(...))` |
| [`lp_lin_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md) | `lp(..., panel = panel(id, time))` |
| [`lp_nl_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md) | `lp(..., panel = panel(id, time), state = state(...))` |
| [`plot()`](https://rdrr.io/r/graphics/plot.default.html), `plot_lin(results_lin)`, `plot_nl(results_nl)` | `autoplot(fit)` or `plot(fit)` |
| [`summary()`](https://rdrr.io/r/base/summary.html) | [`summary()`](https://rdrr.io/r/base/summary.html), and [`glance()`](https://generics.r-lib.org/reference/glance.html) for the diagnostics |
| `results$irf_lin_mean`, `results$irf_lin_low`, … | [`tidy()`](https://generics.r-lib.org/reference/tidy.html), [`coef()`](https://rdrr.io/r/stats/coef.html), [`confint()`](https://rdrr.io/r/stats/confint.html) |

Five conventions apply to all functions:

- **Data.** One data frame and the unquoted names of its columns,
  instead of separate data frames or vectors.
- **Lags.** An equation contains the lags of its own outcome, of the
  shock (with
  [`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md):
  of the ordering), of `controls` and of `contemporaneous`. In 0.2.6 it
  contained the lags of all endogenous variables; to keep them, name the
  others in `controls`.
- **Horizons.**
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) estimates
  `0, 1, ..., horizons`. For
  [`lp_lin()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  and
  [`lp_nl()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  with `hor = H`, use `horizons = H`; for
  [`lp_lin_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
  [`lp_nl_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
  [`lp_lin_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  and
  [`lp_nl_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
  which estimated 0, \dots, H - 1 (shown as 1, \dots, H), use
  `horizons = H - 1`.
- **Bands.** `level = 0.95` instead of `confint = 1.96`; the default is
  68% and 90%.
- **Standard errors.** Heteroskedasticity-robust (`"HC1"`) for
  lag-augmented local projections ([Montiel Olea and Plagborg-Møller
  2021](#ref-montielolea2021)): an observed shock,
  [`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md)
  or [`iv()`](https://adaemmerp.github.io/lpirfs/reference/iv.md), with
  at least one lag and without `state`. Otherwise Newey-West (`"NW"`)
  with bandwidth h; panels cluster by unit.

## Function by function

### `lp_lin()`

``` r

# lpirfs 0.2.6
results <- lp_lin(
  interest_rules_var_data,
  lags_endog_lin = 4,
  trend = 0,
  shock_type = 1,
  confint = 1.96,
  hor = 12
)
plot(results)
```

``` r

# lpirfs 1.0
fit <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  lags = 4,
  horizons = 12,
  identify = recursive(method = "jorda"),
  level = 0.95
)
autoplot(fit)
```

![](migration_files/figure-html/unnamed-chunk-4-1.png)

The point estimates and standard errors are the same; both compute the
bands as in Jordà ([2005](#ref-jorda2005)), from the variance d' V d of
the linear combination of coefficients.

- `shock_type = 0` becomes `shock_size = "sd"`: one standard deviation
  of the orthogonalized innovation (the diagonal of the Cholesky
  factor).
  [`lp_lin()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  used the standard deviation of the reduced-form residual, so the
  responses to all but the first variable differ by a constant factor.
- `lags_criterion = "AIC", max_lags = 8` becomes
  `lags = select_lags("AIC", max = 8)`, chosen once from a VAR.
- `exog_data` with `lags_exog` becomes `controls` with
  `lags = lag_lengths(p, controls = lags_exog)`; the results are the
  same.
- `contemp_data` has no counterpart with `method = "jorda"`, whose
  regressions are dated one period after the shock. With
  `identify = recursive()`, `contemporaneous` orders the variables
  before the system; `lag_lengths(p, contemporaneous = 0)` adds only
  their value in `t`.
- `identify = recursive()` without `method = "jorda"` controls for the
  variables ordered before the shock ([Plagborg-Møller and Wolf
  2021](#ref-plagborgmoller2021)), with heteroskedasticity-robust
  standard errors.

### `lp_nl()`

``` r

# lpirfs 0.2.6
results <- lp_nl(
  interest_rules_var_data,
  lags_endog_lin = 4,
  lags_endog_nl = 4,
  trend = 0,
  shock_type = 1,
  confint = 1.96,
  hor = 12,
  switching = interest_rules_var_data$Infl,
  use_hp = TRUE,
  lambda = 1600,
  gamma = 3
)
```

``` r

# lpirfs 1.0
fit <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  lags = 4,
  horizons = 12,
  identify = recursive(method = "jorda"),
  state = state(
    as.numeric(scale(hp_cycle(Infl, lambda = 1600))),
    transition = "logistic",
    gamma = 3
  ),
  level = 0.95
)
autoplot(fit, shock = FF)
```

![](migration_files/figure-html/unnamed-chunk-6-1.png)

The point estimates are the same when `lags_endog_lin` equals
`lags_endog_nl`, since
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) uses one
lag length for the VAR and the regressions.

- **Regimes.** `labels` names them, `c("low", "high")` by default. With
  the logistic function, `labels[2]` has the weight F_t = 1 / (1 +
  \exp(-\gamma x_t)), high values of `x`, and is regime 1 (`irf_s1_*`)
  of 0.2.6. With a dummy (`use_logistic = FALSE`), regime 2 of 0.2.6 is
  `labels[2]`.
- `use_hp = TRUE` with `lambda` becomes
  `state(as.numeric(scale(hp_cycle(x, lambda = ...))), ...)`; without
  `use_hp`, `state(x, ...)` uses `x` as it is.
- `lag_switching = FALSE` becomes `state(..., lag = 0)`.
- `use_logistic = FALSE` becomes `state(x)`, where `x` lies between 0
  and 1.
- For the linear model that
  [`lp_nl()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  also returned, call
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) without
  `state`.

### `lp_lin_iv()`

With an observed shock:

``` r

# lpirfs 0.2.6
endog_data <- ag_data[7:248, c("Gov", "Tax", "GDP")]
results <- lp_lin_iv(
  endog_data,
  lags_endog_lin = 4,
  shock = ag_data[7:248, "Gov"],
  trend = 0,
  confint = 1.96,
  hor = 20
)
```

``` r

# lpirfs 1.0
rz <- ag_data[7:248, ]
fit <- lp(
  rz,
  outcome = c(Gov, Tax, GDP),
  shock = Gov,
  controls = c(Tax, GDP),
  lags = 4,
  horizons = 19,
  vcov = "NW",
  level = 0.95
)
autoplot(fit)
```

![](migration_files/figure-html/unnamed-chunk-8-1.png)

The point estimates are the same: `controls = c(Tax, GDP)` adds the lags
of the other endogenous variables, as in 0.2.6. With the shock first
among the endogenous variables, this is recursive identification, so

``` r

lp(
  rz,
  outcome = c(Gov, Tax, GDP),
  shock = Gov,
  lags = 4,
  horizons = 19,
  identify = recursive()
)
```

gives the same estimates with heteroskedasticity-robust standard errors.

- [`lp_lin_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  used the Newey-West bandwidth h + 1,
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) uses h;
  `lp_options(nw_lag = ...)` matches `nw_lag` in
  [`lp_lin_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md).
- If the shock is not an endogenous variable,
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) adds its
  lags. `lags = lag_lengths(4, shock = 0)` leaves them out, as
  [`lp_lin_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  did (with Newey-West as default), and `lag_lengths(4, shock = 2)`
  matches `exog_data = shock` with `lags_exog = 2`.

With two-stage least squares (`use_twosls = TRUE`), the shock variable
is endogenous and `identify = iv()` names the instruments:

``` r

# lpirfs 0.2.6
results <- lp_lin_iv(
  endog_data,
  lags_endog_lin = 4,
  shock = ag_data[7:248, "Gov"],
  instrum = ag_data[7:248, "Gov_shock_mean"],
  use_twosls = TRUE,
  trend = 0,
  confint = 1.96,
  hor = 20
)
```

``` r

# lpirfs 1.0
fit <- lp(
  rz,
  outcome = c(Gov, Tax, GDP),
  shock = Gov,
  controls = c(Tax, GDP),
  lags = 4,
  horizons = 19,
  identify = iv(Gov_shock_mean),
  level = 0.95
)
```

The lags of the instruments enter every equation, so the estimates
differ from 0.2.6. `glance(fit)` reports the first-stage F statistic.
`cumul_mult = TRUE` regresses y\_{t+h} - y\_{t-1} on lags in levels,
which include y\_{t-1}; with lags, `transform = "level"` gives the same
responses. `transform = "long_diff"` uses lags of the first difference
instead ([Jordà and Taylor 2025](#ref-jorda2025)).

### `lp_nl_iv()`

``` r

# lpirfs 0.2.6
results <- lp_nl_iv(
  endog_data,
  lags_endog_nl = 3,
  shock = ag_data[7:248, "Gov_shock_mean"],
  exog_data = ag_data[7:248, "GDP_MA"],
  lags_exog = 4,
  trend = 0,
  confint = 1.96,
  hor = 20,
  switching = ag_data$GDP_MA[7:248] - 0.8,
  use_hp = FALSE,
  gamma = 3
)
```

``` r

# lpirfs 1.0
fit <- lp(
  rz,
  outcome = c(Gov, Tax, GDP),
  shock = Gov_shock_mean,
  controls = GDP_MA,
  lags = lag_lengths(
    3,
    shock = 0,
    controls = 4
  ),
  horizons = 19,
  state = state(
    GDP_MA - 0.8,
    transition = "logistic",
    gamma = 3,
    labels = c("recession", "expansion")
  ),
  level = 0.95
)
autoplot(fit)
```

![](migration_files/figure-html/unnamed-chunk-13-1.png)

`lag_lengths(3, shock = 0, controls = 4)` matches `lags_endog_nl = 3`
and `lags_exog = 4`. Since each equation has only its own outcome’s
lags, the estimates differ from 0.2.6; add the other endogenous
variables to `controls` to include theirs. Regime 1 (`irf_s1_*`) of
0.2.6 is `"expansion"` here.

### `lp_lin_panel()`

[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) needs one
row per unit and period between its first and last period, with `NA` for
missing values, and stops if a unit has missing periods. The examples
use the simulated `sim_panel`.

``` r

# lpirfs 0.2.6
results <- lp_lin_panel(
  data_set = sim_panel,
  endog_data = "y",
  cumul_mult = TRUE,
  shock = "x",
  diff_shock = FALSE,
  panel_model = "within",
  panel_effect = "individual",
  robust_cov = "vcovSCC",
  confint = 1.96,
  hor = 8
)
```

``` r

# lpirfs 1.0
fit <- lp(
  sim_panel,
  outcome = y,
  shock = x,
  lags = 0,
  horizons = 7,
  panel = panel(id, year, fe = "individual"),
  transform = "long_diff",
  vcov = "DK",
  level = 0.95,
  options = lp_options(nw_lag = 2)
)
autoplot(fit)
```

![](migration_files/figure-html/unnamed-chunk-15-1.png)

The estimates and standard errors are the same. `nw_lag = 2` is plm’s
bandwidth, \lfloor T^{1/4} \rfloor with T the longest unit.

- [`lp_lin_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  defaulted to `cumul_mult = TRUE` and `diff_shock = TRUE`;
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) uses
  levels and the shock as given. Difference the shock within units in
  the data, e.g. `ave(x, id, FUN = function(v) c(NA, diff(v)))` on data
  sorted by time.
- `l_exog_data` with `lags_exog_data` becomes `controls`, `c_exog_data`
  becomes `contemporaneous`. `lags = p` also gives the outcome and the
  shock `p` lags;
  `lags = lag_lengths(0, controls = 2, contemporaneous = 0)` gives two
  lags of the controls only. For `c_fd_exog_data` and `l_fd_exog_data`,
  compute the differences in the data.
- `iv_reg = TRUE` with `instrum = "z"` becomes `identify = iv(z)`.
- For `data_sample`, set the shock to `NA` in the periods to leave out;
  they still serve as leads. With `lags = 0`, this gives the point
  estimates of `data_sample`. Removing rows creates gaps, which
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) does not
  accept.
- `panel_effect` becomes `panel(..., fe = )`, `robust_cov` becomes
  `vcov` ([table below](#panel-data)).

### `lp_nl_panel()`

``` r

# lpirfs 0.2.6
results <- lp_nl_panel(
  data_set = sim_panel,
  endog_data = "y",
  cumul_mult = FALSE,
  shock = "x",
  diff_shock = FALSE,
  panel_model = "within",
  panel_effect = "individual",
  robust_cov = "vcovSCC",
  switching = "w",
  use_logistic = TRUE,
  use_hp = FALSE,
  lag_switching = TRUE,
  gamma = 3,
  confint = 1.96,
  hor = 8
)
```

``` r

# lpirfs 1.0
fit <- lp(
  sim_panel,
  outcome = y,
  shock = x,
  lags = 0,
  horizons = 7,
  panel = panel(id, year),
  state = state(
    w,
    transition = "logistic",
    gamma = 3
  ),
  vcov = "DK",
  level = 0.95,
  options = lp_options(nw_lag = 2)
)
autoplot(fit)
```

![](migration_files/figure-html/unnamed-chunk-17-1.png)

The estimates and standard errors are the same; regime 1 of 0.2.6 is
`"high"`.
[`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md)
evaluates its expression within units, so
[`hp_cycle()`](https://adaemmerp.github.io/lpirfs/reference/hp_cycle.md)
and [`scale()`](https://rdrr.io/r/base/scale.html) work per unit.

### Plots and summaries

``` r

# lpirfs 0.2.6
results <- lp_lin(
  interest_rules_var_data,
  lags_endog_lin = 4,
  trend = 0,
  shock_type = 1,
  confint = 1.96,
  hor = 12
)
plots <- plot_lin(results)
plots[[1]]
summary(results)
```

``` r

# lpirfs 1.0
fit <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  lags = 4,
  horizons = 12,
  identify = recursive(method = "jorda")
)
autoplot(fit, outcome = GDP_gap, shock = GDP_gap)
```

![](migration_files/figure-html/unnamed-chunk-19-1.png)

``` r

summary(fit)
#> Local projections: 3 outcomes x 3 shocks, horizons 0-12
#> Identification: recursive (Jordà 2005), GDP_gap -> Infl -> FF
#> Lags: 4 | Standard errors: Newey-West (bandwidth h) | Bands: 68%, 90%
#> Observations: 189 (h = 0) to 178 (h = 12)
#> Equation: not shown, since the responses combine coefficients with the shock matrix
#> 
#> Responses to a shock in GDP_gap (standard errors):
#>              GDP_gap           Infl            FF
#> h = 0  1.000 (0.000) -0.082 (0.000) 0.250 (0.000)
#> h = 1  1.139 (0.081)  0.115 (0.087) 0.615 (0.088)
#> h = 2  1.122 (0.107)  0.182 (0.108) 0.832 (0.140)
#> h = 3  0.999 (0.126)  0.312 (0.112) 0.892 (0.147)
#> h = 4  0.844 (0.129)  0.467 (0.103) 0.767 (0.151)
#> h = 5  0.558 (0.152)  0.396 (0.149) 0.856 (0.198)
#> h = 6  0.403 (0.145)  0.417 (0.175) 0.937 (0.240)
#> h = 7  0.235 (0.134)  0.486 (0.187) 0.742 (0.241)
#> h = 8  0.021 (0.178)  0.450 (0.154) 0.437 (0.206)
#> h = 9  0.016 (0.193)  0.356 (0.126) 0.331 (0.183)
#> h = 10 0.061 (0.229)  0.477 (0.142) 0.645 (0.238)
#> h = 11 0.094 (0.232)  0.546 (0.127) 0.553 (0.234)
#> h = 12 0.042 (0.267)  0.310 (0.132) 0.378 (0.218)
#> 
#> Responses to a shock in Infl (standard errors):
#>               GDP_gap          Infl            FF
#> h = 0   0.000 (0.000) 1.000 (0.000) 0.154 (0.000)
#> h = 1   0.121 (0.058) 0.539 (0.107) 0.280 (0.076)
#> h = 2   0.062 (0.088) 0.456 (0.086) 0.467 (0.164)
#> h = 3   0.040 (0.113) 0.395 (0.086) 0.511 (0.202)
#> h = 4  -0.035 (0.094) 0.617 (0.100) 0.423 (0.177)
#> h = 5  -0.062 (0.094) 0.412 (0.105) 0.392 (0.188)
#> h = 6  -0.105 (0.121) 0.464 (0.144) 0.570 (0.207)
#> h = 7  -0.117 (0.142) 0.377 (0.106) 0.451 (0.193)
#> h = 8  -0.252 (0.156) 0.443 (0.102) 0.404 (0.233)
#> h = 9  -0.261 (0.123) 0.285 (0.148) 0.340 (0.217)
#> h = 10 -0.353 (0.123) 0.397 (0.141) 0.310 (0.203)
#> h = 11 -0.262 (0.147) 0.279 (0.158) 0.317 (0.231)
#> h = 12 -0.282 (0.131) 0.202 (0.144) 0.305 (0.297)
#> 
#> Responses to a shock in FF (standard errors):
#>               GDP_gap           Infl             FF
#> h = 0   0.000 (0.000)  0.000 (0.000)  1.000 (0.000)
#> h = 1   0.044 (0.065)  0.226 (0.119)  1.057 (0.146)
#> h = 2  -0.256 (0.095)  0.101 (0.201)  0.692 (0.185)
#> h = 3  -0.338 (0.117)  0.085 (0.153)  0.709 (0.154)
#> h = 4  -0.443 (0.121)  0.060 (0.168)  0.642 (0.220)
#> h = 5  -0.597 (0.126)  0.158 (0.229)  0.671 (0.247)
#> h = 6  -0.639 (0.143) -0.073 (0.200)  0.565 (0.274)
#> h = 7  -0.684 (0.145) -0.206 (0.110)  0.238 (0.298)
#> h = 8  -0.711 (0.166) -0.381 (0.106)  0.100 (0.268)
#> h = 9  -0.771 (0.197) -0.519 (0.142)  0.057 (0.244)
#> h = 10 -0.703 (0.239) -0.658 (0.158) -0.132 (0.233)
#> h = 11 -0.574 (0.228) -0.441 (0.141) -0.319 (0.205)
#> h = 12 -0.412 (0.220) -0.632 (0.152) -0.348 (0.188)
#> 
#> Diagnostics across horizons:
#>  outcome      nobs   r.squared
#>  GDP_gap 178 - 189 0.26 - 0.91
#>     Infl 178 - 189 0.53 - 0.84
#>       FF 178 - 189 0.42 - 0.94
```

[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
returns one ggplot with a panel per outcome and shock; `outcome`,
`shock` and `state` select panels. `plot(fit)` draws the same figure.

### Working with the results

[`tidy()`](https://generics.r-lib.org/reference/tidy.html) returns one
row per outcome, shock, state and horizon:

``` r

irf <- tidy(fit, conf.level = 0.95)
head(irf)
#>   outcome   shock state h  estimate  std.error  conf.low conf.high conf.level
#> 1 GDP_gap GDP_gap  <NA> 0 1.0000000 0.00000000 1.0000000 1.0000000       0.95
#> 2 GDP_gap GDP_gap  <NA> 1 1.1385939 0.08137437 0.9791031 1.2980848       0.95
#> 3 GDP_gap GDP_gap  <NA> 2 1.1216869 0.10678164 0.9123987 1.3309750       0.95
#> 4 GDP_gap GDP_gap  <NA> 3 0.9992910 0.12594870 0.7524361 1.2461459       0.95
#> 5 GDP_gap GDP_gap  <NA> 4 0.8444629 0.12911400 0.5914041 1.0975217       0.95
#> 6 GDP_gap GDP_gap  <NA> 5 0.5575936 0.15203067 0.2596190 0.8555683       0.95
```

| lpirfs 0.2.6 | lpirfs 1.0 |
|----|----|
| `irf_lin_mean`, `irf_s1_mean`, … | `tidy(fit)$estimate` or `coef(fit)` |
| `irf_lin_low`, `irf_lin_up` | `tidy(fit)$conf.low`, `tidy(fit)$conf.high`, or `confint(fit)` |
| `specs` | `print(fit)` |
| `diagnostic_list` | `glance(fit)` |
| no counterpart | `formula(fit)` and `model.frame(fit, h = ...)`, the regression behind a response |

Results saved with 0.2.6 are lists and can still be read; to plot or
summarize them, use lpirfs 0.2.6.

## Arguments

### Time series

| lpirfs 0.2.6 | [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) |
|----|----|
| `endog_data` | `data` and `outcome` |
| `lags_endog_lin = p`, `lags_endog_nl = p` | `lags = p` |
| different lag lengths per group of variables | `lags = lag_lengths(p, outcome = , shock = , controls = , contemporaneous = )` |
| `lags_criterion = "BIC"`, `max_lags = 8` | `lags = select_lags("BIC", max = 8)` |
| `trend = 0`, `1`, `2` | `options = lp_options(deterministic = "constant")`, `"trend"`, `"trend2"` |
| `shock_type = 0`, `1` | `shock_size = "sd"`, `"unit"` |
| `confint = 1.96` | `level = 0.95` |
| `use_nw = TRUE`, `nw_lag` | `vcov = "NW"`, `options = lp_options(nw_lag = ...)` |
| `use_nw = FALSE` | `vcov = "iid"` |
| `nw_prewhite` | not available |
| `adjust_se = TRUE` | no direct counterpart; `vcov = "HC1"` corrects heteroskedasticity-robust standard errors for degrees of freedom |
| `hor = H` | `horizons = H` (`H - 1` for [`lp_lin_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md) and [`lp_nl_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)) |
| `exog_data`, `lags_exog = q` | `controls`, with `lags = lag_lengths(p, controls = q)` |
| `contemp_data` | `contemporaneous`, with `lags = lag_lengths(p, contemporaneous = 0)` for the value in `t` only |
| lags of all endogenous variables | `controls` with the other endogenous variables |
| `shock` (observed) | `shock`, which also adds its lags; without them `lags = lag_lengths(p, shock = 0)` |
| `instr` (earlier name of `shock`) | `shock` |
| `use_twosls = TRUE`, `instrum` | `shock` and `identify = iv(...)` |
| `cumul_mult = TRUE` | `transform = "level"` with lags, `"long_diff"` without |
| `switching`, `use_logistic`, `gamma` | `state = state(x, transition = "logistic", gamma = ...)` |
| `use_hp = TRUE`, `lambda` | `state(as.numeric(scale(hp_cycle(x, lambda = ...))), ...)` |
| `lag_switching = FALSE` | `state(..., lag = 0)` |
| `lags_endog_nl` | `lags`, interacted with the regimes; `lag_lengths(p, ...)` for other lengths of the shock or the controls |
| `num_cores` | not needed; [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) runs in the current session |

### Panel data

| lpirfs 0.2.6 | [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) |
|----|----|
| `data_set` (unit and time in the first two columns) | `data` and `panel = panel(id, time)` |
| `endog_data`, `shock` | `outcome`, `shock` |
| `panel_model = "within"`, `panel_effect` | `panel(..., fe = "individual")`, `"time"`, `"twoways"` |
| `panel_model` other than `"within"` | not available |
| `use_gmm`, `gmm_model`, `gmm_effect`, `gmm_transformation` | not available |
| `cumul_mult = TRUE` (default) | `transform = "level"` with lags of the outcome, `"long_diff"` without |
| `diff_shock = TRUE` (default) | difference the shock in the data |
| `iv_reg = TRUE`, `instrum` | `identify = iv(...)` |
| `l_exog_data`, `lags_exog_data = q` | `controls`, `lags = lag_lengths(p, controls = q)` |
| `c_exog_data` | `contemporaneous`, with `lag_lengths(p, contemporaneous = 0)` for the value in `t` only |
| `c_fd_exog_data`, `l_fd_exog_data`, `lags_fd_exog_data` | first differences in the data |
| `switching`, `use_logistic`, `use_hp`, `lambda`, `gamma`, `lag_switching` | [`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md), as for time series, evaluated within units |
| `data_sample` | prepare the data |
| `robust_cov` | `vcov` (table below) |
| `robust_type`, `robust_method` | the estimator in `vcov`; small-sample corrections as in [`fixest::feols()`](https://lrberge.github.io/fixest/reference/feols.html) |
| `robust_maxlag` | `options = lp_options(nw_lag = ...)` |
| `robust_cluster = "time"` | `options = lp_options(cluster = time)` |
| `num_cores` | not needed |

| `robust_cov` | `vcov` |
|----|----|
| none | `"iid"` |
| `"vcovSCC"` | `"DK"` ([Driscoll and Kraay 1998](#ref-driscoll1998)) |
| `"vcovNW"` | `"NW"`, within units |
| `"vcovHC"` | `"cluster"` |
| `"vcovHC"` with `robust_cluster = "time"` | `"cluster"` with `lp_options(cluster = time)` |
| `"vcovDC"`, `"Vcxt"` | `"twoway"` ([Cameron et al. 2011](#ref-cameron2011)) |
| `"vcovBK"`, `"vcovG"` | not available |

`"iid"`, `"DK"` and `"NW"` reproduce 0.2.6 with the same bandwidth. The
clustered variants use the small-sample corrections of
[`fixest::feols()`](https://lrberge.github.io/fixest/reference/feols.html).
Like `feols()`,
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) leaves out
rows alone in their fixed-effect group, so the number of observations
can differ slightly from plm.

### No longer available

Prewhitening (`nw_prewhite`), `adjust_se` in its earlier form, lag
lengths per variable
([`lag_lengths()`](https://adaemmerp.github.io/lpirfs/reference/lag_lengths.md)
sets them per group), a lag length chosen per regression, GMM, random
effects and other panel models besides fixed effects, `vcovBK` and
`vcovG`. For these, use lpirfs 0.2.6.

## Why results can differ

Where the model can be written the same way, the point estimates agree.
Results differ when:

- [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) uses
  heteroskedasticity-robust instead of Newey-West standard errors (the
  default for an observed shock,
  [`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md)
  and [`iv()`](https://adaemmerp.github.io/lpirfs/reference/iv.md));
- an equation contains the lags of the outcome and the shock instead of
  the lags of all endogenous variables;
- the lags of an observed shock or of the instruments enter;
- the lag length is chosen once instead of for each regression;
- [`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md)
  controls for the variables ordered before the shock instead of using
  the shock matrix of a VAR;
- a shock of one standard deviation is scaled by the diagonal of the
  Cholesky factor;
- the logistic function of
  [`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md) is
  increasing, so the regimes swap places;
- the defaults for panels differ (levels instead of `cumul_mult = TRUE`,
  the shock as given instead of `diff_shock = TRUE`);
- Newey-West and Driscoll-Kraay standard errors pair observations by
  their distance in time, which matters when values are missing in the
  middle of a series.

Versions before 0.2.6 computed the bands of
[`lp_lin()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
and
[`lp_nl()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
differently for all shocks except the last variable of the ordering; see
the NEWS of 0.2.6.

### Panel functions of 0.2.6

Two properties of
[`lp_lin_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
and
[`lp_nl_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
in lpirfs 0.2.6 and earlier can affect results:

- They formed leads and lags by row position within each unit. If
  periods were missing as rows (rather than present with `NA`), leads
  and lags were misaligned. Results are unaffected for data with one row
  per unit and period, which includes the documented examples and
  samples restricted via `data_sample`. For a time variable in whole
  numbers,

  ``` r

  any(tapply(data$year, data$id, function(t) any(diff(sort(t)) != 1)))
  ```

  returns `FALSE` if the data were not affected.

- [`lp_nl_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  did not pass `robust_cluster`, `robust_type`, `robust_method` and
  `robust_maxlag` on to plm, so plm’s defaults were used (for `vcovHC`,
  clustering by unit). Point estimates were not affected.

## Using lpirfs 0.2.6

lpirfs 0.2.6 stays available from the CRAN archive:

``` r

pak::pak("lpirfs@0.2.6")
```

`renv::install("lpirfs@0.2.6")` installs it into one project’s library.
To keep both versions, install 0.2.6 into a separate library and put it
on `R_LIBS`, e.g. `R_LIBS=~/R/lpirfs-0.2.6 Rscript old.R`; its worker
processes do not see
[`library(lpirfs, lib.loc = ...)`](https://rdrr.io/r/base/library.html).

## References

Cameron, A. C., J. B. Gelbach, and D. L. Miller. 2011. “Robust Inference
with Multiway Clustering.” *Journal of Business & Economic Statistics*
29 (2): 238–49. <https://doi.org/10.1198/jbes.2010.07136>.

Driscoll, J. C., and A. C. Kraay. 1998. “Consistent Covariance Matrix
Estimation with Spatially Dependent Panel Data.” *Review of Economics
and Statistics* 80 (4): 549–60.
<https://doi.org/10.1162/003465398557825>.

Jordà, Ò. 2005. “Estimation and Inference of Impulse Responses by Local
Projections.” *American Economic Review* 95 (1): 161–82.
<https://doi.org/10.1257/0002828053828518>.

Jordà, Ò., and A. M. Taylor. 2025. “Local Projections.” *Journal of
Economic Literature* 63 (1): 59–110.
<https://doi.org/10.1257/jel.20241521>.

Montiel Olea, J. L., and M. Plagborg-Møller. 2021. “Local Projection
Inference Is Simpler and More Robust Than You Think.” *Econometrica* 89
(4): 1789–823. <https://doi.org/10.3982/ECTA18756>.

Plagborg-Møller, M., and C. K. Wolf. 2021. “Local Projections and VARs
Estimate the Same Impulse Responses.” *Econometrica* 89 (2): 955–80.
<https://doi.org/10.3982/ECTA17813>.

# Defunct functions in lpirfs

`lp_lin()`, `lp_lin_iv()`, `lp_nl()`, `lp_nl_iv()`, `lp_lin_panel()`,
`lp_nl_panel()`, `plot_lin()` and `plot_nl()` were removed in lpirfs
1.0.0. [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md)
estimates their models and
[autoplot()](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws the responses. Calling one of these functions stops with an error
that shows an
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) call for
the same kind of model; the examples below are these calls.

[`vignette("migration", package = "lpirfs")`](https://adaemmerp.github.io/lpirfs/articles/migration.md)
maps the arguments of each function to those of
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) and
explains where the results differ. The functions remain available in
lpirfs 0.2.6, the last version of the 0.2 series:
`pak::pak("lpirfs@0.2.6")`.

## Usage

``` r
lp_lin(...)

lp_lin_iv(...)

lp_nl(...)

lp_nl_iv(...)

lp_lin_panel(...)

lp_nl_panel(...)

plot_lin(...)

plot_nl(...)
```

## Arguments

- ...:

  Not used.

## Value

None; these functions always stop with an error.

## Examples

``` r
# Instead of lp_lin()
lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  lags = 4,
  horizons = 12,
  identify = recursive(method = "jorda")
)
#> Local projections: 3 outcomes x 3 shocks, horizons 0-12
#> Identification: recursive (Jorda 2005), GDP_gap -> Infl -> FF
#> Lags: 4 | Standard errors: Newey-West (bandwidth h) | Bands: 68%, 90%
#> Observations: 189 (h = 0) to 178 (h = 12)
#> Equation: not shown, since the responses combine coefficients with the shock matrix
#> Use summary(), tidy() or autoplot() to inspect the results.

# Instead of lp_lin_iv()
lp(
  ag_data,
  outcome = c(Gov, Tax, GDP),
  shock = Gov_shock_mean,
  lags = 4,
  horizons = 20
)
#> Local projections: 3 outcomes x 1 shock, horizons 0-20
#> Identification: observed shock Gov_shock_mean
#> Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
#> Observations: 234 (h = 0) to 214 (h = 20)
#> 
#> Equation for Gov and Gov_shock_mean, 1 of 3 (fixest syntax, see formula()):
#>   f(Gov, 0:20) ~ Gov_shock_mean + l(Gov, 1:4) + l(Gov_shock_mean, 1:4)
#> 
#> Use summary(), tidy() or autoplot() to inspect the results.

# Instead of lp_nl()
lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  lags = 4,
  horizons = 12,
  identify = recursive(method = "jorda"),
  state = state(
    as.numeric(scale(hp_cycle(Infl, lambda = 1600))),
    transition = "logistic",
    gamma = 3
  )
)
#> Local projections: 3 outcomes x 3 shocks, horizons 0-12
#> Identification: recursive (Jorda 2005), GDP_gap -> Infl -> FF
#> Lags: 4 | Standard errors: Newey-West (bandwidth h) | Bands: 68%, 90%
#> States: low / high; weight of high = 1 / (1 + exp(-3 x)), x = as.numeric(scale(hp_cycle(Infl, lambda = 1600))), lagged 1 period
#> Observations: 189 (h = 0) to 178 (h = 12)
#> Equation: not shown, since the responses combine coefficients with the shock matrix
#> Use summary(), tidy() or autoplot() to inspect the results.

# Instead of lp_nl_iv()
lp(
  ag_data[-(1:6), ],
  outcome = c(Gov, Tax, GDP),
  shock = Gov_shock_mean,
  lags = 4,
  controls = GDP_MA,
  horizons = 20,
  state = state(
    GDP_MA - 0.8,
    transition = "logistic",
    gamma = 3
  )
)
#> Local projections: 3 outcomes x 1 shock, horizons 0-20
#> Identification: observed shock Gov_shock_mean
#> Lags: 4 | Standard errors: Newey-West (bandwidth h) | Bands: 68%, 90%
#> States: low / high; weight of high = 1 / (1 + exp(-3 x)), x = GDP_MA - 0.8, lagged 1 period
#> Observations: 234 (h = 0) to 214 (h = 20)
#> Equation: not shown, since the regime weights are not a column of the data (see model.frame())
#> Use summary(), tidy() or autoplot() to inspect the results.

# Instead of lp_lin_panel()
lp(
  sim_panel,
  outcome = y,
  shock = x,
  lags = 2,
  panel = panel(id, year),
  vcov = "DK"
)
#> Local projections: 1 outcome x 1 shock, horizons 0-20
#> Identification: observed shock x
#> Panel: 20 units, 1961 to 2020 | Fixed effects: unit
#> Lags: 2 | Standard errors: Driscoll-Kraay (bandwidth h) | Bands: 68%, 90%
#> Observations: 1160 (h = 0) to 760 (h = 20)
#> 
#> Equation for y and x (fixest syntax, see formula()):
#>   f(y, 0:20) ~ x + l(y, 1:2) + l(x, 1:2) | id
#> 
#> Use summary(), tidy() or autoplot() to inspect the results.

# Instead of lp_nl_panel()
lp(
  sim_panel,
  outcome = y,
  shock = x,
  lags = 2,
  panel = panel(id, year),
  state = state(
    w,
    transition = "logistic",
    gamma = 3
  ),
  vcov = "DK"
)
#> Local projections: 1 outcome x 1 shock, horizons 0-20
#> Identification: observed shock x
#> Panel: 20 units, 1961 to 2020 | Fixed effects: unit
#> Lags: 2 | Standard errors: Driscoll-Kraay (bandwidth h) | Bands: 68%, 90%
#> States: low / high; weight of high = 1 / (1 + exp(-3 x)), x = w, lagged 1 period
#> Observations: 1160 (h = 0) to 760 (h = 20)
#> Equation: not shown, since the regime weights are not a column of the data (see model.frame())
#> Use summary(), tidy() or autoplot() to inspect the results.

# Instead of plot_lin()
fit <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  lags = 4,
  horizons = 12,
  identify = recursive(method = "jorda")
)
autoplot(fit, outcome = GDP_gap, shock = FF)


# Instead of plot_nl()
fit <- lp(
  ag_data[-(1:6), ],
  outcome = c(Gov, Tax, GDP),
  shock = Gov_shock_mean,
  lags = 4,
  controls = GDP_MA,
  horizons = 20,
  state = state(
    GDP_MA - 0.8,
    transition = "logistic",
    gamma = 3
  )
)
autoplot(fit, outcome = GDP)
```

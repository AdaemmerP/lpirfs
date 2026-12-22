# Package index

## Estimate

- [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) :
  Estimate impulse responses with local projections

## Specify the model

Helpers for the arguments of
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).

- [`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md)
  : Recursive identification
- [`iv()`](https://adaemmerp.github.io/lpirfs/reference/iv.md) :
  Identification with instruments
- [`diff_in_diff()`](https://adaemmerp.github.io/lpirfs/reference/diff_in_diff.md)
  : Difference-in-differences with local projections
- [`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md) :
  State-dependent local projections
- [`asymmetry()`](https://adaemmerp.github.io/lpirfs/reference/asymmetry.md)
  : Asymmetric responses to positive and negative shocks
- [`panel()`](https://adaemmerp.github.io/lpirfs/reference/panel.md) :
  Panel structure
- [`select_lags()`](https://adaemmerp.github.io/lpirfs/reference/select_lags.md)
  : Choose the number of lags by an information criterion
- [`lag_lengths()`](https://adaemmerp.github.io/lpirfs/reference/lag_lengths.md)
  : Lag lengths per group of variables
- [`lp_options()`](https://adaemmerp.github.io/lpirfs/reference/lp_options.md)
  : Further options for lp()

## Inspect the results

- [`lp_methods`](https://adaemmerp.github.io/lpirfs/reference/lp_methods.md)
  : Tidy, glance and inspect the result of lp()
- [`lp_plot`](https://adaemmerp.github.io/lpirfs/reference/lp_plot.md) :
  Plot the impulse responses of lp()
- [`reexports`](https://adaemmerp.github.io/lpirfs/reference/reexports.md)
  [`tidy`](https://adaemmerp.github.io/lpirfs/reference/reexports.md)
  [`glance`](https://adaemmerp.github.io/lpirfs/reference/reexports.md)
  [`autoplot`](https://adaemmerp.github.io/lpirfs/reference/reexports.md)
  : Objects exported from other packages

## Verify the results

The regression behind a response, for
[`lm()`](https://rdrr.io/r/stats/lm.html), fixest, and others.

- [`lp_equation`](https://adaemmerp.github.io/lpirfs/reference/lp_equation.md)
  : The regression behind a response

## Filters

Cyclical components for state variables.

- [`hp_cycle()`](https://adaemmerp.github.io/lpirfs/reference/hp_cycle.md)
  [`hp_cycle_onesided()`](https://adaemmerp.github.io/lpirfs/reference/hp_cycle.md)
  : Cyclical component of the Hodrick-Prescott filter
- [`hamilton_cycle()`](https://adaemmerp.github.io/lpirfs/reference/hamilton_cycle.md)
  : Cyclical component of the Hamilton filter
- [`hp_filter()`](https://adaemmerp.github.io/lpirfs/reference/hp_filter.md)
  : Decompose a time series with the Hodrick-Prescott filter

## Data

- [`ag_data`](https://adaemmerp.github.io/lpirfs/reference/ag_data.md) :
  Data to estimate fiscal multipliers
- [`interest_rules_var_data`](https://adaemmerp.github.io/lpirfs/reference/interest_rules_var_data.md)
  : Data to estimate the effects of interest rate rules for monetary
  policy
- [`monetary_var_data`](https://adaemmerp.github.io/lpirfs/reference/monetary_var_data.md)
  : Data to estimate a standard monetary VAR
- [`sim_did`](https://adaemmerp.github.io/lpirfs/reference/sim_did.md) :
  Simulated panel with a staggered treatment
- [`sim_panel`](https://adaemmerp.github.io/lpirfs/reference/sim_panel.md)
  : Simulated panel data with a known impulse response
- [`us_macro`](https://adaemmerp.github.io/lpirfs/reference/us_macro.md)
  : US output growth, inflation and interest rate of Barnichon and
  Brownlees (2019)

## Removed functions

- [`lp_lin()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  [`lp_lin_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  [`lp_nl()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  [`lp_nl_iv()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  [`lp_lin_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  [`lp_nl_panel()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  [`plot_lin()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  [`plot_nl()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md)
  : Defunct functions in lpirfs

## Package

- [`lpirfs`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-package.md)
  [`lpirfs-package`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-package.md)
  : Local Projection Impulse Response Functions

# Cyclical component of the Hodrick-Prescott filter

Returns the cyclical component of `x`, for use as a state variable in
[`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md).
`hp_cycle()` uses the two-sided filter, which draws on future values;
`hp_cycle_onesided()` uses only values up to each period.

## Usage

``` r
hp_cycle(x, lambda)

hp_cycle_onesided(x, lambda)
```

## Arguments

- x:

  A numeric vector. Missing values at the start and the end are kept as
  `NA`; missing values in between are not allowed.

- lambda:

  The smoothing parameter, a positive number. There is no default
  because it depends on the frequency of the data.

## Value

A numeric vector of the same length as `x`.

## Details

`hp_cycle_onesided()` filters the data up to each period `t` and keeps
the cycle at `t`; the first two periods are `NA`.

## References

Hodrick, R. J. and Prescott, E. C. (1997). Postwar U.S. Business Cycles:
An Empirical Investigation. *Journal of Money, Credit and Banking*
29(1), 1-16. [doi:10.2307/2953682](https://doi.org/10.2307/2953682)

Ravn, M. O. and Uhlig, H. (2002). On Adjusting the Hodrick-Prescott
Filter for the Frequency of Observations. *Review of Economics and
Statistics* 84(2), 371-376.
[doi:10.1162/003465302317411604](https://doi.org/10.1162/003465302317411604)

## See also

[`hamilton_cycle()`](https://adaemmerp.github.io/lpirfs/reference/hamilton_cycle.md),
[`hp_filter()`](https://adaemmerp.github.io/lpirfs/reference/hp_filter.md)

## Examples

``` r
cycle <- hp_cycle(ag_data$GDP, lambda = 1600)
cycle_rt <- hp_cycle_onesided(ag_data$GDP, lambda = 1600)
plot(cycle, type = "l")
lines(cycle_rt, lty = 2)


# The standardized cycle of inflation as the state variable of lp()
lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  shock = FF,
  lags = 4,
  horizons = 12,
  identify = recursive(),
  state = state(
    as.numeric(scale(hp_cycle(Infl, lambda = 1600))),
    transition = "logistic",
    gamma = 3
  )
)
#> Local projections: 3 outcomes x 1 shock, horizons 0-12
#> Identification: recursive (contemporaneous controls), GDP_gap -> Infl -> FF; shock: FF
#> Lags: 4 | Standard errors: Newey-West (bandwidth h) | Bands: 68%, 90%
#> States: low / high; weight of high = 1 / (1 + exp(-3 x)), x = as.numeric(scale(hp_cycle(Infl, lambda = 1600))), lagged 1 period
#> Observations: 189 (h = 0) to 177 (h = 12)
#> Equation: not shown, since the regime weights are not a column of the data (see model.frame())
#> Use summary(), tidy() or autoplot() to inspect the results.
```

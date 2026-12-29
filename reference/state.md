# State-dependent local projections

Lets the response differ between two regimes. The weight of the regime
with high values of `x` is \\F_t\\, that of the regime with low values
is \\1 - F_t\\. Use it in the `state` argument of
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).

## Usage

``` r
state(
  x,
  transition = c("none", "logistic"),
  gamma = NULL,
  lag = 1,
  labels = c("low", "high"),
  difference = FALSE
)
```

## Arguments

- x:

  An expression evaluated in the data of
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md): a
  column, a transformation such as `GDP_MA - 0.8`, a filter such as
  `hamilton_cycle(GDP, h = 8, p = 4)`, or a vector with one value per
  row. In a panel it is evaluated separately for each unit.

- transition:

  How `x` becomes the weight \\F_t\\.

  - `"none"` (default): \\F_t = x_t\\, which must lie in \[0, 1\], e.g.
    a recession dummy.

  - `"logistic"`: \\F_t = 1 / (1 + \exp(-\gamma x_t))\\, increasing in
    `x`. `x` is not standardized; use `as.numeric(scale(...))` for that.

- gamma:

  The slope of the logistic function, a positive number. Required for
  `transition = "logistic"`.

- lag:

  The number of periods by which the weight is lagged, so that the state
  is determined before the shock. Default 1.

- labels:

  The names of the regimes with low and with high values of `x`, in this
  order.

- difference:

  If `TRUE`, also estimate the difference between the regimes (high
  minus low) with its standard error.

## Value

An object describing the state dependence, for
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).

## Details

If the state itself responds to the shock, state-dependent local
projections identify the response to small shocks only (Gonçalves,
Herrera, Kilian and Pesavento 2024).

## References

Auerbach, A. J. and Gorodnichenko, Y. (2012). Measuring the Output
Responses to Fiscal Policy. *American Economic Journal: Economic Policy*
4(2), 1-27. [doi:10.1257/pol.4.2.1](https://doi.org/10.1257/pol.4.2.1)

Gonçalves, S., Herrera, A. M., Kilian, L. and Pesavento, E. (2024).
State-Dependent Local Projections. *Journal of Econometrics* 244(2),
105702.
[doi:10.1016/j.jeconom.2024.105702](https://doi.org/10.1016/j.jeconom.2024.105702)

## Examples

``` r
state(
  GDP_MA - 0.8,
  transition = "logistic",
  gamma = 3
)
#> <state dependence>
#>   x:          GDP_MA - 0.8
#>   transition: logistic, gamma = 3
#>   lag:        1
#>   labels:     low (low x), high (high x)

# A dummy, with the difference between the regimes
state(
  recession,
  labels = c("expansion", "recession"),
  difference = TRUE
)
#> <state dependence>
#>   x:          recession
#>   transition: none (x is the weight of the high regime)
#>   lag:        1
#>   labels:     expansion (low x), recession (high x)
#>   difference: estimated

lp(
  ag_data[-(1:6), ],
  outcome = GDP,
  shock = Gov_shock_mean,
  lags = 4,
  controls = GDP_MA,
  horizons = 12,
  state = state(
    GDP_MA - 0.8,
    transition = "logistic",
    gamma = 3,
    difference = TRUE
  )
)
#> Local projections: 1 outcome x 1 shock, horizons 0-12
#> Identification: observed shock Gov_shock_mean
#> Lags: 4 | Standard errors: Newey-West (bandwidth h) | Bands: 68%, 90%
#> States: low / high; weight of high = 1 / (1 + exp(-3 x)), x = GDP_MA - 0.8, lagged 1 period
#> Observations: 234 (h = 0) to 222 (h = 12)
#> Equation: not shown, since the regime weights are not a column of the data (see model.frame())
#> Use summary(), tidy() or autoplot() to inspect the results.
```

# Decompose a time series with the Hodrick-Prescott filter

Splits a time series into a trend and a cyclical component with the
filter by Hodrick and Prescott (1997). The trend solves \\(I + \lambda
D'D)\tau = x\\, where \\D\\ is the second-difference matrix. The system
is banded, so the filter runs in linear time.

## Usage

``` r
hp_filter(x, lambda)
```

## Arguments

- x:

  A numeric vector or a one-column numeric matrix without missing values
  and with at least three observations.

- lambda:

  A single positive number, the smoothing parameter. There is no default
  because the value depends on the frequency of the data. Typical values
  are 1600 for quarterly data and, following Ravn and Uhlig (2002), 6.25
  for annual and 129600 for monthly data.

## Value

A list with two one-column matrices: `cycle`, the cyclical component,
and `trend`, the trend component. `cycle + trend` equals `x`.

## References

Hodrick, R. J. and Prescott, E. C. (1997). Postwar U.S. Business Cycles:
An Empirical Investigation. *Journal of Money, Credit and Banking*
29(1), 1-16. [doi:10.2307/2953682](https://doi.org/10.2307/2953682)

Ravn, M. O. and Uhlig, H. (2002). On Adjusting the Hodrick-Prescott
Filter for the Frequency of Observations. *Review of Economics and
Statistics* 84(2), 371-376.
[doi:10.1162/003465302317411604](https://doi.org/10.1162/003465302317411604)

## Author

Philipp Adämmer

## Examples

``` r
# Decompose the Federal Funds Rate (quarterly data)
hp <- hp_filter(interest_rules_var_data$FF, lambda = 1600)

plot(interest_rules_var_data$FF, type = "l", col = "grey50",
     ylab = "Federal Funds Rate")
lines(hp$trend[, 1], lwd = 2)


plot(hp$cycle[, 1], type = "l", ylab = "Cyclical component")
```

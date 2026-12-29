# Cyclical component of the Hamilton filter

Returns the cyclical component of `x` after Hamilton (2018), for use as
a state variable in
[`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md): the
residual of the regression of \\x\_{t+h}\\ on a constant and \\x_t,
\dots, x\_{t-p+1}\\, dated \\t+h\\. It uses only values up to \\t+h\\.

## Usage

``` r
hamilton_cycle(x, h, p)
```

## Arguments

- x:

  A numeric vector. Missing values at the start and the end are kept as
  `NA`; missing values in between are not allowed.

- h:

  The horizon of the regression, a positive whole number.

- p:

  The number of lags in the regression, a positive whole number.

## Value

A numeric vector of the same length as `x`.

## Details

There are no defaults for `h` and `p` because they depend on the
frequency of the data. Hamilton (2018) uses `h = 2, p = 1` for annual,
`h = 8, p = 4` for quarterly and `h = 24, p = 12` for monthly data. The
first `h + p - 1` values of the cycle are `NA`.

## References

Hamilton, J. D. (2018). Why You Should Never Use the Hodrick-Prescott
Filter. *Review of Economics and Statistics* 100(5), 831-843.
[doi:10.1162/rest_a_00706](https://doi.org/10.1162/rest_a_00706)

## See also

[`hp_cycle()`](https://adaemmerp.github.io/lpirfs/reference/hp_cycle.md)

## Examples

``` r
cycle <- hamilton_cycle(ag_data$GDP, h = 8, p = 4)
plot(cycle, type = "l")
```

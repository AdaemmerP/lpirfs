# Identification with instruments

Estimates the response to the shock variable by two-stage least squares.
The shock variable given to
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) is the
endogenous regressor; `iv()` names its instruments. Use it in the
`identify` argument of
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).

## Usage

``` r
iv(instruments)
```

## Arguments

- instruments:

  \<[`tidy-select`](https://tidyselect.r-lib.org/reference/language.html)\>
  One or more instruments for the shock variable.

## Value

An object describing the identification, for
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).

## References

Stock, J. H. and Watson, M. W. (2018). Identification and Estimation of
Dynamic Causal Effects in Macroeconomics Using External Instruments.
*Economic Journal* 128(610), 917-948.
[doi:10.1111/ecoj.12593](https://doi.org/10.1111/ecoj.12593)

## Examples

``` r
iv(Gov_shock_mean)
#> <identification with instruments>
#>   instruments: Gov_shock_mean

lp(
  ag_data,
  outcome = GDP,
  shock = Gov,
  lags = 4,
  identify = iv(Gov_shock_mean)
)
#> Local projections: 1 outcome x 1 shock, horizons 0-20
#> Identification: instrumental variables, Gov instrumented by Gov_shock_mean
#> Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
#> Observations: 234 (h = 0) to 214 (h = 20)
#> 
#> Equation for GDP and Gov (fixest syntax, see formula()):
#>   f(GDP, 0:20) ~ l(GDP, 1:4) + l(Gov, 1:4) + l(Gov_shock_mean, 1:4) |
#>     Gov ~ Gov_shock_mean
#> 
#> Use summary(), tidy() or autoplot() to inspect the results.
```

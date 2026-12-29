# Data to estimate fiscal multipliers

A tibble, containing data to estimate fiscal multipliers. This data was
originally used by Auerbach and Gorodnichenko (2012). Ramey and Zubairy
(2018) use this data to re-evaluate their results with local
projections.

## Usage

``` r
ag_data
```

## Format

A tibble with 248 quarterly observations (rows) and 7 variables
(columns):

- Year:

  Year of observation.

- Quarter:

  Quarter of observation.

- Gov:

  Logs of real government (federal, state, and local) purchases
  (consumption and investment).

- Tax:

  Logs of real government receipts of direct and indirect taxes net of
  transfers to businesses and individuals.

- GDP:

  Logs of real gross domestic product.

- GDP_MA:

  7-quarter moving average growth rate of GDP.

- Gov_shock_mean:

  Identified government spending shock. For details see Supplementary
  Appendix of Ramey and Zubairy (2018).

Sample: 1947:I - 2008:IV

## Source

[doi:10.1086/696277](https://doi.org/10.1086/696277)

## References

Auerbach, A. J. and Gorodnichenko, Y. (2012). Measuring the Output
Responses to Fiscal Policy. *American Economic Journal: Economic Policy*
4(2), 1-27. [doi:10.1257/pol.4.2.1](https://doi.org/10.1257/pol.4.2.1)

Jordà, Ò. (2005). Estimation and Inference of Impulse Responses by Local
Projections. *American Economic Review* 95(1), 161-182.
[doi:10.1257/0002828053828518](https://doi.org/10.1257/0002828053828518)

Ramey, V. A. and Zubairy, S. (2018). Government Spending Multipliers in
Good Times and in Bad: Evidence from US Historical Data. *Journal of
Political Economy* 126(2), 850-901.
[doi:10.1086/696277](https://doi.org/10.1086/696277)

## Examples

``` r
head(ag_data)
#> # A tibble: 6 × 7
#>    Year Quarter   Gov   Tax   GDP GDP_MA Gov_shock_mean
#>   <dbl>   <dbl> <dbl> <dbl> <dbl>  <dbl>          <dbl>
#> 1  1947       1  5.24  5.97  7.48 NA                 NA
#> 2  1947       2  5.25  5.94  7.48 NA                 NA
#> 3  1947       3  5.23  5.82  7.48 NA                 NA
#> 4  1947       4  5.21  5.90  7.49  0.858             NA
#> 5  1948       1  5.27  5.91  7.51  0.766             NA
#> 6  1948       2  5.34  5.87  7.53  0.588             NA

# Government spending shock, after Ramey and Zubairy (2018)
lp(
  ag_data[-(1:6), ],
  outcome = c(Gov, GDP),
  shock = Gov_shock_mean,
  lags = 4,
  horizons = 12
)
#> Local projections: 2 outcomes x 1 shock, horizons 0-12
#> Identification: observed shock Gov_shock_mean
#> Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
#> Observations: 234 (h = 0) to 222 (h = 12)
#> 
#> Equation for Gov and Gov_shock_mean, 1 of 2 (fixest syntax, see formula()):
#>   f(Gov, 0:12) ~ Gov_shock_mean + l(Gov, 1:4) + l(Gov_shock_mean, 1:4)
#> 
#> Use summary(), tidy() or autoplot() to inspect the results.
```

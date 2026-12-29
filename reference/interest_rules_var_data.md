# Data to estimate the effects of interest rate rules for monetary policy

A tibble, containing data to estimate the effects of interest rate rules
for monetary policy. The data are used by Jordà (2005).

## Usage

``` r
interest_rules_var_data
```

## Format

A tibble with 193 quarterly observations (rows) and 3 variables
(columns):

- GDP_gap:

  Percentage difference between real GDP and potential GDP
  (Congressional Budget Office).

- Infl:

  Inflation: Percentage change in the GDP, chain weighted price index at
  annual rate.

- FF:

  Federal funds rate: quarterly average of daily rates.

Sample: 1955:I - 2003:I

## Source

<https://www.aeaweb.org/articles?id=10.1257/0002828053828518>

## References

Jordà, Ò. (2005). Estimation and Inference of Impulse Responses by Local
Projections. *American Economic Review* 95(1), 161-182.
[doi:10.1257/0002828053828518](https://doi.org/10.1257/0002828053828518)

## Examples

``` r
head(interest_rules_var_data)
#> # A tibble: 6 × 3
#>   GDP_gap  Infl    FF
#>     <dbl> <dbl> <dbl>
#> 1    2.62  1.60  1.34
#> 2    3.47  2.26  1.50
#> 3    4.05  2.89  1.94
#> 4    3.80  2.70  2.36
#> 5    2.54  3.96  2.48
#> 6    2.53  3.73  2.69

lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  lags = 4,
  horizons = 12,
  identify = recursive()
)
#> Local projections: 3 outcomes x 3 shocks, horizons 0-12
#> Identification: recursive (contemporaneous controls), GDP_gap -> Infl -> FF
#> Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
#> Observations: 189 (h = 0) to 177 (h = 12)
#> 
#> Equation for GDP_gap and FF, 1 of 9 (fixest syntax, see formula()):
#>   f(GDP_gap, 0:12) ~ FF + GDP_gap + Infl + l(GDP_gap, 1:4) + l(Infl, 1:4) +
#>     l(FF, 1:4)
#> 
#> Use summary(), tidy() or autoplot() to inspect the results.
```

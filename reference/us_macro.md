# US output growth, inflation and interest rate of Barnichon and Brownlees (2019)

Quarterly US data from the replication files of Barnichon and Brownlees
(2019), used in their demonstration of smooth local projections: the
response of GDP growth to a monetary policy shock, identified by
ordering the interest rate last.

## Usage

``` r
us_macro
```

## Format

A data frame with 194 quarterly observations (rows) and 4 variables
(columns):

- date:

  First day of the quarter.

- yg:

  GDP growth.

- pi:

  Inflation, as supplied by the authors; the replication files do not
  define the series further.

- ir:

  Interest rate.

Sample: 1959:I - 2007:II. Barnichon and Brownlees (2019, Section III)
describe the system as GDP growth, inflation of personal consumption
expenditures and the federal funds rate; the replication files contain
no definitions of the series. Their empirical illustration (Section IV,
Figure 3) uses the sample 1966:I - 2007:IV.

## Source

File `us_macro.tab` of Barnichon, R. and Brownlees, C., "Replication
Data for: Impulse Response Estimation by Smooth Local Projections",
Harvard Dataverse, version 1.2,
[doi:10.7910/DVN/8KQJBJ](https://doi.org/10.7910/DVN/8KQJBJ) . Licence
CC0 1.0 (public domain dedication).

## References

Barnichon, R. and Brownlees, C. (2019). Impulse Response Estimation by
Smooth Local Projections. *Review of Economics and Statistics* 101(3),
522-530.
[doi:10.1162/rest_a_00778](https://doi.org/10.1162/rest_a_00778)

## Examples

``` r
head(us_macro)
#>         date      yg     pi     ir
#> 1 1959-01-01  9.9779 4.7650 3.0833
#> 2 1959-04-01 -0.4757 7.1449 3.5767
#> 3 1959-07-01  1.3967 6.5177 3.9900
#> 4 1959-10-01  8.8844 1.5806 3.9333
#> 5 1960-01-01 -1.8741 6.2373 3.6967
#> 6 1960-04-01  0.6492 4.6192 2.9367

# The demonstration of the authors: GDP growth on a monetary policy
# shock of one standard deviation, smoothed towards a line
lp(
  us_macro,
  outcome = yg,
  shock = ir,
  lags = 4,
  horizons = 20,
  identify = recursive(order = c(yg, pi, ir)),
  shock_size = "sd",
  estimator = "smooth",
  options = lp_options(smooth_order = 2)
)
#> Local projections: 1 outcome x 1 shock, horizons 0-20
#> Identification: recursive (contemporaneous controls), yg -> pi -> ir; shock: ir
#> Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
#> Estimator: smooth local projections, order 2 | lambda 0.01 (5-fold cross-validation over 35 values)
#> Bands and standard errors: ordinary local projections
#> Shock size: one standard deviation
#> Observations: 190 (h = 0) to 170 (h = 20)
#> Equation: not shown, since the responses are smoothed across horizons (see model.frame())
#> Use summary(), tidy() or autoplot() to inspect the results.
```

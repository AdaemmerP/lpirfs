# Data to estimate a standard monetary VAR

A tibble, containing data to estimate a standard monetary VAR.

## Usage

``` r
monetary_var_data
```

## Format

A tibble with 494 monthly observations (rows) and 6 variables (columns):

- EM:

  Log of non-agricultural payroll employment.

- P:

  Log of personal consumption expenditures deflator (1996 = 100).

- POCM:

  Annual growth rate of the index of sensitive materials prices issued
  by the Conference Board.

- FF:

  Federal funds rate.

- NBRX:

  Ratio of nonborrowed reserves plus extended credit to total reserves.

- M2:

  Annual growth rate of M2 stock.

Sample: 1960:01 - 2001:02.

## Source

<https://www.aeaweb.org/articles?id=10.1257/0002828053828518>

## References

Jordà, Ò. (2005). Estimation and Inference of Impulse Responses by Local
Projections. *American Economic Review* 95(1), 161-182.
[doi:10.1257/0002828053828518](https://doi.org/10.1257/0002828053828518)

## Examples

``` r
head(monetary_var_data)
#> # A tibble: 6 × 6
#>      EM     P   POCM    FF  NBRX    M2
#>   <dbl> <dbl>  <dbl> <dbl> <dbl> <dbl>
#> 1 1090.  308.  7.55   3.99 0.920  3.97
#> 2 1090.  308.  6.29   3.97 0.926  3.68
#> 3 1090.  308.  3.45   3.84 0.941  3.47
#> 4 1091.  309.  2.81   3.92 0.944  3.37
#> 5 1090.  309.  1.24   3.85 0.954  2.94
#> 6 1090.  309. -0.621  3.32 0.960  2.78

# The response to a monetary policy shock, ordered after the
# slow-moving variables
lp(
  monetary_var_data,
  outcome = c(EM, P, FF),
  shock = FF,
  lags = 12,
  horizons = 24,
  identify = recursive(order = c(EM, P, POCM, FF, NBRX, M2))
)
#> Local projections: 3 outcomes x 1 shock, horizons 0-24
#> Identification: recursive (contemporaneous controls), EM -> P -> POCM -> FF -> NBRX -> M2; shock: FF
#> Lags: 12 | Standard errors: HC1 | Bands: 68%, 90%
#> Observations: 482 (h = 0) to 458 (h = 24)
#> 
#> Equation for EM and FF, 1 of 3 (fixest syntax, see formula()):
#>   f(EM, 0:24) ~ FF + EM + P + POCM + l(EM, 1:12) + l(P, 1:12) + l(POCM, 1:12) +
#>     l(FF, 1:12) + l(NBRX, 1:12) + l(M2, 1:12)
#> 
#> Use summary(), tidy() or autoplot() to inspect the results.
```

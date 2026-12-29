# Recursive identification

Identifies shocks through a recursive (Cholesky) ordering of the system
variables. Use it in the `identify` argument of
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).

## Usage

``` r
recursive(order = NULL, method = c("controls", "jorda"))
```

## Arguments

- order:

  \<[`tidy-select`](https://tidyselect.r-lib.org/reference/language.html)\>
  The system variables in the order of identification. `NULL` (default)
  uses the outcomes in the order given to
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).

- method:

  How the shocks are identified.

  - `"controls"` (default): the response to shock `s` is the coefficient
    on the shock variable in `t` in a regression that controls for the
    variables ordered before it in `t` and for the lags of all system
    variables (Plagborg-Møller and Wolf 2021). Outcomes need not be part
    of the ordering.

  - `"jorda"`: the method of Jordà (2005), with the shock matrix from
    the Cholesky decomposition of the residual covariance of a VAR. All
    outcomes must be part of the ordering.

## Value

An object describing the identification, for
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).

## References

Jordà, Ò. (2005). Estimation and Inference of Impulse Responses by Local
Projections. *American Economic Review* 95(1), 161-182.
[doi:10.1257/0002828053828518](https://doi.org/10.1257/0002828053828518)

Plagborg-Møller, M. and Wolf, C. K. (2021). Local Projections and VARs
Estimate the Same Impulse Responses. *Econometrica* 89(2), 955-980.
[doi:10.3982/ECTA17813](https://doi.org/10.3982/ECTA17813)

## Examples

``` r
recursive()
#> <recursive identification>
#>   order:  the outcomes, in the order given
#>   method: controls
recursive(
  order = c(GDP_gap, Infl, FF),
  method = "jorda"
)
#> <recursive identification>
#>   order:  c(GDP_gap, Infl, FF)
#>   method: jorda

# The responses of the output gap to all shocks of the ordering
lp(
  interest_rules_var_data,
  outcome = GDP_gap,
  lags = 4,
  horizons = 12,
  identify = recursive(order = c(GDP_gap, Infl, FF))
)
#> Local projections: 1 outcome x 3 shocks, horizons 0-12
#> Identification: recursive (contemporaneous controls), GDP_gap -> Infl -> FF
#> Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
#> Observations: 189 (h = 0) to 177 (h = 12)
#> 
#> Equation for GDP_gap and FF, 1 of 3 (fixest syntax, see formula()):
#>   f(GDP_gap, 0:12) ~ FF + GDP_gap + Infl + l(GDP_gap, 1:4) + l(Infl, 1:4) +
#>     l(FF, 1:4)
#> 
#> Use summary(), tidy() or autoplot() to inspect the results.
```

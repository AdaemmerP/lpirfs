# Lag lengths per group of variables

Sets the number of lags separately for the outcome, the shock, the
controls and the contemporaneous controls. Use it in the `lags` argument
of [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md);
`lags = p` is the same as `lags = lag_lengths(p)`.

## Usage

``` r
lag_lengths(
  default,
  outcome = default,
  shock = default,
  controls = default,
  contemporaneous = default
)
```

## Arguments

- default:

  The number of lags of every group that is not named.

- outcome:

  The lags of the outcome in its own equation.

- shock:

  The lags of the observed or instrumented shock. With
  [`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md),
  the lags of the variables of the ordering, which must equal `default`.

- controls:

  The lags of `controls`.

- contemporaneous:

  The lags of `contemporaneous`, which enter in `t` in any case: `0`
  gives only the value in `t`.

## Value

An object with the lag lengths, for the `lags` argument of
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).

## Details

Each value is a whole number of at least 0. The instruments of
[`iv()`](https://adaemmerp.github.io/lpirfs/reference/iv.md) take
`default`. A variable in two groups gets the lags of the first in the
order outcome, shock, controls, contemporaneous.

Heteroskedasticity-robust standard errors are valid with the same number
of lags of all variables (Montiel Olea and Plagborg-Møller 2021), and
Montiel Olea, Plagborg-Møller, Qian and Wolf (2026, Section VII) advise
several lags of the outcome and the shock. Shorter lags of the controls
save degrees of freedom.

With
[`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md),
the variables of the ordering share `default`, on which the equivalence
of local projections and VARs rests (Plagborg-Møller and Wolf 2021);
only `controls` and `contemporaneous` may differ.
`inference = "bootstrap"` needs equal lengths. To combine with
[`select_lags()`](https://adaemmerp.github.io/lpirfs/reference/select_lags.md),
choose `p` first, then write `lag_lengths(p, ...)`.

## Lags of the shock

`shock = 0` leaves out the lags of the shock, as is common with
high-frequency shocks (Inoue, Jordà and Kuersteiner 2026, Section 6.2).
This is reasonable when the other lags cannot predict the shock. The
regression is then no longer lag-augmented, so
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) uses
Newey-West standard errors by default in time series and warns for
`"HC0"`, `"HC1"` and `"iid"`.

## References

Inoue, A., Jordà, Ò. and Kuersteiner, G. M. (2026). Inference for Local
Projections. *Econometrics Journal* 29(1), 2-26.
[doi:10.1093/ectj/utaf004](https://doi.org/10.1093/ectj/utaf004)

Montiel Olea, J. L. and Plagborg-Møller, M. (2021). Local Projection
Inference Is Simpler and More Robust Than You Think. *Econometrica*
89(4), 1789-1823.
[doi:10.3982/ECTA18756](https://doi.org/10.3982/ECTA18756)

Montiel Olea, J. L., Plagborg-Møller, M., Qian, E. and Wolf, C. K.
(2026). Local Projections or Vector Autoregressions? A Primer for
Macroeconomists. *NBER Macroeconomics Annual* 40, 111-152.
[doi:10.1086/738945](https://doi.org/10.1086/738945)

Plagborg-Møller, M. and Wolf, C. K. (2021). Local Projections and VARs
Estimate the Same Impulse Responses. *Econometrica* 89(2), 955-980.
[doi:10.3982/ECTA17813](https://doi.org/10.3982/ECTA17813)

## Examples

``` r
lag_lengths(4, controls = 2)
#> <lag lengths>
#>   default:         4
#>   outcome:         4
#>   shock:           4
#>   controls:        2
#>   contemporaneous: 4 and the value in t

# Without the lags of the shock
lp(
  interest_rules_var_data,
  outcome = GDP_gap,
  shock = FF,
  lags = lag_lengths(4, shock = 0),
  horizons = 12
)
#> Local projections: 1 outcome x 1 shock, horizons 0-12
#> Identification: observed shock FF
#> Lags: 4 (shock 0) | Standard errors: Newey-West (bandwidth h) | Bands: 68%, 90%
#> Observations: 189 (h = 0) to 177 (h = 12)
#> 
#> Equation for GDP_gap and FF (fixest syntax, see formula()):
#>   f(GDP_gap, 0:12) ~ FF + l(GDP_gap, 1:4)
#> 
#> Use summary(), tidy() or autoplot() to inspect the results.

# Two lags of a control, a contemporaneous control only in t
lp(
  ag_data,
  outcome = GDP,
  shock = Gov_shock_mean,
  controls = Tax,
  contemporaneous = GDP_MA,
  lags = lag_lengths(
    4,
    controls = 2,
    contemporaneous = 0
  ),
  horizons = 12
)
#> Local projections: 1 outcome x 1 shock, horizons 0-12
#> Identification: observed shock Gov_shock_mean
#> Lags: 4 (controls 2, contemporaneous 0) | Standard errors: HC1 | Bands: 68%, 90%
#> Observations: 234 (h = 0) to 222 (h = 12)
#> 
#> Equation for GDP and Gov_shock_mean (fixest syntax, see formula()):
#>   f(GDP, 0:12) ~ Gov_shock_mean + GDP_MA + l(GDP, 1:4) +
#>     l(Gov_shock_mean, 1:4) + l(Tax, 1:2)
#> 
#> Use summary(), tidy() or autoplot() to inspect the results.
```

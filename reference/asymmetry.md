# Asymmetric responses to positive and negative shocks

Lets the response to an observed shock differ between positive and
negative values of the shock. Use it in the `asymmetry` argument of
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).

## Usage

``` r
asymmetry(response = c("unconditional", "conditional"), difference = FALSE)
```

## Arguments

- response:

  Which response to report.

  - `"unconditional"` (default): the response to a shock of +1 and to a
    shock of -1 (plus and minus one standard deviation with
    `shock_size = "sd"`), averaged over the distribution of the shock:
    \\\pi\_{x,h} \delta + \pi\_{f,h} \hat A(\delta)\\ with \\\hat
    A(\delta)\\ the sample mean of \\\max(x_t + \delta, 0) - \max(x_t,
    0)\\ (Gonçalves, Herrera, Kilian and Pesavento 2021, Section 5). If
    the response is symmetric, the response to -1 is the negative of
    that to +1.

  - `"conditional"`: the coefficients of the positive and of the
    negative part of the shock, per unit, as in Tenreyro and Thwaites
    (2016). With an i.i.d. shock, the first is the response to an
    increase of 1 when the shock is positive, the second the response to
    an increase of 1 when it is negative (Gonçalves et al. 2021, Remark
    2). If the response is symmetric, both are equal.

- difference:

  If `TRUE`, also estimate the check of symmetry with its standard
  error: the sum of the responses to +1 and -1 for `"unconditional"`,
  the coefficient of the positive part minus that of the negative part
  for `"conditional"`. Both are zero if the response is symmetric.

## Value

An object describing the asymmetry, for
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).

## Details

The regression at horizon h has the shock `x`, its positive part
`max(x, 0)` and the lags of both, together with the other regressors:
\$\$y\_{t+h} = \alpha_h + \pi\_{x,h} x_t + \pi\_{f,h} \max(x_t, 0) +
\textrm{lags} + u\_{t+h}.\$\$ This is the same regression as one with
the positive and the negative part of the shock, `max(x, 0)` and
`min(x, 0)`, each with its own coefficient.

The unconditional response is consistent when the shock is i.i.d. and
the lag order is correct (Gonçalves et al. 2021, Proposition 5.1); with
a serially correlated shock no local projection recovers it.
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) warns when
the first-order autocorrelation of the shock lies outside \\\pm 2 /
\sqrt{T}\\. Unlike a linear response, the unconditional response depends
on the size of the shock (Kilian and Vigfusson 2011): a shock of one
unit far outside the range of the data says little, so consider
`shock_size = "sd"`. The conditional coefficients describe the response
given the sign of the shock, not the response to a shock of a given size
averaged over the history (Gonçalves et al. 2021, Remark 1).

The standard errors of the unconditional response include the estimation
of \\\hat A(\delta)\\, which is averaged over the dates of the
regression at horizon 0. With an i.i.d. shock, the influence functions
of the regression and of \\\hat A(\delta)\\ are serially uncorrelated,
so the default heteroskedasticity-robust standard errors remain valid,
as with lag augmentation (Montiel Olea and Plagborg-Møller 2021). With
`shock_size = "sd"`, the standard deviation is taken as known.

`asymmetry()` is available for time series with an observed shock and
ordinary least squares; not with
[`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md),
[`iv()`](https://adaemmerp.github.io/lpirfs/reference/iv.md),
[`diff_in_diff()`](https://adaemmerp.github.io/lpirfs/reference/diff_in_diff.md),
[`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md),
panels, `estimator = "bias_corrected"` or `"smooth"`, or
`inference = "bootstrap"`. The shock needs positive and negative values.

## References

Gonçalves, S., Herrera, A. M., Kilian, L. and Pesavento, E. (2021).
Impulse Response Analysis for Structural Dynamic Models with Nonlinear
Regressors. *Journal of Econometrics* 225(1), 107-130.
[doi:10.1016/j.jeconom.2021.06.009](https://doi.org/10.1016/j.jeconom.2021.06.009)

Kilian, L. and Vigfusson, R. J. (2011). Are the Responses of the U.S.
Economy Asymmetric in Energy Price Increases and Decreases?
*Quantitative Economics* 2(3), 419-453.
[doi:10.3982/QE99](https://doi.org/10.3982/QE99)

Montiel Olea, J. L. and Plagborg-Møller, M. (2021). Local Projection
Inference Is Simpler and More Robust Than You Think. *Econometrica*
89(4), 1789-1823.
[doi:10.3982/ECTA18756](https://doi.org/10.3982/ECTA18756)

Tenreyro, S. and Thwaites, G. (2016). Pushing on a String: US Monetary
Policy Is Less Powerful in Recessions. *American Economic Journal:
Macroeconomics* 8(4), 43-74.
[doi:10.1257/mac.20150016](https://doi.org/10.1257/mac.20150016)

## Examples

``` r
asymmetry()
#> <asymmetric responses>
#>   response: unconditional, to shocks of +1 and -1

asymmetry(
  response = "conditional",
  difference = TRUE
)
#> <asymmetric responses>
#>   response:   conditional, per unit of the positive and the negative part
#>   difference: positive minus negative

# Spending shocks of plus and minus one standard deviation
fit <- lp(
  ag_data[-(1:6), ],
  outcome = c(Gov, GDP),
  shock = Gov_shock_mean,
  lags = 4,
  horizons = 12,
  shock_size = "sd",
  asymmetry = asymmetry(difference = TRUE)
)
fit
#> Local projections: 2 outcomes x 1 shock, horizons 0-12
#> Identification: observed shock Gov_shock_mean
#> Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
#> Asymmetry: unconditional responses to shocks of +1 sd and -1 sd | sum of both
#> Shock size: one standard deviation
#> Observations: 234 (h = 0) to 222 (h = 12)
#> Equation: not shown, since the responses average over the distribution of the shock (see model.frame())
#> Use summary(), tidy() or autoplot() to inspect the results.
autoplot(fit, asymmetry = c(positive, negative))
```

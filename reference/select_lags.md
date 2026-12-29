# Choose the number of lags by an information criterion

Chooses the lag length once, from a VAR of all variables that enter with
lags, and uses it for all horizons. Use it in the `lags` argument of
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md); for time
series only.

## Usage

``` r
select_lags(criterion = c("AIC", "BIC", "AICc"), max)
```

## Arguments

- criterion:

  `"AIC"` (default), `"BIC"` or `"AICc"` (Hurvich and Tsai 1989).

- max:

  The largest number of lags to consider. There is no default because it
  depends on the frequency of the data.

## Value

An object describing the lag selection, for
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).

## Details

Inference after choosing the lag length from the data is not robust to
that choice (Montiel Olea and Plagborg-Møller 2021, Section 6). A
generous fixed number of lags is the safer choice.

The chosen length applies to all groups of variables, and the VAR always
includes the shock. For different lengths per group, choose `p` first
and then use
[`lag_lengths()`](https://adaemmerp.github.io/lpirfs/reference/lag_lengths.md)
with that number.

## References

Hurvich, C. M. and Tsai, C.-L. (1989). Regression and Time Series Model
Selection in Small Samples. *Biometrika* 76(2), 297-307.
[doi:10.1093/biomet/76.2.297](https://doi.org/10.1093/biomet/76.2.297)

Montiel Olea, J. L. and Plagborg-Møller, M. (2021). Local Projection
Inference Is Simpler and More Robust Than You Think. *Econometrica*
89(4), 1789-1823.
[doi:10.3982/ECTA18756](https://doi.org/10.3982/ECTA18756)

## Examples

``` r
select_lags("BIC", max = 8)
#> <lag selection>
#>   criterion: BIC
#>   max:       8

lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  lags = select_lags("BIC", max = 8),
  horizons = 12,
  identify = recursive()
)
#> Local projections: 3 outcomes x 3 shocks, horizons 0-12
#> Identification: recursive (contemporaneous controls), GDP_gap -> Infl -> FF
#> Lags: 2 (BIC, max 8) | Standard errors: HC1 | Bands: 68%, 90%
#> Observations: 191 (h = 0) to 179 (h = 12)
#> 
#> Equation for GDP_gap and FF, 1 of 9 (fixest syntax, see formula()):
#>   f(GDP_gap, 0:12) ~ FF + GDP_gap + Infl + l(GDP_gap, 1:2) + l(Infl, 1:2) +
#>     l(FF, 1:2)
#> 
#> Use summary(), tidy() or autoplot() to inspect the results.
```

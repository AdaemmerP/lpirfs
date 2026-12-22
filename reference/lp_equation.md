# The regression behind a response

[`print()`](https://rdrr.io/r/base/print.html) and
[`summary()`](https://rdrr.io/r/base/summary.html) of an
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) result show
the equation of one response.
[`formula()`](https://rdrr.io/r/stats/formula.html) returns the equation
of any response and
[`model.frame()`](https://rdrr.io/r/stats/model.frame.html) the data of
its regression at one horizon, so that you can estimate it with other
packages.

## Arguments

- x, formula:

  The result of
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).

- outcome, shock:

  \<[`tidy-select`](https://tidyselect.r-lib.org/reference/language.html)\>
  The outcome and the shock of the response. By default the response
  that [`print()`](https://rdrr.io/r/base/print.html) shows: the first
  outcome and the last shock.

- h:

  The horizon, a whole number.

- ...:

  Not used.

## Value

[`formula()`](https://rdrr.io/r/stats/formula.html) returns a formula,
[`model.frame()`](https://rdrr.io/r/stats/model.frame.html) a data frame
with one row per observation. The row names are the rows of the data, or
unit and period in a panel.

## Formula

The formula uses the syntax of
[`fixest::feols()`](https://lrberge.github.io/fixest/reference/feols.html):
`f(y, 0:8)` is the outcome 0 to 8 periods ahead, which gives one
regression per horizon, and `l(x, 1:4)` stands for lags 1 to 4.
[`stats::lm()`](https://rdrr.io/r/stats/lm.html) does not know these
operators; use
[`model.frame()`](https://rdrr.io/r/stats/model.frame.html) there.
`feols()` finds leads and lags through `panel.id`. A time series needs
two columns for it, a constant `id` and the period `t = 1, 2, ...`, as
in the examples; `t` is also the name of the trend with
`lp_options(deterministic = "trend")`. For a time variable of class
`Date`, add `panel.time.step = "consecutive"`.

The coefficient of the shock is the response to a shock of one unit,
before the bias correction with `estimator = "bias_corrected"`. With
`asymmetry(response = "conditional")`, the coefficient of the shock is
the response to negative shocks, and that of `pmax(shock, 0)` the
difference to positive shocks. The standard errors depend on the `vcov`
argument of `feols()`.

There is no formula if one regression per horizon on the columns of the
data does not give the responses: with
[`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md),
[`diff_in_diff()`](https://adaemmerp.github.io/lpirfs/reference/diff_in_diff.md),
`recursive(method = "jorda")`, unconditional
[`asymmetry()`](https://adaemmerp.github.io/lpirfs/reference/asymmetry.md),
`estimator = "smooth"`, `transform = "long_diff"` or `"cumulative"`,
`lp_options(sample = "fixed")`, column names that need backticks, and if
missing values in another variable of the model shorten the sample.

## Data of the regression

[`model.frame()`](https://rdrr.io/r/stats/model.frame.html) returns the
rows and columns of the regression at horizon `h`: first the outcome,
for example `GDP_h4`, then the shock, then the other regressors, with
lags such as `GDP_l1`. `lm(GDP_h4 ~ ., data = d)` estimates it, and so
does `fixest::feols(GDP_h4 ~ ..("."), data = d)`. Further columns:

- With fixed effects, the unit and the period as factors, which
  [`lm()`](https://rdrr.io/r/stats/lm.html) turns into dummies.

- With [`iv()`](https://adaemmerp.github.io/lpirfs/reference/iv.md), the
  instruments in the last columns before the factors.

- With
  [`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md),
  each regressor once per regime, for example `x[low]`.

- With
  [`asymmetry()`](https://adaemmerp.github.io/lpirfs/reference/asymmetry.md),
  the positive part of the shock.

- With trends, `trend` and its square `trend2`, from 0 to 1.

With `transform = "long_diff"`, the lags of the outcome are lags of its
first difference. With `estimator = "smooth"`, the regression is the one
before the smoothing.
[`model.frame()`](https://rdrr.io/r/stats/model.frame.html) is not
available for
[`diff_in_diff()`](https://adaemmerp.github.io/lpirfs/reference/diff_in_diff.md)
and `recursive(method = "jorda")`.

## Examples

``` r
fit <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  lags = 4,
  horizons = 8,
  identify = recursive()
)
fit
#> Local projections: 3 outcomes x 3 shocks, horizons 0-8
#> Identification: recursive (contemporaneous controls), GDP_gap -> Infl -> FF
#> Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
#> Observations: 189 (h = 0) to 181 (h = 8)
#> 
#> Equation for GDP_gap and FF, 1 of 9 (fixest syntax, see formula()):
#>   f(GDP_gap, 0:8) ~ FF + GDP_gap + Infl + l(GDP_gap, 1:4) + l(Infl, 1:4) +
#>     l(FF, 1:4)
#> 
#> Use summary(), tidy() or autoplot() to inspect the results.
formula(fit, outcome = Infl, shock = FF)
#> f(Infl, 0:8) ~ FF + GDP_gap + Infl + l(GDP_gap, 1:4) + l(Infl, 
#>     1:4) + l(FF, 1:4)

# All horizons with fixest
d <- interest_rules_var_data
d$id <- 1
d$t <- seq_len(nrow(d))
fixest::feols(
  formula(fit, outcome = Infl, shock = FF),
  data = d,
  panel.id = ~ id + t,
  vcov = "hetero",
  nthreads = 1
)
#> NOTE: 4 observations removed because of NA values (RHS: 4).
#>       |-> this msg only concerns the variables common to all estimations
#>                                  x.1                x.2                x.3
#> Dependent Var.:            f(Infl,0)          f(Infl,1)          f(Infl,2)
#>                                                                           
#> Constant            0e-16 (2.63e-14)    0.1199 (0.1449)    0.2654 (0.1701)
#> FF               1.42e-14 (2.55e-14)   0.2058. (0.1239)    0.0973 (0.1631)
#> GDP_gap         -3.55e-15 (1.44e-14)    0.0910 (0.1014)    0.1757 (0.1078)
#> Infl             1.000*** (1.47e-14) 0.5226*** (0.1009) 0.4118*** (0.1098)
#> l(GDP_gap, 1)   -1.05e-15 (2.23e-14)   -0.0396 (0.1483)    0.0452 (0.1700)
#> l(GDP_gap, 2)    -1.78e-15 (2.4e-14)    0.0725 (0.1414)    0.1173 (0.1932)
#> l(GDP_gap, 3)       0e-16 (2.55e-14)    0.1393 (0.1678)   -0.1641 (0.1864)
#> l(GDP_gap, 4)   -3.11e-15 (1.64e-14)   -0.1649 (0.1224)   -0.0223 (0.1256)
#> l(Infl, 1)       1.33e-15 (1.45e-14)    0.1424 (0.1012)    0.1435 (0.1167)
#> l(Infl, 2)      -8.88e-16 (1.51e-14)    0.0580 (0.0944)  0.3276** (0.1041)
#> l(Infl, 3)       4.44e-15 (1.48e-14) 0.3360*** (0.0871)   -0.0006 (0.1161)
#> l(Infl, 4)       -2.66e-15 (1.4e-14)   -0.0978 (0.0868)    0.0903 (0.1185)
#> l(FF, 1)        -7.11e-15 (3.98e-14)   -0.2385 (0.1638)   -0.1193 (0.2503)
#> l(FF, 2)         1.07e-14 (4.03e-14)    0.0763 (0.1912)    0.0488 (0.2348)
#> l(FF, 3)            0e-16 (4.09e-14)   -0.0327 (0.1609)    0.1025 (0.2499)
#> l(FF, 4)            2e-15 (2.44e-14)   -0.0050 (0.1262)   -0.1534 (0.1909)
#> _______________ ____________________ __________________ __________________
#> S.E. type       Heteroskedasti.-rob. Heteroskedas.-rob. Heteroskedas.-rob.
#> Observations                     189                188                187
#> R2                                 1            0.84532            0.79501
#> Adj. R2                            1            0.83183            0.77702
#> 
#>                               x.4                x.5               x.6
#> Dependent Var.:         f(Infl,3)          f(Infl,4)         f(Infl,5)
#>                                                                       
#> Constant         0.3953* (0.1886)   0.5426* (0.2099) 0.7128** (0.2302)
#> FF                0.0789 (0.1581)    0.0677 (0.1969)   0.1767 (0.2350)
#> GDP_gap         0.3082** (0.1161) 0.4758*** (0.1283)  0.3706* (0.1546)
#> Infl            0.3647** (0.1166) 0.5646*** (0.1130)  0.3513* (0.1468)
#> l(GDP_gap, 1)     0.0857 (0.2051)   -0.2368 (0.2174)  -0.0476 (0.2318)
#> l(GDP_gap, 2)    -0.1875 (0.2045)    0.0661 (0.2041)   0.1434 (0.2169)
#> l(GDP_gap, 3)     0.0507 (0.1790)    0.0955 (0.1804)   0.0236 (0.2039)
#> l(GDP_gap, 4)    -0.0853 (0.1133)  -0.2097. (0.1248) -0.2735* (0.1336)
#> l(Infl, 1)      0.3799** (0.1175)    0.0427 (0.1442)   0.2364 (0.1623)
#> l(Infl, 2)       -0.0004 (0.1377)    0.1909 (0.1476)   0.1188 (0.1555)
#> l(Infl, 3)        0.1900 (0.1313)    0.1015 (0.1279)  0.2390. (0.1324)
#> l(Infl, 4)        0.0432 (0.1078)    0.1069 (0.1085)   0.0804 (0.1405)
#> l(FF, 1)         -0.1198 (0.2731)   -0.0614 (0.3156)  -0.3549 (0.3424)
#> l(FF, 2)          0.1728 (0.3146)    0.0165 (0.3214)   0.0860 (0.3031)
#> l(FF, 3)         -0.0823 (0.3146)   -0.1212 (0.2861)  -0.1421 (0.2659)
#> l(FF, 4)         -0.0989 (0.1854)    0.0085 (0.1561)   0.1046 (0.1613)
#> _______________ _________________ __________________ _________________
#> S.E. type       Heteroskeda.-rob. Heteroskedas.-rob. Heteroskeda.-rob.
#> Observations                  186                185               184
#> R2                        0.76551            0.74122           0.67756
#> Adj. R2                   0.74482            0.71825           0.64877
#> 
#>                               x.7                x.8                x.9
#> Dependent Var.:         f(Infl,6)          f(Infl,7)          f(Infl,8)
#>                                                                        
#> Constant        0.7947** (0.2393) 0.8537*** (0.2481) 0.9811*** (0.2553)
#> FF               -0.0216 (0.2005)   -0.1799 (0.1535)  -0.3567* (0.1698)
#> GDP_gap         0.4530** (0.1524) 0.5425*** (0.1531) 0.5484*** (0.1365)
#> Infl             0.3994* (0.1651)   0.3661* (0.1438)  0.4439** (0.1392)
#> l(GDP_gap, 1)     0.0219 (0.2308)   -0.0013 (0.2214)   -0.0251 (0.2291)
#> l(GDP_gap, 2)     0.1233 (0.2129)    0.0582 (0.2254)    0.3523 (0.2592)
#> l(GDP_gap, 3)    -0.0511 (0.2107)    0.2500 (0.2329)   -0.0342 (0.2618)
#> l(GDP_gap, 4)   -0.2745* (0.1378) -0.5579** (0.1692) -0.5552** (0.1705)
#> l(Infl, 1)        0.1590 (0.1586)   0.2748. (0.1626)    0.1189 (0.1923)
#> l(Infl, 2)        0.2339 (0.1538)    0.1056 (0.1824)    0.3722 (0.2315)
#> l(Infl, 3)        0.0716 (0.1670)    0.3429 (0.2120)    0.1456 (0.2198)
#> l(Infl, 4)        0.2205 (0.1762)    0.0425 (0.1841)    0.0888 (0.1521)
#> l(FF, 1)         -0.2930 (0.2830)   -0.2953 (0.2582)   -0.2647 (0.2713)
#> l(FF, 2)          0.0796 (0.2753)    0.0317 (0.2975)   -0.0103 (0.2700)
#> l(FF, 3)         -0.1597 (0.3030)   -0.1071 (0.2774)    0.1140 (0.2578)
#> l(FF, 4)          0.2197 (0.1766)   0.3394. (0.1766)    0.2646 (0.1702)
#> _______________ _________________ __________________ __________________
#> S.E. type       Heteroskeda.-rob. Heteroskedas.-rob. Heteroskedas.-rob.
#> Observations                  183                182                181
#> R2                        0.65838            0.65366            0.65020
#> Adj. R2                   0.62770            0.62237            0.61840
#> ---
#> Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

# One horizon with lm()
d4 <- model.frame(
  fit,
  outcome = Infl,
  shock = FF,
  h = 4
)
coef(lm(Infl_h4 ~ ., data = d4))["FF"]
#>         FF 
#> 0.06765979 
coef(fit)["Infl:FF:h4"]
#> Infl:FF:h4 
#> 0.06765979 
```

# Further options for lp()

Settings that most estimations leave at their defaults.

## Usage

``` r
lp_options(
  deterministic = c("constant", "trend", "trend2", "none"),
  sample = c("varying", "fixed"),
  nw_lag = NULL,
  cluster = NULL,
  smooth_order = 3,
  smooth_lambda = NULL,
  smooth_folds = 5,
  smooth_bands = c("ols", "smooth"),
  boot_reps = NULL,
  boot_weights = c("rademacher", "webb"),
  threads = 1
)
```

## Arguments

- deterministic:

  Deterministic terms in every regression: `"constant"` (default),
  `"trend"` (constant and linear trend), `"trend2"` (constant, linear
  and quadratic trend) or `"none"`. Time series only.

- sample:

  `"varying"` (default) uses all observations available at each horizon;
  `"fixed"` uses the same observations at all horizons, those available
  at the largest horizon.

- nw_lag:

  The bandwidth of the Newey-West and Driscoll-Kraay estimators. `NULL`
  (default) uses the horizon `h`. Lag `l` pairs observations `l` periods
  apart; in a panel, Newey-West pairs them within units.

- cluster:

  \<[`tidy-select`](https://tidyselect.r-lib.org/reference/language.html)\>
  A column with the clusters for `vcov = "cluster"` in a panel. `NULL`
  (default) clusters by unit.

- smooth_order:

  The order of the differences that the penalty of
  `estimator = "smooth"` shrinks: a large `lambda` pulls the response
  towards a polynomial of degree `smooth_order - 1` in the horizon, a
  line for `smooth_order = 2` and a parabola for the default
  `smooth_order = 3`.

- smooth_lambda:

  The amount of smoothing of `estimator = "smooth"`, unit-free and at
  least 0. `NULL` (default) chooses it by cross-validation from `0`, 33
  values from `1e-4` to `1e4`, evenly spaced on the log scale, and
  `Inf`; a vector chooses among its values; a single number fixes it.
  `0` gives the ordinary local projection, `Inf` the polynomial of
  degree `smooth_order - 1` closest to it (Almon 1965).

- smooth_folds:

  The number of blocks of consecutive shock dates for the
  cross-validation of `smooth_lambda`, at least 2 (default 5).

- smooth_bands:

  The bands of `estimator = "smooth"`: `"ols"` (default) uses the
  standard errors of the ordinary local projection, `"smooth"` those of
  the smooth estimate, with Newey-West and bandwidth `horizons`, taking
  `lambda` as fixed. Bands around the smooth estimate have no guarantee
  of coverage; see
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).

- boot_reps:

  The number of bootstrap replications of `inference = "bootstrap"`.
  `NULL` (default) uses 1000 for time series and 9999 for panels, where
  each replication is cheap and MacKinnon, Nielsen and Webb (2023)
  recommend at least 9999.

- boot_weights:

  The weights of the wild cluster bootstrap for panels: `"rademacher"`
  (default), +1 or -1 with equal probability, or `"webb"`, the six
  values plus or minus sqrt(3/2), 1 and sqrt(1/2) of Webb (2023), which
  give more distinct replications when there are few clusters. With
  Rademacher weights and at most `log2(boot_reps)` clusters, all sign
  vectors are used once instead of random draws.

- threads:

  The number of threads for the bootstrap replications (default 1). The
  results do not depend on it.

## Value

An object with the options, for the `options` argument of
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).

## Smoothing parameter

The penalty is `lambda * s * TS * P`, with `s` the mean square of the
shock net of the controls and `TS` the number of observations summed
over the horizons, so `lambda` does not depend on the units of the
shock. A value of the R code of Barnichon and Brownlees (2019)
corresponds to `lambda / s` here. Cross-validation chooses the value
with the smallest mean squared prediction error over `smooth_folds`
blocks of consecutive shock dates (Section II.A of the paper);
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) warns if it
is at the edge of the grid, unless it is `0` or `Inf`.

## References

Almon, S. (1965). The Distributed Lag Between Capital Appropriations and
Expenditures. *Econometrica* 33(1), 178-196.
[doi:10.2307/1911894](https://doi.org/10.2307/1911894)

Barnichon, R. and Brownlees, C. (2019). Impulse Response Estimation by
Smooth Local Projections. *Review of Economics and Statistics* 101(3),
522-530.
[doi:10.1162/rest_a_00778](https://doi.org/10.1162/rest_a_00778)

MacKinnon, J. G., Nielsen, M. Ø. and Webb, M. D. (2023). Cluster-Robust
Inference: A Guide to Empirical Practice. *Journal of Econometrics*
232(2), 272-299.
[doi:10.1016/j.jeconom.2022.04.001](https://doi.org/10.1016/j.jeconom.2022.04.001)

Webb, M. D. (2023). Reworking Wild Bootstrap-Based Inference for
Clustered Errors. *Canadian Journal of Economics* 56(3), 839-858.
[doi:10.1111/caje.12661](https://doi.org/10.1111/caje.12661)

## Examples

``` r
lp_options(
  deterministic = "trend",
  sample = "fixed"
)
#> <lp options>
#>   deterministic: trend
#>   sample:        fixed
#>   nw_lag:        horizon h
#>   cluster:       unit

lp(
  interest_rules_var_data,
  outcome = GDP_gap,
  shock = FF,
  lags = 4,
  horizons = 12,
  options = lp_options(
    deterministic = "trend",
    sample = "fixed"
  )
)
#> Local projections: 1 outcome x 1 shock, horizons 0-12
#> Identification: observed shock FF
#> Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
#> Sample: fixed across horizons | Deterministic terms: trend
#> Observations: 177
#> Equation: not shown, since the sample is fixed across horizons (see model.frame())
#> Use summary(), tidy() or autoplot() to inspect the results.

# Smooth local projection with a line as the limit and a fixed lambda
lp(
  interest_rules_var_data,
  outcome = GDP_gap,
  shock = FF,
  lags = 4,
  horizons = 12,
  identify = recursive(order = c(GDP_gap, Infl, FF)),
  estimator = "smooth",
  options = lp_options(
    smooth_order = 2,
    smooth_lambda = 0.05
  )
)
#> Local projections: 1 outcome x 1 shock, horizons 0-12
#> Identification: recursive (contemporaneous controls), GDP_gap -> Infl -> FF; shock: FF
#> Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
#> Estimator: smooth local projections, order 2 | lambda 0.05 (fixed)
#> Bands and standard errors: ordinary local projections
#> Observations: 189 (h = 0) to 177 (h = 12)
#> Equation: not shown, since the responses are smoothed across horizons (see model.frame())
#> Use summary(), tidy() or autoplot() to inspect the results.
```

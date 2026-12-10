
<!-- README.md is generated from README.Rmd. Please edit that file -->

# lpirfs <a href="https://journal.r-project.org/articles/RJ-2019-052/"><img src="man/figures/lpirfs_logo.png" align="right" height="180" alt="lpirfs logo" /></a>

<!-- badges: start -->

[![CRAN
Version](https://www.r-pkg.org/badges/version/lpirfs)](https://CRAN.R-project.org/package=lpirfs)
[![R-CMD-check](https://github.com/AdaemmerP/lpirfs/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/AdaemmerP/lpirfs/actions/workflows/R-CMD-check.yaml)
[![Coverage
Status](https://codecov.io/gh/adaemmerp/lpirfs/graph/badge.svg)](https://app.codecov.io/github/adaemmerp/lpirfs?branch=master)
[![Total
Downloads](https://cranlogs.r-pkg.org/badges/grand-total/lpirfs?color=orange)](https://CRAN.R-project.org/package=lpirfs)
<!-- badges: end -->

> **lpirfs 1.0 replaces `lp_lin()`, `lp_nl()` and the other estimation
> functions with one function, `lp()`.** Calling an old function stops
> with an error that shows the corresponding `lp()` call. The [migration
> guide](https://adaemmerp.github.io/lpirfs/articles/migration.html)
> shows each old model written with `lp()`. To keep using the old
> functions, install lpirfs 0.2.6 with `pak::pak("lpirfs@0.2.6")`.

lpirfs estimates impulse responses by local projections (Jordà 2005).
One function, `lp()`, covers

- time series and panel data with fixed effects,
- observed shocks, recursive identification and instrumental variables,
- responses that differ between two states,

with standard errors from the recent literature on local projections:
heteroskedasticity-robust standard errors for lag-augmented local
projections (Montiel Olea and Plagborg-Møller 2021), Newey-West,
clustered and Driscoll-Kraay standard errors. The results work with
`tidy()`, `glance()` and `autoplot()`.

## Installation

Install the released version from CRAN:

``` r
install.packages("lpirfs")
```

or the development version from GitHub:

``` r
# install.packages("pak")
pak::pak("AdaemmerP/lpirfs")
```

The development version compiles C++ code and needs the compilers for R
packages (Rtools on Windows, the Xcode Command Line Tools on macOS).

## Example

The responses of the output gap, inflation and the federal funds rate to
the three shocks of a recursive ordering, with the data of Jordà (2005):

``` r
library(lpirfs)

fit <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  lags = 4,
  horizons = 12,
  identify = recursive()
)
fit
#> Local projections: 3 outcomes x 3 shocks, horizons 0-12
#> Identification: recursive (contemporaneous controls), GDP_gap -> Infl -> FF
#> Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
#> Observations: 189 (h = 0) to 177 (h = 12)
#> Use summary(), tidy() or autoplot() to inspect the results.
```

``` r
autoplot(fit)
```

<img src="man/figures/README-plot-1.png" alt="Impulse responses of the output gap, inflation and the federal funds rate to the three shocks of a recursive ordering, with 68% and 90% bands." width="100%" style="display: block; margin: auto;" />

`tidy(fit)` returns the responses as a data frame, `summary(fit)` prints
them with their standard errors.

## Learn more

- [Get
  started](https://adaemmerp.github.io/lpirfs/articles/lpirfs.html):
  `lp()` in ten minutes.
- [Migrating to lpirfs
  1.0](https://adaemmerp.github.io/lpirfs/articles/migration.html): each
  function of lpirfs 0.2.6 written with `lp()`.
- [Methods](https://adaemmerp.github.io/lpirfs/articles/methods.html):
  identification, lags, standard errors, states and panels.
- [Replications](https://adaemmerp.github.io/lpirfs/articles/replications.html):
  Jordà (2005) and Ramey and Zubairy (2018).

## Citation

Please cite the paper by [Adämmer
(2019)](https://journal.r-project.org/articles/RJ-2019-052/) when using
the package; `citation("lpirfs")` gives the reference.

## Acknowledgements

I am thankful to Òscar
[Jordà](https://sites.google.com/site/oscarjorda/) for encouraging
comments and helpful suggestions. I am also indebted to Sarah
[Zubairy](https://sites.google.com/site/sarahzubairy/) for providing the
Matlab code before the publication of their
[paper](https://doi.org/10.1086/696277).

I greatly benefitted from the helpful remarks by Jon
[Danielsson](https://www.systemicrisk.ac.uk/people/jon-danielsson) and
the profound *R*, *Rcpp* and *GitHub* knowledge of Philipp
[Wittenberg](https://github.com/wittenberg) and Detlef (overflow)
[Steuer](https://github.com/dsteuer). Last but not least, I am grateful
to Philipp Dybowski without whom I would have never started this
project.

All remaining errors are obviously mine.

## References

Jordà, Ò. (2005). Estimation and Inference of Impulse Responses by Local
Projections. *American Economic Review* 95(1), 161-182.

Montiel Olea, J. L. and Plagborg-Møller, M. (2021). Local Projection
Inference Is Simpler and More Robust Than You Think. *Econometrica*
89(4), 1789-1823.

Ramey, V. A. and Zubairy, S. (2018). Government Spending Multipliers in
Good Times and in Bad: Evidence from US Historical Data. *Journal of
Political Economy* 126(2), 850-901.

## Author

Philipp Adämmer

## License

GPL (\>= 2)


<!-- README.md is generated from README.Rmd. Please edit that file -->

# lpirfs <a href="https://journal.r-project.org/articles/RJ-2019-052/"><img src="man/figures/logo.png" align="right" height="139" alt="lpirfs logo: an impulse response with bands in a hexagon" /></a>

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
- difference-in-differences with local projections for staggered
  treatments (Dube, Girardi, Jordà and Taylor 2025),

with inference from the recent literature on local projections:

- heteroskedasticity-robust standard errors for lag-augmented local
  projections (Montiel Olea and Plagborg-Møller 2021), Newey-West,
  clustered and Driscoll-Kraay standard errors,
- the joint covariance of the responses across horizons (`vcov()`) and
  simultaneous sup-t bands (Montiel Olea and Plagborg-Møller 2019),
- significance bands (Inoue, Jordà and Kuersteiner 2026),
- the bias correction of Herbst and Johannsen (2024) and bootstrap bands
  from a recursive VAR bootstrap, as recommended by Montiel Olea,
  Plagborg-Møller, Qian and Wolf (2026),
- smooth local projections for point estimates (Barnichon and Brownlees
  2019).

Each of these methods is checked against the authors’ code or published
results. The results work with `tidy()`, `glance()` and `autoplot()`.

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
  identification, lags, standard errors, states, panels, bands across
  horizons, the bias correction, the bootstrap and smooth local
  projections.
- [Replications](https://adaemmerp.github.io/lpirfs/articles/replications.html):
  classic applications and the comparisons of the new methods with the
  authors’ code.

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

Barnichon, R. and Brownlees, C. (2019). Impulse Response Estimation by
Smooth Local Projections. *Review of Economics and Statistics* 101(3),
522-530.

Dube, A., Girardi, D., Jordà, Ò. and Taylor, A. M. (2025). A Local
Projections Approach to Difference-in-Differences. *Journal of Applied
Econometrics* 40(7), 741-758.

Herbst, E. P. and Johannsen, B. K. (2024). Bias in Local Projections.
*Journal of Econometrics* 240(1), 105655.

Inoue, A., Jordà, Ò. and Kuersteiner, G. M. (2026). Inference for Local
Projections. *Econometrics Journal* 29(1), 2-26.

Jordà, Ò. (2005). Estimation and Inference of Impulse Responses by Local
Projections. *American Economic Review* 95(1), 161-182.

Montiel Olea, J. L. and Plagborg-Møller, M. (2019). Simultaneous
Confidence Bands: Theory, Implementation, and an Application to SVARs.
*Journal of Applied Econometrics* 34(1), 1-17.

Montiel Olea, J. L. and Plagborg-Møller, M. (2021). Local Projection
Inference Is Simpler and More Robust Than You Think. *Econometrica*
89(4), 1789-1823.

Montiel Olea, J. L., Plagborg-Møller, M., Qian, E. and Wolf, C. K.
(2026). Local Projections or Vector Autoregressions? A Primer for
Macroeconomists. *NBER Macroeconomics Annual* 40, 111-152.

## Author

Philipp Adämmer

## License

GPL (\>= 2)


<!-- README.md is generated from README.Rmd. Please edit that file -->

# lpirfs <a href="https://journal.r-project.org/articles/RJ-2019-052/"><img src="man/figures/logo.png" align="right" height="139" alt="lpirfs logo: an impulse response with bands in a hexagon" /></a>

<!-- badges: start -->

[![Documentation](https://img.shields.io/badge/docs-website-blue.svg)](https://adaemmerp.github.io/lpirfs/)
[![CRAN
Version](https://www.r-pkg.org/badges/version/lpirfs)](https://CRAN.R-project.org/package=lpirfs)
[![R-CMD-check](https://github.com/AdaemmerP/lpirfs/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/AdaemmerP/lpirfs/actions/workflows/R-CMD-check.yaml)
[![Coverage
Status](https://codecov.io/gh/adaemmerp/lpirfs/graph/badge.svg)](https://app.codecov.io/github/adaemmerp/lpirfs?branch=master)
[![Total
Downloads](https://cranlogs.r-pkg.org/badges/grand-total/lpirfs?color=orange)](https://CRAN.R-project.org/package=lpirfs)
[![Downloads](https://cranlogs.r-pkg.org/badges/lpirfs)](https://CRAN.R-project.org/package=lpirfs)
<!-- badges: end -->

> **lpirfs 1.0 is not yet on CRAN.** It replaces `lp_lin()`, `lp_nl()`
> and the other estimation functions with one function, `lp()`. The new
> lean design makes lpirfs [vastly
> faster](https://adaemmerp.github.io/lpirfs/articles/performance.html),
> although most of it is still written in R. Calling an old function
> stops with an error that shows the corresponding `lp()` call. The
> [migration
> guide](https://adaemmerp.github.io/lpirfs/articles/migration.html)
> writes each old model with `lp()`.

lpirfs estimates impulse responses by local projections ([Jordà
2005](#ref-jorda2005)). One function, `lp()`, covers

- time series and panels with fixed effects,
- observed shocks, recursive identification and instrumental variables,
- responses that differ between two states, or between positive and
  negative shocks ([Gonçalves et al. 2021](#ref-goncalves2021)),
- difference in differences for staggered treatments ([Dube et al.
  2025](#ref-dube2025)),

with inference from the recent literature:

- robust standard errors for local projections with lag augmentation
  ([Montiel Olea and Plagborg-Møller 2021](#ref-montielolea2021)),
  Newey-West, clustered and Driscoll-Kraay standard errors, and the wild
  cluster bootstrap for panels,
- the covariance of the responses across horizons (`vcov()`), sup-t
  bands ([Montiel Olea and Plagborg-Møller 2019](#ref-montielolea2019))
  and significance bands ([Inoue, Jordà, and Kuersteiner
  2026](#ref-inoue2026)),
- the bias correction of Herbst and Johannsen ([2024](#ref-herbst2024))
  and bootstrap bands, as recommended by Montiel Olea et al.
  ([2026](#ref-montielolea2026)),
- smooth local projections ([Barnichon and Brownlees
  2019](#ref-barnichon2019)).

Each method is checked against the authors’ code, published results or
independent computations.

**Code you can check.** About 90% of the code is written in R. You can
read the specification, the regressions and the standard errors, run
them step by step and compare them with `lm()`. C++ is used only where R
would be a bottleneck, which is the case for the bootstraps, the
Newey-West sums and the HP filter. All models share the same steps, so a
new method becomes a new argument of `lp()`.

## Example

The responses of the output gap, inflation and the federal funds rate to
the shocks of a recursive ordering, with the data of Jordà
([2005](#ref-jorda2005)):

``` r
library(lpirfs)

fit <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  lags = 4,
  horizons = 12,
  identify = recursive()
)
```

``` r
autoplot(fit)
```

<img src="man/figures/README-plot-1.png" alt="Impulse responses of the output gap, inflation and the federal funds rate to the three shocks of a recursive ordering, with 68% and 90% bands." width="100%" style="display: block; margin: auto;" />

## Installation

lpirfs 1.0 is available from GitHub:

``` r
# install.packages("pak")
pak::pak("AdaemmerP/lpirfs")
```

This compiles C++ code and needs the compilers for R packages (Rtools on
Windows, the Xcode Command Line Tools on macOS). Binaries that need no
compilers come from R-universe:

``` r
install.packages(
  "lpirfs",
  repos = c("https://adaemmerp.r-universe.dev", "https://cloud.r-project.org")
)
```

The version on CRAN is lpirfs 0.2.6, with the old functions:

``` r
install.packages("lpirfs")
```

## Documentation

The documentation is at <https://adaemmerp.github.io/lpirfs/>:

- [Get
  started](https://adaemmerp.github.io/lpirfs/articles/lpirfs.html):
  `lp()` in ten minutes.
- [Migrating to lpirfs
  1.0](https://adaemmerp.github.io/lpirfs/articles/migration.html): the
  functions of 0.2.6 written with `lp()`.
- [Methods](https://adaemmerp.github.io/lpirfs/articles/methods.html):
  what `lp()` estimates and how it computes bands.
- [Replications](https://adaemmerp.github.io/lpirfs/articles/replications.html):
  published results reproduced with `lp()`.
- [Why lpirfs
  1.0?](https://adaemmerp.github.io/lpirfs/articles/why-lpirfs-1-0.html):
  what has changed in the literature, and [how the code is
  organized](https://adaemmerp.github.io/lpirfs/articles/why-lpirfs-1-0.html#how-the-code-is-organized).
- [Performance](https://adaemmerp.github.io/lpirfs/articles/performance.html):
  run times, and where they come from.
- [Parallel
  computing](https://adaemmerp.github.io/lpirfs/articles/parallel.html):
  many calls of `lp()` on several cores.

## Citation

If you use lpirfs, please cite [Adämmer
(2019)](https://journal.r-project.org/articles/RJ-2019-052/), *The R
Journal* 11(2), 421-438. The BibTeX entry is available with
`citation("lpirfs")`.

## References

<div id="refs" class="references csl-bib-body hanging-indent"
entry-spacing="0">

<div id="ref-barnichon2019" class="csl-entry">

Barnichon, R., and C. Brownlees. 2019. “Impulse Response Estimation by
Smooth Local Projections.” *Review of Economics and Statistics* 101 (3):
522–30. <https://doi.org/10.1162/rest_a_00778>.

</div>

<div id="ref-dube2025" class="csl-entry">

Dube, A., D. Girardi, Ò. Jordà, and A. M. Taylor. 2025. “A Local
Projections Approach to Difference-in-Differences.” *Journal of Applied
Econometrics* 40 (7): 741–58. <https://doi.org/10.1002/jae.70000>.

</div>

<div id="ref-goncalves2021" class="csl-entry">

Gonçalves, S., A. M. Herrera, L. Kilian, and E. Pesavento. 2021.
“Impulse Response Analysis for Structural Dynamic Models with Nonlinear
Regressors.” *Journal of Econometrics* 225 (1): 107–30.
<https://doi.org/10.1016/j.jeconom.2021.06.009>.

</div>

<div id="ref-herbst2024" class="csl-entry">

Herbst, E. P., and B. K. Johannsen. 2024. “Bias in Local Projections.”
*Journal of Econometrics* 240 (1): 105655.
<https://doi.org/10.1016/j.jeconom.2024.105655>.

</div>

<div id="ref-inoue2026" class="csl-entry">

Inoue, A., Ò. Jordà, and G. M. Kuersteiner. 2026. “Inference for Local
Projections.” *Econometrics Journal* 29 (1): 2–26.
<https://doi.org/10.1093/ectj/utaf004>.

</div>

<div id="ref-jorda2005" class="csl-entry">

Jordà, Ò. 2005. “Estimation and Inference of Impulse Responses by Local
Projections.” *American Economic Review* 95 (1): 161–82.
<https://doi.org/10.1257/0002828053828518>.

</div>

<div id="ref-montielolea2019" class="csl-entry">

Montiel Olea, J. L., and M. Plagborg-Møller. 2019. “Simultaneous
Confidence Bands: Theory, Implementation, and an Application to SVARs.”
*Journal of Applied Econometrics* 34 (1): 1–17.
<https://doi.org/10.1002/jae.2656>.

</div>

<div id="ref-montielolea2021" class="csl-entry">

———. 2021. “Local Projection Inference Is Simpler and More Robust Than
You Think.” *Econometrica* 89 (4): 1789–1823.
<https://doi.org/10.3982/ECTA18756>.

</div>

<div id="ref-montielolea2026" class="csl-entry">

Montiel Olea, J. L., M. Plagborg-Møller, E. Qian, and C. K. Wolf. 2026.
“Local Projections or Vector Autoregressions? A Primer for
Macroeconomists.” *NBER Macroeconomics Annual* 40: 111–52.
<https://doi.org/10.1086/738945>.

</div>

</div>

## Development

lpirfs has been developed and maintained since 2018. The ideas behind
version 1.0 took shape over several months: which methods the literature
now supports, which defaults follow from it, and how one function can
hold them all. Each part was checked against independent computations,
authors’ code or published results before the next one built on it.

The code was written with the help of Claude (Anthropic). The choice of
methods, the design and the responsibility for the results are mine.

## Author

Philipp Adämmer

## License

GPL (\>= 2)

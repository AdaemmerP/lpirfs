# lpirfs

lpirfs estimates impulse responses by local projections ([Jordà
2005](#ref-jorda2005)) for time series and panels. One function,
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md), covers
observed shocks, recursive identification, instrumental variables, and
difference in differences. For most models, it also prints the
regression behind a response, so that you can check the result with
[`lm()`](https://rdrr.io/r/stats/lm.html) or fixest.

> **Version 1.0 is not yet on CRAN.** Install it from GitHub, as shown
> [below](#installation). It replaces
> [`lp_lin()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
> [`lp_nl()`](https://adaemmerp.github.io/lpirfs/reference/lpirfs-defunct.md),
> and the other functions of 0.2.6 with
> [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md). The
> [migration
> guide](https://adaemmerp.github.io/lpirfs/articles/migration.html)
> shows how to rewrite each of them.

## Example

How do the output gap, inflation, and the federal funds rate respond to
each other’s shocks? With the data of Jordà ([2005](#ref-jorda2005)) and
a recursive ordering:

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
#> 
#> Equation for GDP_gap and FF, 1 of 9 (fixest syntax, see formula()):
#>   f(GDP_gap, 0:12) ~ FF + GDP_gap + Infl + l(GDP_gap, 1:4) + l(Infl, 1:4) +
#>     l(FF, 1:4)
#> 
#> Use summary(), tidy() or autoplot() to inspect the results.
```

The equation is the regression for one of the nine responses.
`f(GDP_gap, 0:12)` is the output gap 0 to 12 quarters ahead,
`l(FF, 1:4)` are four lags of the funds rate, and the coefficient of
`FF` is the response.

``` r

autoplot(fit)
```

![Impulse responses of the output gap, inflation, and the federal funds
rate to the three shocks of a recursive ordering, with 68% and 90%
bands.](reference/figures/README-plot-1.svg)

[`model.frame()`](https://rdrr.io/r/stats/model.frame.html) returns the
data of this regression at one horizon.
[`lm()`](https://rdrr.io/r/stats/lm.html) gives the same response after
four quarters:

``` r

d <- model.frame(
  fit,
  outcome = GDP_gap,
  shock = FF,
  h = 4
)
coef(lm(GDP_gap_h4 ~ ., data = d))["FF"]
#>         FF 
#> -0.4322042
coef(fit)["GDP_gap:FF:h4"]
#> GDP_gap:FF:h4 
#>    -0.4322042
```

## Design

**One function.** Identification, states, panels, and inference are
arguments of
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md), and they
combine. A new method becomes a new argument, so the package can grow
while the way to use it stays the same.

**Results you can check.** For most models,
[`formula()`](https://rdrr.io/r/stats/formula.html) returns the equation
of a response for fixest, and
[`model.frame()`](https://rdrr.io/r/stats/model.frame.html) its data for
[`lm()`](https://rdrr.io/r/stats/lm.html). [Check the
results](https://adaemmerp.github.io/lpirfs/articles/verify.html) shows
how, also for instruments and panels. About 90% of the code is written
in R, so you can read each step.

**Fast through a lean design.** lpirfs is fast, although most of it is
written in R. The regressors are built once for all horizons, one matrix
decomposition per horizon serves all shocks, and C++ takes over only
where R would be a bottleneck, as in the bootstrap. The example above
takes less than 10 milliseconds on a laptop.
[Performance](https://adaemmerp.github.io/lpirfs/articles/performance.html)
reports the run times.

**Methods with evidence.** The defaults follow the recent literature.
Each method is compared with the authors’ code, published results, or
independent computations, and the
[replications](https://adaemmerp.github.io/lpirfs/articles/replications.html)
show the comparisons.

## Methods

Models:

- time series, and panels with fixed effects
- observed shocks, recursive identification, and instrumental variables
- responses that depend on the state, or on the sign of the shock
  ([Gonçalves et al. 2021](#ref-goncalves2021))
- difference in differences for staggered treatments ([Dube et al.
  2025](#ref-dube2025))

Inference and estimators:

- robust standard errors for lag-augmented local projections ([Montiel
  Olea and Plagborg-Møller 2021](#ref-montielolea2021)), Newey-West,
  clustered, and Driscoll-Kraay standard errors
- bands for the whole response: sup-t bands ([Montiel Olea and
  Plagborg-Møller 2019](#ref-montielolea2019)) and significance bands
  ([Inoue, Jordà, and Kuersteiner 2026](#ref-inoue2026))
- bias correction ([Herbst and Johannsen 2024](#ref-herbst2024)) with
  bootstrap bands, as recommended by Montiel Olea et al.
  ([2026](#ref-montielolea2026)), and the wild cluster bootstrap for
  panels ([Cameron, Gelbach, and Miller 2008](#ref-cameron2008))
- smooth local projections ([Barnichon and Brownlees
  2019](#ref-barnichon2019))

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

The version on CRAN is still lpirfs 0.2.6, with the old functions:

``` r

install.packages("lpirfs")
```

## Documentation

The documentation is at <https://adaemmerp.github.io/lpirfs/>:

- [Get
  started](https://adaemmerp.github.io/lpirfs/articles/lpirfs.html):
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) in ten
  minutes.
- [Design](https://adaemmerp.github.io/lpirfs/articles/design.html): the
  choices behind
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md), and [how
  the code is
  organized](https://adaemmerp.github.io/lpirfs/articles/design.html#how-the-code-is-organized).
- [Check the
  results](https://adaemmerp.github.io/lpirfs/articles/verify.html): the
  regressions of
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) with
  [`lm()`](https://rdrr.io/r/stats/lm.html) and fixest.
- [Migrating to lpirfs
  1.0](https://adaemmerp.github.io/lpirfs/articles/migration.html): the
  functions of 0.2.6 written with
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).
- [Methods](https://adaemmerp.github.io/lpirfs/articles/methods.html):
  what [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md)
  estimates and how it computes bands.
- [Replications](https://adaemmerp.github.io/lpirfs/articles/replications.html):
  published results reproduced with
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).
- [Performance](https://adaemmerp.github.io/lpirfs/articles/performance.html):
  run times, and where they come from.
- [Parallel
  computing](https://adaemmerp.github.io/lpirfs/articles/parallel.html):
  many calls of
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) on
  several cores.

## Citation

If you use lpirfs, please cite [Adämmer
(2019)](https://journal.r-project.org/articles/RJ-2019-052/), *The R
Journal* 11(2), 421-438. The BibTeX entry is available with
`citation("lpirfs")`.

## References

Barnichon, R., and C. Brownlees. 2019. “Impulse Response Estimation by
Smooth Local Projections.” *Review of Economics and Statistics* 101 (3):
522–30. <https://doi.org/10.1162/rest_a_00778>.

Cameron, A. C., J. B. Gelbach, and D. L. Miller. 2008. “Bootstrap-Based
Improvements for Inference with Clustered Errors.” *Review of Economics
and Statistics* 90 (3): 414–27. <https://doi.org/10.1162/rest.90.3.414>.

Dube, A., D. Girardi, Ò. Jordà, and A. M. Taylor. 2025. “A Local
Projections Approach to Difference-in-Differences.” *Journal of Applied
Econometrics* 40 (7): 741–58. <https://doi.org/10.1002/jae.70000>.

Gonçalves, S., A. M. Herrera, L. Kilian, and E. Pesavento. 2021.
“Impulse Response Analysis for Structural Dynamic Models with Nonlinear
Regressors.” *Journal of Econometrics* 225 (1): 107–30.
<https://doi.org/10.1016/j.jeconom.2021.06.009>.

Herbst, E. P., and B. K. Johannsen. 2024. “Bias in Local Projections.”
*Journal of Econometrics* 240 (1): 105655.
<https://doi.org/10.1016/j.jeconom.2024.105655>.

Inoue, A., Ò. Jordà, and G. M. Kuersteiner. 2026. “Inference for Local
Projections.” *Econometrics Journal* 29 (1): 2–26.
<https://doi.org/10.1093/ectj/utaf004>.

Jordà, Ò. 2005. “Estimation and Inference of Impulse Responses by Local
Projections.” *American Economic Review* 95 (1): 161–82.
<https://doi.org/10.1257/0002828053828518>.

Montiel Olea, J. L., and M. Plagborg-Møller. 2019. “Simultaneous
Confidence Bands: Theory, Implementation, and an Application to SVARs.”
*Journal of Applied Econometrics* 34 (1): 1–17.
<https://doi.org/10.1002/jae.2656>.

———. 2021. “Local Projection Inference Is Simpler and More Robust Than
You Think.” *Econometrica* 89 (4): 1789–1823.
<https://doi.org/10.3982/ECTA18756>.

Montiel Olea, J. L., M. Plagborg-Møller, E. Qian, and C. K. Wolf. 2026.
“Local Projections or Vector Autoregressions? A Primer for
Macroeconomists.” *NBER Macroeconomics Annual* 40: 111–52.
<https://doi.org/10.1086/738945>.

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

# Plot the impulse responses of lp()

[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws the responses with one panel per outcome (rows) and shock
(columns) and a band for each confidence level, the narrower bands
darker. With
[`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md), each
regime has its own colour, named by the `labels` of
[`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md): blue
for the regime of low values of the state variable, orange for high
values and grey for the difference. With
[`asymmetry()`](https://adaemmerp.github.io/lpirfs/reference/asymmetry.md),
the responses to positive and negative shocks are blue and orange, their
sum or difference grey. The colours carry no meaning such as good or bad
times and remain distinguishable with colour vision deficiencies (Okabe
and Ito 2008); they can be changed with
[`ggplot2::scale_colour_manual()`](https://ggplot2.tidyverse.org/reference/scale_manual.html)
as in the examples. The bands are pointwise or simultaneous (sup-t) and
analytic or from the bootstrap, as chosen in
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md); the
caption says which.
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws the same
figure.

## Arguments

- object, x:

  The result of
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).

- outcome, shock:

  \<[`tidy-select`](https://tidyselect.r-lib.org/reference/language.html)\>
  The outcomes and shocks to show; all if `NULL`. Useful for large
  systems.

- state:

  \<[`tidy-select`](https://tidyselect.r-lib.org/reference/language.html)\>
  For a model with
  [`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md),
  the regimes to show, by their `labels`, and `difference` if it was
  estimated; all if `NULL`.

- asymmetry:

  \<[`tidy-select`](https://tidyselect.r-lib.org/reference/language.html)\>
  For a model with
  [`asymmetry()`](https://adaemmerp.github.io/lpirfs/reference/asymmetry.md),
  the responses to show: `positive`, `negative` and `sum` or
  `difference` if it was estimated; all if `NULL`.

- significance:

  If `TRUE`, add dashed significance bands around zero for the largest
  level, as in Inoue, Jorda and Kuersteiner (2026, Figure 4); see the
  section in
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).

- ...:

  Not used.

## Value

A ggplot object, which can be changed further with ggplot2.
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws it and
returns it invisibly.

## References

Inoue, A., Jorda, O. and Kuersteiner, G. M. (2026). Inference for Local
Projections. *Econometrics Journal* 29(1), 2-26.
[doi:10.1093/ectj/utaf004](https://doi.org/10.1093/ectj/utaf004)

Okabe, M. and Ito, K. (2008). Color Universal Design (CUD): How to Make
Figures and Presentations That Are Friendly to Colorblind People.
<https://jfly.uni-koeln.de/color/>

## Examples

``` r
fit <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  lags = 4,
  horizons = 12,
  identify = recursive()
)
autoplot(fit)

autoplot(fit, outcome = c(GDP_gap, FF), shock = FF)


# Two regimes, after Ramey and Zubairy (2018)
fit <- lp(
  ag_data[-(1:6), ],
  outcome = c(Gov, GDP),
  shock = Gov_shock_mean,
  lags = 4,
  controls = GDP_MA,
  horizons = 20,
  state = state(
    GDP_MA - 0.8,
    transition = "logistic",
    gamma = 3,
    labels = c("recession", "expansion")
  )
)
autoplot(fit)

autoplot(fit, outcome = GDP, state = recession)


# Own colours for the regimes, for lines and bands
autoplot(fit) +
  ggplot2::scale_colour_manual(
    values = c(recession = "firebrick", expansion = "steelblue"),
    aesthetics = c("colour", "fill")
  )
#> Scale for colour is already present.
#> Adding another scale for colour, which will replace the existing scale.
```

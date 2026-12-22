# Tidy, glance and inspect the result of lp()

Methods for the result of
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).

## Arguments

- x, object:

  The result of
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).

- conf.level:

  Confidence levels of the bands. `NULL` uses the largest level of
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md)'s `level`
  in [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  [`confint()`](https://rdrr.io/r/stats/confint.html).

- parm:

  Names or positions of the responses, as in
  [`coef()`](https://rdrr.io/r/stats/coef.html); all if missing.

- level:

  Confidence level for
  [`confint()`](https://rdrr.io/r/stats/confint.html); `NULL` uses the
  largest level of
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md)'s
  `level`.

- significance:

  If `TRUE`, add the significance bands around zero for each level.

- row.names, optional:

  Not used.

- ...:

  Not used.

## Value

[`tidy()`](https://generics.r-lib.org/reference/tidy.html),
[`glance()`](https://generics.r-lib.org/reference/glance.html) and
[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) return
data frames, [`coef()`](https://rdrr.io/r/stats/coef.html) a named
vector, [`confint()`](https://rdrr.io/r/stats/confint.html) a matrix
with the lower and upper bounds,
[`vcov()`](https://rdrr.io/r/stats/vcov.html) a matrix with the names of
[`coef()`](https://rdrr.io/r/stats/coef.html) and
[`nobs()`](https://rdrr.io/r/stats/nobs.html) an integer vector named by
horizon.

## Details

- [`tidy()`](https://generics.r-lib.org/reference/tidy.html) returns one
  row per outcome, shock, state and horizon with the estimate, its
  standard error and the band for each confidence level. With
  [`asymmetry()`](https://adaemmerp.github.io/lpirfs/reference/asymmetry.md),
  the column `asymmetry` gives the response: `"positive"`, `"negative"`
  and `"sum"` or `"difference"`. With `significance = TRUE` it adds the
  significance band around zero, `sig.low` and `sig.high` (see the
  section in
  [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md)).

- [`glance()`](https://generics.r-lib.org/reference/glance.html) returns
  one row per regression with its diagnostics and the number of lags of
  each group (`lags.outcome`, `lags.shock`, `lags.controls`,
  `lags.contemporaneous`; see
  [`lag_lengths()`](https://adaemmerp.github.io/lpirfs/reference/lag_lengths.md)).
  With `estimator = "smooth"`, the column `lambda` gives the smoothing
  parameter of the response; `r.squared` and the other diagnostics are
  those of the ordinary regression at that horizon. With
  `estimator = "bias_corrected"`, the column `ols.estimate` gives the
  response before the correction. With `inference = "bootstrap"`, the
  column `boot.truth` gives the response of the bootstrap VAR, the true
  value in the bootstrap (`NA` with `recursive(method = "jorda")`, whose
  regressions serve all shocks).

- [`coef()`](https://rdrr.io/r/stats/coef.html) returns the estimated
  responses as a named vector,
  [`confint()`](https://rdrr.io/r/stats/confint.html) their bands for
  any level, [`vcov()`](https://rdrr.io/r/stats/vcov.html) their joint
  covariance across horizons, outcomes and shocks, and
  [`nobs()`](https://rdrr.io/r/stats/nobs.html) the number of
  observations per horizon.

- [`summary()`](https://rdrr.io/r/base/summary.html) prints the
  responses to each shock with standard errors. Like
  [`print()`](https://rdrr.io/r/base/print.html), it shows the equation
  of one response; see
  [formula()](https://adaemmerp.github.io/lpirfs/reference/lp_equation.md)
  for the others.

- `x$irf`, `x$diagnostics`, `x$coefficients`, `x$nobs` and
  `x$shock_matrix` give the same results as `tidy(x)`, `glance(x)`,
  `coef(x)` and `nobs(x)`, and the shock matrix of
  `recursive(method = "jorda")`.

The bands of [`tidy()`](https://generics.r-lib.org/reference/tidy.html)
and [`confint()`](https://rdrr.io/r/stats/confint.html) follow `bands`
of [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md):
pointwise or simultaneous (sup-t). For a level that
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) did not
compute, the sup-t critical values are computed again from the stored
influence functions. With `inference = "bootstrap"`, the bands of every
level come from the stored bootstrap t statistics.

## Examples

``` r
fit <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  shock = FF,
  lags = 4,
  horizons = 8,
  identify = recursive()
)
fit
#> Local projections: 3 outcomes x 1 shock, horizons 0-8
#> Identification: recursive (contemporaneous controls), GDP_gap -> Infl -> FF; shock: FF
#> Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
#> Observations: 189 (h = 0) to 181 (h = 8)
#> 
#> Equation for GDP_gap and FF, 1 of 3 (fixest syntax, see formula()):
#>   f(GDP_gap, 0:8) ~ FF + GDP_gap + Infl + l(GDP_gap, 1:4) + l(Infl, 1:4) +
#>     l(FF, 1:4)
#> 
#> Use summary(), tidy() or autoplot() to inspect the results.
tidy(fit)
#>    outcome shock state h    estimate  std.error     conf.low   conf.high
#> 1  GDP_gap    FF  <NA> 0  0.00000000 0.00000000  0.000000000  0.00000000
#> 2  GDP_gap    FF  <NA> 1  0.05483934 0.07194388 -0.063497815  0.17317649
#> 3  GDP_gap    FF  <NA> 2 -0.24162247 0.10481235 -0.414023439 -0.06922150
#> 4  GDP_gap    FF  <NA> 3 -0.32776408 0.13807572 -0.554878435 -0.10064972
#> 5  GDP_gap    FF  <NA> 4 -0.43220417 0.13541040 -0.654934461 -0.20947388
#> 6  GDP_gap    FF  <NA> 5 -0.57068770 0.14686087 -0.812252322 -0.32912307
#> 7  GDP_gap    FF  <NA> 6 -0.62161349 0.15023724 -0.868731755 -0.37449522
#> 8  GDP_gap    FF  <NA> 7 -0.64509863 0.16024436 -0.908677153 -0.38152011
#> 9  GDP_gap    FF  <NA> 8 -0.69232641 0.16553752 -0.964611403 -0.42004142
#> 10    Infl    FF  <NA> 0  0.00000000 0.00000000  0.000000000  0.00000000
#> 11    Infl    FF  <NA> 1  0.20575558 0.12386971  0.002008047  0.40950312
#> 12    Infl    FF  <NA> 2  0.09731358 0.16308424 -0.170936117  0.36556328
#> 13    Infl    FF  <NA> 3  0.07892004 0.15811032 -0.181148295  0.33898837
#> 14    Infl    FF  <NA> 4  0.06765979 0.19694639 -0.256288190  0.39160777
#> 15    Infl    FF  <NA> 5  0.17668513 0.23502848 -0.209902322  0.56327258
#> 16    Infl    FF  <NA> 6 -0.02165039 0.20046325 -0.351383101  0.30808232
#> 17    Infl    FF  <NA> 7 -0.17990277 0.15346954 -0.432337699  0.07253216
#> 18    Infl    FF  <NA> 8 -0.35670599 0.16976662 -0.635947229 -0.07746474
#> 19      FF    FF  <NA> 0  1.00000000 0.00000000  1.000000000  1.00000000
#> 20      FF    FF  <NA> 1  1.04641286 0.14653121  0.805390478  1.28743525
#> 21      FF    FF  <NA> 2  0.65940096 0.18854411  0.349273505  0.96952842
#> 22      FF    FF  <NA> 3  0.67146709 0.22237981  0.305684851  1.03724933
#> 23      FF    FF  <NA> 4  0.64562666 0.24332157  0.245398287  1.04585503
#> 24      FF    FF  <NA> 5  0.66735172 0.24765361  0.259997780  1.07470567
#> 25      FF    FF  <NA> 6  0.55694221 0.28569664  0.087013053  1.02687136
#> 26      FF    FF  <NA> 7  0.25383980 0.31387062 -0.262431423  0.77011102
#> 27      FF    FF  <NA> 8  0.14411350 0.26891411 -0.298210842  0.58643785
#>    conf.level
#> 1         0.9
#> 2         0.9
#> 3         0.9
#> 4         0.9
#> 5         0.9
#> 6         0.9
#> 7         0.9
#> 8         0.9
#> 9         0.9
#> 10        0.9
#> 11        0.9
#> 12        0.9
#> 13        0.9
#> 14        0.9
#> 15        0.9
#> 16        0.9
#> 17        0.9
#> 18        0.9
#> 19        0.9
#> 20        0.9
#> 21        0.9
#> 22        0.9
#> 23        0.9
#> 24        0.9
#> 25        0.9
#> 26        0.9
#> 27        0.9
tidy(fit, conf.level = c(0.68, 0.90))
#>    outcome shock state h    estimate  std.error     conf.low   conf.high
#> 1  GDP_gap    FF  <NA> 0  0.00000000 0.00000000  0.000000000  0.00000000
#> 2  GDP_gap    FF  <NA> 1  0.05483934 0.07194388 -0.016705822  0.12638449
#> 3  GDP_gap    FF  <NA> 2 -0.24162247 0.10481235 -0.345853934 -0.13739100
#> 4  GDP_gap    FF  <NA> 3 -0.32776408 0.13807572 -0.465074572 -0.19045359
#> 5  GDP_gap    FF  <NA> 4 -0.43220417 0.13541040 -0.566864111 -0.29754423
#> 6  GDP_gap    FF  <NA> 5 -0.57068770 0.14686087 -0.716734640 -0.42464075
#> 7  GDP_gap    FF  <NA> 6 -0.62161349 0.15023724 -0.771018095 -0.47220888
#> 8  GDP_gap    FF  <NA> 7 -0.64509863 0.16024436 -0.804454901 -0.48574236
#> 9  GDP_gap    FF  <NA> 8 -0.69232641 0.16553752 -0.856946504 -0.52770632
#> 10    Infl    FF  <NA> 0  0.00000000 0.00000000  0.000000000  0.00000000
#> 11    Infl    FF  <NA> 1  0.20575558 0.12386971  0.082572377  0.32893879
#> 12    Infl    FF  <NA> 2  0.09731358 0.16308424 -0.064866823  0.25949399
#> 13    Infl    FF  <NA> 3  0.07892004 0.15811032 -0.078314017  0.23615409
#> 14    Infl    FF  <NA> 4  0.06765979 0.19694639 -0.128195097  0.26351468
#> 15    Infl    FF  <NA> 5  0.17668513 0.23502848 -0.057040798  0.41041106
#> 16    Infl    FF  <NA> 6 -0.02165039 0.20046325 -0.221002654  0.17770187
#> 17    Infl    FF  <NA> 7 -0.17990277 0.15346954 -0.332521762 -0.02728377
#> 18    Infl    FF  <NA> 8 -0.35670599 0.16976662 -0.525531741 -0.18788023
#> 19      FF    FF  <NA> 0  1.00000000 0.00000000  1.000000000  1.00000000
#> 20      FF    FF  <NA> 1  1.04641286 0.14653121  0.900693751  1.19213198
#> 21      FF    FF  <NA> 2  0.65940096 0.18854411  0.471901789  0.84690014
#> 22      FF    FF  <NA> 3  0.67146709 0.22237981  0.450319734  0.89261445
#> 23      FF    FF  <NA> 4  0.64562666 0.24332157  0.403653602  0.88759971
#> 24      FF    FF  <NA> 5  0.66735172 0.24765361  0.421070636  0.91363281
#> 25      FF    FF  <NA> 6  0.55694221 0.28569664  0.272828931  0.84105548
#> 26      FF    FF  <NA> 7  0.25383980 0.31387062 -0.058291310  0.56597091
#> 27      FF    FF  <NA> 8  0.14411350 0.26891411 -0.123310251  0.41153726
#> 28 GDP_gap    FF  <NA> 0  0.00000000 0.00000000  0.000000000  0.00000000
#> 29 GDP_gap    FF  <NA> 1  0.05483934 0.07194388 -0.063497815  0.17317649
#> 30 GDP_gap    FF  <NA> 2 -0.24162247 0.10481235 -0.414023439 -0.06922150
#> 31 GDP_gap    FF  <NA> 3 -0.32776408 0.13807572 -0.554878435 -0.10064972
#> 32 GDP_gap    FF  <NA> 4 -0.43220417 0.13541040 -0.654934461 -0.20947388
#> 33 GDP_gap    FF  <NA> 5 -0.57068770 0.14686087 -0.812252322 -0.32912307
#> 34 GDP_gap    FF  <NA> 6 -0.62161349 0.15023724 -0.868731755 -0.37449522
#> 35 GDP_gap    FF  <NA> 7 -0.64509863 0.16024436 -0.908677153 -0.38152011
#> 36 GDP_gap    FF  <NA> 8 -0.69232641 0.16553752 -0.964611403 -0.42004142
#> 37    Infl    FF  <NA> 0  0.00000000 0.00000000  0.000000000  0.00000000
#> 38    Infl    FF  <NA> 1  0.20575558 0.12386971  0.002008047  0.40950312
#> 39    Infl    FF  <NA> 2  0.09731358 0.16308424 -0.170936117  0.36556328
#> 40    Infl    FF  <NA> 3  0.07892004 0.15811032 -0.181148295  0.33898837
#> 41    Infl    FF  <NA> 4  0.06765979 0.19694639 -0.256288190  0.39160777
#> 42    Infl    FF  <NA> 5  0.17668513 0.23502848 -0.209902322  0.56327258
#> 43    Infl    FF  <NA> 6 -0.02165039 0.20046325 -0.351383101  0.30808232
#> 44    Infl    FF  <NA> 7 -0.17990277 0.15346954 -0.432337699  0.07253216
#> 45    Infl    FF  <NA> 8 -0.35670599 0.16976662 -0.635947229 -0.07746474
#> 46      FF    FF  <NA> 0  1.00000000 0.00000000  1.000000000  1.00000000
#> 47      FF    FF  <NA> 1  1.04641286 0.14653121  0.805390478  1.28743525
#> 48      FF    FF  <NA> 2  0.65940096 0.18854411  0.349273505  0.96952842
#> 49      FF    FF  <NA> 3  0.67146709 0.22237981  0.305684851  1.03724933
#> 50      FF    FF  <NA> 4  0.64562666 0.24332157  0.245398287  1.04585503
#> 51      FF    FF  <NA> 5  0.66735172 0.24765361  0.259997780  1.07470567
#> 52      FF    FF  <NA> 6  0.55694221 0.28569664  0.087013053  1.02687136
#> 53      FF    FF  <NA> 7  0.25383980 0.31387062 -0.262431423  0.77011102
#> 54      FF    FF  <NA> 8  0.14411350 0.26891411 -0.298210842  0.58643785
#>    conf.level
#> 1        0.68
#> 2        0.68
#> 3        0.68
#> 4        0.68
#> 5        0.68
#> 6        0.68
#> 7        0.68
#> 8        0.68
#> 9        0.68
#> 10       0.68
#> 11       0.68
#> 12       0.68
#> 13       0.68
#> 14       0.68
#> 15       0.68
#> 16       0.68
#> 17       0.68
#> 18       0.68
#> 19       0.68
#> 20       0.68
#> 21       0.68
#> 22       0.68
#> 23       0.68
#> 24       0.68
#> 25       0.68
#> 26       0.68
#> 27       0.68
#> 28       0.90
#> 29       0.90
#> 30       0.90
#> 31       0.90
#> 32       0.90
#> 33       0.90
#> 34       0.90
#> 35       0.90
#> 36       0.90
#> 37       0.90
#> 38       0.90
#> 39       0.90
#> 40       0.90
#> 41       0.90
#> 42       0.90
#> 43       0.90
#> 44       0.90
#> 45       0.90
#> 46       0.90
#> 47       0.90
#> 48       0.90
#> 49       0.90
#> 50       0.90
#> 51       0.90
#> 52       0.90
#> 53       0.90
#> 54       0.90
glance(fit)
#>    outcome shock state h r.squared adj.r.squared first_stage_F nobs
#> 1  GDP_gap    FF  <NA> 0        NA            NA            NA  189
#> 2     Infl    FF  <NA> 0        NA            NA            NA  189
#> 3       FF    FF  <NA> 0        NA            NA            NA  189
#> 4  GDP_gap    FF  <NA> 1 0.9115631     0.9038505            NA  188
#> 5     Infl    FF  <NA> 1 0.8453191     0.8318295            NA  188
#> 6       FF    FF  <NA> 1 0.9370403     0.9315496            NA  188
#> 7  GDP_gap    FF  <NA> 2 0.7930540     0.7749009            NA  187
#> 8     Infl    FF  <NA> 2 0.7950050     0.7770230            NA  187
#> 9       FF    FF  <NA> 2 0.8516977     0.8386887            NA  187
#> 10 GDP_gap    FF  <NA> 3 0.6764973     0.6479530            NA  186
#> 11    Infl    FF  <NA> 3 0.7655147     0.7448248            NA  186
#> 12      FF    FF  <NA> 3 0.7785287     0.7589871            NA  186
#> 13 GDP_gap    FF  <NA> 4 0.5846070     0.5477378            NA  185
#> 14    Infl    FF  <NA> 4 0.7412164     0.7182475            NA  185
#> 15      FF    FF  <NA> 4 0.6878104     0.6601013            NA  185
#> 16 GDP_gap    FF  <NA> 5 0.5123661     0.4688274            NA  184
#> 17    Infl    FF  <NA> 5 0.6775621     0.6487730            NA  184
#> 18      FF    FF  <NA> 5 0.6152421     0.5808888            NA  184
#> 19 GDP_gap    FF  <NA> 6 0.4745923     0.4274000            NA  183
#> 20    Infl    FF  <NA> 6 0.6583808     0.6276964            NA  183
#> 21      FF    FF  <NA> 6 0.5374495     0.4959031            NA  183
#> 22 GDP_gap    FF  <NA> 7 0.4483138     0.3984626            NA  182
#> 23    Infl    FF  <NA> 7 0.6536628     0.6223673            NA  182
#> 24      FF    FF  <NA> 7 0.4642597     0.4158494            NA  182
#> 25 GDP_gap    FF  <NA> 8 0.4289465     0.3770325            NA  181
#> 26    Infl    FF  <NA> 8 0.6502041     0.6184045            NA  181
#> 27      FF    FF  <NA> 8 0.4418459     0.3911047            NA  181
#>    lags.outcome lags.shock lags.controls lags.contemporaneous
#> 1             4          4             4                    4
#> 2             4          4             4                    4
#> 3             4          4             4                    4
#> 4             4          4             4                    4
#> 5             4          4             4                    4
#> 6             4          4             4                    4
#> 7             4          4             4                    4
#> 8             4          4             4                    4
#> 9             4          4             4                    4
#> 10            4          4             4                    4
#> 11            4          4             4                    4
#> 12            4          4             4                    4
#> 13            4          4             4                    4
#> 14            4          4             4                    4
#> 15            4          4             4                    4
#> 16            4          4             4                    4
#> 17            4          4             4                    4
#> 18            4          4             4                    4
#> 19            4          4             4                    4
#> 20            4          4             4                    4
#> 21            4          4             4                    4
#> 22            4          4             4                    4
#> 23            4          4             4                    4
#> 24            4          4             4                    4
#> 25            4          4             4                    4
#> 26            4          4             4                    4
#> 27            4          4             4                    4
head(coef(fit))
#> GDP_gap:FF:h0 GDP_gap:FF:h1 GDP_gap:FF:h2 GDP_gap:FF:h3 GDP_gap:FF:h4 
#>    0.00000000    0.05483934   -0.24162247   -0.32776408   -0.43220417 
#> GDP_gap:FF:h5 
#>   -0.57068770 
head(confint(fit, level = 0.95))
#>                     2.5 %      97.5 %
#> GDP_gap:FF:h0  0.00000000  0.00000000
#> GDP_gap:FF:h1 -0.08616808  0.19584675
#> GDP_gap:FF:h2 -0.44705089 -0.03619404
#> GDP_gap:FF:h3 -0.59838753 -0.05714063
#> GDP_gap:FF:h4 -0.69760368 -0.16680466
#> GDP_gap:FF:h5 -0.85852970 -0.28284569
vcov(fit)[1:3, 1:3]
#>               GDP_gap:FF:h0 GDP_gap:FF:h1 GDP_gap:FF:h2
#> GDP_gap:FF:h0             0   0.000000000   0.000000000
#> GDP_gap:FF:h1             0   0.005175922   0.005716719
#> GDP_gap:FF:h2             0   0.005716719   0.010985628
tidy(fit, significance = TRUE)
#>    outcome shock state h    estimate  std.error     conf.low   conf.high
#> 1  GDP_gap    FF  <NA> 0  0.00000000 0.00000000  0.000000000  0.00000000
#> 2  GDP_gap    FF  <NA> 1  0.05483934 0.07194388 -0.063497815  0.17317649
#> 3  GDP_gap    FF  <NA> 2 -0.24162247 0.10481235 -0.414023439 -0.06922150
#> 4  GDP_gap    FF  <NA> 3 -0.32776408 0.13807572 -0.554878435 -0.10064972
#> 5  GDP_gap    FF  <NA> 4 -0.43220417 0.13541040 -0.654934461 -0.20947388
#> 6  GDP_gap    FF  <NA> 5 -0.57068770 0.14686087 -0.812252322 -0.32912307
#> 7  GDP_gap    FF  <NA> 6 -0.62161349 0.15023724 -0.868731755 -0.37449522
#> 8  GDP_gap    FF  <NA> 7 -0.64509863 0.16024436 -0.908677153 -0.38152011
#> 9  GDP_gap    FF  <NA> 8 -0.69232641 0.16553752 -0.964611403 -0.42004142
#> 10    Infl    FF  <NA> 0  0.00000000 0.00000000  0.000000000  0.00000000
#> 11    Infl    FF  <NA> 1  0.20575558 0.12386971  0.002008047  0.40950312
#> 12    Infl    FF  <NA> 2  0.09731358 0.16308424 -0.170936117  0.36556328
#> 13    Infl    FF  <NA> 3  0.07892004 0.15811032 -0.181148295  0.33898837
#> 14    Infl    FF  <NA> 4  0.06765979 0.19694639 -0.256288190  0.39160777
#> 15    Infl    FF  <NA> 5  0.17668513 0.23502848 -0.209902322  0.56327258
#> 16    Infl    FF  <NA> 6 -0.02165039 0.20046325 -0.351383101  0.30808232
#> 17    Infl    FF  <NA> 7 -0.17990277 0.15346954 -0.432337699  0.07253216
#> 18    Infl    FF  <NA> 8 -0.35670599 0.16976662 -0.635947229 -0.07746474
#> 19      FF    FF  <NA> 0  1.00000000 0.00000000  1.000000000  1.00000000
#> 20      FF    FF  <NA> 1  1.04641286 0.14653121  0.805390478  1.28743525
#> 21      FF    FF  <NA> 2  0.65940096 0.18854411  0.349273505  0.96952842
#> 22      FF    FF  <NA> 3  0.67146709 0.22237981  0.305684851  1.03724933
#> 23      FF    FF  <NA> 4  0.64562666 0.24332157  0.245398287  1.04585503
#> 24      FF    FF  <NA> 5  0.66735172 0.24765361  0.259997780  1.07470567
#> 25      FF    FF  <NA> 6  0.55694221 0.28569664  0.087013053  1.02687136
#> 26      FF    FF  <NA> 7  0.25383980 0.31387062 -0.262431423  0.77011102
#> 27      FF    FF  <NA> 8  0.14411350 0.26891411 -0.298210842  0.58643785
#>    conf.level    sig.low  sig.high
#> 1         0.9  0.0000000 0.0000000
#> 2         0.9 -0.1300270 0.1300270
#> 3         0.9 -0.3860289 0.3860289
#> 4         0.9 -0.4249519 0.4249519
#> 5         0.9 -0.5143336 0.5143336
#> 6         0.9 -0.6678029 0.6678029
#> 7         0.9 -0.6499648 0.6499648
#> 8         0.9 -0.6705175 0.6705175
#> 9         0.9 -0.6603259 0.6603259
#> 10        0.9  0.0000000 0.0000000
#> 11        0.9 -0.3526384 0.3526384
#> 12        0.9 -0.4761077 0.4761077
#> 13        0.9 -0.2776088 0.2776088
#> 14        0.9 -0.3547223 0.3547223
#> 15        0.9 -0.5198217 0.5198217
#> 16        0.9 -0.4956550 0.4956550
#> 17        0.9 -0.4051620 0.4051620
#> 18        0.9 -0.5310496 0.5310496
#> 19        0.9  0.0000000 0.0000000
#> 20        0.9 -0.8259361 0.8259361
#> 21        0.9 -0.4795155 0.4795155
#> 22        0.9 -0.5708928 0.5708928
#> 23        0.9 -0.5335455 0.5335455
#> 24        0.9 -0.6380893 0.6380893
#> 25        0.9 -0.6747571 0.6747571
#> 26        0.9 -0.6347043 0.6347043
#> 27        0.9 -0.6093794 0.6093794
nobs(fit)
#>  h0  h1  h2  h3  h4  h5  h6  h7  h8 
#> 189 188 187 186 185 184 183 182 181 
summary(fit)
#> Local projections: 3 outcomes x 1 shock, horizons 0-8
#> Identification: recursive (contemporaneous controls), GDP_gap -> Infl -> FF; shock: FF
#> Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
#> Observations: 189 (h = 0) to 181 (h = 8)
#> 
#> Equation for GDP_gap and FF, 1 of 3 (fixest syntax, see formula()):
#>   f(GDP_gap, 0:8) ~ FF + GDP_gap + Infl + l(GDP_gap, 1:4) + l(Infl, 1:4) +
#>     l(FF, 1:4)
#> 
#> Responses to a shock in FF (standard errors):
#>              GDP_gap           Infl            FF
#> h = 0  0.000 (0.000)  0.000 (0.000) 1.000 (0.000)
#> h = 1  0.055 (0.072)  0.206 (0.124) 1.046 (0.147)
#> h = 2 -0.242 (0.105)  0.097 (0.163) 0.659 (0.189)
#> h = 3 -0.328 (0.138)  0.079 (0.158) 0.671 (0.222)
#> h = 4 -0.432 (0.135)  0.068 (0.197) 0.646 (0.243)
#> h = 5 -0.571 (0.147)  0.177 (0.235) 0.667 (0.248)
#> h = 6 -0.622 (0.150) -0.022 (0.200) 0.557 (0.286)
#> h = 7 -0.645 (0.160) -0.180 (0.153) 0.254 (0.314)
#> h = 8 -0.692 (0.166) -0.357 (0.170) 0.144 (0.269)
#> 
#> Diagnostics across horizons:
#>  outcome shock      nobs   r.squared
#>  GDP_gap    FF 181 - 189 0.43 - 0.91
#>     Infl    FF 181 - 189 0.65 - 0.85
#>       FF    FF 181 - 189 0.44 - 0.94
```

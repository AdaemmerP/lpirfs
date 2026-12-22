# Panel structure

Declares the unit and time variables and the fixed effects for panel
local projections. Use it in the `panel` argument of
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).

## Usage

``` r
panel(id, time, fe = c("individual", "time", "twoways", "none"))
```

## Arguments

- id:

  \<[`tidy-select`](https://tidyselect.r-lib.org/reference/language.html)\>
  The column that identifies the units.

- time:

  \<[`tidy-select`](https://tidyselect.r-lib.org/reference/language.html)\>
  The column that identifies the periods: whole numbers (such as years),
  other numbers in regular steps, or dates. Each unit needs a row for
  every period between its first and last.

- fe:

  The fixed effects: `"individual"` (default, one per unit), `"time"`
  (one per period), `"twoways"` (both) or `"none"`.

## Value

An object describing the panel, for
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).

## Details

The fixed effects are partialed out with
[`fixest::demean()`](https://lrberge.github.io/fixest/reference/demean.html),
which uses several threads by default;
[`fixest::setFixest_nthreads()`](https://lrberge.github.io/fixest/reference/setFixest_nthreads.html)
sets their number.

fixest also has a function `panel()`. If fixest is attached after
lpirfs, its `panel()` masks this one; write `lpirfs::panel()` then.

## Examples

``` r
panel(id, year)
#> <panel>
#>   id:            id
#>   time:          year
#>   fixed_effects: individual
panel(id, year, fe = "twoways")
#> <panel>
#>   id:            id
#>   time:          year
#>   fixed_effects: twoways

lp(
  sim_panel,
  outcome = y,
  shock = x,
  lags = 2,
  panel = panel(id, year, fe = "twoways")
)
#> Local projections: 1 outcome x 1 shock, horizons 0-20
#> Identification: observed shock x
#> Panel: 20 units, 1961 to 2020 | Fixed effects: unit and time
#> Lags: 2 | Standard errors: cluster (id) | Bands: 68%, 90%
#> Observations: 1160 (h = 0) to 760 (h = 20)
#> 
#> Equation for y and x (fixest syntax, see formula()):
#>   f(y, 0:20) ~ x + l(y, 1:2) + l(x, 1:2) | id + year
#> 
#> Use summary(), tidy() or autoplot() to inspect the results.
```

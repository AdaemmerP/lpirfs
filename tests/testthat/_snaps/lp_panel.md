# lp() explains problems with panel data

    Code
      lp(d, outcome = y, shock = fixed, lags = 1, panel = panel(id, year))
    Condition
      Error in `lp()`:
      ! The shock `fixed` does not change over time within units.
      x With `fe = "individual"` it is collinear with the unit fixed effects.
      i Use a shock that varies over time, or `fe = "time"`.
    Code
      lp(no_1990, outcome = y, shock = x, lags = 1, panel = panel(id, year))
    Condition
      Error in `lp()`:
      ! The periods of each unit must be consecutive.
      x No unit has a row for the period after 1989.
      i Add rows with missing values for the missing periods, or count the periods in a column of whole numbers.
    Code
      lp(dates, outcome = y, shock = x, lags = 1, panel = panel(id, date))
    Condition
      Error in `lp()`:
      ! The periods of each unit must be consecutive.
      x No unit has a row for the period after 1989-01-01.
      i Add rows with missing values for the missing periods, or count the periods in a column of whole numbers.
    Code
      lp(odd, outcome = y, shock = x, lags = 1, panel = panel(id, t))
    Condition
      Error in `lp()`:
      ! The time variable must have a regular frequency.
      x The steps between its values are not whole multiples of one period.
      i Use a column of whole numbers that count the periods.
    Code
      lp(sim_panel[sim_panel$year <= 1964, ], outcome = y, shock = x, lags = 2,
      horizons = 1, panel = panel(id, year))
    Condition
      Error in `lp()`:
      ! Too few complete observations at horizon 1.
      x The regression for `y` has 0 observations for 5 regressors.
      i 20 rows alone in their fixed-effect group were left out; they do not identify the coefficients.
      i Reduce `horizons` or `lags`, or check the data for missing values.

# lp() names the package whose panel() masks lpirfs::panel()

    Code
      lp(sim_panel, outcome = y, shock = x, lags = 1, panel = panel(id, year))
    Condition
      Error in `lp()`:
      ! `panel()` in `panel` is not `lpirfs::panel()`.
      i `fixest::panel()` masks it.
      i Write `panel = lpirfs::panel(id, time)`.

# regressors absorbed by the fixed effects are dropped

    Code
      fit <- lp(d, outcome = y, shock = x, lags = 1, contemporaneous = trend,
        horizons = 0, panel = panel(id, year, fe = "twoways"))
    Condition
      Warning:
      Dropped 2 regressors absorbed by the fixed effects: `trend_l1` and `trend`.
      i They do not vary within the fixed-effect groups.

# a negative two-way clustered variance gives NA with a warning

    Code
      fit <- run(x, "twoway")
    Condition
      Warning:
      The two-way clustered variance of 1 response (horizon 3) is negative.
      x The standard error is `NA`.
      i The estimator subtracts one variance from the sum of two others, which can turn negative with few units or periods. Cluster by unit with `vcov = "cluster"` instead.

# print() describes the panel

    Code
      lp(sim_panel, outcome = y, shock = x, lags = 2, horizons = 8, panel = panel(id,
        year, fe = "twoways"), vcov = "DK")
    Output
      Local projections: 1 outcome x 1 shock, horizons 0-8
      Identification: observed shock x
      Panel: 20 units, 1961 to 2020 | Fixed effects: unit and time
      Lags: 2 | Standard errors: Driscoll-Kraay (bandwidth h) | Bands: 68%, 90%
      Observations: 1160 (h = 0) to 1000 (h = 8)
      
      Equation for y and x (fixest syntax, see formula()):
        f(y, 0:8) ~ x + l(y, 1:2) + l(x, 1:2) | id + year
      
      Use summary(), tidy() or autoplot() to inspect the results.


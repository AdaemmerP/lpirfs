# vcov() explains when the influence functions are not stored

    Code
      vcov(fit)
    Condition
      Error in `vcov()`:
      ! The influence functions per observation are not stored for this model.
      i They would take more than 50 MB. With `vcov = "cluster"` or `vcov = "DK"` they are stored per cluster or period.

# sup-t bands stop if a panel's influence functions are too large

    Code
      lp(sim_panel, outcome = y, shock = x, lags = 1, horizons = 4, panel = panel(id,
        year), vcov = "HC1", bands = "supt")
    Condition
      Error in `lp()`:
      ! `bands = "supt"` needs the influence functions of all horizons, which would take more than 50 MB with `vcov = "HC1"`.
      i Use `vcov = "cluster"` or `vcov = "DK"`, which store them per cluster or period, or reduce `horizons`.

# print() names sup-t bands

    Code
      print(fit)
    Output
      Local projections: 1 outcome x 1 shock, horizons 0-6
      Identification: observed shock FF
      Lags: 2 | Standard errors: HC1 | Bands: 68%, 90% (sup-t)
      Observations: 191 (h = 0) to 185 (h = 6)
      
      Equation for GDP_gap and FF (fixest syntax, see formula()):
        f(GDP_gap, 0:6) ~ FF + l(GDP_gap, 1:2) + l(FF, 1:2)
      
      Use summary(), tidy() or autoplot() to inspect the results.

# bands must be pointwise or supt

    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = 2, bands = "simultaneous")
    Condition
      Error in `lp()`:
      ! `bands` must be one of "pointwise" or "supt", not "simultaneous".


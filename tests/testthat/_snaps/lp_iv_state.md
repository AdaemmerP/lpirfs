# print() describes instruments and states

    Code
      lp(ag, outcome = GDP, shock = Gov, lags = 4, horizons = 8, identify = iv(
        Gov_shock_mean))
    Output
      Local projections: 1 outcome x 1 shock, horizons 0-8
      Identification: instrumental variables, Gov instrumented by Gov_shock_mean
      Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
      Observations: 234 (h = 0) to 226 (h = 8)
      
      Equation for GDP and Gov (fixest syntax, see formula()):
        f(GDP, 0:8) ~ l(GDP, 1:4) + l(Gov, 1:4) + l(Gov_shock_mean, 1:4) |
          Gov ~ Gov_shock_mean
      
      Use summary(), tidy() or autoplot() to inspect the results.
    Code
      lp(ag[-(1:6), ], outcome = c(Gov, Tax, GDP), shock = Gov_shock_mean, lags = 4,
      controls = GDP_MA, horizons = 20, state = state(GDP_MA - 0.8, transition = "logistic",
      gamma = 3, labels = c("recession", "expansion")))
    Output
      Local projections: 3 outcomes x 1 shock, horizons 0-20
      Identification: observed shock Gov_shock_mean
      Lags: 4 | Standard errors: Newey-West (bandwidth h) | Bands: 68%, 90%
      States: recession / expansion; weight of expansion = 1 / (1 + exp(-3 x)), x = GDP_MA - 0.8, lagged 1 period
      Observations: 234 (h = 0) to 214 (h = 20)
      Equation: not shown, since the regime weights are not a column of the data (see model.frame())
      Use summary(), tidy() or autoplot() to inspect the results.

# autoplot() draws each regime in its own colour

    Code
      autoplot(fit, state = boom)
    Condition
      Error in `autoplot()`:
      ! Can't select `state`.
      i Choose among "recession", "expansion", and "difference".
      Caused by error:
      ! Can't select columns that don't exist.
      x Column `boom` doesn't exist.
    Code
      autoplot(lin, state = high)
    Condition
      Error in `autoplot()`:
      ! `state` can only be chosen for a model with `state()`.
      i Leave `state` as `NULL`.


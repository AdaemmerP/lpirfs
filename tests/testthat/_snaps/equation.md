# print() describes the equation

    Code
      shown(ir, outcome = c(GDP_gap, Infl, FF), lags = 12, horizons = 8, identify = recursive())
    Output
      
      Equation for GDP_gap and FF, 1 of 9 (fixest syntax, see formula()):
        f(GDP_gap, 0:8) ~ FF + GDP_gap + Infl + l(GDP_gap, 1:12) + l(Infl, 1:12) +
          l(FF, 1:12)
    Code
      shown(ag_data, outcome = GDP, shock = Gov, lags = 1, horizons = 0, identify = iv(
        Gov_shock_mean))
    Output
      
      Equation for GDP and Gov (fixest syntax, see formula()):
        f(GDP, 0) ~ l(GDP, 1) + l(Gov, 1) + l(Gov_shock_mean, 1) |
          Gov ~ Gov_shock_mean
    Code
      shown(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 3, estimator = "bias_corrected",
        shock_size = "sd")
    Output
      
      Equation for GDP_gap and FF (fixest syntax, see formula()):
        f(GDP_gap, 0:3) ~ FF + l(GDP_gap, 1:2) + l(FF, 1:2)
        Gives the response before the bias correction, for a shock of one unit.
    Code
      shown(ag_data, outcome = GDP, shock = Gov_shock_mean, lags = 1, horizons = 2,
        asymmetry = asymmetry(response = "conditional"))
    Output
      
      Equation for GDP and Gov_shock_mean (fixest syntax, see formula()):
        f(GDP, 0:2) ~ Gov_shock_mean + pmax(Gov_shock_mean, 0) + l(GDP, 1) +
          l(Gov_shock_mean, 1) + l(pmax(Gov_shock_mean, 0), 1)
        The coefficient of Gov_shock_mean is the response to negative shocks.
    Code
      shown(ag_data, outcome = GDP, shock = Gov_shock_mean, lags = 1, horizons = 2,
        asymmetry = asymmetry())
    Output
      Equation: not shown, since the responses average over the distribution of the shock (see model.frame())
    Code
      shown(ir, outcome = GDP_gap, shock = FF, lags = 1, horizons = 2, transform = "cumulative")
    Output
      Equation: not shown, since the outcome combines several periods (see model.frame())
    Code
      shown(ir, outcome = c(GDP_gap, FF), lags = 1, horizons = 2, identify = recursive(
        method = "jorda"))
    Output
      Equation: not shown, since the responses combine coefficients with the shock matrix

# messages of formula() and model.frame()

    Code
      formula(fit, outcome = c(GDP_gap, Infl))
    Condition
      Error in `formula()`:
      ! `outcome` must select one of "GDP_gap" and "Infl", not 2.
    Code
      formula(fit, shock = Infl)
    Condition
      Error in `formula()`:
      ! Can't select `shock`.
      i Choose among "FF".
      Caused by error:
      ! Can't select columns that don't exist.
      x Column `Infl` doesn't exist.
    Code
      formula(smooth)
    Condition
      Error in `formula()`:
      ! There is no formula for this response.
      x Reason: the responses are smoothed across horizons.
      i Use `model.frame()` for the data of the regression at one horizon.
    Code
      formula(jorda)
    Condition
      Error in `formula()`:
      ! There is no formula for this response.
      x Reason: the responses combine coefficients with the shock matrix.
    Code
      model.frame(fit)
    Condition
      Error in `model.frame()`:
      ! `h` is missing, with no default.
      i Choose a horizon between 0 and 4.
    Code
      model.frame(fit, h = 5)
    Condition
      Error in `model.frame()`:
      ! `h` must be at most 4, the largest horizon of the model, not 5.
    Code
      model.frame(fit, h = 1.5)
    Condition
      Error in `model.frame()`:
      ! `h` must be a non-negative whole number, not 1.5.
    Code
      model.frame(jorda, h = 1)
    Condition
      Error in `model.frame()`:
      ! `model.frame()` is not available for this model.
      x Reason: the responses combine coefficients with the shock matrix.


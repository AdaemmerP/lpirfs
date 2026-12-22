# vcov(), sup-t and the methods work with asymmetry()

    Code
      print(fit)
    Output
      Local projections: 1 outcome x 1 shock, horizons 0-3
      Identification: observed shock x
      Lags: 1 | Standard errors: HC1 | Bands: 68%, 90% (sup-t)
      Asymmetry: unconditional responses to shocks of +1 and -1 | sum of both
      Observations: 249 (h = 0) to 246 (h = 3)
      Equation: not shown, since the responses average over the distribution of the shock (see model.frame())
      Use summary(), tidy() or autoplot() to inspect the results.

---

    Code
      print(asymmetry("conditional", difference = TRUE))
    Output
      <asymmetric responses>
        response:   conditional, per unit of the positive and the negative part
        difference: positive minus negative

---

    Code
      print(cond)
    Output
      Local projections: 1 outcome x 1 shock, horizons 0-1
      Identification: observed shock x
      Lags: 1 | Standard errors: HC1 | Bands: 68%, 90%
      Asymmetry: conditional, coefficients of the positive and the negative part | positive minus negative
      Shock size: one standard deviation
      Observations: 249 (h = 0) to 248 (h = 1)
      
      Equation for y and x (fixest syntax, see formula()):
        f(y, 0:1) ~ x + pmax(x, 0) + l(y, 1) + l(x, 1) + l(pmax(x, 0), 1)
        Gives the response for a shock of one unit.
        The coefficient of x is the response to negative shocks.
      
      Use summary(), tidy() or autoplot() to inspect the results.

# asymmetry() checks its arguments and combinations

    Code
      asymmetry(response = "average")
    Condition
      Error in `asymmetry()`:
      ! `response` must be one of "unconditional" or "conditional", not "average".

---

    Code
      asymmetry(difference = NA)
    Condition
      Error in `asymmetry()`:
      ! `difference` must be `TRUE` or `FALSE`.

---

    Code
      lp(d_asym, outcome = y, shock = x, lags = 1, asymmetry = "unconditional")
    Condition
      Error in `lp()`:
      ! `asymmetry` must be created with `asymmetry()`.

---

    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = 1, identify = recursive(),
      asymmetry = asymmetry())
    Condition
      Error in `lp()`:
      ! `asymmetry()` is not available with `recursive()`.
      i Its responses are derived for an observed shock; a shock estimated from a VAR needs a different estimator.

---

    Code
      lp(ag, outcome = GDP, shock = Gov, lags = 1, identify = iv(Gov_shock_mean),
      asymmetry = asymmetry())
    Condition
      Error in `lp()`:
      ! `asymmetry()` is not available with `iv()`.
      i The positive part of the shock would need an instrument of its own.

---

    Code
      lp(sim_did, outcome = y, shock = treat, identify = diff_in_diff(pre = 2),
      panel = panel(unit, time, fe = "time"), asymmetry = asymmetry())
    Condition
      Error in `lp()`:
      ! `asymmetry()` is not available with `diff_in_diff()`.
      i The treatment is binary, so it has no negative values.

---

    Code
      lp(sim_panel, outcome = y, shock = x, lags = 1, panel = panel(id, year),
      asymmetry = asymmetry())
    Condition
      Error in `lp()`:
      ! `asymmetry()` is only available for time series.
      i Its responses are derived for a single time series.

---

    Code
      lp(ag[-(1:6), ], outcome = GDP, shock = Gov_shock_mean, lags = 1, state = state(
        GDP_MA > 0.8), asymmetry = asymmetry())
    Condition
      Error in `lp()`:
      ! `asymmetry()` and `state()` cannot be combined.
      i Estimate the asymmetry and the state dependence in separate calls.

---

    Code
      lp(d_asym, outcome = y, shock = x, lags = 1, estimator = "bias_corrected",
        asymmetry = asymmetry())
    Condition
      Error in `lp()`:
      ! `asymmetry()` is only available with `estimator = "ols"`.
      x `estimator` is "bias_corrected", which assumes a linear model.

---

    Code
      lp(d_asym, outcome = y, shock = x, lags = 1, estimator = "smooth", asymmetry = asymmetry())
    Condition
      Error in `lp()`:
      ! `asymmetry()` is only available with `estimator = "ols"`.
      x `estimator` is "smooth", which assumes a linear model.

---

    Code
      lp(d_asym, outcome = y, shock = x, lags = 1, inference = "bootstrap",
        asymmetry = asymmetry())
    Condition
      Error in `lp()`:
      ! `asymmetry()` is not available with `inference = "bootstrap"`.
      i The bootstrap draws from a linear VAR. Use `inference = "analytic"`.

---

    Code
      lp(d_pos, outcome = y, shock = x, lags = 1, asymmetry = asymmetry())
    Condition
      Error in `lp()`:
      ! `asymmetry()` needs positive and negative values of the shock.
      x `x` has no negative values.
      i Use a shock that is centered, such as a surprise or an innovation.

---

    Code
      tidy(fit, significance = TRUE)
    Condition
      Error in `tidy()`:
      ! Significance bands are not available for `asymmetry()`.
      i They are available for time series with an observed shock, `recursive(method = "controls")` or `iv()`, without `state()` or `asymmetry()`.
      i Use `significance = FALSE`.

---

    Code
      autoplot(fit, state = high)
    Condition
      Error in `autoplot()`:
      ! `state` can only be chosen for a model with `state()`.
      i Leave `state` as `NULL`.

---

    Code
      autoplot(lin, asymmetry = positive)
    Condition
      Error in `autoplot()`:
      ! `asymmetry` can only be chosen for a model with `asymmetry()`.
      i Leave `asymmetry` as `NULL`.

# a serially correlated shock draws a warning

    Code
      fit <- lp(d, outcome = y, shock = x, lags = 1, horizons = 1, asymmetry = asymmetry())
    Condition
      Warning in `lp()`:
      The shock `x` looks serially correlated.
      x Its first-order autocorrelation is 0.594, outside +-0.126.
      i The responses of `asymmetry()` assume an i.i.d. shock; with a serially correlated shock they are not consistent.


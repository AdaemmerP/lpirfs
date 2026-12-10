# helpers explain invalid arguments

    Code
      recursive(method = "cholesky")
    Condition
      Error in `recursive()`:
      ! `method` must be one of "controls" or "jorda", not "cholesky".
    Code
      iv()
    Condition
      Error in `iv()`:
      ! `instruments` is missing, with no default.
      i Name the instruments for the shock variable.
    Code
      state()
    Condition
      Error in `state()`:
      ! `x` is missing, with no default.
      i Give the state variable or an expression for it.
    Code
      state(x, transition = "logistic")
    Condition
      Error in `state()`:
      ! `gamma` is missing, with no default.
      x The logistic transition needs a slope.
      i For a standardised state variable, values between 1.5 and 5 are common; Auerbach and Gorodnichenko (2012) use 1.5.
    Code
      state(x, transition = "logistic", gamma = -1)
    Condition
      Error in `state()`:
      ! `gamma` must be a single positive number.
    Code
      state(x, gamma = 2)
    Condition
      Error in `state()`:
      ! `gamma` is only used with `transition = "logistic"`.
      i Remove `gamma` or set `transition`.
    Code
      state(x, lag = 1.5)
    Condition
      Error in `state()`:
      ! `lag` must be a non-negative whole number, not 1.5.
    Code
      state(x, labels = c("a", "a"))
    Condition
      Error in `state()`:
      ! `labels` must be two different names, for low and high values.
      i "difference" is reserved for the difference of the regimes.
    Code
      state(x, labels = c("difference", "b"))
    Condition
      Error in `state()`:
      ! `labels` must be two different names, for low and high values.
      i "difference" is reserved for the difference of the regimes.
    Code
      state(x, difference = NA)
    Condition
      Error in `state()`:
      ! `difference` must be `TRUE` or `FALSE`.
    Code
      panel()
    Condition
      Error in `panel()`:
      ! `id` is missing, with no default.
      i Name the column that identifies the units.
    Code
      panel(id)
    Condition
      Error in `panel()`:
      ! `time` is missing, with no default.
      i Name the column that identifies the periods.
    Code
      panel(id, year, fe = "unit")
    Condition
      Error in `panel()`:
      ! `fe` must be one of "individual", "time", "twoways", or "none", not "unit".
    Code
      select_lags()
    Condition
      Error in `select_lags()`:
      ! `max` is missing, with no default.
      i Typical values are 4 for annual, 8 to 12 for quarterly and 12 to 24 for monthly data.
    Code
      select_lags(max = 0)
    Condition
      Error in `select_lags()`:
      ! `max` must be a positive whole number, not 0.
    Code
      select_lags("HQ", max = 4)
    Condition
      Error in `select_lags()`:
      ! `criterion` must be one of "AIC", "BIC", or "AICc", not "HQ".
    Code
      lp_options(deterministic = "quadratic")
    Condition
      Error in `lp_options()`:
      ! `deterministic` must be one of "constant", "trend", "trend2", or "none", not "quadratic".
    Code
      lp_options(sample = "rolling")
    Condition
      Error in `lp_options()`:
      ! `sample` must be one of "varying" or "fixed", not "rolling".
    Code
      lp_options(nw_lag = -1)
    Condition
      Error in `lp_options()`:
      ! `nw_lag` must be a non-negative whole number, not -1.

# helpers print their settings

    Code
      recursive()
    Output
      <recursive identification>
        order:  the outcomes, in the order given
        method: controls
    Code
      recursive(c(GDP_gap, Infl, FF), method = "jorda")
    Output
      <recursive identification>
        order:  c(GDP_gap, Infl, FF)
        method: jorda
    Code
      iv(c(z1, z2))
    Output
      <identification with instruments>
        instruments: c(z1, z2)
    Code
      state(GDP_MA - 0.8, transition = "logistic", gamma = 3, difference = TRUE)
    Output
      <state dependence>
        x:          GDP_MA - 0.8
        transition: logistic, gamma = 3
        lag:        1
        labels:     low (low x), high (high x)
        difference: estimated
    Code
      state(recession, labels = c("expansion", "recession"))
    Output
      <state dependence>
        x:          recession
        transition: none (x is the weight of the high regime)
        lag:        1
        labels:     expansion (low x), recession (high x)
    Code
      panel(id, year, fe = "twoways")
    Output
      <panel>
        id:            id
        time:          year
        fixed_effects: twoways
    Code
      select_lags("BIC", max = 8)
    Output
      <lag selection>
        criterion: BIC
        max:       8
    Code
      lp_options()
    Output
      <lp options>
        deterministic: constant
        sample:        varying
        nw_lag:        horizon h
        cluster:       unit
        shock_lags:    TRUE
    Code
      lp_options(deterministic = "trend", nw_lag = 4, cluster = region)
    Output
      <lp options>
        deterministic: trend
        sample:        varying
        nw_lag:        4
        cluster:       region
        shock_lags:    TRUE


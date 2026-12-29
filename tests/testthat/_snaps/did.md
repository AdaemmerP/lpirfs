# outcomes that the lags reproduce are set to zero

    Code
      fit <- did_fit(d, lags = 2, identify = diff_in_diff(pre = 3))
    Message
      Set the estimate at horizon -2 to zero: the lagged outcomes in the regression reproduce `y[t + h] - y[t - 1]` there.
      i It carries no information about pre-trends.

# a horizon without clean controls gives NA with a warning

    Code
      fit <- did_fit(horizons = 25, identify = diff_in_diff(pre = 0, control = "never"))
    Condition
      Warning:
      At horizon 23 the clean sample of `y` has no treated units; its estimate is `NA`.
      i Reduce `horizons` or `pre`, or relax the conditions of `diff_in_diff()`.
      Warning:
      At horizon 24 the clean sample of `y` has no treated units; its estimate is `NA`.
      i Reduce `horizons` or `pre`, or relax the conditions of `diff_in_diff()`.
      Warning:
      At horizon 25 the clean sample of `y` has no treated units; its estimate is `NA`.
      i Reduce `horizons` or `pre`, or relax the conditions of `diff_in_diff()`.

# treated units in periods without clean controls are reported

    Code
      fit <- lp(d, outcome = y, shock = treat, horizons = 1, panel = panel(unit, time,
        fe = "time"), identify = diff_in_diff(pre = 0, weights = "equal"))
    Message
      i Left out 8 treated observations in periods without clean controls, at horizon 0.
        The equally weighted effect compares each treated unit with the clean controls of its period.

# printing shows the LP-DiD settings

    Code
      diff_in_diff(pre = 5)
    Output
      <difference-in-differences (LP-DiD)>
        pre:       5
        weights:   variance-weighted ATT (OLS)
        baseline:  y(t-1)
        treatment: absorbing
        control:   clean
        future:    both

---

    Code
      diff_in_diff(pre = 3, weights = "equal", stable_after = 2, future = "none",
        pooled = TRUE)
    Output
      <difference-in-differences (LP-DiD)>
        pre:             3
        weights:         equally weighted ATT (regression adjustment)
        baseline:        y(t-1)
        treatment:       switches on and off, effects stable after 2 periods
        control:         clean
        future:          none
        unknown_history: exclude
        pooled:          estimated

---

    Code
      fit
    Output
      Local projections difference-in-differences: 1 outcome, horizons -2 to 4
      Treatment: treat (absorbing)
      Estimand: variance-weighted ATT (OLS) | Baseline: y(t-1)
      Controls: not yet treated | clean through t+h
      Panel: 40 units, 1 to 30 | Fixed effects: time
      Lags: 0 | Standard errors: cluster (unit) | Bands: 68%, 90%
      Treated: 32 | Clean controls: 456 to 616 per horizon
      Clusters with treated: 32 | with controls: 40 per horizon
      Equation: not shown, since the clean controls change with the horizon
      Use summary(), tidy() or autoplot() to inspect the results.

---

    Code
      summary(fit)
    Output
      Local projections difference-in-differences: 1 outcome, horizons -2 to 4
      Treatment: treat (absorbing)
      Estimand: variance-weighted ATT (OLS) | Baseline: y(t-1)
      Controls: not yet treated | clean through t+h
      Panel: 40 units, 1 to 30 | Fixed effects: time
      Lags: 0 | Standard errors: cluster (unit) | Bands: 68%, 90%
      Treated: 32 | Clean controls: 456 to 616 per horizon
      Clusters with treated: 32 | with controls: 40 per horizon
      Equation: not shown, since the clean controls change with the horizon
      
      Effects of the treatment treat (standard errors):
                          y
      h = -2  0.153 (0.279)
      h = -1  0.000 (0.000)
      h = 0  -0.439 (0.189)
      h = 1  -0.741 (0.314)
      h = 2  -1.373 (0.362)
      h = 3  -1.798 (0.305)
      h = 4  -1.729 (0.308)
      
      Pooled estimates:
       outcome window estimate std.error nobs
             y   post  -1.2990    0.2158  488
             y    pre   0.1532    0.2794  608
      
      Diagnostics across horizons:
       outcome shock      nobs   r.squared
             y treat 488 - 648 0.00 - 0.06

# diff_in_diff() checks its arguments

    Code
      diff_in_diff()
    Condition
      Error in `diff_in_diff()`:
      ! `pre` is missing, with no default.
      i Give the number of horizons before the treatment, for example `pre = 5`, or `pre = 0` for none.

---

    Code
      diff_in_diff(pre = -1)
    Condition
      Error in `diff_in_diff()`:
      ! `pre` must be a non-negative whole number, not -1.

---

    Code
      diff_in_diff(pre = 2, baseline = 0)
    Condition
      Error in `diff_in_diff()`:
      ! `baseline` must be a whole number of at least 1 or "all".
      i `1` compares with the period before the treatment, `k` with the mean of the `k` periods before it.

---

    Code
      diff_in_diff(pre = 2, baseline = "all", stable_after = 2)
    Condition
      Error in `diff_in_diff()`:
      ! `baseline = "all"` is not available with `stable_after`.
      i With treatment that switches on and off, the mean must cover periods without earlier changes; use a number such as `baseline = 2`.

---

    Code
      diff_in_diff(pre = 2, other_lags = 2)
    Condition
      Error in `diff_in_diff()`:
      ! `other_lags` is only used with `other_treatment`.
      i Name the second treatment or leave out `other_lags`.

---

    Code
      diff_in_diff(pre = 2, other_treatment = x)
    Condition
      Error in `diff_in_diff()`:
      ! `other_lags` is missing, with no default.
      i Give the number of lags of the changes of `other_treatment`; Dube et al. (2025) use 4 with annual data.

---

    Code
      diff_in_diff(pre = 2, weights = "ols")
    Condition
      Error in `diff_in_diff()`:
      ! `weights` must be one of "variance" or "equal", not "ols".

# lp() rejects combinations that LP-DiD does not support

    Code
      run(identify = dd)
    Condition
      Error in `lp()`:
      ! `diff_in_diff()` needs panel data.
      i Set `panel = panel(id, time, fe = "time")`.

---

    Code
      run(panel = panel(unit, time), identify = dd)
    Condition
      Error in `lp()`:
      ! `diff_in_diff()` needs time fixed effects.
      x `fe` of `panel()` is "individual".
      i Use `fe = "time"`. The outcome is a difference to the period before the treatment, which removes the unit effects already; `"twoways"` adds unit-specific trends.

---

    Code
      run(panel = panel(unit, time, fe = "none"), identify = dd)
    Condition
      Error in `lp()`:
      ! `diff_in_diff()` needs time fixed effects.
      x `fe` of `panel()` is "none".
      i Use `fe = "time"`. The outcome is a difference to the period before the treatment, which removes the unit effects already; `"twoways"` adds unit-specific trends.

---

    Code
      run(panel = panel(unit, time, fe = "twoways"), identify = diff_in_diff(pre = 2,
        weights = "equal"))
    Condition
      Error in `lp()`:
      ! `weights = "equal"` needs `fe = "time"`.
      i The regression adjustment predicts the outcome of the treated from the controls, which do not identify the unit effects of the treated units.

---

    Code
      run(panel = p, identify = dd, state = state(x))
    Condition
      Error in `lp()`:
      ! `diff_in_diff()` is not available with `state()`.
      i Estimate the effect for subsets of the units instead.

---

    Code
      run(panel = p, identify = dd, transform = "long_diff")
    Condition
      Error in `lp()`:
      ! `transform` must keep its default with `diff_in_diff()`.
      x `transform` is "long_diff".
      i The outcome is always a difference to the period before the treatment; choose that period with `baseline` of `diff_in_diff()`.

---

    Code
      run(panel = p, identify = dd, shock_size = "sd")
    Condition
      Error in `lp()`:
      ! `shock_size = "sd"` is not available with `diff_in_diff()`.
      i The effect is that of a change of the treatment from 0 to 1.

---

    Code
      run(panel = p, identify = dd, lags = lag_lengths(2, shock = 1))
    Condition
      Error in `lp()`:
      ! The treatment has no lags with `diff_in_diff()`.
      x `shock` of `lag_lengths()` is 1.
      i Leave out `shock` in `lag_lengths()`.

---

    Code
      run(panel = p, identify = dd, lags = select_lags("AIC", max = 4))
    Condition
      Error in `lp()`:
      ! `select_lags()` is not available with `diff_in_diff()`.
      i Set `lags` to a number, or leave it out for none.

---

    Code
      run(panel = p, identify = dd, estimator = "bias_corrected")
    Condition
      Error in `lp()`:
      ! `estimator = "bias_corrected"` is not available with `diff_in_diff()`.
      i Use `estimator = "ols"`.

---

    Code
      run(panel = p, vcov = "iid", identify = diff_in_diff(pre = 2, weights = "equal"))
    Condition
      Error in `lp()`:
      ! `vcov = "iid"` is not available with `weights = "equal"`.
      i The standard errors come from the influence function of the regression adjustment; use `"cluster"` or `"HC0"`.

---

    Code
      tidy(fit, significance = TRUE)
    Condition
      Error in `tidy()`:
      ! Significance bands are not available for panels.
      i They are available for time series with an observed shock, `recursive(method = "controls")` or `iv()`, without `state()` or `asymmetry()`.
      i Use `significance = FALSE`.

---

    Code
      lp(d, outcome = y, shock = c(treat, policy), horizons = 2, panel = p, identify = dd)
    Condition
      Error in `lp()`:
      ! Estimate one treatment per call.
      x `shock` selects 2 variables: `treat` and `policy`.
      i Control for a second treatment with `other_treatment` of `diff_in_diff()`.

# the treatment must be binary and absorbing without stable_after

    Code
      lp(d2, outcome = y, shock = treat, horizons = 2, panel = p, identify = diff_in_diff(
        pre = 2))
    Condition
      Error in `lp()`:
      ! `shock` must be a binary treatment with values 0 and 1.
      x `treat` has 1 other value, such as 2.
      i Missing values are allowed.

---

    Code
      lp(d, outcome = z, shock = policy, horizons = 2, panel = p, identify = diff_in_diff(
        pre = 2))
    Condition
      Error in `lp()`:
      ! The treatment `policy` switches off in some units.
      x 60 changes from 1 to 0.
      i For treatment that switches on and off, set `stable_after` of `diff_in_diff()` to the number of periods after which its effects are stable.

---

    Code
      lp(d2, outcome = y, shock = treat, horizons = 2, panel = p, identify = diff_in_diff(
        pre = 2, other_treatment = policy, other_lags = 1))
    Condition
      Error in `lp()`:
      ! `other_treatment` must be a binary treatment with values 0 and 1.
      x `policy` has 1 other value, such as 3.
      i Missing values are allowed.

# a control never takes the name of another regressor

    Code
      run(contemporaneous = treat, identify = diff_in_diff(pre = 2))
    Condition
      Error in `lp()`:
      ! Each regressor needs a name of its own.
      x `treat` would stand for more than one regressor.
      i In `lp()`, the treatment indicator is called `treat`, lags of a variable `x` are called `x_l1`, `x_l2` and so on, and changes of the other treatment `d_x`, `d_x_l1` and `d_x_f1`.
      i Rename the column `treat` in `data`.
    Code
      run(controls = d_policy, lags = 1, identify = dd)
    Condition
      Error in `lp()`:
      ! Each regressor needs a name of its own.
      x `d_policy_l1` would stand for more than one regressor.
      i In `lp()`, the treatment indicator is called `treat`, lags of a variable `x` are called `x_l1`, `x_l2` and so on, and changes of the other treatment `d_x`, `d_x_l1` and `d_x_f1`.
      i Rename one of the columns `d_policy` or `policy` in `data`.
    Code
      run(contemporaneous = d_policy, identify = dd)
    Condition
      Error in `lp()`:
      ! Each regressor needs a name of its own.
      x `d_policy` would stand for more than one regressor.
      i In `lp()`, the treatment indicator is called `treat`, lags of a variable `x` are called `x_l1`, `x_l2` and so on, and changes of the other treatment `d_x`, `d_x_l1` and `d_x_f1`.
      i Rename one of the columns `d_policy` or `policy` in `data`.


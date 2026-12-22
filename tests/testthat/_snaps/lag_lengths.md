# heteroskedasticity-robust errors without lags of the shock warn

    Code
      fit <- lp(ir, outcome = GDP_gap, shock = FF, lags = lag_lengths(2, shock = 0),
      horizons = 2, vcov = "HC1")
    Condition
      Warning in `lp()`:
      `vcov = "HC1"` assumes serially uncorrelated scores, which lag augmentation provides only with the lags of the shock.
      i With `lag_lengths(shock = 0)`, consider `vcov = "NW"`.

# print(), summary() and glance() report the lag lengths

    Code
      print(fit)
    Output
      Local projections: 1 outcome x 1 shock, horizons 0-2
      Identification: observed shock FF
      Lags: 4 (shock 0, controls 1, contemporaneous 0) | Standard errors: Newey-West (bandwidth h) | Bands: 68%, 90%
      Observations: 189 (h = 0) to 187 (h = 2)
      
      Equation for GDP_gap and FF (fixest syntax, see formula()):
        f(GDP_gap, 0:2) ~ FF + w + l(GDP_gap, 1:4) + l(Infl, 1)
      
      Use summary(), tidy() or autoplot() to inspect the results.

---

    Code
      print(lag_lengths(4, shock = 0, controls = 1))
    Output
      <lag lengths>
        default:         4
        outcome:         4
        shock:           0
        controls:        1
        contemporaneous: 4 and the value in t

# lag_lengths() checks its arguments

    Code
      lag_lengths()
    Condition
      Error in `lag_lengths()`:
      ! `default` is missing, with no default.
      i Typical values are 2 for annual, 4 for quarterly and 12 for monthly data.

---

    Code
      lag_lengths(4, shock = -1)
    Condition
      Error in `lag_lengths()`:
      ! `shock` must be a non-negative whole number, not -1.

---

    Code
      lag_lengths(4, controls = 1.5)
    Condition
      Error in `lag_lengths()`:
      ! `controls` must be a non-negative whole number, not 1.5.

---

    Code
      lag_lengths(4, outcome = c(1, 2))
    Condition
      Error in `lag_lengths()`:
      ! `outcome` must be a non-negative whole number, not a double vector.

---

    Code
      lag_lengths(select_lags("AIC", max = 8))
    Condition
      Error in `lag_lengths()`:
      ! `select_lags()` cannot be used inside `lag_lengths()`.
      x `default` is a lag selection.
      i Choose the number of lags with `select_lags()` first, then write `lag_lengths(p, ...)` with that number.

---

    Code
      lag_lengths(4, controls = select_lags("AIC", max = 8))
    Condition
      Error in `lag_lengths()`:
      ! `select_lags()` cannot be used inside `lag_lengths()`.
      x `controls` is a lag selection.
      i Choose the number of lags with `select_lags()` first, then write `lag_lengths(p, ...)` with that number.

---

    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = "4")
    Condition
      Error in `lp()`:
      ! `lags` must be a number, `lag_lengths()` or `select_lags()`, not a string.

# recursive() needs one lag length for the ordering

    Code
      lp(ir, outcome = c(GDP_gap, Infl, FF), lags = lag_lengths(4, shock = 0),
      horizons = 2, identify = recursive())
    Condition
      Error in `lp()`:
      ! With `recursive()`, all variables of the ordering share the default number of lags.
      x `shock` differs from the default 4 in `lag_lengths()`.
      i The Cholesky interpretation rests on a common lag length. Set the lags with the first argument of `lag_lengths()`; only `controls` and `contemporaneous` may differ.

---

    Code
      lp(ir, outcome = c(GDP_gap, Infl, FF), lags = lag_lengths(4, shock = 0),
      horizons = 2, identify = recursive(method = "jorda"))
    Condition
      Error in `lp()`:
      ! With `recursive()`, all variables of the ordering share the default number of lags.
      x `shock` differs from the default 4 in `lag_lengths()`.
      i The Cholesky interpretation rests on a common lag length. Set the lags with the first argument of `lag_lengths()`; only `controls` and `contemporaneous` may differ.

---

    Code
      lp(ir, outcome = c(GDP_gap, Infl, FF), lags = lag_lengths(4, outcome = 2,
        shock = 3), horizons = 2, identify = recursive())
    Condition
      Error in `lp()`:
      ! With `recursive()`, all variables of the ordering share the default number of lags.
      x `shock` and `outcome` differ from the default 4 in `lag_lengths()`.
      i The Cholesky interpretation rests on a common lag length. Set the lags with the first argument of `lag_lengths()`; only `controls` and `contemporaneous` may differ.

---

    Code
      lp(ir, outcome = c(GDP_gap, Infl, FF), lags = lag_lengths(4, outcome = 2),
      horizons = 2, identify = recursive(method = "jorda"))
    Condition
      Error in `lp()`:
      ! With `recursive()`, all variables of the ordering share the default number of lags.
      x `outcome` differs from the default 4 in `lag_lengths()`.
      i The Cholesky interpretation rests on a common lag length. Set the lags with the first argument of `lag_lengths()`; only `controls` and `contemporaneous` may differ.

---

    Code
      lp(ir, outcome = c(GDP_gap, Infl, FF), lags = lag_lengths(0, controls = 2),
      controls = NULL, horizons = 2, identify = recursive(method = "jorda"))
    Condition
      Error in `lp()`:
      ! `method = "jorda"` needs at least one lag.
      i The shock matrix comes from a VAR, which needs lags.

# recursive(method = "jorda") does not take contemporaneous controls

    Code
      lp(ts_data, outcome = c(GDP_gap, FF), contemporaneous = w, lags = 2, horizons = 2,
      identify = recursive(order = c(GDP_gap, FF), method = "jorda"))
    Condition
      Error in `lp()`:
      ! `contemporaneous` is not available with `recursive(method = "jorda")`.
      i The regressions of Jorda (2005) are dated one period after the shock, so the contemporaneous controls would enter after it.
      i Use `recursive(method = "controls")`, or name the variables in `controls`.


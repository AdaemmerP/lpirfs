# long differences need an outcome that enters nowhere else

    Code
      lp(ir, outcome = c(GDP_gap, FF), lags = 2, identify = recursive(), transform = "long_diff")
    Condition
      Error in `lp()`:
      ! `transform = "long_diff"` is not available with `recursive()`.
      i The outcomes are part of the ordering, whose lags enter in levels. `transform = "level"` estimates the same response with lags in levels.
    Code
      lp(ir, outcome = c(GDP_gap, Infl), shock = FF, controls = Infl, lags = 2,
      transform = "long_diff")
    Condition
      Error in `lp()`:
      ! With `transform = "long_diff"`, an outcome cannot also be the shock or a control.
      x `Infl` is also selected as shock or control.
      i The outcome enters with lags of its first difference. Use `transform = "level"` for lags in levels.
    Code
      lp(ir, outcome = FF, shock = FF, lags = 2, transform = "long_diff")
    Condition
      Error in `lp()`:
      ! With `transform = "long_diff"`, an outcome cannot also be the shock or a control.
      x `FF` is also selected as shock or control.
      i The outcome enters with lags of its first difference. Use `transform = "level"` for lags in levels.

# print() and summary() describe the estimation

    Code
      ir_fit(identify = recursive())
    Output
      Local projections: 3 outcomes x 3 shocks, horizons 0-6
      Identification: recursive (contemporaneous controls), GDP_gap -> Infl -> FF
      Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
      Observations: 189 (h = 0) to 183 (h = 6)
      
      Equation for GDP_gap and FF, 1 of 9 (fixest syntax, see formula()):
        f(GDP_gap, 0:6) ~ FF + GDP_gap + Infl + l(GDP_gap, 1:4) + l(Infl, 1:4) +
          l(FF, 1:4)
      
      Use summary(), tidy() or autoplot() to inspect the results.
    Code
      ir_fit(shock = FF, identify = recursive(method = "jorda"), shock_size = "sd",
      transform = "cumulative")
    Output
      Local projections: 3 outcomes x 1 shock, horizons 0-6
      Identification: recursive (Jorda 2005), GDP_gap -> Infl -> FF; shock: FF
      Lags: 4 | Standard errors: Newey-West (bandwidth h) | Bands: 68%, 90%
      Outcome: y(t) + ... + y(t+h) | Shock size: one standard deviation
      Observations: 189 (h = 0) to 184 (h = 6)
      Equation: not shown, since the responses combine coefficients with the shock matrix
      Use summary(), tidy() or autoplot() to inspect the results.
    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 3, transform = "long_diff")
    Output
      Local projections: 1 outcome x 1 shock, horizons 0-3
      Identification: observed shock FF
      Lags: 2 | Standard errors: HC1 | Bands: 68%, 90%
      Outcome: y(t+h) - y(t-1), lags in first differences
      Observations: 190 (h = 0) to 187 (h = 3)
      Equation: not shown, since the outcome combines several periods (see model.frame())
      Use summary(), tidy() or autoplot() to inspect the results.
    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = select_lags("BIC", max = 4),
      horizons = 3, vcov = "NW", options = lp_options(nw_lag = 2))
    Output
      Local projections: 1 outcome x 1 shock, horizons 0-3
      Identification: observed shock FF
      Lags: 3 (BIC, max 4) | Standard errors: Newey-West (bandwidth 2) | Bands: 68%, 90%
      Observations: 190 (h = 0) to 187 (h = 3)
      
      Equation for GDP_gap and FF (fixest syntax, see formula()):
        f(GDP_gap, 0:3) ~ FF + l(GDP_gap, 1:3) + l(FF, 1:3)
      
      Use summary(), tidy() or autoplot() to inspect the results.
    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = 0, horizons = 0)
    Output
      Local projections: 1 outcome x 1 shock, horizon 0
      Identification: observed shock FF
      Lags: 0 | Standard errors: Newey-West (bandwidth h) | Bands: 68%, 90%
      Observations: 193
      
      Equation for GDP_gap and FF (fixest syntax, see formula()):
        f(GDP_gap, 0) ~ FF
      
      Use summary(), tidy() or autoplot() to inspect the results.
    Code
      summary(lp(ir, outcome = c(GDP_gap, Infl), shock = FF, lags = 2, horizons = 3))
    Output
      Local projections: 2 outcomes x 1 shock, horizons 0-3
      Identification: observed shock FF
      Lags: 2 | Standard errors: HC1 | Bands: 68%, 90%
      Observations: 191 (h = 0) to 188 (h = 3)
      
      Equation for GDP_gap and FF, 1 of 2 (fixest syntax, see formula()):
        f(GDP_gap, 0:3) ~ FF + l(GDP_gap, 1:2) + l(FF, 1:2)
      
      Responses to a shock in FF (standard errors):
                   GDP_gap          Infl
      h = 0  0.254 (0.061) 0.145 (0.128)
      h = 1  0.329 (0.089) 0.311 (0.127)
      h = 2  0.078 (0.114) 0.296 (0.164)
      h = 3 -0.019 (0.146) 0.284 (0.127)
      
      Diagnostics across horizons:
       outcome shock      nobs   r.squared
       GDP_gap    FF 188 - 191 0.55 - 0.91
          Infl    FF 188 - 191 0.68 - 0.82

# $ gives the accessor results and explains unknown names

    Code
      fit$coef
    Condition
      Error:
      ! The result of `lp()` has no element "coef".
      i Available: "irf", "diagnostics", "coefficients", "nobs", and "shock_matrix".
      i Use `tidy()` for the responses as a data frame.

# autoplot() draws the selected responses

    Code
      autoplot(fit, outcome = GDP)
    Condition
      Error in `autoplot()`:
      ! Can't select `outcome`.
      i Choose among "GDP_gap", "Infl", and "FF".
      Caused by error:
      ! Can't select columns that don't exist.
      x Column `GDP` doesn't exist.
    Code
      autoplot(fit, shock = starts_with("x"))
    Condition
      Error in `autoplot()`:
      ! `shock` must select at least one of "GDP_gap", "Infl", and "FF".

# lp() explains estimation problems

    Code
      lp(short, outcome = GDP_gap, shock = FF, lags = 4, horizons = 4)
    Condition
      Error in `lp()`:
      ! Too few complete observations at horizon 0.
      x The regression for `GDP_gap` has 4 observations for 10 regressors.
      i Reduce `horizons` or `lags`, or check the data for missing values.


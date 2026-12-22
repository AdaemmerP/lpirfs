# estimator = "bias_corrected" explains the settings it does not cover

    Code
      lp(ir, outcome = c(GDP_gap, Infl, FF), lags = 4, identify = recursive(method = "jorda"),
      estimator = "bias_corrected")
    Condition
      Error in `lp()`:
      ! `estimator = "bias_corrected"` is not available with `recursive(method = "jorda")`.
      i Use `recursive(method = "controls")`, whose response at each horizon is a single coefficient.
    Code
      lp(ag_data, outcome = GDP, shock = Gov, lags = 4, identify = iv(Gov_shock_mean),
      estimator = "bias_corrected")
    Condition
      Error in `lp()`:
      ! `estimator = "bias_corrected"` is not available with `iv()`.
      i The correction of Herbst and Johannsen (2024) is derived for an observed shock. Use `estimator = "ols"`.
    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = 4, state = state(Infl, transition = "logistic",
        gamma = 3), estimator = "bias_corrected")
    Condition
      Error in `lp()`:
      ! `estimator = "bias_corrected"` is not available with `state()`.
      i The correction of Herbst and Johannsen (2024) is derived for linear responses. Use `estimator = "ols"`.
    Code
      lp(sim_panel, outcome = y, shock = x, lags = 2, panel = panel(id, year),
      estimator = "bias_corrected")
    Condition
      Error in `lp()`:
      ! `estimator = "bias_corrected"` is only available for time series.
      i Estimate panels with `estimator = "ols"`.
    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = 0, estimator = "bias_corrected")
    Condition
      Error in `lp()`:
      ! `estimator = "bias_corrected"` needs `lags` of at least 1.
      x `lags` is 0.
      i The correction assumes controls that capture the information up to t - 1 (Herbst and Johannsen 2024, Assumption 2).
    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = 4, estimator = "bias_corrected",
        options = lp_options(deterministic = "trend"))
    Condition
      Error in `lp()`:
      ! `estimator = "bias_corrected"` needs `deterministic = "constant"`.
      x `deterministic` is "trend".
      i The correction assumes stationary controls around a constant (Herbst and Johannsen 2024, Assumption 1).
    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = 4, estimator = "bias_corrected",
        options = lp_options(deterministic = "none"))
    Condition
      Error in `lp()`:
      ! `estimator = "bias_corrected"` needs `deterministic = "constant"`.
      x `deterministic` is "none".
      i The correction assumes stationary controls around a constant (Herbst and Johannsen 2024, Assumption 1).
    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = 4, estimator = "bias_corrected",
        options = lp_options(smooth_order = 2))
    Condition
      Error in `lp()`:
      ! `smooth_order` in `lp_options()` applies only with `estimator = "smooth"`.
      i Set `estimator = "smooth"` or leave it out.
    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = 4, estimator = c("bias_corrected",
        "smooth"))
    Condition
      Error in `lp()`:
      ! `estimator` must be a single value, not 2.
      i Choose one of "ols", "bias_corrected", or "smooth". The bias correction and the smoothing are separate estimators and cannot be combined.

# print(), summary() and glance() name the correction

    Code
      fit
    Output
      Local projections: 3 outcomes x 1 shock, horizons 0-4
      Identification: recursive (contemporaneous controls), GDP_gap -> Infl -> FF; shock: FF
      Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
      Estimator: bias-corrected local projections (Herbst and Johannsen 2024)
      Bands and standard errors: ordinary local projections
      Observations: 189 (h = 0) to 185 (h = 4)
      
      Equation for GDP_gap and FF, 1 of 3 (fixest syntax, see formula()):
        f(GDP_gap, 0:4) ~ FF + GDP_gap + Infl + l(GDP_gap, 1:4) + l(Infl, 1:4) +
          l(FF, 1:4)
        Gives the response before the bias correction.
      
      Use summary(), tidy() or autoplot() to inspect the results.
    Code
      summary(fit)
    Output
      Local projections: 3 outcomes x 1 shock, horizons 0-4
      Identification: recursive (contemporaneous controls), GDP_gap -> Infl -> FF; shock: FF
      Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
      Estimator: bias-corrected local projections (Herbst and Johannsen 2024)
      Bands and standard errors: ordinary local projections
      Observations: 189 (h = 0) to 185 (h = 4)
      
      Equation for GDP_gap and FF, 1 of 3 (fixest syntax, see formula()):
        f(GDP_gap, 0:4) ~ FF + GDP_gap + Infl + l(GDP_gap, 1:4) + l(Infl, 1:4) +
          l(FF, 1:4)
        Gives the response before the bias correction.
      
      Responses to a shock in FF (standard errors):
                   GDP_gap          Infl            FF
      h = 0  0.000 (0.000) 0.000 (0.000) 1.000 (0.000)
      h = 1  0.055 (0.072) 0.206 (0.124) 1.066 (0.147)
      h = 2 -0.241 (0.105) 0.101 (0.163) 0.696 (0.189)
      h = 3 -0.332 (0.138) 0.084 (0.158) 0.720 (0.222)
      h = 4 -0.442 (0.135) 0.075 (0.197) 0.713 (0.243)
      
      Diagnostics across horizons:
       outcome shock      nobs   r.squared
       GDP_gap    FF 185 - 189 0.58 - 0.91
          Infl    FF 185 - 189 0.74 - 0.85
            FF    FF 185 - 189 0.69 - 0.94


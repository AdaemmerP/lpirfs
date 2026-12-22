# print(), summary() and autoplot() name the bootstrap

    Code
      fit
    Output
      Local projections: 2 outcomes x 1 shock, horizons 0-3
      Identification: observed shock FF
      Lags: 2 | Standard errors: HC1 | Bands: 68%, 90% (bootstrap percentile-t)
      Bootstrap: 50 replications, VAR(2) with Pope correction, residuals drawn i.i.d.
      Observations: 191 (h = 0) to 188 (h = 3)
      
      Equation for GDP_gap and FF, 1 of 2 (fixest syntax, see formula()):
        f(GDP_gap, 0:3) ~ FF + l(GDP_gap, 1:2) + l(FF, 1:2)
      
      Use summary(), tidy() or autoplot() to inspect the results.
    Code
      summary(fit)
    Output
      Local projections: 2 outcomes x 1 shock, horizons 0-3
      Identification: observed shock FF
      Lags: 2 | Standard errors: HC1 | Bands: 68%, 90% (bootstrap percentile-t)
      Bootstrap: 50 replications, VAR(2) with Pope correction, residuals drawn i.i.d.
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

# failed replications are left out with a warning

    Code
      check_failed_reps(100, 100)
    Condition
      Error:
      ! All 100 bootstrap replications failed.
      x A regression was rank deficient in every bootstrap sample.
      i Check the variables for linear dependence, or reduce `lags` or `horizons`.

---

    Code
      check_failed_reps(3, 100)
    Condition
      Warning:
      3 of 100 bootstrap replications failed and are left out.
      i A regression was rank deficient in these bootstrap samples; the bands use the other 97.

# the bootstrap rejects what its VAR cannot simulate

    Code
      lp(ag_data, outcome = GDP, shock = Gov, lags = 4, identify = iv(Gov_shock_mean),
      inference = "bootstrap")
    Condition
      Error in `lp()`:
      ! `inference = "bootstrap"` is not available with `iv()`.
      i The bootstrap simulates a VAR, which does not cover instruments. Use `inference = "analytic"`.
    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = 4, state = state(Infl, transition = "logistic",
        gamma = 3), inference = "bootstrap")
    Condition
      Error in `lp()`:
      ! `inference = "bootstrap"` is not available with `state()`.
      i The bootstrap simulates a linear VAR, whose responses do not depend on the state. Use `inference = "analytic"`.
    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = 4, estimator = "smooth",
        inference = "bootstrap")
    Condition
      Error in `lp()`:
      ! `inference = "bootstrap"` is not available with `estimator = "smooth"`.
      i Use `estimator = "ols"` or `estimator = "bias_corrected"`.
    Code
      lp(ir, outcome = c(GDP_gap, FF), lags = 2, identify = recursive(order = c(
        GDP_gap, FF), method = "jorda"), contemporaneous = Infl, inference = "bootstrap")
    Condition
      Error in `lp()`:
      ! `contemporaneous` is not available with `recursive(method = "jorda")`.
      i The regressions of Jorda (2005) are dated one period after the shock, so the contemporaneous controls would enter after it.
      i Use `recursive(method = "controls")`, or name the variables in `controls`.
    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = 0, inference = "bootstrap")
    Condition
      Error in `lp()`:
      ! `inference = "bootstrap"` needs `lags` of at least 1.
      x `lags` is 0.
      i The bootstrap simulates a VAR, which needs lags.
    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = lag_lengths(2, shock = 0),
      inference = "bootstrap")
    Condition
      Error in `lp()`:
      ! `inference = "bootstrap"` needs the same number of lags for all variables.
      x `lags` is 2 (shock 0).
      i The bootstrap simulates a VAR with the same lags of all its variables. Use a single number for `lags`, or `inference = "analytic"`.
    Code
      lp(ir, outcome = GDP_gap, shock = FF, controls = Infl, lags = lag_lengths(2,
        controls = 1), inference = "bootstrap")
    Condition
      Error in `lp()`:
      ! `inference = "bootstrap"` needs the same number of lags for all variables.
      x `lags` is 2 (controls 1).
      i The bootstrap simulates a VAR with the same lags of all its variables. Use a single number for `lags`, or `inference = "analytic"`.
    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = 2, inference = "bootstrap",
        options = lp_options(deterministic = "trend"))
    Condition
      Error in `lp()`:
      ! `inference = "bootstrap"` needs `deterministic = "constant"`.
      x `deterministic` is "trend".
      i The VAR of the bootstrap has a constant and no trends.
    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = 2, options = boot)
    Condition
      Error in `lp()`:
      ! `boot_reps` in `lp_options()` applies only with `inference = "bootstrap"`.
      i Set `inference = "bootstrap"` or leave it out.
    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = 2, options = lp_options(boot_reps = 50,
        threads = 2))
    Condition
      Error in `lp()`:
      ! `boot_reps` and `threads` in `lp_options()` apply only with `inference = "bootstrap"`.
      i Set `inference = "bootstrap"` or leave them out.
    Code
      lp(gap, outcome = GDP_gap, shock = FF, lags = 2, inference = "bootstrap",
        options = boot)
    Condition
      Error in `lp()`:
      ! `inference = "bootstrap"` needs data without gaps.
      x `FF` has missing values between the first and the last complete row (row 40).
      i Fill the gaps or shorten the sample. Missing values at the start or the end are fine.
    Code
      lp(explosive, outcome = y, shock = s, lags = 1, shock_size = "sd", inference = "bootstrap",
        options = boot)
    Condition
      Error in `lp()`:
      ! `shock_size = "sd"` with an observed shock needs a stationary VAR for the bootstrap.
      x The VAR of the bootstrap is not stationary, so the standard deviation of `s` is not defined in it.
      i Use `shock_size = "unit"`.
    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = 2, inference = "wild")
    Condition
      Error in `lp()`:
      ! `inference` must be one of "analytic" or "bootstrap", not "wild".
    Code
      lp_options(boot_reps = 0)
    Condition
      Error in `lp_options()`:
      ! `boot_reps` must be a positive whole number, not 0.
    Code
      lp_options(threads = 1.5)
    Condition
      Error in `lp_options()`:
      ! `threads` must be a positive whole number, not 1.5.


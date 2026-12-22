# estimator = "smooth" explains the settings it does not cover

    Code
      lp(ir, outcome = c(GDP_gap, Infl, FF), lags = 4, identify = recursive(method = "jorda"),
      estimator = "smooth")
    Condition
      Error in `lp()`:
      ! `estimator = "smooth"` is not available with `recursive(method = "jorda")`.
      i Use `recursive(method = "controls")`, whose response at each horizon is a single coefficient.
    Code
      lp(sim_panel, outcome = y, shock = x, lags = 2, panel = panel(id, year),
      estimator = "smooth")
    Condition
      Error in `lp()`:
      ! `estimator = "smooth"` is only available for time series.
      i Estimate panels with `estimator = "ols"`.
    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = 4, options = lp_options(
        smooth_order = 2, smooth_bands = "smooth"))
    Condition
      Error in `lp()`:
      ! `smooth_order` and `smooth_bands` in `lp_options()` apply only with `estimator = "smooth"`.
      i Set `estimator = "smooth"` or leave them out.
    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = 4, estimator = "smooth", options = lp_options(
        smooth_lambda = 1, smooth_folds = 4))
    Condition
      Error in `lp()`:
      ! `smooth_folds` is only used when cross-validation chooses `smooth_lambda`.
      x `smooth_lambda` is fixed at 1.
      i Give several values of `smooth_lambda`, or leave out `smooth_folds`.
    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = 4, vcov = "HC1", estimator = "smooth",
        options = lp_options(smooth_bands = "smooth"))
    Condition
      Error in `lp()`:
      ! `smooth_bands = "smooth"` needs Newey-West standard errors.
      x `vcov` is "HC1".
      i The smooth response at each horizon combines the scores of all horizons of a shock date, which are serially correlated.
      i Leave `vcov` at `NULL` or use `"NW"`; set the bandwidth with `lp_options(nw_lag = )`.
    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = 4, horizons = 2, estimator = "smooth")
    Condition
      Error in `lp()`:
      ! `smooth_order = 3` needs at least 4 estimated horizons.
      x With `horizons = 2`, the smoothed responses have 3.
      i Any 3 horizons lie on a polynomial of degree 2, so the penalty would not change the estimates. Increase `horizons` or reduce `smooth_order`.
    Code
      lp(ir, outcome = FF, lags = 4, horizons = 3, identify = recursive(), estimator = "smooth")
    Condition
      Error in `lp()`:
      ! `smooth_order = 3` needs at least 4 estimated horizons.
      x With `horizons = 3`, the smoothed responses have 3.
      i Any 3 horizons lie on a polynomial of degree 2, so the penalty would not change the estimates. Increase `horizons` or reduce `smooth_order`.
    Code
      lp(ir[1:30, ], outcome = GDP_gap, shock = FF, lags = 4, horizons = 10,
      estimator = "smooth", options = lp_options(smooth_folds = 2))
    Condition
      Error in `lp()`:
      ! Too few observations for the cross-validation of `smooth_lambda`.
      x Without block 1 of 2, horizon 3 has 10 observations for 10 regressors.
      i Use more `smooth_folds`, so that each block is smaller, reduce `horizons` or `lags`, or fix `smooth_lambda`.
    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = 4, estimator = "lasso")
    Condition
      Error in `lp()`:
      ! `estimator` must be one of "ols", "bias_corrected", or "smooth", not "lasso".

---

    Code
      tidy(fit, significance = TRUE)
    Condition
      Error in `tidy()`:
      ! Significance bands are not available for `estimator = "smooth"`.
      i They show the spread of the ordinary estimate if the shock had no effect; the smooth estimate spreads less, since it borrows from the other horizons.
      i Use `significance = FALSE`, or estimate with `estimator = "ols"`.

# lp_options() checks the smooth settings

    Code
      lp_options(smooth_order = 0)
    Condition
      Error in `lp_options()`:
      ! `smooth_order` must be a positive whole number, not 0.
    Code
      lp_options(smooth_lambda = -1)
    Condition
      Error in `lp_options()`:
      ! `smooth_lambda` must contain non-negative numbers.
      i Use a single value to fix the smoothing, or several values for cross-validation to choose from.
    Code
      lp_options(smooth_lambda = c(1, NA))
    Condition
      Error in `lp_options()`:
      ! `smooth_lambda` must contain non-negative numbers.
      i Use a single value to fix the smoothing, or several values for cross-validation to choose from.
    Code
      lp_options(smooth_folds = 1)
    Condition
      Error in `lp_options()`:
      ! `smooth_folds` must be a whole number of at least 2.
      i Cross-validation predicts each block of shock dates from the others.
    Code
      lp_options(smooth_bands = "both")
    Condition
      Error in `lp_options()`:
      ! `smooth_bands` must be one of "ols" or "smooth", not "both".
      i Did you mean "smooth"?

---

    Code
      lp_options(smooth_order = 2, smooth_lambda = c(0.1, 1))
    Output
      <lp options>
        deterministic: constant
        sample:        varying
        nw_lag:        horizon h
        cluster:       unit
        smooth_order:  2
        smooth_lambda: 0.1, 1.0

# lp() warns when cross-validation picks the end of the grid

    Code
      fit <- lp(ir, outcome = GDP_gap, shock = FF, lags = 4, horizons = 12,
        estimator = "smooth", options = lp_options(smooth_lambda = c(10, 100)))
    Condition
      Warning in `lp()`:
      Cross-validation chose `smooth_lambda` at the end of the grid.
      x Response: GDP_gap to FF (smallest).
      i A value beyond the grid may predict better. Extend the grid with `lp_options(smooth_lambda = )`.

# print(), summary() and glance() show the smoothing

    Code
      fit
    Output
      Local projections: 1 outcome x 1 shock, horizons 0-8
      Identification: recursive (contemporaneous controls), yg -> pi -> ir; shock: ir
      Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
      Estimator: smooth local projections, order 2 | lambda 0.00562 (5-fold cross-validation over 35 values)
      Bands and standard errors: ordinary local projections
      Observations: 190 (h = 0) to 182 (h = 8)
      Equation: not shown, since the responses are smoothed across horizons (see model.frame())
      Use summary(), tidy() or autoplot() to inspect the results.
    Code
      summary(fit)
    Output
      Local projections: 1 outcome x 1 shock, horizons 0-8
      Identification: recursive (contemporaneous controls), yg -> pi -> ir; shock: ir
      Lags: 4 | Standard errors: HC1 | Bands: 68%, 90%
      Estimator: smooth local projections, order 2 | lambda 0.00562 (5-fold cross-validation over 35 values)
      Bands and standard errors: ordinary local projections
      Observations: 190 (h = 0) to 182 (h = 8)
      Equation: not shown, since the responses are smoothed across horizons (see model.frame())
      
      Responses to a shock in ir (standard errors):
                        yg
      h = 0  0.000 (0.000)
      h = 1  0.094 (0.278)
      h = 2 -0.958 (0.262)
      h = 3 -0.703 (0.350)
      h = 4 -0.559 (0.375)
      h = 5 -0.658 (0.372)
      h = 6 -0.398 (0.322)
      h = 7 -0.171 (0.312)
      h = 8 -0.277 (0.323)
      
      Smoothing per response:
       outcome shock horizons  lambda cv_error
            yg    ir      1-8 0.00562    12.51
      
      Diagnostics across horizons:
       outcome shock      nobs   r.squared
            yg    ir 182 - 190 0.10 - 0.32

---

    Code
      fixed
    Output
      Local projections: 2 outcomes x 1 shock, horizons 0-8
      Identification: recursive (contemporaneous controls), yg -> pi -> ir; shock: ir
      Lags: 4 | Standard errors: Newey-West (bandwidth 8) | Bands: 68%, 90%
      Estimator: smooth local projections, order 3 | lambda 0.1 (fixed)
      Bands and standard errors: smooth local projections
      Observations: 190 (h = 0) to 182 (h = 8)
      Equation: not shown, since the responses are smoothed across horizons (see model.frame())
      Use summary(), tidy() or autoplot() to inspect the results.


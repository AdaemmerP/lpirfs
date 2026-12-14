test_that("lp_estimate() and lp_variance() dispatch to the core", {
  des <- lag_design(ir_matrix(), p = 4, h = 3)
  des$time <- seq_len(nrow(des$X))
  fit <- lp_estimate(lp_ols(), des)
  expect_equal(fit, fit_design(des))

  expect_equal(lp_variance(lp_vcov_hc(type = "HC1"), fit, des, 3),
               vcov_targets(fit, "HC1"))
  expect_equal(lp_variance(lp_vcov_iid(), fit, des, 3),
               vcov_targets(fit, "iid"))
  # Bandwidth h unless set
  expect_equal(lp_variance(lp_vcov_nw(lag = NULL), fit, des, 3),
               vcov_targets(fit, "NW", L = 3))
  expect_equal(lp_variance(lp_vcov_nw(lag = 1L), fit, des, 3),
               vcov_targets(fit, "NW", L = 1))
})

test_that("abstract classes cannot be instantiated", {
  expect_error(lp_vcov())
  expect_error(lp_identification())
  expect_error(lp_estimator())
})

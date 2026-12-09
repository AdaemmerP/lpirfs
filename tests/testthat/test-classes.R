test_that("validators guard the internal settings objects", {
  q <- rlang::quo(NULL)
  expect_error(lp_recursive(order = q, method = "cholesky"), "@method")
  expect_error(lp_state(x = q, transition = "probit", lag = 1L,
                        labels = c("low", "high"), difference = FALSE),
               "@transition")
  expect_error(lp_state(x = q, transition = "logistic", lag = 1L,
                        labels = c("low", "high"), difference = FALSE),
               "@gamma")
  expect_error(lp_state(x = q, transition = "none", lag = 1L,
                        labels = "low", difference = FALSE),
               "@labels")
  expect_error(lp_panel(id = q, time = q, fe = "unit"), "@fe")
  expect_error(lp_lag_select(criterion = "AIC", max = 0L), "@max")
  expect_error(lp_vcov_hc(type = "HC3"), "@type")
  expect_error(lp_vcov_cluster(type = "threeway", cluster = "id"), "@type")
  expect_error(lp_vcov_nw(lag = 1.5), "@lag")
})

test_that("valid objects pass the validators", {
  q <- rlang::quo(NULL)
  expect_no_error(lp_recursive(order = q, method = "jorda"))
  expect_no_error(lp_state(x = q, transition = "logistic", gamma = 2,
                           lag = 1L, labels = c("low", "high"),
                           difference = FALSE))
  expect_no_error(lp_panel(id = q, time = q, fe = "twoways"))
  expect_no_error(lp_vcov_cluster(type = "twoway", cluster = "id"))
  expect_no_error(lp_vcov_nw())
})

test_that("identification_type() names the identification", {
  expect_equal(identification_type(NULL), "observed")
  expect_equal(identification_type(iv(z)), "iv")
  expect_equal(identification_type(recursive()), "recursive_controls")
  expect_equal(identification_type(recursive(method = "jorda")),
               "recursive_jorda")
})

# With Cholesky identification, the response of variable k to shock s is the
# linear combination b' d_s of the coefficients on the first lags. Its band
# is confint * sqrt(d_s' V d_s) (Jorda, 2005). The references below compute
# V with lm() and sandwich, independently of the package code.

ref_half_width <- function(res, endog_data, vcov_fun, regime = "lin") {
  specs <- res$specs
  K     <- specs$endog
  d     <- lpirfs:::get_mat_chol(specs$y_lin, specs$x_lin, endog_data, specs)

  if (regime == "lin") {
    y   <- specs$y_lin
    x   <- specs$x_lin
    idx <- 2:(K + 1)
  } else {
    y   <- specs$y_nl
    x   <- specs$x_nl
    s2  <- 2 + K * specs$lags_endog_nl
    idx <- if (regime == "s1") 2:(K + 1) else s2:(s2 + K - 1)
  }

  hw <- array(NA_real_, c(K, specs$hor, K))
  for (h in 1:specs$hor) {
    yy <- y[h:nrow(y), , drop = FALSE]
    xx <- x[1:(nrow(x) - h + 1), , drop = FALSE]
    for (k in 1:K) {
      fit <- stats::lm(yy[, k] ~ xx)
      V   <- vcov_fun(fit, h)[idx, idx]
      for (s in 1:K) {
        hw[k, h, s] <- specs$confint * sqrt(drop(t(d[, s]) %*% V %*% d[, s]))
      }
    }
  }
  hw
}

nw_vcov  <- function(fit, h) sandwich::NeweyWest(fit, lag = h, prewhite = FALSE,
                                                 adjust = FALSE)
ols_vcov <- function(fit, h) stats::vcov(fit)

test_that("lp_lin() bands use the variance of the linear combination", {
  endog_data <- interest_rules_var_data

  res <- lp_lin(endog_data, lags_endog_lin = 4, trend = 0, shock_type = 1,
                confint = 1.96, hor = 6, num_cores = 1)
  ref <- ref_half_width(res, endog_data, nw_vcov)
  expect_equal((res$irf_lin_up - res$irf_lin_mean)[, -1, ], ref,
               tolerance = 1e-8)
  expect_equal((res$irf_lin_mean - res$irf_lin_low)[, -1, ], ref,
               tolerance = 1e-8)

  res_ols <- lp_lin(endog_data, lags_endog_lin = 4, trend = 0, shock_type = 0,
                    confint = 1.65, hor = 6, use_nw = FALSE, num_cores = 1)
  expect_equal((res_ols$irf_lin_up - res_ols$irf_lin_mean)[, -1, ],
               ref_half_width(res_ols, endog_data, ols_vcov),
               tolerance = 1e-8)
})

test_that("lp_nl() bands use the variance of the linear combination", {
  endog_data <- interest_rules_var_data

  res <- lp_nl(endog_data, lags_endog_lin = 4, lags_endog_nl = 3, trend = 0,
               shock_type = 1, confint = 1.96, hor = 6,
               switching = endog_data$Infl, use_hp = TRUE, lambda = 1600,
               gamma = 3, num_cores = 1)

  expect_equal((res$irf_s1_up - res$irf_s1_mean)[, -1, ],
               ref_half_width(res, endog_data, nw_vcov, "s1"),
               tolerance = 1e-8)
  expect_equal((res$irf_s2_mean - res$irf_s2_low)[, -1, ],
               ref_half_width(res, endog_data, nw_vcov, "s2"),
               tolerance = 1e-8)
})

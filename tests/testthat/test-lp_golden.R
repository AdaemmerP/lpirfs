# lp() with recursive(method = "jorda") against lpirfs 0.2.5. The point
# estimates must agree; the bands against the variance d' V d of the linear
# combination of the first-lag coefficients (Jorda 2005).

# Responses as an array outcome x horizon x shock, the layout of 0.2.5.
irf_array <- function(fit, what = "estimate") {
  irf <- tidy(fit)
  out <- unique(irf$outcome)
  shk <- unique(irf$shock)
  arr <- array(NA_real_, c(length(out), max(irf$h) + 1, length(shk)))
  arr[cbind(match(irf$outcome, out), irf$h + 1, match(irf$shock, shk))] <-
    irf[[what]]
  arr
}

lp_jorda <- function(case) {
  a <- case$args
  det <- c("constant", "trend", "trend2")[a$trend + 1]
  lp(as.data.frame(a$endog_data), outcome = everything(),
     lags = a$lags_endog_lin, horizons = a$hor,
     identify = recursive(method = "jorda"),
     shock_size = if (a$shock_type == 0) "sd" else "unit",
     options = lp_options(deterministic = det, nw_lag = a$nw_lag))
}

expect_golden_jorda <- function(id, tolerance = 1e-8) {
  case <- golden_case(id)
  fit  <- lp_jorda(case)
  ref  <- golden_bands(id)

  expect_irf_equal(irf_array(fit), case$result$irf_lin_mean, tolerance)
  expect_irf_equal(fit@shock_matrix, ref$shock_matrix, tolerance)
  se_ref <- (ref$irf_lin_up - ref$irf_lin_mean) / case$args$confint
  expect_irf_equal(irf_array(fit, "std.error"), se_ref, tolerance)
  invisible(fit)
}

test_that("the method of Jorda (2005) reproduces lpirfs 0.2.5", {
  for (id in c("lin_example", "lin_trend_1", "lin_trend_2", "lin_nw_lag")) {
    expect_golden_jorda(id)
  }
})

test_that("the method of Jorda (2005) holds for a large, persistent system", {
  # Twelve lags of six persistent series in levels give regressors with a
  # condition number near 1e6, so that equivalent computations agree only
  # to about 1e-5. The responses are checked against lm() and sandwich at
  # full precision and against the reference values at that tolerance.
  fit <- expect_golden_jorda("lin_monetary_12", tolerance = 1e-5)

  sp <- fit@spec
  for (h in c(1, 6, 12)) {
    des <- build_designs(sp, h, 12, fit@shock_matrix)[[1]]
    C   <- des$C
    irf <- fit@irf[fit@irf$h == h, ]
    for (k in colnames(des$Y)[c(1, 6)]) {
      m <- lm(des$Y[, k] ~ des$X - 1)
      names(m$coefficients) <- colnames(des$X)
      V <- sandwich::NeweyWest(m, lag = h, prewhite = FALSE, adjust = FALSE)
      dimnames(V) <- list(colnames(des$X), colnames(des$X))
      expect_equal(irf$estimate[irf$outcome == k],
                   unname(drop(crossprod(C, coef(m)))), tolerance = 1e-10)
      expect_equal(irf$std.error[irf$outcome == k],
                   unname(sqrt(diag(t(C) %*% V %*% C))), tolerance = 1e-7)
    }
  }
})

test_that("a shock of one standard deviation is a column of the Cholesky factor", {
  # The reference scales column s by the standard deviation of the
  # reduced-form residual of variable s, sqrt(sum_j A[s, j]^2); lp() scales
  # by A[s, s], the standard deviation of the orthogonalised innovation, as
  # with recursive(method = "controls").
  case <- golden_case("lin_sd_shock")
  fit  <- lp_jorda(case)
  A    <- fit@shock_matrix
  expect_equal(A[upper.tri(A)], rep(0, 3))
  ratio <- sqrt(rowSums(A^2)) / diag(A)

  irf <- irf_array(fit)
  for (s in 1:3) irf[, , s] <- irf[, , s] * ratio[s]
  expect_irf_equal(irf, case$result$irf_lin_mean)
})

test_that("select_lags() chooses the lag length of the VAR as 0.2.5 does", {
  for (crit in c("AIC", "AICc", "BIC")) {
    case <- golden_case(paste0("lin_", crit))
    a <- case$args
    fit <- lp(as.data.frame(a$endog_data), outcome = everything(),
              lags = select_lags(crit, max = a$max_lags), horizons = 1,
              identify = recursive(method = "jorda"))
    # The impact responses are the shock matrix of the selected VAR.
    expect_irf_equal(irf_array(fit)[, 1, ], case$result$irf_lin_mean[, 1, ])
  }
})

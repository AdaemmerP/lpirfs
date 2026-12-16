test_that("OLS targets and coefficients match lm()", {
  y <- ir_matrix()
  for (h in c(0, 3, 12)) {
    des <- lag_design(y, p = 4, h = h)
    fit <- fit_design(des, method = "qr")
    for (k in seq_len(ncol(y))) {
      ref <- lm(.y ~ ., data = design_frame(des$X, des$Y[, k]))
      expect_equal(unname(fit$coef[, k]), unname(coef(ref)), tolerance = 1e-10)
      expect_equal(unname(fit$estimate[, k]), unname(coef(ref)[1 + 1:3]),
                   tolerance = 1e-10)
      expect_equal(unname(fit$stats[k, "r2"]), summary(ref)$r.squared,
                   tolerance = 1e-10)
      expect_equal(unname(fit$stats[k, "adj_r2"]), summary(ref)$adj.r.squared,
                   tolerance = 1e-10)
      expect_equal(unname(fit$stats[k, "f"]),
                   unname(summary(ref)$fstatistic["value"]), tolerance = 1e-10)
    }
  }
})

test_that("Cholesky and QR give the same fit", {
  des <- lag_design(ir_matrix(), p = 4, h = 2)
  f_qr <- fit_design(des, method = "qr")
  f_ch <- fit_design(des, method = "chol")
  expect_equal(f_ch$estimate, f_qr$estimate, tolerance = 1e-10)
  expect_equal(f_ch$psi, f_qr$psi, tolerance = 1e-10)
})

test_that("Cholesky falls back to QR for ill-conditioned designs", {
  des <- lag_design(ir_matrix(), p = 2, h = 0)
  # A quadratic trend in calendar units makes X'X badly conditioned.
  t <- seq_len(nrow(des$X)) + 1e4
  des$X <- cbind(des$X, trend = t, trend2 = t^2)
  des$C <- rbind(des$C, matrix(0, 2, ncol(des$C)))
  expect_null(fit_ols_chol(des))
  ref <- fit_design(des, method = "qr")
  expect_equal(fit_design(des, method = "chol")$estimate, ref$estimate)
})

test_that("2SLS matches AER::ivreg()", {
  skip_if_not_installed("AER")
  set.seed(2)
  n <- 300
  z1 <- rnorm(n); z2 <- rnorm(n); w <- rnorm(n); e <- rnorm(n)
  x  <- 0.8 * z1 + 0.4 * z2 + 0.5 * e + rnorm(n)
  y  <- cbind(y1 = 1 + 0.5 * x + 0.3 * w + e, y2 = -x + w + rnorm(n) + e)
  X  <- cbind(const = 1, x = x, w = w)
  Z  <- cbind(const = 1, z1 = z1, z2 = z2, w = w)
  C  <- matrix(c(0, 1, 0), 3, 1, dimnames = list(colnames(X), "x"))
  fit <- fit_design(list(X = X, Y = y, C = C, Z = Z, h = 0))

  for (k in 1:2) {
    ref <- AER::ivreg(y[, k] ~ x + w | z1 + z2 + w)
    expect_equal(unname(fit$coef[, k]), unname(coef(ref)), tolerance = 1e-10)
    expect_equal(fit$estimate[1, k], unname(coef(ref)["x"]), tolerance = 1e-10)
  }
})

test_that("2SLS from the QR of Z alone matches the two-stage fit", {
  set.seed(4)
  n <- 200
  w1 <- rnorm(n); w2 <- rnorm(n); z1 <- rnorm(n); z2 <- rnorm(n)
  e  <- rnorm(n)
  x1 <- 0.8 * z1 + 0.3 * z2 + 0.4 * w1 + 0.5 * e + rnorm(n)
  x2 <- -0.5 * z1 + 0.7 * z2 + 0.5 * e + rnorm(n)
  Y  <- cbind(y1 = 1 + 0.5 * x1 - x2 + w1 + e, y2 = x1 + w2 + rnorm(n))
  # One endogenous column, and two as with state()
  for (endo in list("x1", c("x1", "x2"))) {
    X <- cbind(const = 1, w1 = w1, w2 = w2, x1 = x1, x2 = x2)[
      , c("const", "w1", "w2", endo)]
    Z <- cbind(const = 1, w1 = w1, w2 = w2, z1 = z1, z2 = z2)
    C <- diag(ncol(X))[, -(1:3), drop = FALSE]
    dimnames(C) <- list(colnames(X), endo)
    des <- list(X = X, Y = Y, C = C, Z = Z, h = 0)
    # The instruments in another order take the general path
    slow <- des
    slow$Z <- Z[, c("z1", "const", "w1", "w2", "z2")]
    expect_false(is.null(fit_2sls_partial(des, qr(Z))))
    expect_null(fit_2sls_partial(slow, qr(slow$Z)))
    fast <- fit_design(des)
    ref  <- fit_design(slow)
    for (el in c("estimate", "psi", "G", "vcov_iid", "coef", "resid",
                 "first_stage_resid")) {
      expect_equal(fast[[el]], ref[[el]], tolerance = 1e-10)
    }
    expect_equal(first_stage_f(des, fast), first_stage_f(des),
                 tolerance = 1e-10)
  }
})

test_that("2SLS stops when the instruments do not identify the model", {
  set.seed(3)
  n <- 50
  X <- cbind(const = 1, x1 = rnorm(n), x2 = rnorm(n))
  Z <- cbind(const = 1, z = rnorm(n))
  C <- diag(3)[, 2, drop = FALSE]
  expect_snapshot(error = TRUE,
                  fit_design(list(X = X, Y = matrix(rnorm(n)), C = C, Z = Z)))
})

test_that("nested QR matches one lm() per shock and outcome", {
  y <- ir_matrix()
  for (h in c(1, 4, 12)) {
    des <- nested_design(y, p = 4, h = h)
    fit <- fit_design(des)
    for (s in 1:3) {
      j <- des$nested$shock_cols[s]
      Xs <- des$X[, seq_len(j), drop = FALSE]
      for (k in 1:3) {
        ref <- lm(.y ~ ., data = design_frame(Xs, des$Y[, k]))
        expect_equal(fit$estimate[s, k], unname(coef(ref)[j]), tolerance = 1e-10)
        expect_equal(unname(fit$stats[[s]][k, "r2"]), summary(ref)$r.squared,
                     tolerance = 1e-10)
      }
      # Standard deviation of y_s,t given the variables before it
      aux <- lm(.y ~ ., data = design_frame(des$X[, seq_len(j - 1), drop = FALSE],
                                            des$X[, j]))
      expect_equal(unname(fit$sigma[s]), summary(aux)$sigma, tolerance = 1e-10)
    }
  }
})

test_that("nested QR sets the responses at h = 0 exactly", {
  fit <- fit_design(nested_design(ir_matrix(), p = 4, h = 0))
  expect_identical(diag(fit$estimate), c(GDP_gap = 1, Infl = 1, FF = 1))
  expect_identical(fit$estimate[lower.tri(fit$estimate)], rep(0, 3))
  for (s in 1:3) {
    expect_true(all(fit$psi[, s, seq_len(s)] == 0))
  }
  # Variables ordered after the shock still respond at h = 0.
  ref <- lm(.y ~ ., data = design_frame(
    nested_design(ir_matrix(), 4, 0)$X[, 1:14], ir_matrix()[5:193, "FF"]))
  expect_equal(fit$estimate["GDP_gap", "FF"], unname(coef(ref)[14]),
               tolerance = 1e-10)
})

test_that("collinear regressors are dropped with a warning", {
  des <- lag_design(ir_matrix(), p = 2, h = 1)
  des$X <- cbind(des$X, copy = des$X[, "Infl_l1"] + des$X[, "FF_l1"])
  des$C <- rbind(des$C, copy = c(0, 0, 0))
  des$C <- cbind(des$C, on_copy = c(rep(0, nrow(des$C) - 1), 1))

  expect_snapshot(fit <- fit_design(des))
  expect_true(all(is.na(fit$estimate["on_copy", ])))
  ref <- fit_design(lag_design(ir_matrix(), p = 2, h = 1))
  expect_equal(fit$estimate[1:3, ], ref$estimate)
})

test_that("a shock collinear with earlier variables stops the nested fit", {
  des <- nested_design(ir_matrix(), p = 2, h = 1)
  j <- des$nested$shock_cols[3]
  des$X[, j] <- des$X[, j - 1] * 2
  expect_snapshot(error = TRUE, fit_design(des))
})

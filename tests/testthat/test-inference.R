# Covariance of the targets C' V C from a sandwich estimator on lm()
target_vcov <- function(V, C) unname(t(C) %*% V %*% C)

test_that("HC0 and HC1 match sandwich::vcovHC()", {
  skip_if_not_installed("sandwich")
  des <- lag_design(ir_matrix(), p = 4, h = 3)
  fit <- fit_design(des)
  for (type in c("HC0", "HC1")) {
    V <- vcov_targets(fit, type)
    for (k in 1:3) {
      ref <- lm(.y ~ ., data = design_frame(des$X, des$Y[, k]))
      expect_equal(unname(V[, , k]),
                   target_vcov(sandwich::vcovHC(ref, type = type), des$C),
                   tolerance = 1e-10)
    }
  }
})

test_that("NW matches sandwich::NeweyWest() without prewhitening or adjustment", {
  skip_if_not_installed("sandwich")
  for (h in c(0, 4, 8)) {
    des <- lag_design(ir_matrix(), p = 4, h = h)
    fit <- fit_design(des)
    V <- vcov_targets(fit, "NW", L = h)
    for (k in 1:3) {
      ref <- lm(.y ~ ., data = design_frame(des$X, des$Y[, k]))
      nw  <- sandwich::NeweyWest(ref, lag = h, prewhite = FALSE, adjust = FALSE)
      expect_equal(unname(V[, , k]), target_vcov(nw, des$C), tolerance = 1e-10)
    }
  }
})

test_that("the variance of a linear combination is d' V d", {
  skip_if_not_installed("sandwich")
  des <- lag_design(ir_matrix(), p = 4, h = 5)
  d <- c(1, -0.08, 0.25)
  des$C <- des$C %*% cbind(jorda = d)
  fit <- fit_design(des)
  V <- vcov_targets(fit, "NW", L = 5)
  for (k in 1:3) {
    ref <- lm(.y ~ ., data = design_frame(des$X, des$Y[, k]))
    nw  <- sandwich::NeweyWest(ref, lag = 5, prewhite = FALSE, adjust = FALSE)
    b   <- coef(ref)[1 + 1:3]
    Vb  <- nw[1 + 1:3, 1 + 1:3]
    expect_equal(fit$estimate[1, k], sum(b * d), tolerance = 1e-10)
    expect_equal(V[1, 1, k], drop(t(d) %*% Vb %*% d), tolerance = 1e-10)
  }
})

test_that("HC1 of the nested QR matches lm() and sandwich per shock", {
  skip_if_not_installed("sandwich")
  des <- nested_design(ir_matrix(), p = 4, h = 6)
  fit <- fit_design(des)
  se  <- se_targets(vcov_targets(fit, "HC1"))
  for (s in 1:3) {
    j  <- des$nested$shock_cols[s]
    Xs <- des$X[, seq_len(j), drop = FALSE]
    for (k in 1:3) {
      ref <- lm(.y ~ ., data = design_frame(Xs, des$Y[, k]))
      expect_equal(se[s, k], sqrt(sandwich::vcovHC(ref, type = "HC1")[j, j]),
                   tolerance = 1e-10)
    }
  }
})

test_that("the set responses at h = 0 have zero standard errors", {
  fit <- fit_design(nested_design(ir_matrix(), p = 4, h = 0))
  se  <- se_targets(vcov_targets(fit, "HC1"))
  # Rows are shocks, columns outcomes: outcomes ordered up to the shock are set.
  expect_identical(se[lower.tri(se, diag = TRUE)], rep(0, 6))
  expect_true(all(se[upper.tri(se)] > 0))
})

# Panel data for the cluster estimators
sim_small_panel <- function() {
  set.seed(4)
  N <- 30; T <- 25
  d <- expand.grid(time = seq_len(T), id = seq_len(N))
  a <- rnorm(N)[d$id]; b <- rnorm(T)[d$time]
  d$x <- rnorm(N * T) + 0.5 * b
  d$w <- rnorm(N * T)
  d$y <- 1 + 0.7 * d$x - 0.3 * d$w + a + b + rnorm(N * T)
  d
}

panel_fit <- function(d) {
  X <- cbind(const = 1, x = d$x, w = d$w)
  C <- matrix(c(0, 1, 0), 3, 1, dimnames = list(colnames(X), "x"))
  fit_design(list(X = X, Y = cbind(y = d$y), C = C, h = 0))
}

test_that("cluster matches sandwich::vcovCL() with HC1 adjustment", {
  skip_if_not_installed("sandwich")
  d   <- sim_small_panel()
  fit <- panel_fit(d)
  ref <- lm(y ~ x + w, data = d)
  V   <- vcov_targets(fit, "cluster", cluster = d$id)
  expect_equal(V[1, 1, 1],
               sandwich::vcovCL(ref, cluster = ~id, type = "HC1")["x", "x"],
               tolerance = 1e-10)
})

test_that("twoway and DK match fixest::feols() without fixed effects", {
  skip_if_not_installed("fixest")
  d   <- sim_small_panel()
  fit <- panel_fit(d)
  fe  <- fixest::feols(y ~ x + w, data = d, panel.id = ~ id + time)

  V <- vcov_targets(fit, "twoway", cluster = d$id, time = d$time)
  expect_equal(V[1, 1, 1], unname(vcov(fe, vcov = ~ id + time)["x", "x"]),
               tolerance = 1e-10)

  V <- vcov_targets(fit, "DK", time = d$time, L = 2)
  ref <- vcov(fe, vcov = fixest::DK(2), ssc = fixest::ssc(adj = FALSE,
                                                          cluster.adj = FALSE))
  expect_equal(V[1, 1, 1], unname(ref["x", "x"]), tolerance = 1e-10)
})

test_that("influence functions aggregate to the level of the estimator", {
  d   <- sim_small_panel()
  fit <- panel_fit(d)
  P   <- matrix(fit$psi[, , 1], ncol = 1)
  agg <- aggregate_influence(P, d$time)
  expect_equal(nrow(agg), 25)
  expect_equal(sum(agg), sum(P))
  expect_equal(vcov_targets(fit, "DK", time = d$time, L = 0)[1, 1, 1],
               sum(agg^2))
})

test_that("iid matches vcov() of lm() and AER::ivreg()", {
  des <- lag_design(ir_matrix(), p = 4, h = 2)
  fit <- fit_design(des)
  V   <- vcov_targets(fit, "iid")
  for (k in 1:3) {
    ref <- lm(.y ~ ., data = design_frame(des$X, des$Y[, k]))
    expect_equal(unname(V[, , k]), target_vcov(vcov(ref), des$C),
                 tolerance = 1e-10)
  }

  # Nested regressions: one classical variance per shock and outcome
  des <- nested_design(ir_matrix(), p = 4, h = 3)
  fit <- fit_design(des)
  se  <- se_targets(vcov_targets(fit, "iid"))
  for (s in 1:3) {
    j <- des$nested$shock_cols[s]
    for (k in 1:3) {
      ref <- lm(.y ~ ., data = design_frame(des$X[, seq_len(j)], des$Y[, k]))
      expect_equal(se[s, k], sqrt(vcov(ref)[j, j]), tolerance = 1e-10)
    }
  }

  skip_if_not_installed("AER")
  set.seed(5)
  n <- 200
  z <- rnorm(n); e <- rnorm(n)
  x <- z + 0.5 * e + rnorm(n)
  y <- 1 + 2 * x + e
  fit <- fit_design(list(X = cbind(const = 1, x = x), Y = cbind(y = y),
                         C = cbind(x = c(0, 1)), Z = cbind(const = 1, z = z)))
  ref <- AER::ivreg(y ~ x | z)
  expect_equal(vcov_targets(fit, "iid")[1, 1, 1], vcov(ref)["x", "x"],
               tolerance = 1e-10)
})

test_that("Newey-West pairs observations by their distance in time", {
  # A missing value in the middle of the series removes regressions; the
  # autocovariances still pair observations l periods apart, with zero for
  # the missing ones (Parzen 1963). sandwich::NeweyWest() would pair them by
  # their position in the sample instead.
  ir <- interest_rules_var_data
  ir$Infl[100] <- NA
  fit <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 3,
            controls = Infl, vcov = "NW")
  d <- data.frame(t = seq_len(nrow(ir)), one = 1, ir)
  for (h in 1:3) {
    f <- fixest::feols(
      stats::as.formula(sprintf(
        "f(GDP_gap, %d) ~ FF + l(GDP_gap, 1:2) + l(FF, 1:2) + l(Infl, 1:2)", h)),
      d, panel.id = ~ one + t, notes = FALSE)
    X  <- stats::model.matrix(f)
    tt <- d$t[fixest::obs(f)]
    expect_true(any(diff(tt) > 1))
    S  <- matrix(0, max(tt) - min(tt) + 1, ncol(X))
    S[tt - min(tt) + 1, ] <- X * stats::resid(f)
    B  <- solve(crossprod(X))
    V  <- B %*% nw_meat(S, h) %*% B
    j  <- match("FF", colnames(X))
    row <- fit@irf[fit@irf$h == h, ]
    expect_equal(row$estimate, unname(stats::coef(f)["FF"]), tolerance = 1e-8)
    expect_equal(row$std.error, sqrt(V[j, j]), tolerance = 1e-8)
  }
})

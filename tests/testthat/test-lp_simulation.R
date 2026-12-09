# Lag-augmented local projections with heteroskedasticity-robust standard
# errors have bands with correct coverage when the lags cover the lag order
# of the system (Montiel Olea and Plagborg-Moller 2021). VAR(2) with three
# variables, T = 200, recursive identification, 4 lags, 500 replications.

test_that("recursive() recovers the responses of a VAR(2) with valid bands", {
  skip_on_cran()

  K <- 3
  H <- 8
  A1 <- matrix(c(0.5, 0.1, 0.0,
                 0.2, 0.4, 0.1,
                -0.1, 0.2, 0.3), K, byrow = TRUE)
  A2 <- diag(c(0.1, 0.1, 0.2))
  # Impact matrix with unit diagonal: responses to unit orthogonalised shocks
  B <- matrix(c(1.0,  0.0, 0,
                0.5,  1.0, 0,
                0.3, -0.4, 1), K, byrow = TRUE)

  companion <- rbind(cbind(A1, A2), cbind(diag(K), matrix(0, K, K)))
  true <- array(NA_real_, c(K, H + 1, K))
  P <- diag(2 * K)
  for (h in 0:H) {
    true[, h + 1, ] <- P[1:K, 1:K] %*% B
    P <- P %*% companion
  }

  sim_var <- function(n, burn = 100) {
    e <- matrix(stats::rnorm((n + burn) * K), ncol = K) %*% t(B)
    y <- matrix(0, n + burn, K)
    for (t in 3:(n + burn)) {
      y[t, ] <- A1 %*% y[t - 1, ] + A2 %*% y[t - 2, ] + e[t, ]
    }
    stats::setNames(as.data.frame(y[-seq_len(burn), ]), c("y1", "y2", "y3"))
  }

  set.seed(20261209)
  vars <- c("y1", "y2", "y3")
  reps <- 500
  cover <- err <- NULL
  for (r in seq_len(reps)) {
    fit <- lp(sim_var(200), outcome = c(y1, y2, y3), lags = 4, horizons = H,
              identify = recursive(), level = 0.9)
    td <- tidy(fit)
    est <- td$std.error > 0   # responses set at h = 0 are exact
    tr <- true[cbind(match(td$outcome, vars), td$h + 1,
                     match(td$shock, vars))]
    cover <- rbind(cover, (td$conf.low <= tr & tr <= td$conf.high)[est])
    err   <- rbind(err, (td$estimate - tr)[est])
  }
  h <- td$h[est]

  coverage <- tapply(colMeans(cover), h, mean)
  expect_true(mean(cover) > 0.85 && mean(cover) < 0.95)
  expect_true(all(coverage > 0.85 & coverage < 0.95))
  # Mean errors are small relative to the sampling variation.
  expect_lt(max(abs(colMeans(err)) / apply(err, 2, stats::sd)), 0.5)
})

# State-dependent impact, y_t = 0.7 y_{t-1} + (1 + D_{t-1}) s_t + e_t, with an
# exogenous Markov state D. The response to s in regime d at horizon h is
# (1 + d) 0.7^h, so the difference between the regimes is 0.7^h.
test_that("state() recovers the difference between the regimes", {
  skip_on_cran()

  H <- 8
  sim_state <- function(n, burn = 100) {
    m <- n + burn
    D <- numeric(m)
    for (t in 2:m) D[t] <- stats::rbinom(1, 1, if (D[t - 1] == 1) 0.9 else 0.1)
    s <- stats::rnorm(m)
    e <- stats::rnorm(m)
    y <- numeric(m)
    for (t in 2:m) y[t] <- 0.7 * y[t - 1] + (1 + D[t - 1]) * s[t] + e[t]
    i <- -seq_len(burn)
    data.frame(y = y[i], s = s[i], D = D[i])
  }

  set.seed(20261210)
  reps <- 300
  cover <- err <- NULL
  for (r in seq_len(reps)) {
    fit <- lp(sim_state(300), outcome = y, shock = s, lags = 2, horizons = H,
              state = state(D == 1, difference = TRUE), level = 0.9)
    td <- tidy(fit)
    td <- td[td$state == "difference", ]
    tr <- 0.7^td$h
    cover <- rbind(cover, td$conf.low <= tr & tr <= td$conf.high)
    err   <- rbind(err, td$estimate - tr)
  }

  expect_true(mean(cover) > 0.8 && mean(cover) < 0.95)
  expect_lt(max(abs(colMeans(err)) / apply(err, 2, stats::sd)), 0.2)
})

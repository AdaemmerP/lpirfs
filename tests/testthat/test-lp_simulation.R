# Lag-augmented local projections with heteroskedasticity-robust standard
# errors have bands with correct coverage when the lags cover the lag order
# of the system (Montiel Olea and Plagborg-Moller 2021). VAR(2) with three
# variables, T = 200, recursive identification, 4 lags, 500 replications.
# Sup-t bands cover the whole response with the given probability (Montiel
# Olea and Plagborg-Moller 2019).

# The VAR(2) and its responses to unit orthogonalised shocks up to H.
var2_model <- function(H) {
  K <- 3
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

  sim <- function(n, burn = 100) {
    e <- matrix(stats::rnorm((n + burn) * K), ncol = K) %*% t(B)
    y <- matrix(0, n + burn, K)
    for (t in 3:(n + burn)) {
      y[t, ] <- A1 %*% y[t - 1, ] + A2 %*% y[t - 2, ] + e[t, ]
    }
    stats::setNames(as.data.frame(y[-seq_len(burn), ]), c("y1", "y2", "y3"))
  }
  list(true = true, sim = sim)
}

test_that("recursive() recovers the responses of a VAR(2) with valid bands", {
  skip_on_cran()

  H <- 8
  model <- var2_model(H)
  true <- model$true
  sim_var <- model$sim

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

test_that("sup-t bands cover the responses of a VAR(2) at all horizons", {
  skip_on_cran()

  H <- 8
  model <- var2_model(H)
  vars <- c("y1", "y2", "y3")
  set.seed(20261211)
  reps <- 500
  cover <- NULL
  for (r in seq_len(reps)) {
    fit <- lp(model$sim(200), outcome = c(y1, y2, y3), lags = 4,
              horizons = H, identify = recursive(), level = 0.9,
              bands = "supt")
    td <- tidy(fit)
    tr <- model$true[cbind(match(td$outcome, vars), td$h + 1,
                           match(td$shock, vars))]
    inside <- td$conf.low <= tr & tr <= td$conf.high
    # A family is covered if its band contains the response at all horizons.
    cover <- rbind(cover, tapply(inside, paste(td$outcome, td$shock), all))
  }
  expect_true(mean(cover) > 0.85 && mean(cover) < 0.95)
})

# The recursive VAR bootstrap with percentile-t bands (Montiel Olea and
# Plagborg-Moller 2021, Section 5) in the same VAR(2): pointwise bands and
# sup-t bands from the bootstrap t statistics (Montiel Olea and
# Plagborg-Moller 2019, Algorithm 2).
test_that("bootstrap bands cover the responses of a VAR(2)", {
  skip_on_cran()

  H <- 8
  model <- var2_model(H)
  vars <- c("y1", "y2", "y3")
  set.seed(20261212)
  reps <- 500
  pointwise <- supt <- NULL
  for (r in seq_len(reps)) {
    fit <- lp(
      model$sim(200),
      outcome = c(y1, y2, y3),
      lags = 4,
      horizons = H,
      identify = recursive(),
      level = 0.9,
      bands = "supt",
      inference = "bootstrap",
      options = lp_options(boot_reps = 299, threads = 2)
    )
    irf <- fit@irf
    tr <- model$true[cbind(match(irf$outcome, vars), irf$h + 1,
                           match(irf$shock, vars))]
    band <- boot_limits(fit, 0.9)
    inside <- band$low <= tr & tr <= band$high
    supt <- rbind(supt, tapply(inside, paste(irf$outcome, irf$shock), all))
    fit@spec@bands <- "pointwise"
    band <- boot_limits(fit, 0.9)
    est <- irf$std.error > 0 # responses set at h = 0 are exact
    pointwise <- rbind(pointwise, (band$low <= tr & tr <= band$high)[est])
  }
  coverage <- tapply(colMeans(pointwise), irf$h[est], mean)
  expect_true(mean(pointwise) > 0.85 && mean(pointwise) < 0.95)
  expect_true(all(coverage > 0.85 & coverage < 0.95))
  expect_true(mean(supt) > 0.85 && mean(supt) < 0.95)
})

# Monte Carlo of Inoue, Jorda and Kuersteiner (2026, Section 6.3 and
# Figure 5; Figure5.do)
# without an effect: y_t = 0.75 y_{t-1} + u_t, s_t = 0.5 s_{t-1} -
# 0.25 y_{t-1} + z_t + v_t, the shock s instrumented by z. The null of no
# effect at any of the horizons 0 to 8 is rejected when an estimate lies
# outside its significance band at 95%. With T = 500 the authors report a
# rejection rate of 0.038; with T = 100 the Newey-West step with 8 lags
# gives about 0.10 in their simulation as well.
test_that("significance bands reject no effect at most at their level", {
  skip_on_cran()

  sim <- function(n, burn = 500) {
    m <- n + burn
    z <- stats::rnorm(m)
    u <- stats::rnorm(m)
    v <- stats::rnorm(m)
    y <- s <- numeric(m)
    for (t in 2:m) {
      y[t] <- 0.75 * y[t - 1] + u[t]
      s[t] <- 0.5 * s[t - 1] - 0.25 * y[t - 1] + z[t] + v[t]
    }
    i <- -seq_len(burn)
    data.frame(y = y[i], s = s[i], z = z[i])
  }

  set.seed(20261212)
  reps <- 1000
  reject <- vapply(seq_len(reps), function(r) {
    fit <- lp(sim(500), outcome = y, shock = s, lags = 1, horizons = 8,
              identify = iv(z), level = 0.95)
    td <- tidy(fit, significance = TRUE)
    any(td$estimate < td$sig.low | td$estimate > td$sig.high)
  }, logical(1))
  expect_lte(mean(reject), 0.05 + 3 * sqrt(0.05 * 0.95 / reps))
})

# Smoothing reduces the mean squared error of the response when the true
# response is smooth (Barnichon and Brownlees 2019, Section III and Table 1):
# DGP (A), T = 100, penalty order 2, 5-fold cross-validation.
test_that("smooth local projections have a lower MSE in a smooth DGP", {
  skip_on_cran()

  dgp <- smooth_dgp(H = 20)
  set.seed(20261211)
  reps <- 100
  mse <- replicate(reps, {
    x <- dgp$sim(100)
    est <- vapply(c("ols", "smooth"), function(estimator) {
      fit <- suppressWarnings(lp(
        x,
        outcome = c(yg, pi, ir),
        shock = ir,
        lags = 4,
        horizons = 20,
        identify = recursive(),
        estimator = estimator,
        options = if (estimator == "smooth") {
          lp_options(smooth_order = 2)
        } else {
          lp_options()
        }
      ))
      td <- tidy(fit)
      td$estimate[td$outcome == "yg"]
    }, numeric(21))
    colSums((est - dgp$true)^2)
  })
  expect_lt(mean(mse["smooth", ]), 0.8 * mean(mse["ols", ]))
})

# AR(1) example of Herbst and Johannsen (2024, Section 3.2, eq. 5) with
# theta_0 = 1, unit variances and y[t - 1] as the only control: the mean bias
# of the ordinary response is close to the approximate bias of their eq. (6)
# (Figure 2), and the correction reduces it at every horizon h >= 2
# (Figure 3). data-raw/sim_bias_correction.R runs the full design with 5000
# replications.
test_that("the bias correction reduces the bias in the AR(1) of Herbst and Johannsen", {
  skip_on_cran()

  rho <- 0.95
  T <- 100
  H <- 20
  reps <- 1000
  set.seed(20261211)
  est <- replicate(reps, {
    eps <- stats::rnorm(T)
    nu <- stats::rnorm(T)
    y <- as.numeric(stats::filter(eps + nu, rho, method = "recursive",
                                  init = stats::rnorm(1, sd = sqrt(2 / (1 - rho^2)))))
    fit <- lp(
      data.frame(y = y, eps = eps),
      outcome = y,
      shock = eps,
      lags = 1,
      horizons = H,
      estimator = "bias_corrected",
      options = lp_options(shock_lags = FALSE)
    )
    c(fit@estimator_info$ols$estimate, fit@irf$estimate)
  })
  truth <- rho^(0:H)
  err_ols <- est[1:(H + 1), ] - truth
  err_bcc <- est[(H + 2):(2 * H + 2), ] - truth
  h <- 0:H
  approx <- -1 / (T - h) * ((1 - rho^h) / (1 - rho) + h * rho^h)
  bias_ols <- rowMeans(err_ols)
  se_ols <- apply(err_ols, 1, stats::sd) / sqrt(reps)
  bias_bcc <- rowMeans(err_bcc)
  k <- h >= 1
  expect_true(all(abs(bias_ols[k] - approx[k]) <=
                    0.25 * abs(approx[k]) + 3 * se_ols[k]))
  expect_true(all(abs(bias_bcc[h >= 2]) < abs(bias_ols[h >= 2])))
})

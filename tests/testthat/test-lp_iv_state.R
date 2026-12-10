ag <- as.data.frame(ag_data)
n_ag <- nrow(ag)

# Columns of the regressions at horizon h for the example of instruments
# (shock Gov, instrument Gov_shock_mean, outcome GDP, 2 lags) by hand.
iv_frame <- function(h, p = 2) {
  t <- (p + 1):(n_ag - h)
  d <- data.frame(y = ag$GDP[t + h], s = ag$Gov[t], z = ag$Gov_shock_mean[t])
  for (l in seq_len(p)) {
    d[[paste0("y", l)]] <- ag$GDP[t - l]
    d[[paste0("s", l)]] <- ag$Gov[t - l]
    d[[paste0("z", l)]] <- ag$Gov_shock_mean[t - l]
  }
  d
}

test_that("iv() matches AER::ivreg() and sandwich", {
  skip_if_not_installed("AER")
  skip_if_not_installed("sandwich")
  fit <- lp(ag, outcome = GDP, shock = Gov, lags = 2, horizons = 3,
            identify = iv(Gov_shock_mean), vcov = "HC1")
  fit_nw <- lp(ag, outcome = GDP, shock = Gov, lags = 2, horizons = 3,
               identify = iv(Gov_shock_mean), vcov = "NW")
  for (h in c(0, 3)) {
    d <- iv_frame(h)
    m <- AER::ivreg(y ~ s + y1 + s1 + z1 + y2 + s2 + z2 |
                      z + y1 + s1 + z1 + y2 + s2 + z2, data = d)
    r <- fit@irf[fit@irf$h == h, ]
    expect_equal(r$estimate, unname(coef(m)["s"]))
    expect_equal(r$std.error,
                 unname(sqrt(sandwich::vcovHC(m, type = "HC1")["s", "s"])))
    nw <- sandwich::NeweyWest(m, lag = h, prewhite = FALSE, adjust = FALSE)
    expect_equal(fit_nw@irf$std.error[fit_nw@irf$h == h],
                 unname(sqrt(nw["s", "s"])))

    # First stage: F statistic of the excluded instrument
    weak <- summary(m, diagnostics = TRUE)$diagnostics["Weak instruments",
                                                        "statistic"]
    expect_equal(glance(fit)$first_stage_F[glance(fit)$h == h], weak)
  }
})

test_that("state() interacts all regressors except the constant", {
  skip_if_not_installed("sandwich")
  st <- state(GDP_MA - 0.8, transition = "logistic", gamma = 3,
              labels = c("recession", "expansion"), difference = TRUE)
  fit <- lp(ag, outcome = GDP, shock = Gov_shock_mean, lags = 2,
            horizons = 2, state = st, vcov = "HC1")

  w <- c(NA, 1 / (1 + exp(-3 * (ag$GDP_MA - 0.8))))[seq_len(n_ag)]
  for (h in c(0, 2)) {
    t <- 3:(n_ag - h)
    x <- cbind(s = ag$Gov_shock_mean[t],
               y1 = ag$GDP[t - 1], s1 = ag$Gov_shock_mean[t - 1],
               y2 = ag$GDP[t - 2], s2 = ag$Gov_shock_mean[t - 2])
    X <- cbind(x * (1 - w[t]), x * w[t])
    colnames(X) <- c(paste0(colnames(x), "_lo"), paste0(colnames(x), "_hi"))
    m <- lm(ag$GDP[t + h] ~ X)
    V <- sandwich::vcovHC(m, type = "HC1")
    i <- c("Xs_lo", "Xs_hi")
    cvec <- c(-1, 1)

    r <- fit@irf[fit@irf$h == h, ]
    expect_equal(r$state, c("recession", "expansion", "difference"))
    expect_equal(r$estimate,
                 unname(c(coef(m)[i], sum(cvec * coef(m)[i]))))
    expect_equal(r$std.error,
                 unname(sqrt(c(diag(V[i, i]),
                               drop(t(cvec) %*% V[i, i] %*% cvec)))))
  }
})

test_that("high values of the state variable belong to labels[2]", {
  set.seed(5)
  n <- 400
  x <- rnorm(n)
  s <- rnorm(n)
  y <- ifelse(c(NA, x[-n]) > 0, 2, 0.5) * s + rnorm(n, sd = 0.1)
  d <- data.frame(y = y, s = s, x = x)
  for (st in list(state(x > 0), state(x, transition = "logistic",
                                       gamma = 20))) {
    fit <- lp(d[-1, ], outcome = y, shock = s, lags = 1, horizons = 0,
              state = st)
    est <- fit@irf$estimate
    expect_equal(fit@irf$state, c("low", "high"))
    expect_true(est[2] > 1.8 && est[1] < 0.7)
  }
})

test_that("state() with recursive() estimates each regime in the nested regression", {
  skip_if_not_installed("sandwich")
  ir <- interest_rules_var_data
  st <- state(GDP_gap > 0, lag = 0, difference = TRUE)
  fit <- lp(ir, outcome = c(GDP_gap, Infl, FF), lags = 2, horizons = 2,
            identify = recursive(), state = st, vcov = "HC1")

  n <- nrow(ir)
  w <- as.numeric(ir$GDP_gap > 0)
  h <- 2
  t <- 3:(n - h)
  lags <- do.call(cbind, lapply(1:2, function(l) {
    as.matrix(ir[t - l, c("GDP_gap", "Infl", "FF")])
  }))
  # Shock Infl: lags and GDP_gap in t in both regimes, then Infl in t
  x <- cbind(lags, g = ir$GDP_gap[t], i = ir$Infl[t])
  X <- cbind(x * (1 - w[t]), x * w[t])
  colnames(X) <- c(paste0("lo", seq_len(ncol(x))), paste0("hi", seq_len(ncol(x))))
  m <- lm(ir$FF[t + h] ~ X)
  V <- sandwich::vcovHC(m, type = "HC1")
  i <- paste0("X", c("lo", "hi"), ncol(x))

  r <- fit@irf[fit@irf$h == h & fit@irf$outcome == "FF" &
                 fit@irf$shock == "Infl", ]
  expect_equal(r$estimate[1:2], unname(coef(m)[i]))
  expect_equal(r$std.error[1:2], unname(sqrt(diag(V[i, i]))))
  expect_equal(r$estimate[3], unname(diff(coef(m)[i])))

  # At h = 0 the shock moves itself one for one in both regimes.
  h0 <- fit@irf[fit@irf$h == 0 & fit@irf$outcome == "Infl" &
                  fit@irf$shock == "Infl", ]
  expect_equal(h0$estimate, c(1, 1, 0))
  expect_equal(h0$std.error, c(0, 0, 0))
})

test_that("iv() with state() instruments the shock in each regime", {
  skip_if_not_installed("AER")
  skip_if_not_installed("sandwich")
  st <- state(GDP_MA - 0.8, transition = "logistic", gamma = 3)
  fit <- lp(ag, outcome = GDP, shock = Gov, lags = 1, horizons = 1,
            identify = iv(Gov_shock_mean), state = st, vcov = "HC0")

  w <- c(NA, 1 / (1 + exp(-3 * (ag$GDP_MA - 0.8))))[seq_len(n_ag)]
  h <- 1
  t <- 2:(n_ag - h)
  x <- cbind(s = ag$Gov[t], y1 = ag$GDP[t - 1], s1 = ag$Gov[t - 1],
             z1 = ag$Gov_shock_mean[t - 1])
  z <- cbind(z = ag$Gov_shock_mean[t], x[, -1])
  X <- cbind(x * (1 - w[t]), x * w[t])
  Z <- cbind(z * (1 - w[t]), z * w[t])
  colnames(X) <- paste0("x", 1:8)
  colnames(Z) <- paste0("z", 1:8)
  d <- data.frame(y = ag$GDP[t + h], X, Z)
  m <- AER::ivreg(stats::reformulate(
    paste(paste(colnames(X), collapse = " + "), "|",
          paste(colnames(Z), collapse = " + ")), response = "y"), data = d)
  V <- sandwich::vcovHC(m, type = "HC0")
  i <- c("x1", "x5")
  r <- fit@irf[fit@irf$h == h, ]
  expect_equal(r$estimate, unname(coef(m)[i]))
  expect_equal(r$std.error, unname(sqrt(diag(V[i, i]))))
  expect_equal(glance(fit)$state[glance(fit)$h == h], c("low", "high"))
})

test_that("print() describes instruments and states", {
  expect_snapshot({
    lp(ag, outcome = GDP, shock = Gov, lags = 4, horizons = 8,
       identify = iv(Gov_shock_mean))
    lp(ag[-(1:6), ], outcome = c(Gov, Tax, GDP), shock = Gov_shock_mean,
       lags = 4, controls = GDP_MA, horizons = 20,
       state = state(GDP_MA - 0.8, transition = "logistic", gamma = 3,
                     labels = c("recession", "expansion")))
  })
})

test_that("autoplot() draws each regime in its own colour", {
  fit <- lp(ag[-(1:6), ], outcome = c(Gov, GDP), shock = Gov_shock_mean,
            lags = 4, controls = GDP_MA, horizons = 8,
            state = state(GDP_MA - 0.8, transition = "logistic", gamma = 3,
                          labels = c("recession", "expansion"),
                          difference = TRUE))
  p <- autoplot(fit)
  expect_equal(levels(p$data$state), c("recession", "expansion", "difference"))
  # One line per outcome, regime and horizon
  expect_equal(nrow(p$data), 2 * 3 * 9)
  b <- ggplot2::ggplot_build(p)
  line <- b$data[[length(b$data)]]
  expect_equal(length(unique(line$colour)), 3)
  expect_equal(length(unique(line$group)), 3)

  # A regime keeps its colour when it is shown alone
  p2 <- autoplot(fit, outcome = GDP, state = expansion)
  expect_equal(unique(as.character(p2$data$state)), "expansion")
  line2 <- ggplot2::ggplot_build(p2)$data[[length(b$data)]]
  expansion <- unique(line$colour[line$group == 2])
  expect_equal(unique(line2$colour), expansion)

  lin <- lp(ag, outcome = GDP, shock = Gov_shock_mean, lags = 4, horizons = 4)
  expect_snapshot(error = TRUE, {
    autoplot(fit, state = boom)
    autoplot(lin, state = high)
  })
})

test_that("the examples with instruments and states run without warnings", {
  expect_no_warning({
    rz <- ag_data[-(1:6), ]
    lp(rz, outcome = c(Gov, Tax, GDP), shock = Gov_shock_mean,
       lags = 4, controls = GDP_MA, horizons = 20,
       state = state(GDP_MA - 0.8, transition = "logistic", gamma = 3,
                     labels = c("recession", "expansion")))
    lp(ag_data, outcome = GDP, shock = Gov, lags = 4,
       identify = iv(Gov_shock_mean))
  })
})

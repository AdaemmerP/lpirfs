# Asymmetric responses: the modified local projection of Goncalves, Herrera,
# Kilian and Pesavento (2021, Section 5) and the conditional coefficients of
# Tenreyro and Thwaites (2016).

pos <- function(x) pmax(x, 0)

# DGP 1 of Goncalves et al. (2021, eq. 18): an i.i.d. observed shock x and
#   y_t = 0.5 y_{t-1} + 0.5 x_t + 0.3 x_{t-1} - 0.4 f(x_t) + 0.3 f(x_{t-1})
#         + e_t,  f(x) = max(x, 0).
asym_dgp <- function(n, seed, burn = 200) {
  set.seed(seed)
  N <- n + burn
  x <- stats::rnorm(N)
  e <- stats::rnorm(N)
  y <- numeric(N)
  for (t in 2:N) {
    y[t] <- 0.5 * y[t - 1] + 0.5 * x[t] + 0.3 * x[t - 1] - 0.4 * pos(x[t]) +
      0.3 * pos(x[t - 1]) + e[t]
  }
  data.frame(x = x, y = y)[-seq_len(burn), ]
}

# True responses: Theta_h delta + Gamma_h A(delta), A(delta) = E f(x + delta)
# - E f(x) for x ~ N(0, 1).
asym_truth <- function(H, delta) {
  Theta <- Gamma <- numeric(H + 1)
  Theta[1:2] <- c(0.5, 0.55)
  Gamma[1:2] <- c(-0.4, 0.1)
  for (h in seq_len(H - 1) + 2) {
    Theta[h] <- 0.5 * Theta[h - 1]
    Gamma[h] <- 0.5 * Gamma[h - 1]
  }
  A <- delta * stats::pnorm(delta) + stats::dnorm(delta) - stats::dnorm(0)
  Theta * delta + Gamma * A
}

# Regression at horizon h by hand with p lags of y, x and f(x).
asym_lm <- function(d, h, p = 1) {
  n <- nrow(d)
  t <- (p + 1):(n - h)
  X <- data.frame(yh = d$y[t + h], x = d$x[t], fx = pos(d$x[t]))
  for (l in seq_len(p)) {
    X[[paste0("y", l)]]  <- d$y[t - l]
    X[[paste0("x", l)]]  <- d$x[t - l]
    X[[paste0("fx", l)]] <- pos(d$x[t - l])
  }
  list(m = stats::lm(yh ~ ., data = X), t = t)
}

d_asym <- asym_dgp(250, seed = 7)

test_that("conditional coefficients match lm() and sandwich", {
  skip_if_not_installed("sandwich")
  fit <- lp(d_asym, outcome = y, shock = x, lags = 2, horizons = 3,
            asymmetry = asymmetry("conditional", difference = TRUE))
  fit_nw <- lp(d_asym, outcome = y, shock = x, lags = 2, horizons = 3,
               vcov = "NW",
               asymmetry = asymmetry("conditional", difference = TRUE))
  for (h in c(0, 3)) {
    m <- asym_lm(d_asym, h, p = 2)$m
    # positive: coefficient of max(x, 0) = pi_x + pi_f; negative: of
    # min(x, 0) = pi_x; difference: pi_f
    C <- cbind(positive = c(0, 1, 1, rep(0, 6)),
               negative = c(0, 1, 0, rep(0, 6)),
               difference = c(0, 0, 1, rep(0, 6)))
    V  <- sandwich::vcovHC(m, type = "HC1")
    NW <- sandwich::NeweyWest(m, lag = h, prewhite = FALSE, adjust = FALSE)
    r  <- fit@irf[fit@irf$h == h, ]
    rn <- fit_nw@irf[fit_nw@irf$h == h, ]
    i  <- match(colnames(C), r$state)
    expect_equal(r$estimate[i], unname(drop(crossprod(C, coef(m)))),
                 tolerance = 1e-8)
    expect_equal(r$std.error[i], unname(sqrt(diag(t(C) %*% V %*% C))),
                 tolerance = 1e-8)
    expect_equal(rn$std.error[match(colnames(C), rn$state)],
                 unname(sqrt(diag(t(C) %*% NW %*% C))), tolerance = 1e-8)
  }
})

test_that("conditional coefficients scale with shock_size = \"sd\"", {
  unit <- lp(d_asym, outcome = y, shock = x, lags = 1, horizons = 2,
             asymmetry = asymmetry("conditional"))
  sd1 <- lp(d_asym, outcome = y, shock = x, lags = 1, horizons = 2,
            shock_size = "sd", asymmetry = asymmetry("conditional"))
  expect_equal(sd1@irf$estimate, unit@irf$estimate * sd(d_asym$x))
  expect_equal(sd1@irf$std.error, unit@irf$std.error * sd(d_asym$x))
})

# Influence function of pi_x delta + pi_f A_hat(delta) from sandwich's
# pieces: (X'X)^{-1} x_t u_t = bread(m) estfun(m)_t / n, plus
# pi_f (a_t - A_hat) / n_A on the dates of the regression at h = 0.
asym_influence <- function(m, t, t0, x, delta, which) {
  n <- stats::nobs(m)
  b <- coef(m)
  a <- vapply(delta, function(dl) pos(x[t0] + dl) - pos(x[t0]),
              numeric(length(t0)))
  A <- colMeans(a)
  load <- switch(which,
    positive = c(delta[1], A[1]),
    negative = c(delta[2], A[2]),
    sum      = c(0, sum(A))
  )
  aw <- switch(which,
    positive = a[, 1] - A[1],
    negative = a[, 2] - A[2],
    sum      = rowSums(a) - sum(A)
  )
  c_vec <- c(0, load, rep(0, length(b) - 3))
  psi_reg <- drop(sandwich::estfun(m) %*% sandwich::bread(m) %*% c_vec) / n
  psi <- numeric(length(t0))
  psi[match(t, t0)] <- psi_reg
  psi <- psi + b[["fx"]] * aw / length(t0)
  list(estimate = sum(c_vec * b), psi = psi, n = n, m = length(b))
}

test_that("unconditional responses match lm() with A_hat and its influence", {
  skip_if_not_installed("sandwich")
  H <- 4
  fit <- lp(d_asym, outcome = y, shock = x, lags = 1, horizons = H,
            asymmetry = asymmetry(difference = TRUE))
  fit_nw <- lp(d_asym, outcome = y, shock = x, lags = 1, horizons = H,
               vcov = "NW", asymmetry = asymmetry(difference = TRUE))
  t0 <- asym_lm(d_asym, 0)$t
  nw <- function(p, L) {
    s <- sum(p^2)
    for (l in seq_len(L)) {
      s <- s + 2 * (1 - l / (L + 1)) *
        sum(p[(l + 1):length(p)] * p[seq_len(length(p) - l)])
    }
    s
  }
  for (h in c(0, 2, H)) {
    reg <- asym_lm(d_asym, h)
    for (which in c("positive", "negative", "sum")) {
      inf <- asym_influence(reg$m, reg$t, t0, d_asym$x, c(1, -1), which)
      r <- fit@irf[fit@irf$h == h & fit@irf$state == which, ]
      expect_equal(r$estimate, inf$estimate, tolerance = 1e-8)
      expect_equal(r$std.error,
                   sqrt(inf$n / (inf$n - inf$m) * sum(inf$psi^2)),
                   tolerance = 1e-8)
      rn <- fit_nw@irf[fit_nw@irf$h == h & fit_nw@irf$state == which, ]
      expect_equal(rn$std.error, sqrt(nw(inf$psi, h)), tolerance = 1e-8)
    }
  }

  # Without the estimation of A_hat the regression part alone equals
  # sandwich::vcovHC() of the linear combination.
  reg <- asym_lm(d_asym, 2)
  inf <- asym_influence(reg$m, reg$t, t0, d_asym$x, c(1, -1), "positive")
  A1 <- mean(pos(d_asym$x[t0] + 1) - pos(d_asym$x[t0]))
  cc <- c(0, 1, A1, 0, 0, 0)
  V <- drop(t(cc) %*% sandwich::vcovHC(reg$m, type = "HC1") %*% cc)
  psi_reg <- drop(sandwich::estfun(reg$m) %*% sandwich::bread(reg$m) %*% cc) /
    stats::nobs(reg$m)
  expect_equal(sum(psi_reg^2) * inf$n / (inf$n - inf$m), V, tolerance = 1e-8)
})

test_that("unconditional responses with shock_size = \"sd\" use delta = +-sd", {
  fit <- lp(d_asym, outcome = y, shock = x, lags = 1, horizons = 1,
            shock_size = "sd", asymmetry = asymmetry())
  reg <- asym_lm(d_asym, 1)
  t0 <- asym_lm(d_asym, 0)$t
  s <- sd(d_asym$x)
  inf <- asym_influence(reg$m, reg$t, t0, d_asym$x, c(s, -s), "negative")
  r <- fit@irf[fit@irf$h == 1 & fit@irf$state == "negative", ]
  expect_equal(r$estimate, inf$estimate, tolerance = 1e-8)
  expect_equal(r$std.error, sqrt(inf$n / (inf$n - inf$m) * sum(inf$psi^2)),
               tolerance = 1e-8)
})

test_that("iid standard errors add the variance of A_hat", {
  fit <- lp(d_asym, outcome = y, shock = x, lags = 1, horizons = 2,
            vcov = "iid", asymmetry = asymmetry())
  reg <- asym_lm(d_asym, 2)
  t0 <- asym_lm(d_asym, 0)$t
  inf <- asym_influence(reg$m, reg$t, t0, d_asym$x, c(1, -1), "positive")
  A1 <- mean(pos(d_asym$x[t0] + 1) - pos(d_asym$x[t0]))
  cc <- c(0, 1, A1, 0, 0, 0)
  a <- pos(d_asym$x[t0] + 1) - pos(d_asym$x[t0])
  v <- drop(t(cc) %*% stats::vcov(reg$m) %*% cc) +
    coef(reg$m)[["fx"]]^2 * sum((a - A1)^2) / length(t0)^2
  r <- fit@irf[fit@irf$h == 2 & fit@irf$state == "positive", ]
  expect_equal(r$std.error, sqrt(v), tolerance = 1e-8)
})

test_that("vcov(), sup-t and the methods work with asymmetry()", {
  fit <- lp(d_asym, outcome = y, shock = x, lags = 1, horizons = 3,
            bands = "supt", asymmetry = asymmetry(difference = TRUE))
  V <- vcov(fit)
  expect_equal(unname(sqrt(diag(V))), fit@irf$std.error)
  expect_true(all(grepl(":(positive|negative|sum):h", rownames(V))))
  expect_setequal(fit@critical$state, c("positive", "negative", "sum"))

  td <- tidy(fit)
  expect_identical(names(td)[1:5],
                   c("outcome", "shock", "state", "asymmetry", "h"))
  expect_true(all(is.na(td$state)))
  expect_identical(unique(td$asymmetry), c("positive", "negative", "sum"))
  expect_identical(fit$irf, td)
  expect_s3_class(autoplot(fit), "ggplot")
  p <- autoplot(fit, asymmetry = c(positive, negative))
  expect_setequal(as.character(unique(p$data$state)), c("positive", "negative"))
  expect_snapshot(print(fit))
  expect_snapshot(print(asymmetry("conditional", difference = TRUE)))

  cond <- lp(d_asym, outcome = y, shock = x, lags = 1, horizons = 1,
             shock_size = "sd",
             asymmetry = asymmetry("conditional", difference = TRUE))
  expect_identical(unique(tidy(cond)$asymmetry),
                   c("positive", "negative", "difference"))
  expect_snapshot(print(cond))
})

test_that("models without asymmetry() keep their columns", {
  fit <- lp(d_asym, outcome = y, shock = x, lags = 1, horizons = 1)
  expect_false("asymmetry" %in% names(tidy(fit)))
})

test_that("asymmetry() checks its arguments and combinations", {
  expect_snapshot(error = TRUE, asymmetry(response = "average"))
  expect_snapshot(error = TRUE, asymmetry(difference = NA))
  expect_snapshot(error = TRUE,
                  lp(d_asym, outcome = y, shock = x, lags = 1,
                     asymmetry = "unconditional"))

  ir <- interest_rules_var_data
  expect_snapshot(error = TRUE,
                  lp(ir, outcome = GDP_gap, shock = FF, lags = 1,
                     identify = recursive(), asymmetry = asymmetry()))
  ag <- as.data.frame(ag_data)
  expect_snapshot(error = TRUE,
                  lp(ag, outcome = GDP, shock = Gov, lags = 1,
                     identify = iv(Gov_shock_mean), asymmetry = asymmetry()))
  expect_snapshot(error = TRUE,
                  lp(sim_did, outcome = y, shock = treat,
                     identify = diff_in_diff(pre = 2),
                     panel = panel(unit, time, fe = "time"),
                     asymmetry = asymmetry()))
  expect_snapshot(error = TRUE,
                  lp(sim_panel, outcome = y, shock = x, lags = 1,
                     panel = panel(id, year), asymmetry = asymmetry()))
  expect_snapshot(error = TRUE,
                  lp(ag[-(1:6), ], outcome = GDP, shock = Gov_shock_mean,
                     lags = 1, state = state(GDP_MA > 0.8),
                     asymmetry = asymmetry()))
  expect_snapshot(error = TRUE,
                  lp(d_asym, outcome = y, shock = x, lags = 1,
                     estimator = "bias_corrected", asymmetry = asymmetry()))
  expect_snapshot(error = TRUE,
                  lp(d_asym, outcome = y, shock = x, lags = 1,
                     estimator = "smooth", asymmetry = asymmetry()))
  expect_snapshot(error = TRUE,
                  lp(d_asym, outcome = y, shock = x, lags = 1,
                     inference = "bootstrap", asymmetry = asymmetry()))
  d_pos <- transform(d_asym, x = abs(x))
  expect_snapshot(error = TRUE,
                  lp(d_pos, outcome = y, shock = x, lags = 1,
                     asymmetry = asymmetry()))

  fit <- lp(d_asym, outcome = y, shock = x, lags = 1, horizons = 1,
            asymmetry = asymmetry())
  expect_snapshot(error = TRUE, tidy(fit, significance = TRUE))
  expect_snapshot(error = TRUE, autoplot(fit, state = high))
  lin <- lp(d_asym, outcome = y, shock = x, lags = 1, horizons = 1)
  expect_snapshot(error = TRUE, autoplot(lin, asymmetry = positive))
})

test_that("a serially correlated shock draws a warning", {
  d <- d_asym
  d$x <- as.numeric(stats::filter(d$x, 0.6, method = "recursive"))
  expect_snapshot(
    fit <- lp(d, outcome = y, shock = x, lags = 1, horizons = 1,
              asymmetry = asymmetry())
  )
  expect_no_warning(
    lp(d_asym, outcome = y, shock = x, lags = 1, horizons = 1,
       asymmetry = asymmetry())
  )
})

test_that("a column named like the positive part keeps its own name", {
  d <- d_asym
  d$x_positive <- sin(seq_len(nrow(d)))
  fit <- lp(d, outcome = y, shock = x, lags = 1, horizons = 1,
            controls = x_positive, asymmetry = asymmetry("conditional"))
  d$w <- d$x_positive
  d$x_positive <- NULL
  ref <- lp(d, outcome = y, shock = x, lags = 1, horizons = 1,
            controls = w, asymmetry = asymmetry("conditional"))
  expect_identical(fit@spec@shock_positive, "x_positive.1")
  expect_equal(fit@irf$estimate, ref@irf$estimate)
  expect_equal(fit@irf$std.error, ref@irf$std.error)
})

test_that("the unconditional response is consistent in DGP 1", {
  skip_slow()
  d <- asym_dgp(40000, seed = 11)
  H <- 6
  fit <- lp(d, outcome = y, shock = x, lags = 1, horizons = H,
            asymmetry = asymmetry(difference = TRUE))
  truth <- list(positive = asym_truth(H, 1), negative = asym_truth(H, -1))
  truth$sum <- truth$positive + truth$negative
  for (which in names(truth)) {
    r <- fit@irf[fit@irf$state == which, ]
    expect_true(all(abs(r$estimate - truth[[which]]) < 4 * r$std.error))
    expect_true(all(abs(r$estimate - truth[[which]]) < 0.05))
  }
})

test_that("90% bands of the unconditional response cover in DGP 1", {
  skip_slow()
  set.seed(20261216)
  reps <- 300
  H <- 4
  truth <- asym_truth(H, 1)
  hit <- matrix(NA, reps, H + 1)
  for (i in seq_len(reps)) {
    d <- asym_dgp(240, seed = 1000 + i)
    # The check of serial correlation is a 5% test, so it warns in about
    # one in twenty i.i.d. samples.
    fit <- suppressWarnings(
      lp(d, outcome = y, shock = x, lags = 1, horizons = H, level = 0.9,
         asymmetry = asymmetry())
    )
    r <- tidy(fit)
    r <- r[r$asymmetry == "positive", ]
    hit[i, ] <- r$conf.low <= truth & truth <= r$conf.high
  }
  # 300 replications: Monte Carlo standard error of about 1.7 points
  expect_true(all(abs(colMeans(hit) - 0.9) < 0.06))
})

test_that("conditional coefficients match the code of Tenreyro and Thwaites", {
  # Written by data-raw/make_tt_reference.R from the authors' stlpm2.m in
  # Octave and lp() on their data, which is not part of lpirfs.
  ref <- readRDS(test_path("fixtures", "tt_asymmetry.rds"))
  ours <- ref$conditional[ref$conditional$conf.level == 0.9, ]
  oct <- ref$octave
  i <- match(paste(oct$variable, oct$part, oct$h),
             paste(ours$outcome, ours$asymmetry, ours$h))
  expect_false(anyNA(i))
  expect_equal(ours$estimate[i], oct$estimate, tolerance = 1e-8)

  # Table 2: cumulative responses of GDP, scaled to a rise of the federal
  # funds rate by one point on impact (the negative part with its sign
  # turned, as in the paper).
  gdp <- function(part) oct$estimate[oct$variable == "GDP" & oct$part == part]
  pos_cum <- cumsum(gdp("positive"))[c(5, 9, 13, 17)] / ref$ff_impact[[1]]
  neg_cum <- -cumsum(gdp("negative"))[c(5, 9, 13, 17)] / ref$ff_impact[[2]]
  expect_equal(round(pos_cum, 4), c(-0.0108, -0.0415, -0.0754, -0.0837))
  expect_equal(round(neg_cum, 4), c(-0.0101, -0.0153, -0.0269, -0.0288))
})

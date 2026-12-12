ir <- interest_rules_var_data

# Standard error under the null as in Inoue, Jorda and Kuersteiner (2026,
# Section 6.1):
# Newey-West on the regression of eta = z~ y~ on a constant, without
# prewhitening or small-sample factor, divided by the mean of z~ s~.
sig_sandwich <- function(y, s, W, z = s, L) {
  yt <- stats::lm.fit(W, y)$residuals
  st <- stats::lm.fit(W, s)$residuals
  zt <- stats::lm.fit(W, z)$residuals
  eta <- zt * yt
  V <- sandwich::NeweyWest(stats::lm(eta ~ 1), lag = L, prewhite = FALSE,
                           adjust = FALSE)
  sqrt(V[1, 1]) / mean(zt * st)
}

lag_of <- function(x, t, k) x[t - k]

test_that("sig.se matches sandwich for an observed shock", {
  skip_if_not_installed("sandwich")
  H <- 6
  fit <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = H)
  n <- nrow(ir)
  for (h in c(0, 3, H)) {
    t <- 3:(n - h)
    W <- cbind(1, lag_of(ir$GDP_gap, t, 1), lag_of(ir$FF, t, 1),
               lag_of(ir$GDP_gap, t, 2), lag_of(ir$FF, t, 2))
    expected <- sig_sandwich(ir$GDP_gap[t + h], ir$FF[t], W, L = H)
    expect_equal(fit@irf$sig.se[fit@irf$h == h], expected, tolerance = 1e-8)
  }
})

test_that("sig.se matches sandwich for recursive() with controls", {
  skip_if_not_installed("sandwich")
  H <- 4
  fit <- lp(ir, outcome = c(GDP_gap, Infl, FF), lags = 1, horizons = H,
            identify = recursive())
  n <- nrow(ir)
  h <- 2
  t <- 2:(n - h)
  lags <- cbind(1, lag_of(ir$GDP_gap, t, 1), lag_of(ir$Infl, t, 1),
                lag_of(ir$FF, t, 1))
  # Shock Infl: controls for GDP_gap in t; shock FF: for GDP_gap and Infl.
  for (shock in c("Infl", "FF")) {
    W <- if (shock == "Infl") cbind(lags, ir$GDP_gap[t]) else
      cbind(lags, ir$GDP_gap[t], ir$Infl[t])
    for (k in c("GDP_gap", "FF")) {
      expected <- sig_sandwich(ir[[k]][t + h], ir[[shock]][t], W, L = H)
      r <- fit@irf$outcome == k & fit@irf$shock == shock & fit@irf$h == h
      expect_equal(fit@irf$sig.se[r], expected, tolerance = 1e-8)
    }
  }
  # Responses set at h = 0 have no band.
  set0 <- fit@irf$h == 0 & fit@irf$std.error == 0
  expect_true(all(fit@irf$sig.se[set0] == 0))
})

test_that("sig.se matches sandwich for iv() with the fitted first stage", {
  skip_if_not_installed("sandwich")
  H <- 4
  n <- nrow(ir)
  h <- 3
  t <- 2:(n - h)
  W <- cbind(1, lag_of(ir$GDP_gap, t, 1), lag_of(ir$FF, t, 1))
  y <- ir$GDP_gap[t + h]

  # One instrument: z~ is the instrument itself.
  fit <- lp(ir, outcome = GDP_gap, shock = FF, lags = 1, horizons = H,
            identify = iv(Infl))
  W1 <- cbind(W, lag_of(ir$Infl, t, 1))
  expected <- sig_sandwich(y, ir$FF[t], W1, z = ir$Infl[t], L = H)
  expect_equal(fit@irf$sig.se[fit@irf$h == h], expected, tolerance = 1e-8)

  # Two instruments: z~ is the fitted value of the first stage.
  d <- ir
  d$z2 <- withr::with_seed(1, ir$FF + stats::rnorm(n))
  fit <- lp(d, outcome = GDP_gap, shock = FF,
            lags = lag_lengths(1, shock = 0), horizons = H,
            identify = iv(c(Infl, z2)), vcov = "NW")
  W2 <- cbind(1, lag_of(d$GDP_gap, t, 1), lag_of(d$Infl, t, 1),
              lag_of(d$z2, t, 1))
  Z <- cbind(W2, d$Infl[t], d$z2[t])
  fitted <- d$FF[t] - stats::lm.fit(Z, d$FF[t])$residuals
  expected <- sig_sandwich(y, d$FF[t], W2, z = fitted, L = H)
  expect_equal(fit@irf$sig.se[fit@irf$h == h], expected, tolerance = 1e-8)
})

test_that("sig.se scales with the shock like the standard error", {
  unit <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 4)
  sd <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 4,
           shock_size = "sd")
  expect_equal(sd@irf$sig.se / unit@irf$sig.se,
               sd@irf$std.error / unit@irf$std.error)
})

test_that("sig.se does not depend on vcov or nw_lag", {
  a <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 4)
  b <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 4,
          vcov = "NW", options = lp_options(nw_lag = 1))
  expect_equal(a@irf$sig.se, b@irf$sig.se)
})


# Shelter example on the data of Inoue, Jorda and Kuersteiner (2026) ----------

test_that("significance bands reproduce the transcription of Figure4.do", {
  shelter <- readRDS(test_path("fixtures", "sigband_shelter.rds"))
  ref <- readRDS(test_path("fixtures", "sigband_reference.rds"))
  H <- ref$horizons
  run <- function(script, shock_lags) {
    controls <- c("urate", "stir",
                  if (script) c("d_starts", "d_completions"))
    lags <- lag_lengths(ref$lags, shock = if (shock_lags) ref$lags else 0)
    lp(shelter, outcome = d_shelter, shock = shock, lags = lags,
       controls = tidyselect::all_of(controls), horizons = H,
       transform = "cumulative", vcov = "NW",
       options = lp_options(nw_lag = H))
  }
  # Figure4.do takes the second moment of the shock from the sample of
  # h = 0 in "authors" and "script_controls"; lp() uses the sample of each
  # horizon, so their standard errors under the null are not compared.
  cases <- list(
    authors                           = list(FALSE, FALSE, FALSE),
    horizon                           = list(FALSE, FALSE, TRUE),
    horizon_shocklags                 = list(FALSE, TRUE, TRUE),
    script_controls                   = list(TRUE, FALSE, FALSE),
    script_controls_horizon           = list(TRUE, FALSE, TRUE),
    script_controls_horizon_shocklags = list(TRUE, TRUE, TRUE)
  )
  expect_setequal(names(cases), names(ref$variants))
  for (v in names(cases)) {
    fit <- run(cases[[v]][[1]], cases[[v]][[2]])
    r <- ref$variants[[v]]
    irf <- fit@irf
    expect_equal(irf$estimate, r$estimate, tolerance = 1e-8)
    expect_equal(irf$nobs, as.integer(r$nobs))
    # Stata's newey multiplies by n / (n - k), k the number of regressors
    # (the constant and the shock included).
    k <- nrow(lag_spec(fit@spec, "d_shelter", fit@lags)) + 1
    expect_equal(irf$std.error * sqrt(r$nobs / (r$nobs - k)), r$std.error,
                 tolerance = 1e-8)
    if (!cases[[v]][[3]]) next
    # Here k = 1, the constant of the regression of eta.
    stata <- sqrt(r$n_eta / (r$n_eta - 1))
    expect_equal(irf$sig.se * stata, r$sig.se, tolerance = 1e-8)

    td <- tidy(fit, conf.level = 1 - ref$alpha, significance = TRUE)
    expect_equal(td$sig.high * stata, r$sig.high.bonf, tolerance = 1e-8)
    expect_equal(td$sig.low, -td$sig.high)
  }
})


# tidy(), autoplot() and messages ----------------------------------------------

test_that("tidy() adds significance bands with a Bonferroni split per family", {
  fit <- lp(ir, outcome = c(GDP_gap, Infl, FF), lags = 4, horizons = 8,
            identify = recursive())
  td <- tidy(fit, conf.level = c(0.68, 0.9), significance = TRUE)
  expect_named(td, c("outcome", "shock", "state", "h", "estimate",
                     "std.error", "conf.low", "conf.high", "conf.level",
                     "sig.low", "sig.high"))
  # The response of a shock on itself has 8 estimated horizons, the others 9.
  k <- ifelse(td$outcome == td$shock |
                (td$outcome == "GDP_gap" & td$shock != "GDP_gap") |
                (td$outcome == "Infl" & td$shock == "FF"), 8, 9)
  q <- stats::qnorm(1 - (1 - td$conf.level) / (2 * k))
  expect_equal(td$sig.high, q * rep(fit@irf$sig.se, 2))
  expect_named(tidy(fit), c("outcome", "shock", "state", "h", "estimate",
                            "std.error", "conf.low", "conf.high",
                            "conf.level"))
})

test_that("autoplot() draws significance bands", {
  fit <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 6)
  p <- autoplot(fit, significance = TRUE)
  expect_s3_class(p, "ggplot")
  expect_match(p$labels$caption, "Significance bands \\(Bonferroni\\): 90%")
  n_layers <- length(autoplot(fit)$layers)
  expect_length(p$layers, n_layers + 2)
})

test_that("significance bands explain where they are not available", {
  jorda <- lp(ir, outcome = c(GDP_gap, FF), lags = 2, horizons = 4,
              identify = recursive(method = "jorda"))
  expect_true(all(is.na(jorda@irf$sig.se)))
  states <- lp(ag_data[-(1:6), ], outcome = GDP, shock = Gov_shock_mean,
               lags = 2, horizons = 4,
               state = state(GDP_MA - 0.8, transition = "logistic",
                             gamma = 3))
  panels <- lp(sim_panel, outcome = y, shock = x, lags = 1, horizons = 2,
               panel = panel(id, year))
  expect_snapshot(error = TRUE, tidy(jorda, significance = TRUE))
  expect_snapshot(error = TRUE, tidy(states, significance = TRUE))
  expect_snapshot(error = TRUE, autoplot(panels, significance = TRUE))
  expect_snapshot(error = TRUE, tidy(panels, significance = "yes"))
})

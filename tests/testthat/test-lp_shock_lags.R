ir <- interest_rules_var_data
no_shock_lags <- lp_options(shock_lags = FALSE)

response <- function(fit, h) fit@irf[fit@irf$h == h, , drop = FALSE]

# Newey-West as in lp(): Bartlett weights, bandwidth h, no prewhitening and
# no small-sample factor.
nw_se <- function(m, coef, L) {
  unname(sqrt(sandwich::NeweyWest(m, lag = L, prewhite = FALSE,
                                  adjust = FALSE)[coef, coef]))
}


test_that("an observed shock without its lags matches lm() and sandwich", {
  skip_if_not_installed("sandwich")
  fit <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 3,
            options = no_shock_lags)
  n <- nrow(ir)
  for (h in c(0, 3)) {
    t <- 3:(n - h)
    d <- data.frame(y = ir$GDP_gap[t + h], s = ir$FF[t],
                    y1 = ir$GDP_gap[t - 1], y2 = ir$GDP_gap[t - 2])
    m <- lm(y ~ s + y1 + y2, data = d)
    r <- response(fit, h)
    expect_equal(r$estimate, unname(coef(m)["s"]))
    expect_equal(r$std.error, nw_se(m, "s", h))
    expect_equal(r$nobs, length(t))
  }
})

test_that("iv() without lags of the shock keeps the lags of the instruments", {
  skip_if_not_installed("AER")
  skip_if_not_installed("sandwich")
  fit <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 2,
            identify = iv(Infl), options = no_shock_lags)
  n <- nrow(ir)
  h <- 2
  t <- 3:(n - h)
  d <- data.frame(y = ir$GDP_gap[t + h], s = ir$FF[t], z = ir$Infl[t],
                  y1 = ir$GDP_gap[t - 1], y2 = ir$GDP_gap[t - 2],
                  z1 = ir$Infl[t - 1], z2 = ir$Infl[t - 2])
  m <- AER::ivreg(y ~ s + y1 + y2 + z1 + z2 | z + y1 + y2 + z1 + z2, data = d)
  r <- response(fit, h)
  expect_equal(r$estimate, unname(coef(m)["s"]))
  expect_equal(r$std.error, nw_se(m, "s", h))
})

test_that("without lags of the shock the default standard errors are Newey-West", {
  fit <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 2,
            options = no_shock_lags)
  expect_true(S7::S7_inherits(fit@spec@vcov, lp_vcov_nw))
  with_lags <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 2)
  expect_true(S7::S7_inherits(with_lags@spec@vcov, lp_vcov_hc))
})

test_that("the panel default stays clustered without lags of the shock", {
  fit <- lp(sim_panel, outcome = y, shock = x, lags = 1, horizons = 1,
            panel = panel(id, year), options = no_shock_lags)
  expect_true(S7::S7_inherits(fit@spec@vcov, lp_vcov_cluster))
})

test_that("select_lags() chooses from a VAR without the shock", {
  sel <- select_lags("AIC", max = 6)
  a <- lp(ir, outcome = GDP_gap, shock = FF, lags = sel, horizons = 1,
          options = no_shock_lags)
  b <- lp(ir, outcome = GDP_gap, shock = Infl, lags = sel, horizons = 1,
          options = no_shock_lags)
  expect_identical(a@lags, b@lags)
})

test_that("print() says that the lags of the shock are left out", {
  fit <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 2,
            options = no_shock_lags)
  expect_snapshot(print(fit))
  expect_snapshot(print(no_shock_lags))
})

test_that("lp() explains where the lags of the shock must stay", {
  expect_snapshot(error = TRUE, {
    lp(ir, outcome = c(GDP_gap, Infl, FF), lags = 2, horizons = 2,
       identify = recursive(), options = no_shock_lags)
  })
  expect_snapshot(error = TRUE, {
    lp(ir, outcome = GDP_gap, shock = FF, lags = 0, horizons = 2,
       options = no_shock_lags)
  })
  expect_snapshot(error = TRUE, lp_options(shock_lags = NA))
})

test_that("heteroskedasticity-robust errors without lags of the shock warn", {
  expect_snapshot({
    fit <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 2,
              vcov = "HC1", options = no_shock_lags)
  })
})


# Inoue, Jorda and Kuersteiner (2024), Section 6.2 -------------------------------

test_that("lp() reproduces the responses of Inoue, Jorda and Kuersteiner (2024)", {
  shelter <- readRDS(test_path("fixtures", "sigband_shelter.rds"))
  ref <- readRDS(test_path("fixtures", "sigband_reference.rds"))
  opts <- lp_options(shock_lags = FALSE, nw_lag = ref$nw_lag)
  cases <- list(
    authors         = rlang::quo(c(urate, stir)),
    script_controls = rlang::quo(c(urate, stir, d_starts, d_completions))
  )
  for (v in names(cases)) {
    fit <- lp(shelter, outcome = d_shelter, shock = shock, lags = ref$lags,
              controls = !!cases[[v]], horizons = ref$horizons,
              transform = "cumulative", vcov = "NW", options = opts)
    r <- ref$variants[[v]]
    expect_irf_equal(fit@irf$estimate, r$estimate)
    expect_equal(fit@irf$nobs, r$nobs)
    # Stata's newey scales by n / (n - k), with k the constant, the shock and
    # the lags of the outcome and of the controls.
    n_lagged <- c(authors = 3, script_controls = 5)[[v]]
    k <- 2 + ref$lags * n_lagged
    expect_irf_equal(fit@irf$std.error * sqrt(r$nobs / (r$nobs - k)),
                     r$std.error)
  }
})

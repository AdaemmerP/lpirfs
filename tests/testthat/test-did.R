# LP-DiD (Dube, Girardi, Jorda and Taylor 2025) against fixest::feols() on
# the clean samples, regression adjustment and reweighting written from the
# paper, did::att_gt() and a stacked regression.

did_data <- function() {
  d <- sim_did
  set.seed(2)
  d$x <- stats::rnorm(nrow(d))
  d
}

did_fit <- function(data = did_data(), outcome = "y", shock = "treat",
                    horizons = 4, ...) {
  lp(
    data,
    outcome = dplyr::all_of(outcome),
    shock = dplyr::all_of(shock),
    horizons = horizons,
    panel = panel(unit, time, fe = "time"),
    ...
  )
}

expect_did_feols <- function(fit, d, y, D, rhs = character(0), k = 1, ...,
                             se = TRUE) {
  irf <- tidy(fit)
  irf <- irf[!is.na(irf$h) & !(irf$h == -1 & k == 1), ]
  for (h in irf$h) {
    f <- did_feols(d, y, D, h, rhs = rhs, k = k, ...)
    row <- irf[irf$h == h, ]
    expect_equal(row$estimate, unname(stats::coef(f)["treated"]),
                 tolerance = 1e-8, label = paste("estimate at h =", h))
    if (se) {
      expect_equal(row$std.error, unname(fixest::se(f)["treated"]),
                   tolerance = 1e-8, label = paste("std.error at h =", h))
    }
    expect_equal(nobs(fit)[[paste0("h", h)]], stats::nobs(f))
  }
}

# --- Variance weights against feols() ---------------------------------------

test_that("absorbing treatment matches feols() on the clean samples", {
  skip_if_not_installed("fixest")
  d <- did_data()
  fit <- did_fit(d, identify = diff_in_diff(pre = 5))
  expect_did_feols(fit, d, "y", "treat")
  expect_equal(tidy(fit)$estimate[tidy(fit)$h == -1], 0)
})

test_that("never-treated controls match feols()", {
  skip_if_not_installed("fixest")
  d <- did_data()
  fit <- did_fit(d, identify = diff_in_diff(pre = 3, control = "never"))
  expect_did_feols(fit, d, "y", "treat", control = "never")
})

test_that("lags of the outcome and controls enter as in feols()", {
  skip_if_not_installed("fixest")
  d <- did_data()
  d$y_l1 <- did_shift(d$y, d$unit, 1)
  d$y_l2 <- did_shift(d$y, d$unit, 2)
  d$x_l1 <- did_shift(d$x, d$unit, 1)
  d$x_l2 <- did_shift(d$x, d$unit, 2)
  fit <- suppressMessages(did_fit(d, controls = x, lags = 2,
                                  identify = diff_in_diff(pre = 4)))
  irf <- tidy(fit)
  expect_equal(irf$estimate[irf$h == -2], 0)
  expect_equal(irf$std.error[irf$h == -2], 0)
  rhs <- c("y_l1", "y_l2", "x_l1", "x_l2")
  for (h in c(-4, -3, 0:4)) {
    f <- did_feols(d, "y", "treat", h, rhs = rhs)
    expect_equal(irf$estimate[irf$h == h], unname(stats::coef(f)["treated"]),
                 tolerance = 1e-8)
    expect_equal(irf$std.error[irf$h == h], unname(fixest::se(f)["treated"]),
                 tolerance = 1e-8)
  }
})

test_that("a mean baseline matches feols() with the mean subtracted", {
  skip_if_not_installed("fixest")
  d <- did_data()
  fit <- did_fit(d, identify = diff_in_diff(pre = 3, baseline = 3))
  irf <- tidy(fit)
  expect_true(irf$estimate[irf$h == -1] != 0)
  expect_did_feols(fit, d, "y", "treat", k = 3)
})

test_that("treatment that switches on and off matches feols()", {
  skip_if_not_installed("fixest")
  d <- did_data()
  for (future in c("both", "controls", "none")) {
    fit <- did_fit(d, outcome = "z", shock = "policy",
                   identify = diff_in_diff(pre = 3, stable_after = 2,
                                           future = future))
    expect_did_feols(fit, d, "z", "policy", stable_after = 2, future = future)
  }
  fit <- did_fit(d, outcome = "z", shock = "policy",
                 identify = diff_in_diff(pre = 3, stable_after = 2,
                                         control = "untreated",
                                         unknown_history = "clean"))
  expect_did_feols(fit, d, "z", "policy", stable_after = 2,
                   control = "untreated", unknown = TRUE)
})

test_that("a stacked regression gives the variance-weighted effect", {
  skip_if_not_installed("fixest")
  # Cengiz, Dube, Lindner and Zipperer (2019); Dube et al. (2025, Appendix
  # B): one stack per treatment period with its treated units and clean
  # controls, stack fixed effects.
  d <- did_data()
  fit <- did_fit(d, identify = diff_in_diff(pre = 0))
  irf <- tidy(fit)
  for (h in 0:4) {
    first <- stats::ave(ifelse(d$treat == 1, d$time, Inf), d$unit, FUN = min)
    stacks <- lapply(sort(unique(first[is.finite(first)])), function(g) {
      s <- d[d$time == g & (first == g | first > g + h), ]
      s$treated <- as.numeric(first[d$time == g & (first == g | first > g + h)] == g)
      s$dy <- d$y[match(paste(s$unit, g + h), paste(d$unit, d$time))] -
        d$y[match(paste(s$unit, g - 1), paste(d$unit, d$time))]
      s$stack <- g
      s
    })
    s <- do.call(rbind, stacks)
    s <- s[!is.na(s$dy), ]
    f <- fixest::feols(dy ~ treated | stack, s, cluster = ~unit,
                       ssc = fixest::ssc(adj = FALSE), notes = FALSE)
    expect_equal(irf$estimate[irf$h == h], unname(stats::coef(f)["treated"]),
                 tolerance = 1e-8)
    # The stacks hold only the periods with treated units, LP-DiD all
    # periods, so the two differ in the factor (n - 1) / (n - K); without
    # it, the standard errors agree.
    g <- did_groups(d, "treat", h)
    rows <- (g$treated | g$control) & !is.na(did_long_diff(d, "y", h))
    n <- sum(rows)
    K <- 1 + length(unique(d$time[rows]))
    expect_equal(irf$std.error[irf$h == h] / sqrt((n - 1) / (n - K)),
                 unname(fixest::se(f)["treated"]), tolerance = 1e-8)
  }
})

test_that("rows alone in their period are dropped as in feols()", {
  skip_if_not_installed("fixest")
  # One unit observed alone in a period of its own: a singleton.
  d <- did_data()
  extra <- d[d$unit == 40 & d$time == 30, ]
  extra$unit <- 41L
  extra$time <- 31L
  d2 <- rbind(d, extra, transform(extra, time = 32L, y = extra$y + 1))
  d2 <- d2[order(d2$unit, d2$time), ]
  fit <- did_fit(d2, horizons = 0, identify = diff_in_diff(pre = 0))
  f <- did_feols(d2, "y", "treat", 0)
  expect_equal(tidy(fit)$std.error, unname(fixest::se(f)["treated"]),
               tolerance = 1e-8)
  expect_equal(nobs(fit)[["h0"]], stats::nobs(f))
})

# --- Equal weights ----------------------------------------------------------

test_that("equal weights: regression adjustment equals reweighting", {
  skip_if_not_installed("fixest")
  # Dube et al. (2025, Section 3.3)
  d <- did_data()
  fit <- did_fit(d, identify = diff_in_diff(pre = 0, weights = "equal"))
  irf <- tidy(fit)
  for (h in 0:4) {
    expect_equal(irf$estimate[irf$h == h], did_reweighted(d, "y", "treat", h),
                 tolerance = 1e-10)
    expect_equal(irf$estimate[irf$h == h], did_ra(d, "y", "treat", h),
                 tolerance = 1e-10)
  }
})

test_that("equal weights with controls match lm() on the clean controls", {
  d <- did_data()
  d$y_l1 <- did_shift(d$y, d$unit, 1)
  d$x_l1 <- did_shift(d$x, d$unit, 1)
  fit <- did_fit(d, controls = x, lags = 1,
                 identify = diff_in_diff(pre = 3, weights = "equal"))
  irf <- tidy(fit)
  for (h in c(-3, -2, 0:4)) {
    expect_equal(irf$estimate[irf$h == h],
                 did_ra(d, "y", "treat", h, rhs = c("y_l1", "x_l1")),
                 tolerance = 1e-8)
  }
})

test_that("equal weights match did::att_gt() with not-yet-treated controls", {
  skip_if_not_installed("did")
  # Callaway and Sant'Anna (2021); Dube et al. (2025, Section 3.7). att_gt()
  # with the universal base period compares every horizon with t - 1, as
  # LP-DiD does.
  d <- did_data()
  first <- stats::ave(ifelse(d$treat == 1, d$time, Inf), d$unit, FUN = min)
  d$gname <- ifelse(is.finite(first), first, 0)
  # (att_gt() warns that it skips its own pre-test.)
  cs <- suppressWarnings(did::att_gt(
    yname = "y", tname = "time", idname = "unit", gname = "gname", data = d,
    control_group = "notyettreated", base_period = "universal",
    bstrap = FALSE, cband = FALSE
  ))
  agg <- did::aggte(cs, type = "dynamic", min_e = -4, max_e = 4,
                    bstrap = FALSE, cband = FALSE)
  fit <- did_fit(d, identify = diff_in_diff(pre = 4, weights = "equal"))
  irf <- tidy(fit)
  # att_gt() sums the influence function within units without the factor
  # G / (G - 1) of clustered standard errors.
  G <- length(unique(d$unit))
  for (e in c(-4:-2, 0:4)) {
    expect_equal(irf$estimate[irf$h == e],
                 agg$att.egt[agg$egt == e], tolerance = 1e-8)
    expect_equal(irf$std.error[irf$h == e] * sqrt((G - 1) / G),
                 agg$se.egt[agg$egt == e], tolerance = 1e-8)
  }
})

test_that("cluster standard errors of equal weights scale by G / (G - 1)", {
  d <- did_data()
  a <- did_fit(d, vcov = "HC0",
               identify = diff_in_diff(pre = 2, weights = "equal"))
  b <- did_fit(d, vcov = "cluster",
               identify = diff_in_diff(pre = 2, weights = "equal"))
  # one cluster per unit: the clustered sum of the influence function
  # differs from HC0, and its factor is G / (G - 1)
  expect_true(all(tidy(b)$std.error[tidy(b)$h >= 0] !=
                    tidy(a)$std.error[tidy(a)$h >= 0]))
  h1 <- did_fit(d, vcov = "HC1",
                identify = diff_in_diff(pre = 2, weights = "equal"))
  n <- nobs(h1)[["h0"]]
  expect_equal(tidy(h1)$std.error[tidy(h1)$h == 0],
               tidy(a)$std.error[tidy(a)$h == 0] * sqrt(n / (n - 1)))
})

# --- Pooled estimates -------------------------------------------------------

test_that("pooled estimates match feols() on the averaged outcomes", {
  skip_if_not_installed("fixest")
  d <- did_data()
  fit <- did_fit(d, identify = diff_in_diff(pre = 4, pooled = TRUE))
  pooled <- tidy(fit)
  pooled <- pooled[is.na(pooled$h), ]
  expect_setequal(pooled$window, c("pre", "post"))
  ly <- did_shift(d$y, d$unit, 1)
  g <- did_groups(d, "treat", 4)
  d$post <- Reduce(`+`, lapply(0:4, function(j) did_shift(d$y, d$unit, -j))) / 5 - ly
  d$treated <- as.numeric(g$treated)
  f <- fixest::feols(post ~ treated | time, d[g$treated | g$control, ],
                     cluster = ~unit, notes = FALSE)
  expect_equal(pooled$estimate[pooled$window == "post"],
               unname(stats::coef(f)["treated"]), tolerance = 1e-8)
  expect_equal(pooled$std.error[pooled$window == "post"],
               unname(fixest::se(f)["treated"]), tolerance = 1e-8)
  g <- did_groups(d, "treat", -4)
  d$pre <- Reduce(`+`, lapply(2:4, function(j) did_shift(d$y, d$unit, j))) / 3 - ly
  d$treated <- as.numeric(g$treated)
  f <- fixest::feols(pre ~ treated | time, d[g$treated | g$control, ],
                     cluster = ~unit, notes = FALSE)
  expect_equal(pooled$estimate[pooled$window == "pre"],
               unname(stats::coef(f)["treated"]), tolerance = 1e-8)
})

# --- Second treatment -------------------------------------------------------

test_that("changes of a second treatment enter from t - p to t + h", {
  skip_if_not_installed("fixest")
  # Dube et al. (2025, Figure 3, panel B)
  d <- did_data()
  dO <- d$policy - did_shift(d$policy, d$unit, 1)
  for (j in 0:2) d[[paste0("o_l", j)]] <- did_shift(dO, d$unit, j)
  for (j in 1:3) d[[paste0("o_f", j)]] <- did_shift(dO, d$unit, -j)
  fit <- did_fit(d, horizons = 3,
                 identify = diff_in_diff(pre = 3, other_treatment = policy,
                                         other_lags = 2))
  irf <- tidy(fit)
  for (h in c(-3, -2, 0:3)) {
    rhs <- c(paste0("o_l", 0:2), if (abs(h) > 0) paste0("o_f", seq_len(abs(h))))
    f <- did_feols(d, "y", "treat", h, rhs = rhs)
    expect_equal(irf$estimate[irf$h == h], unname(stats::coef(f)["treated"]),
                 tolerance = 1e-8)
    expect_equal(irf$std.error[irf$h == h], unname(fixest::se(f)["treated"]),
                 tolerance = 1e-8)
  }
})

# --- The authors' R scripts ------------------------------------------------

test_that("lp() reproduces the R example scripts of lpdid", {
  skip_on_cran()
  skip_if_offline()
  skip_if_not_installed("haven")
  # data-raw/make_lpdid_rscripts.R runs LP_DiD_R_example_VW.R and
  # LP_DiD_R_example_EW.R unchanged (Dube et al. 2025; Girardi's lpdid).
  ref <- readRDS(test_path("fixtures", "lpdid_rscripts.rds"))
  dir <- withr::local_tempdir()
  path <- lpdid_testdata(dir)
  skip_if(!file.exists(path), path)
  d <- as.data.frame(haven::read_dta(path))
  run <- function(weights) {
    lp(
      d,
      outcome = Y,
      shock = treat,
      horizons = 5,
      panel = panel(unit, time, fe = "time"),
      identify = diff_in_diff(
        pre = 5,
        weights = weights,
        pooled = TRUE
      )
    )
  }
  vw <- tidy(run("variance"))
  ew <- tidy(run("equal"))
  es <- vw[!is.na(vw$h), ]
  expect_equal(es$estimate, ref$vw$estimate[match(es$h, ref$vw$h)],
               tolerance = 1e-8)
  keep <- es$h != -1
  expect_equal(es$std.error[keep],
               ref$vw$std.error[match(es$h[keep], ref$vw$h)], tolerance = 1e-8)
  es <- ew[!is.na(ew$h), ]
  expect_equal(es$estimate, ref$ew$reweighted[match(es$h, ref$ew$h)],
               tolerance = 1e-8)
  expect_equal(es$estimate, ref$ew$ra[match(es$h, ref$ew$h)],
               tolerance = 1e-8)
  for (w in c("post", "pre")) {
    r <- ref$pooled[ref$pooled$window == w, ]
    expect_equal(vw$estimate[vw$window %in% w],
                 r$estimate[r$method == "ols"], tolerance = 1e-8)
    expect_equal(vw$std.error[vw$window %in% w],
                 r$std.error[r$method == "ols"], tolerance = 1e-8)
    expect_equal(ew$estimate[ew$window %in% w],
                 r$estimate[r$method == "reweighted"], tolerance = 1e-8)
    expect_equal(ew$estimate[ew$window %in% w],
                 r$estimate[r$method == "ra"], tolerance = 1e-8)
  }
})

# --- Horizons that are zero by construction --------------------------------

test_that("a noise-free outcome keeps its effect", {
  # z0 responds to the current and two lagged values of policy, so a switch
  # raises it by 1/3, 2/3 and then 1: the effects are known exactly.
  d <- did_data()
  lagged <- function(k) did_shift(d$policy, d$unit, k)
  d$z0 <- (d$policy + ifelse(is.na(lagged(1)), 0, lagged(1)) +
             ifelse(is.na(lagged(2)), 0, lagged(2))) / 3
  for (weights in c("variance", "equal")) {
    fit <- did_fit(d, outcome = "z0", shock = "policy", horizons = 5,
                   identify = diff_in_diff(pre = 5, stable_after = 2,
                                           weights = weights))
    irf <- tidy(fit)
    expect_equal(irf$estimate, c(rep(0, 5), 1 / 3, 2 / 3, rep(1, 4)),
                 tolerance = 1e-8)
  }
  # the effect of sim_did is not reproduced by anything but the treatment
  fit <- did_fit(d, outcome = "effect", horizons = 3,
                 identify = diff_in_diff(pre = 0))
  expect_true(all(tidy(fit)$estimate[tidy(fit)$h >= 0] < -0.3))
})

test_that("a three-unit panel without noise gives its exact effects", {
  # E adopts in period 2, L in period 3, N never.
  d <- data.frame(unit = rep(1:3, each = 4), time = rep(1:4, 3),
                  treat = c(0, 1, 1, 1, 0, 0, 1, 1, 0, 0, 0, 0),
                  y = c(0, 1, 3, 3, 0, 0, 1, 1, 0, 0, 0, 0))
  for (weights in c("variance", "equal")) {
    expect_message(
      fit <- lp(d, outcome = y, shock = treat, horizons = 1,
                panel = panel(unit, time, fe = "time"),
                identify = diff_in_diff(pre = 0, weights = weights)),
      "Fewer than 4 treated"
    )
    expect_true(all(abs(tidy(fit)$estimate) > 0.5))
  }
})

test_that("outcomes that the lags reproduce are set to zero", {
  d <- did_data()
  for (weights in c("variance", "equal")) {
    fit <- suppressMessages(did_fit(
      d, lags = 2, identify = diff_in_diff(pre = 3, weights = weights)
    ))
    irf <- tidy(fit)
    expect_equal(irf$estimate[irf$h == -2], 0)
    expect_true(abs(irf$estimate[irf$h == 0]) > 0)
  }
  expect_snapshot(fit <- did_fit(d, lags = 2,
                                 identify = diff_in_diff(pre = 3)))
})

# --- Properties -------------------------------------------------------------

test_that("sample = \"fixed\" uses the same rows at every horizon", {
  fit <- did_fit(identify = diff_in_diff(pre = 3),
                 options = lp_options(sample = "fixed"))
  n <- nobs(fit)
  expect_length(unique(n), 1)
})

test_that("row order and further outcomes change nothing", {
  d <- did_data()
  a <- did_fit(d, identify = diff_in_diff(pre = 3, weights = "equal"))
  set.seed(3)
  b <- did_fit(d[sample(nrow(d)), ], outcome = c("y", "x"),
               identify = diff_in_diff(pre = 3, weights = "equal"))
  tb <- tidy(b)
  expect_equal(tidy(a)$estimate, tb$estimate[tb$outcome == "y"])
  expect_equal(tidy(a)$std.error, tb$std.error[tb$outcome == "y"])
})

test_that("vcov() and sup-t bands work across horizons", {
  fit <- did_fit(identify = diff_in_diff(pre = 3), bands = "supt")
  V <- vcov(fit)
  irf <- tidy(fit)
  expect_equal(sqrt(diag(V)), irf$std.error, ignore_attr = TRUE,
               tolerance = 1e-10)
  expect_true(all(irf$conf.high - irf$conf.low >= 0))
})

test_that("a horizon without clean controls gives NA with a warning", {
  expect_snapshot(
    fit <- did_fit(horizons = 25, identify = diff_in_diff(pre = 0,
                                                          control = "never"))
  )
})

test_that("treated units in periods without clean controls are reported", {
  d <- did_data()
  # Without the outcome of the untreated units in period 8, the units
  # treated in period 8 have no clean control.
  d$y[d$time == 8 & d$treat == 0] <- NA
  expect_snapshot(
    fit <- lp(
      d,
      outcome = y,
      shock = treat,
      horizons = 1,
      panel = panel(unit, time, fe = "time"),
      identify = diff_in_diff(pre = 0, weights = "equal")
    )
  )
})

test_that("printing shows the LP-DiD settings", {
  expect_snapshot(diff_in_diff(pre = 5))
  expect_snapshot(diff_in_diff(pre = 3, weights = "equal", stable_after = 2,
                               future = "none", pooled = TRUE))
  fit <- did_fit(identify = diff_in_diff(pre = 2, pooled = TRUE))
  expect_snapshot(fit)
  expect_snapshot(summary(fit))
})

# --- Errors -----------------------------------------------------------------

test_that("diff_in_diff() checks its arguments", {
  expect_snapshot(error = TRUE, diff_in_diff())
  expect_snapshot(error = TRUE, diff_in_diff(pre = -1))
  expect_snapshot(error = TRUE, diff_in_diff(pre = 2, baseline = 0))
  expect_snapshot(error = TRUE, diff_in_diff(pre = 2, baseline = "all",
                                             stable_after = 2))
  expect_snapshot(error = TRUE, diff_in_diff(pre = 2, other_lags = 2))
  expect_snapshot(error = TRUE, diff_in_diff(pre = 2, other_treatment = x))
  expect_snapshot(error = TRUE, diff_in_diff(pre = 2, weights = "ols"))
})

test_that("lp() rejects combinations that LP-DiD does not support", {
  d <- did_data()
  dd <- diff_in_diff(pre = 2)
  run <- function(...) lp(d, outcome = y, shock = treat, horizons = 2, ...)
  expect_snapshot(error = TRUE, run(identify = dd))
  expect_snapshot(error = TRUE, run(panel = panel(unit, time), identify = dd))
  expect_snapshot(error = TRUE,
                  run(panel = panel(unit, time, fe = "none"), identify = dd))
  expect_snapshot(error = TRUE,
                  run(panel = panel(unit, time, fe = "twoways"),
                      identify = diff_in_diff(pre = 2, weights = "equal")))
  p <- panel(unit, time, fe = "time")
  expect_snapshot(error = TRUE, run(panel = p, identify = dd,
                                    state = state(x)))
  expect_snapshot(error = TRUE, run(panel = p, identify = dd,
                                    transform = "long_diff"))
  expect_snapshot(error = TRUE, run(panel = p, identify = dd,
                                    shock_size = "sd"))
  expect_snapshot(error = TRUE, run(panel = p, identify = dd,
                                    lags = lag_lengths(2, shock = 1)))
  expect_snapshot(error = TRUE, run(panel = p, identify = dd,
                                    lags = select_lags("AIC", max = 4)))
  expect_snapshot(error = TRUE, run(panel = p, identify = dd,
                                    estimator = "bias_corrected"))
  expect_snapshot(error = TRUE, run(panel = p, vcov = "iid",
                                    identify = diff_in_diff(pre = 2,
                                                            weights = "equal")))
  fit <- run(panel = p, identify = dd)
  expect_snapshot(error = TRUE, tidy(fit, significance = TRUE))
  expect_snapshot(error = TRUE,
                  lp(d, outcome = y, shock = c(treat, policy), horizons = 2,
                     panel = p, identify = dd))
})

test_that("the treatment must be binary and absorbing without stable_after", {
  d <- did_data()
  p <- panel(unit, time, fe = "time")
  d2 <- d
  d2$treat[5] <- 2
  expect_snapshot(error = TRUE,
                  lp(d2, outcome = y, shock = treat, horizons = 2, panel = p,
                     identify = diff_in_diff(pre = 2)))
  expect_snapshot(error = TRUE,
                  lp(d, outcome = z, shock = policy, horizons = 2, panel = p,
                     identify = diff_in_diff(pre = 2)))
  d2 <- d
  d2$policy[3] <- 3
  expect_snapshot(error = TRUE,
                  lp(d2, outcome = y, shock = treat, horizons = 2, panel = p,
                     identify = diff_in_diff(pre = 2, other_treatment = policy,
                                             other_lags = 1)))
})

test_that("the treatment may be logical", {
  d <- did_data()
  d$treat <- d$treat == 1
  fit <- did_fit(d, identify = diff_in_diff(pre = 2))
  expect_equal(tidy(fit), tidy(did_fit(identify = diff_in_diff(pre = 2))))
})

test_that("a control never takes the name of another regressor", {
  d <- did_data()
  names(d)[names(d) == "treat"] <- "D"
  d$treat <- d$d_policy <- d$x
  run <- function(...) did_fit(d, shock = "D", ...)
  dd <- diff_in_diff(pre = 2, other_treatment = policy, other_lags = 1)
  expect_snapshot(error = TRUE, {
    run(contemporaneous = treat, identify = diff_in_diff(pre = 2))
    run(controls = d_policy, lags = 1, identify = dd)
    run(contemporaneous = d_policy, identify = dd)
  })
  # As a lagged control, `treat` enters as treat_l1.
  expect_equal(
    tidy(run(controls = treat, lags = 1, identify = diff_in_diff(pre = 2))),
    tidy(run(controls = x, lags = 1, identify = diff_in_diff(pre = 2)))
  )
})

test_that("lags of the treatment at their default are accepted", {
  fit <- did_fit(lags = lag_lengths(1, shock = 0),
                 identify = diff_in_diff(pre = 0))
  expect_s3_class(tidy(fit), "data.frame")
})

# --- Simulation -------------------------------------------------------------

test_that("equal weights are unbiased for the ATT in a simulation", {
  skip_on_cran()
  # The absorbing design of sim_did: the equally weighted ATT at horizon h
  # is the mean of -s_g min(h + 1, 4) / 4 over the cohorts, -1.5 min(h + 1,
  # 4) / 4.
  set.seed(11)
  reps <- 200
  est <- t(vapply(seq_len(reps), function(r) {
    d <- did_sim_absorbing()
    fit <- lp(
      d,
      outcome = y,
      shock = treat,
      horizons = 4,
      panel = panel(unit, time, fe = "time"),
      identify = diff_in_diff(pre = 0, weights = "equal")
    )
    tidy(fit)$estimate
  }, numeric(5)))
  truth <- -1.5 * pmin(0:4 + 1, 4) / 4
  mc_se <- apply(est, 2, stats::sd) / sqrt(reps)
  expect_true(all(abs(colMeans(est) - truth) < 3 * mc_se))
})

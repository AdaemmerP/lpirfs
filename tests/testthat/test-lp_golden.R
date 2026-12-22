# lp() with recursive(method = "jorda") against lpirfs 0.2.6. The point
# estimates must agree; the bands against the variance d' V d of the linear
# combination of the first-lag coefficients (Jorda 2005).

# Responses as an array outcome x horizon x shock, the layout of 0.2.6.
irf_array <- function(fit, what = "estimate", state = NA) {
  irf <- tidy(fit)
  irf <- irf[if (is.na(state)) is.na(irf$state) else irf$state %in% state, ]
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

test_that("the method of Jorda (2005) reproduces lpirfs 0.2.6", {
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

  skip_if_not_installed("sandwich")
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

test_that("shorter lags of the controls reproduce lags_exog of lp_lin()", {
  # Two lags of the exogenous variable, four of the system; the VAR of the
  # shock matrix has the same regressors.
  case <- golden_case("lin_exog")
  a <- case$args
  ref <- golden_bands("lin_exog")
  fit <- lp(cbind(as.data.frame(a$endog_data), a$exog_data),
            outcome = c(GDP_gap, Infl, FF),
            controls = xx,
            lags = lag_lengths(a$lags_endog_lin, controls = a$lags_exog),
            horizons = a$hor,
            identify = recursive(method = "jorda"))
  expect_irf_equal(irf_array(fit), case$result$irf_lin_mean)
  expect_irf_equal(fit@shock_matrix, ref$shock_matrix)
  expect_irf_equal(irf_array(fit, "std.error"),
                   (ref$irf_lin_up - ref$irf_lin_mean) / a$confint)
})

test_that("a shock of one standard deviation is a column of the Cholesky factor", {
  # The reference scales column s by the standard deviation of the
  # reduced-form residual of variable s, sqrt(sum_j A[s, j]^2); lp() scales
  # by A[s, s], the standard deviation of the orthogonalized innovation, as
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

test_that("select_lags() chooses the lag length of the VAR as 0.2.6 does", {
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


# States ------------------------------------------------------------------------

# lp_nl() with equal lag lengths: the method of Jorda (2005) with state().
# The weight of labels[2] is F_t, increasing in x. The reference weights the
# regime of irf_s2 with its switching variable for dummies and with
# exp(-gamma z) / (1 + exp(-gamma z)) = 1 - F_t for the logistic function,
# so labels[2] corresponds to irf_s2 for dummies and to irf_s1 otherwise.
lp_nl_case <- function(case) {
  a  <- case$args
  sw <- a$switching
  lag <- if (isFALSE(a$lag_switching)) 0 else 1
  st <- if (isFALSE(a$use_logistic)) {
    state(sw, lag = lag)
  } else {
    state(as.numeric(scale(hp_cycle(sw, a$lambda))), transition = "logistic",
          gamma = a$gamma, lag = lag)
  }
  lp(as.data.frame(a$endog_data), outcome = everything(),
     lags = a$lags_endog_nl, horizons = a$hor,
     identify = recursive(method = "jorda"), state = st,
     shock_size = if (a$shock_type == 0) "sd" else "unit")
}

state_array <- function(fit, state, what = "estimate") {
  irf_array(fit, what, state)
}

test_that("state() reproduces lp_nl() of lpirfs 0.2.6", {
  for (id in c("nl_dummy_vignette", "nl_dummy_lagged", "nl_equal_lags")) {
    case <- golden_case(id)
    fit  <- lp_nl_case(case)
    ref  <- golden_bands(id)
    high <- if (isFALSE(case$args$use_logistic)) "s2" else "s1"
    low  <- setdiff(c("s1", "s2"), high)
    for (st in c("low", "high")) {
      s <- if (st == "high") high else low
      expect_irf_equal(state_array(fit, st),
                       case$result[[paste0("irf_", s, "_mean")]])
      se_ref <- (ref[[paste0("irf_", s, "_up")]] -
                   ref[[paste0("irf_", s, "_mean")]]) / case$args$confint
      expect_irf_equal(state_array(fit, st, "std.error"), se_ref)
    }
  }
})

test_that("state() scales a shock of one standard deviation by A[s, s]", {
  case <- golden_case("nl_gap_gamma_5")
  fit  <- lp_nl_case(case)
  A    <- fit@shock_matrix
  ratio <- sqrt(rowSums(A^2)) / diag(A)
  for (st in c("low", "high")) {
    s <- if (st == "high") "s1" else "s2"
    irf <- state_array(fit, st)
    for (j in 1:3) irf[, , j] <- irf[, , j] * ratio[j]
    expect_irf_equal(irf, case$result[[paste0("irf_", s, "_mean")]])
  }
})


# Observed shocks ---------------------------------------------------------------

# lp_lin_iv() without instruments regresses each outcome on the shock in t
# and the lags of all endogenous variables. With the shock among them, this
# is lp() with the other variables as controls. Its horizon index h = 1
# is h = 0 here; its Newey-West bandwidth at horizon h is h + 1.
lp_iv_case <- function(case, data = as.data.frame(case$args$endog_data),
                       horizons = case$args$hor - 1, nw_lag = case$args$nw_lag,
                       transform = "level") {
  a <- case$args
  lp(data, outcome = c(Gov, Tax, GDP), shock = Gov, controls = c(Tax, GDP),
     lags = a$lags_endog_lin, horizons = horizons, vcov = "NW",
     transform = transform,
     options = lp_options(deterministic = c("constant", "trend",
                                            "trend2")[a$trend + 1],
                          nw_lag = nw_lag))
}

test_that("an observed shock reproduces lp_lin_iv() of lpirfs 0.2.6", {
  for (id in c("liniv_example", "liniv_trend_1", "liniv_trend_2")) {
    case <- golden_case(id)
    expect_irf_equal(irf_array(lp_iv_case(case))[, , 1],
                     case$result$irf_lin_mean)
  }

  # Levels of Gov, Tax and GDP with four lags are close to collinear; the
  # standard errors agree to about 1e-7.
  case <- golden_case("liniv_nw_lag")
  fit  <- lp_iv_case(case)
  ref  <- case$result
  expect_irf_equal(irf_array(fit, "std.error")[, , 1],
                   (ref$irf_lin_up - ref$irf_lin_mean) / case$args$confint,
                   tolerance = 1e-6)

  # Bandwidth h + 1 at horizon h, one horizon at a time
  case <- golden_case("liniv_example")
  ref  <- case$result
  se <- vapply(0:(case$args$hor - 1), function(h) {
    fit <- lp_iv_case(case, horizons = h, nw_lag = h + 1)
    fit@irf$std.error[fit@irf$h == h]
  }, numeric(3))
  expect_irf_equal(se, (ref$irf_lin_up - ref$irf_lin_mean) / case$args$confint,
                   tolerance = 1e-6)
})

test_that("shorter lags of the shock reproduce lags_exog of lp_lin_iv()", {
  # The shock enters as exog_data with two lags, the outcomes with four.
  case <- golden_case("liniv_example_exog")
  a <- case$args
  ref <- case$result
  run <- function(horizons, nw_lag = NULL) {
    lp(cbind(a$shock, as.data.frame(a$endog_data)),
       outcome = c(Tax, GDP),
       shock = Gov,
       controls = c(Tax, GDP),
       lags = lag_lengths(a$lags_endog_lin, shock = a$lags_exog),
       horizons = horizons,
       vcov = "NW",
       options = lp_options(nw_lag = nw_lag))
  }
  expect_irf_equal(irf_array(run(a$hor - 1))[, , 1], ref$irf_lin_mean)

  # Bandwidth h + 1 at horizon h, one horizon at a time
  se <- vapply(0:(a$hor - 1), function(h) {
    fit <- run(h, nw_lag = h + 1)
    fit@irf$std.error[fit@irf$h == h]
  }, numeric(2))
  expect_irf_equal(se, (ref$irf_lin_up - ref$irf_lin_mean) / a$confint)
})

test_that("levels reproduce cumul_mult of lp_lin_iv()", {
  # cumul_mult regresses y[t + h] - y[t - 1] on lags in levels, which
  # include y[t - 1], so the responses are those in levels. The reference
  # forms y[t - 1] after dropping the first `lags` rows, so its sample
  # starts one period later.
  case <- golden_case("liniv_cumul")
  expect_gte(case$args$lags_endog_lin, 1)
  data <- as.data.frame(case$args$endog_data)[-1, ]
  fit  <- lp_iv_case(case, data = data)
  expect_irf_equal(irf_array(fit)[, , 1], case$result$irf_lin_mean)
})


# Panels -----------------------------------------------------------------------

# Responses and standard errors of one regime (or of the linear model) in
# horizon order, against those of lp_lin_panel() or lp_nl_panel().
expect_golden_panel <- function(id, fit, regimes = c(NA, NA)) {
  case <- golden_case(id)
  ref  <- case$result
  irf  <- tidy(fit)
  if (case$fun == "lp_lin_panel") {
    refs <- list(list(mean = ref$irf_panel_mean, up = ref$irf_panel_up,
                      state = NA))
  } else {
    # lp_nl_panel() weights its first regime with 1 - F(-gamma x) = F(gamma x)
    # of the logistic function in state(), so its regimes map to `regimes`.
    refs <- list(list(mean = ref$irf_s1_mean, up = ref$irf_s1_up,
                      state = regimes[1]),
                 list(mean = ref$irf_s2_mean, up = ref$irf_s2_up,
                      state = regimes[2]))
  }
  for (r in refs) {
    rows <- if (is.na(r$state)) is.na(irf$state) else irf$state %in% r$state
    expect_irf_equal(irf$estimate[rows], as.vector(r$mean))
    expect_irf_equal(irf$std.error[rows],
                     as.vector(r$up - r$mean) / case$args$confint)
  }
}

# lp() for a panel case: horizons 0 to hor - 1, the Bartlett bandwidth of
# vcovSCC() and vcovNW() in plm, floor(max T_i^(1/4)) = 2 for sim_panel.
lp_panel_case <- function(id, vcov, lags = 0, ...) {
  a <- golden_case(id)$args
  lp(a$data_set, outcome = y, shock = !!rlang::sym(a$shock), lags = lags,
     horizons = a$hor - 1, panel = panel(id, year, fe = a$panel_effect),
     vcov = vcov, options = lp_options(nw_lag = 2), ...)
}

test_that("lp() reproduces lp_lin_panel() of lpirfs 0.2.6", {
  # Classical standard errors with the absorbed fixed effects in the degrees
  # of freedom, as plm
  expect_golden_panel("pan_plain", lp_panel_case("pan_plain", "iid"))
  expect_golden_panel("pan_twoways", lp_panel_case("pan_twoways", "iid"))
  expect_golden_panel("pan_iv", lp_panel_case("pan_iv", "iid",
                                              identify = iv(z)))

  # vcovSCC() is Driscoll-Kraay, vcovNW() Newey-West within units; neither
  # has a small-sample correction
  expect_golden_panel("pan_scc", lp_panel_case("pan_scc", "DK"))
  expect_golden_panel("pan_twoways_scc", lp_panel_case("pan_twoways_scc", "DK"))
  expect_golden_panel("pan_nw", lp_panel_case("pan_nw", "NW"))
  expect_golden_panel("pan_iv_scc", lp_panel_case("pan_iv_scc", "DK",
                                                  identify = iv(z)))
  expect_golden_panel("pan_aggregate_shock",
                      lp_panel_case("pan_aggregate_shock", "DK"))

  # cumul_mult is the long difference y[t + h] - y[t - 1]
  expect_golden_panel("pan_cumul", lp_panel_case("pan_cumul", "DK",
                                                 transform = "long_diff"))

  # Lags of the outcome and the shock, and a contemporaneous control with lags
  expect_golden_panel("pan_controls", lp_panel_case("pan_controls", "DK",
                                                    lags = 2))
  expect_golden_panel("pan_controls_contemp",
                      lp_panel_case("pan_controls_contemp", "DK", lags = 2,
                                    contemporaneous = w))
})

test_that("state() reproduces lp_nl_panel() of lpirfs 0.2.6", {
  logistic <- function(lag = 1) {
    state(w, transition = "logistic", gamma = 3, lag = lag)
  }
  high_low <- c("high", "low")
  expect_golden_panel("nlpan_plain",
                      lp_panel_case("nlpan_plain", "iid", state = logistic()),
                      high_low)
  expect_golden_panel("nlpan_unlagged",
                      lp_panel_case("nlpan_unlagged", "iid",
                                    state = logistic(lag = 0)), high_low)
  expect_golden_panel("nlpan_scc",
                      lp_panel_case("nlpan_scc", "DK", state = logistic()),
                      high_low)
  expect_golden_panel("nlpan_nw",
                      lp_panel_case("nlpan_nw", "NW", state = logistic()),
                      high_low)
  expect_golden_panel("nlpan_twoways",
                      lp_panel_case("nlpan_twoways", "DK", state = logistic()),
                      high_low)
  # The lagged controls are interacted with both regimes
  expect_golden_panel("nlpan_controls",
                      lp_panel_case("nlpan_controls", "DK", lags = 2,
                                    state = logistic()), high_low)
  # A dummy is the weight of the second regime
  expect_golden_panel("nlpan_dummy",
                      lp_panel_case("nlpan_dummy", "iid", state = state(d)),
                      c("low", "high"))
})

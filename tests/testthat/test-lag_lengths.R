# Lag lengths per group: lag_lengths() against regressions built by hand
# with lm(), AER::ivreg() and fixest::feols(), and the rules for the
# combinations with recursive(), the bootstrap and select_lags().

ir <- interest_rules_var_data
n_ir <- nrow(ir)
ts_data <- ir
ts_data$w <- withr::with_seed(1, 0.5 * ir$Infl + stats::rnorm(n_ir))
ts_data$regime <- as.numeric(ir$Infl > stats::median(ir$Infl))
ag <- ag_data[-(1:6), ]

# Newey-West as in lp(): Bartlett weights, bandwidth h, no prewhitening and
# no small-sample factor.
nw_se <- function(m, coef, L) {
  unname(sqrt(sandwich::NeweyWest(m, lag = L, prewhite = FALSE,
                                  adjust = FALSE)[coef, coef]))
}

# Lags 1..L of the variables `vars` on the dates `t`, named v_l1, ...
lag_block <- function(d, vars, L, t) {
  cols <- list()
  for (l in seq_len(L)) {
    for (v in vars) cols[[paste0(v, "_l", l)]] <- d[[v]][t - l]
  }
  if (length(cols) == 0) return(matrix(numeric(0), length(t), 0))
  do.call(cbind, cols)
}

# Lag lengths of each group as a list, from lag_lengths(4, ...) style
# arguments.
groups_of <- function(p) as.list(lag_vector(p))

# Every group set to 0, 1 and p in turn, the others at p.
lag_grid <- function(p, groups) {
  out <- list()
  for (g in groups) {
    for (v in c(0L, 1L, p)) {
      args <- list(p)
      args[[g]] <- v
      out[[paste0(g, "=", v)]] <- do.call(lag_lengths, args)
    }
  }
  out
}

response <- function(fit, h, state = NA) {
  irf <- fit@irf
  rows <- irf$h == h & (if (is.na(state)) is.na(irf$state) else
    irf$state %in% state)
  irf[rows, , drop = FALSE]
}


# Equality with a single number and with the saved responses ----------------

test_that("lag_lengths(p) gives the same results as lags = p", {
  same <- function(...) {
    a <- lp(..., lags = 3)
    b <- lp(..., lags = lag_lengths(3))
    expect_identical(a@irf, b@irf)
    expect_identical(a@diagnostics, b@diagnostics)
    expect_identical(a@influence, b@influence)
    expect_identical(a@shock_matrix, b@shock_matrix)
  }
  same(ir, outcome = GDP_gap, shock = FF, controls = Infl, horizons = 4)
  same(ir, outcome = c(GDP_gap, Infl, FF), horizons = 4,
       identify = recursive())
  same(ir, outcome = c(GDP_gap, Infl, FF), horizons = 4,
       identify = recursive(method = "jorda"))
  same(ag, outcome = GDP, shock = Gov, identify = iv(Gov_shock_mean),
       horizons = 4)
  same(sim_panel, outcome = y, shock = x, controls = w, horizons = 3,
       panel = panel(id, year))
})

test_that("lag_lengths(p, shock = 0) reproduces the saved responses", {
  ref <- readRDS(test_path("fixtures", "no_shock_lags.rds"))
  L <- function(p) lag_lengths(p, shock = 0)
  fits <- list(
    observed = lp(ir, outcome = c(GDP_gap, Infl), shock = FF, lags = L(4),
                  horizons = 8),
    observed_controls = lp(ir, outcome = GDP_gap, shock = FF, lags = L(2),
                           controls = Infl, horizons = 8,
                           transform = "cumulative"),
    observed_contemporaneous = lp(ir, outcome = FF, shock = GDP_gap,
                                  lags = L(3), contemporaneous = Infl,
                                  horizons = 6),
    observed_state = lp(ag, outcome = GDP, shock = Gov_shock_mean,
                        lags = L(4), controls = GDP_MA, horizons = 8,
                        state = state(GDP_MA - 0.8, transition = "logistic",
                                      gamma = 3, difference = TRUE)),
    iv = lp(ag, outcome = c(GDP, Tax), shock = Gov,
            identify = iv(Gov_shock_mean), lags = L(4), horizons = 8),
    iv_state = lp(ag, outcome = GDP, shock = Gov,
                  identify = iv(Gov_shock_mean), lags = L(2), horizons = 6,
                  state = state(as.numeric(GDP_MA > 0.8))),
    panel = lp(sim_panel, outcome = y, shock = x, lags = L(2), controls = w,
               horizons = 4, panel = panel(id, year)),
    panel_iv = lp(sim_panel, outcome = y, shock = x, identify = iv(z),
                  lags = L(2), horizons = 4,
                  panel = panel(id, year, fe = "twoways"))
  )
  expect_setequal(names(fits), names(ref))
  # The fixture was computed on one platform; linear algebra libraries
  # differ in the last digits, most in the weakly instrumented regime of
  # iv_state. The tolerance is that of the golden tests.
  for (nm in names(fits)) {
    expect_equal(fits[[nm]]@irf[names(ref[[nm]])], ref[[nm]],
                 tolerance = 1e-8, label = nm)
  }
})


# Cross-checks with lm(), AER::ivreg() and fixest ---------------------------

test_that("an observed shock matches lm() for every group at 0, 1 and p", {
  skip_if_not_installed("sandwich")
  d <- ts_data
  for (nm in names(grid <- lag_grid(3L, c("outcome", "shock", "controls",
                                         "contemporaneous")))) {
    p <- groups_of(grid[[nm]])
    fit <- lp(d, outcome = GDP_gap, shock = FF, controls = Infl,
              contemporaneous = w, lags = grid[[nm]], horizons = 3,
              vcov = "NW")
    for (h in c(0, 3)) {
      t <- (max(unlist(p[-1])) + 1):(n_ir - h)
      X <- cbind(s = d$FF[t], w = d$w[t],
                 lag_block(d, "GDP_gap", p$outcome, t),
                 lag_block(d, "FF", p$shock, t),
                 lag_block(d, "Infl", p$controls, t),
                 lag_block(d, "w", p$contemporaneous, t))
      m <- lm(d$GDP_gap[t + h] ~ X)
      r <- response(fit, h)
      expect_equal(r$estimate, unname(coef(m)["Xs"]), tolerance = 1e-8,
                   label = paste(nm, h))
      expect_equal(r$std.error, nw_se(m, "Xs", h), tolerance = 1e-8,
                   label = paste(nm, h))
      expect_equal(r$nobs, length(t))
    }
  }
})

test_that("iv() matches AER::ivreg() for every group at 0, 1 and p", {
  skip_if_not_installed("AER")
  skip_if_not_installed("sandwich")
  d <- ag
  n <- nrow(d)
  for (nm in names(grid <- lag_grid(3L, c("outcome", "shock", "controls",
                                         "contemporaneous")))) {
    p <- groups_of(grid[[nm]])
    fit <- lp(d, outcome = GDP, shock = Gov, identify = iv(Gov_shock_mean),
              controls = Tax, contemporaneous = GDP_MA, lags = grid[[nm]],
              horizons = 2, vcov = "NW")
    h <- 2
    # The instruments take the default length.
    t <- (max(unlist(p)) + 1):(n - h)
    W <- cbind(GDP_MA = d$GDP_MA[t],
               lag_block(d, "GDP", p$outcome, t),
               lag_block(d, "Gov", p$shock, t),
               lag_block(d, "Tax", p$controls, t),
               lag_block(d, "GDP_MA", p$contemporaneous, t),
               lag_block(d, "Gov_shock_mean", p$default, t))
    s <- d$Gov[t]
    z <- d$Gov_shock_mean[t]
    y <- d$GDP[t + h]
    m <- AER::ivreg(y ~ s + W | z + W)
    r <- response(fit, h)
    expect_equal(r$estimate, unname(coef(m)["s"]), tolerance = 1e-8,
                 label = nm)
    expect_equal(r$std.error, nw_se(m, "s", h), tolerance = 1e-8, label = nm)
  }
})

test_that("recursive() matches lm() with controls and contemporaneous lags", {
  skip_if_not_installed("sandwich")
  d <- ts_data
  grid <- c(lag_grid(3L, c("controls", "contemporaneous")),
            list(default0 = lag_lengths(0, controls = 2,
                                        contemporaneous = 1)))
  for (nm in names(grid)) {
    p <- groups_of(grid[[nm]])
    fit <- lp(d, outcome = GDP_gap, controls = regime, contemporaneous = w,
              lags = grid[[nm]], horizons = 3,
              identify = recursive(order = c(GDP_gap, Infl, FF)),
              vcov = "HC1")
    order <- c("GDP_gap", "Infl", "FF")
    for (s in c("Infl", "FF")) {
      before <- order[seq_len(match(s, order) - 1)]
      for (h in c(1, 3)) {
        t <- (max(unlist(p)) + 1):(n_ir - h)
        X <- cbind(s = d[[s]][t], w = d$w[t],
                   as.matrix(d[t, before, drop = FALSE]),
                   lag_block(d, order, p$default, t),
                   lag_block(d, "regime", p$controls, t),
                   lag_block(d, "w", p$contemporaneous, t))
        m <- lm(d$GDP_gap[t + h] ~ X)
        r <- response(fit, h)
        r <- r[r$shock == s, ]
        expect_equal(r$estimate, unname(coef(m)["Xs"]), tolerance = 1e-8,
                     label = paste(nm, s, h))
        se <- unname(sqrt(sandwich::vcovHC(m, type = "HC1")["Xs", "Xs"]))
        expect_equal(r$std.error, se, tolerance = 1e-8,
                     label = paste(nm, s, h))
      }
    }
  }
})

test_that("recursive(method = \"jorda\") allows shorter lags of the controls", {
  # The VAR of the shock matrix has the same regressors in every equation,
  # the lags of the ordering and of the controls, so least squares equation
  # by equation is its estimator.
  d <- ts_data
  order <- c("GDP_gap", "Infl", "FF")
  for (pc in c(0L, 1L)) {
    fit <- lp(d, outcome = c(GDP_gap, Infl, FF), controls = w,
              lags = lag_lengths(3, controls = pc), horizons = 2,
              identify = recursive(method = "jorda"))
    t <- 4:n_ir
    W <- cbind(lag_block(d, order, 3, t), lag_block(d, "w", pc, t))
    U <- stats::lm.fit(cbind(1, W), as.matrix(d[t, order]))$residuals
    A <- t(chol(stats::cov(U)))
    D <- sweep(A, 2, diag(A), "/")
    expect_equal(unname(fit@shock_matrix), unname(D), tolerance = 1e-8)
    h <- 2
    # The regressions are dated one period after the shock.
    t <- 4:(n_ir - h + 1)
    W <- cbind(lag_block(d, order, 3, t), lag_block(d, "w", pc, t))
    for (k in order) {
      b <- coef(lm(d[[k]][t + h - 1] ~ W))
      b1 <- b[paste0("W", order, "_l1")]
      r <- response(fit, h)
      expect_equal(r$estimate[r$outcome == k], unname(drop(b1 %*% D)),
                   tolerance = 1e-8)
    }
  }
})

test_that("state() matches lm() for every group at 0, 1 and p", {
  skip_if_not_installed("sandwich")
  d <- ts_data
  for (nm in names(grid <- lag_grid(2L, c("outcome", "shock", "controls",
                                         "contemporaneous")))) {
    p <- groups_of(grid[[nm]])
    fit <- lp(d, outcome = GDP_gap, shock = FF, controls = Infl,
              contemporaneous = w, lags = grid[[nm]], horizons = 2,
              state = state(regime))
    h <- 2
    t <- (max(unlist(p[-1]), 1) + 1):(n_ir - h)
    X <- cbind(s = d$FF[t], w = d$w[t],
               lag_block(d, "GDP_gap", p$outcome, t),
               lag_block(d, "FF", p$shock, t),
               lag_block(d, "Infl", p$controls, t),
               lag_block(d, "w", p$contemporaneous, t))
    F <- d$regime[t - 1]
    XF <- cbind(X * (1 - F), X * F)
    colnames(XF) <- c(paste0(colnames(X), "_low"), paste0(colnames(X), "_high"))
    m <- lm(d$GDP_gap[t + h] ~ XF)
    for (st in c("low", "high")) {
      cf <- paste0("XFs_", st)
      r <- response(fit, h, st)
      expect_equal(r$estimate, unname(coef(m)[cf]), tolerance = 1e-8,
                   label = paste(nm, st))
      expect_equal(r$std.error, nw_se(m, cf, h), tolerance = 1e-8,
                   label = paste(nm, st))
    }
  }
})

test_that("panels match fixest::feols() for every group at 0, 1 and p", {
  skip_if_not_installed("fixest")
  d <- sim_panel
  at <- function(v, k) {
    d[[v]][match(paste(d$id, d$year + k), paste(d$id, d$year))]
  }
  lags_of <- function(v, L) {
    if (L == 0) return(character(0))
    for (l in seq_len(L)) d[[paste0(v, "_l", l)]] <<- at(v, -l)
    paste0(v, "_l", seq_len(L))
  }
  for (nm in names(grid <- lag_grid(2L, c("outcome", "shock", "controls",
                                         "contemporaneous")))) {
    p <- groups_of(grid[[nm]])
    for (iv_case in c(FALSE, TRUE)) {
      fit <- lp(sim_panel, outcome = y, shock = x, controls = a,
                contemporaneous = w, lags = grid[[nm]], horizons = 2,
                identify = if (iv_case) iv(z),
                panel = panel(id, year))
      h <- 2
      d$Y <- at("y", h)
      rhs <- c("w", lags_of("y", p$outcome), lags_of("x", p$shock),
               lags_of("a", p$controls), lags_of("w", p$contemporaneous),
               if (iv_case) lags_of("z", p$default))
      f <- if (iv_case) {
        stats::as.formula(paste("Y ~", paste(rhs, collapse = " + "),
                                "| id | x ~ z"))
      } else {
        stats::as.formula(paste("Y ~", paste(c("x", rhs), collapse = " + "),
                                "| id"))
      }
      m <- fixest::feols(f, d, vcov = ~id, notes = FALSE)
      cf <- if (iv_case) "fit_x" else "x"
      r <- response(fit, h)
      expect_equal(r$estimate, unname(coef(m)[cf]), tolerance = 1e-8,
                   label = paste(nm, iv_case))
      expect_equal(r$std.error, unname(fixest::se(m)[cf]), tolerance = 1e-8,
                   label = paste(nm, iv_case))
      expect_equal(r$nobs, stats::nobs(m))
    }
  }
})


# Bias correction and smoothing use only the design ---------------------------

# The lags that lag_lengths() leaves out of a group can be added by hand as
# contemporaneous controls with lag length 0; the design matrix, and so
# every estimator that works on it, is the same.
test_that("bias correction and smoothing with unequal lags equal a hand-built design", {
  d <- ts_data
  for (v in c("GDP_gap", "Infl")) {
    for (l in 1:3) d[[paste0(v, "_l", l)]] <- c(rep(NA, l), utils::head(d[[v]], -l))
  }
  # Outcome with 3 lags, the shock without lags, Infl with one lag
  fit <- function(est, ...) {
    lp(d, outcome = GDP_gap, shock = FF, horizons = 8, vcov = "NW",
       estimator = est, ...)
  }
  hand <- function(est, ...) {
    fit(est, contemporaneous = c(GDP_gap_l2, GDP_gap_l3, Infl_l1),
        lags = lag_lengths(0, outcome = 1), ...)
  }
  a <- fit("bias_corrected", controls = Infl,
           lags = lag_lengths(3, shock = 0, controls = 1))
  b <- hand("bias_corrected")
  expect_equal(a@irf$estimate, b@irf$estimate, tolerance = 1e-8)
  expect_equal(a@irf$std.error, b@irf$std.error, tolerance = 1e-8)
  expect_equal(a@estimator_info$matrix, b@estimator_info$matrix,
               tolerance = 1e-8)

  opts <- lp_options(smooth_lambda = c(0, 1, Inf))
  a <- fit("smooth", controls = Infl,
           lags = lag_lengths(3, shock = 0, controls = 1), options = opts)
  b <- hand("smooth", options = opts)
  expect_equal(a@irf$estimate, b@irf$estimate, tolerance = 1e-8)
  expect_equal(a@irf$std.error, b@irf$std.error, tolerance = 1e-8)
  expect_equal(a@estimator_info$lambda, b@estimator_info$lambda)

  # recursive(): two lags of the ordering, one of the control
  a <- lp(d, outcome = c(GDP_gap, FF), controls = Infl,
          lags = lag_lengths(2, controls = 1), horizons = 8,
          identify = recursive(order = c(GDP_gap, FF)),
          estimator = "bias_corrected")
  b <- lp(d, outcome = c(GDP_gap, FF), contemporaneous = Infl_l1,
          lags = lag_lengths(2, contemporaneous = 0), horizons = 8,
          identify = recursive(order = c(GDP_gap, FF)),
          estimator = "bias_corrected")
  expect_equal(a@irf$estimate, b@irf$estimate, tolerance = 1e-8)
})


# Standard errors, selection, printing ----------------------------------------

test_that("without lags of the shock the default standard errors are Newey-West", {
  fit <- lp(ir, outcome = GDP_gap, shock = FF,
            lags = lag_lengths(2, shock = 0), horizons = 2)
  expect_true(S7::S7_inherits(fit@spec@vcov, lp_vcov_nw))
  fit <- lp(ir, outcome = GDP_gap, shock = FF, controls = Infl,
            lags = lag_lengths(2, outcome = 1, controls = 0), horizons = 2)
  expect_true(S7::S7_inherits(fit@spec@vcov, lp_vcov_hc))
  fit <- lp(sim_panel, outcome = y, shock = x,
            lags = lag_lengths(1, shock = 0), horizons = 1,
            panel = panel(id, year))
  expect_true(S7::S7_inherits(fit@spec@vcov, lp_vcov_cluster))
})

test_that("heteroskedasticity-robust errors without lags of the shock warn", {
  expect_snapshot({
    fit <- lp(ir, outcome = GDP_gap, shock = FF,
              lags = lag_lengths(2, shock = 0), horizons = 2, vcov = "HC1")
  })
  # No lags at all: nothing is left out
  expect_no_warning(lp(ir, outcome = GDP_gap, shock = FF, lags = 0,
                       horizons = 2, vcov = "HC1"))
})

test_that("select_lags() chooses one length from a VAR with the shock", {
  sel <- select_lags("AIC", max = 6)
  a <- lp(ir, outcome = GDP_gap, shock = FF, lags = sel, horizons = 1)
  b <- lp(ir, outcome = c(GDP_gap, FF), lags = sel, horizons = 1,
          identify = recursive())
  expect_identical(a@lags, b@lags)
  expect_identical(unname(a@lags), rep(a@lags[["default"]], 5L))
})

test_that("print(), summary() and glance() report the lag lengths", {
  fit <- lp(ts_data, outcome = GDP_gap, shock = FF, controls = Infl,
            contemporaneous = w, horizons = 2,
            lags = lag_lengths(4, shock = 0, controls = 1,
                               contemporaneous = 0))
  expect_snapshot(print(fit))
  expect_snapshot(print(lag_lengths(4, shock = 0, controls = 1)))
  out <- utils::capture.output(print(summary(fit)))
  expect_true(any(grepl("Lags: 4 (shock 0, controls 1, contemporaneous 0)",
                        out, fixed = TRUE)))
  g <- glance(fit)
  expect_equal(unique(g$lags.outcome), 4L)
  expect_equal(unique(g$lags.shock), 0L)
  expect_equal(unique(g$lags.controls), 1L)
  expect_equal(unique(g$lags.contemporaneous), 0L)

  fit <- lp(ir, outcome = GDP_gap, shock = FF, lags = lag_lengths(4),
            horizons = 1)
  expect_true(any(grepl("Lags: 4 |", utils::capture.output(print(fit)),
                        fixed = TRUE)))
})


# Errors ------------------------------------------------------------------------

test_that("lag_lengths() checks its arguments", {
  expect_snapshot(error = TRUE, lag_lengths())
  expect_snapshot(error = TRUE, lag_lengths(4, shock = -1))
  expect_snapshot(error = TRUE, lag_lengths(4, controls = 1.5))
  expect_snapshot(error = TRUE, lag_lengths(4, outcome = c(1, 2)))
  expect_snapshot(error = TRUE, lag_lengths(select_lags("AIC", max = 8)))
  expect_snapshot(error = TRUE,
                  lag_lengths(4, controls = select_lags("AIC", max = 8)))
  expect_snapshot(error = TRUE,
                  lp(ir, outcome = GDP_gap, shock = FF, lags = "4"))
})

test_that("recursive() needs one lag length for the ordering", {
  expect_snapshot(error = TRUE, {
    lp(ir, outcome = c(GDP_gap, Infl, FF), lags = lag_lengths(4, shock = 0),
       horizons = 2, identify = recursive())
  })
  expect_snapshot(error = TRUE, {
    lp(ir, outcome = c(GDP_gap, Infl, FF), lags = lag_lengths(4, shock = 0),
       horizons = 2, identify = recursive(method = "jorda"))
  })
  expect_snapshot(error = TRUE, {
    lp(ir, outcome = c(GDP_gap, Infl, FF),
       lags = lag_lengths(4, outcome = 2, shock = 3), horizons = 2,
       identify = recursive())
  })
  expect_snapshot(error = TRUE, {
    lp(ir, outcome = c(GDP_gap, Infl, FF), lags = lag_lengths(4, outcome = 2),
       horizons = 2, identify = recursive(method = "jorda"))
  })
  expect_snapshot(error = TRUE, {
    lp(ir, outcome = c(GDP_gap, Infl, FF), lags = lag_lengths(0, controls = 2),
       controls = NULL, horizons = 2, identify = recursive(method = "jorda"))
  })
})

test_that("recursive(method = \"jorda\") does not take contemporaneous controls", {
  expect_snapshot(error = TRUE, {
    lp(ts_data, outcome = c(GDP_gap, FF), contemporaneous = w, lags = 2,
       horizons = 2, identify = recursive(order = c(GDP_gap, FF),
                                          method = "jorda"))
  })
})


# Shelter example on the data of Inoue, Jorda and Kuersteiner (2026) ----------

test_that("lp() reproduces the responses of the transcription of Figure4.do", {
  shelter <- readRDS(test_path("fixtures", "sigband_shelter.rds"))
  ref <- readRDS(test_path("fixtures", "sigband_reference.rds"))
  cases <- list(
    authors         = rlang::quo(c(urate, stir)),
    script_controls = rlang::quo(c(urate, stir, d_starts, d_completions))
  )
  for (v in names(cases)) {
    fit <- lp(shelter, outcome = d_shelter, shock = shock,
              lags = lag_lengths(ref$lags, shock = 0),
              controls = !!cases[[v]], horizons = ref$horizons,
              transform = "cumulative", vcov = "NW",
              options = lp_options(nw_lag = ref$nw_lag))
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

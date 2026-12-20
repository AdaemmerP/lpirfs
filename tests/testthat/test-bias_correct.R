# Bias correction of Herbst and Johannsen (2024).
#
# Reference values come from the code of Montiel Olea, Plagborg-Moller, Qian
# and Wolf (2026), ir_estim(..., 'bias_corr', true), run unchanged in Octave
# by data-raw/make_bc_octave.R; data-raw/make_bc_reference.R transcribes the
# same code to R as a second check.

bc_octave <- function() readRDS(test_path("fixtures", "bc_octave.rds"))

bc_data <- function(name) {
  if (name == "jorda") interest_rules_var_data else us_macro
}

# Compare a 9 x 21 matrix of responses with the reference: relative to each
# value, except for the impact responses that lp() sets to 0 or 1, which the
# regressions of the reference reproduce up to rounding.
expect_bc_equal <- function(ours, ref, tolerance = 1e-10) {
  set <- abs(ref) < 1e-12 | abs(ref - 1) < 1e-12
  set[, -1] <- FALSE
  expect_lt(max(abs(ours[set] - ref[set])), 1e-12)
  expect_lt(max(abs(ours[!set] - ref[!set]) / abs(ref[!set])), tolerance)
}

# Responses of lp() in the layout of the fixture: rows "response:shock"
responses <- function(fit, rows, H = 20) {
  irf <- fit@irf
  t(vapply(rows, function(r) {
    rs <- strsplit(r, ":", fixed = TRUE)[[1]]
    sel <- irf$outcome == rs[1] & irf$shock == rs[2]
    irf$estimate[sel][base::order(irf$h[sel])]
  }, numeric(H + 1)))
}


# Replication of the authors' code ------------------------------------------------

test_that("recursive() reproduces ir_estim() of the Primer for every position", {
  ref <- bc_octave()
  for (name in c("jorda", "us_macro")) {
    vars <- ref[[name]]$vars
    data <- bc_data(name)
    for (estimator in c("bias_corrected", "ols")) {
      fit <- lp(
        data,
        outcome = tidyselect::all_of(vars),
        lags = 4,
        horizons = 20,
        identify = recursive(order = tidyselect::all_of(vars)),
        estimator = estimator
      )
      what <- if (estimator == "ols") "ols" else "corrected"
      expect_bc_equal(responses(fit, rownames(ref[[name]][[what]])),
                      ref[[name]][[what]])
    }
  }
})

test_that("an observed shock reproduces ir_estim() with the shock first", {
  ref <- bc_octave()
  for (name in c("jorda", "us_macro")) {
    vars <- ref[[name]]$vars
    data <- bc_data(name)
    # innov_ind = 1: the shock in t and four lags of all variables
    rows <- paste(vars, vars[1], sep = ":")
    ours <- t(vapply(vars, function(k) {
      fit <- lp(
        data,
        outcome = tidyselect::all_of(k),
        shock = tidyselect::all_of(vars[1]),
        controls = tidyselect::all_of(setdiff(vars, c(k, vars[1]))),
        lags = 4,
        horizons = 20,
        estimator = "bias_corrected"
      )
      fit@irf$estimate
    }, numeric(21)))
    expect_bc_equal(ours, ref[[name]]$corrected[rows, ])
  }
})

test_that("the transcription to R matches the original code", {
  ref <- bc_octave()
  tr <- readRDS(test_path("fixtures", "bc_transcription.rds"))
  for (name in c("jorda", "us_macro")) {
    for (what in c("corrected", "ols")) {
      expect_bc_equal(tr[[name]][[what]], ref[[name]][[what]])
    }
  }
})


# Properties -------------------------------------------------------------------------

jorda_bc <- function(...) {
  lp(
    interest_rules_var_data,
    outcome = c(GDP_gap, Infl, FF),
    lags = 4,
    horizons = 12,
    identify = recursive(),
    ...
  )
}

test_that("the correction is M theta with M unit lower triangular", {
  fit <- jorda_bc(estimator = "bias_corrected")
  info <- fit@estimator_info
  expect_equal(info$estimator, "bias_corrected")
  expect_length(info$matrix, 9)
  irf <- fit@irf
  for (nm in names(info$matrix)) {
    M <- info$matrix[[nm]]
    expect_equal(unname(diag(M)), rep(1, 13))
    expect_true(all(M[upper.tri(M)] == 0))
    os <- strsplit(nm, ":", fixed = TRUE)[[1]]
    sel <- irf$outcome == os[1] & irf$shock == os[2]
    ols <- info$ols$estimate[sel]
    expect_equal(irf$estimate[sel], unname(drop(M %*% ols)), tolerance = 1e-14)
    # The impact response is unchanged
    expect_identical(irf$estimate[sel][1], ols[1])
  }
  # M depends only on the controls: outcomes that share them share M
  expect_identical(info$matrix[["GDP_gap:FF"]], info$matrix[["Infl:FF"]])
})

test_that("standard errors, vcov(), sup-t and significance bands are those of OLS", {
  bc  <- jorda_bc(estimator = "bias_corrected", bands = "supt")
  ols <- jorda_bc(bands = "supt")
  expect_equal(bc@irf$std.error, ols@irf$std.error, tolerance = 1e-12)
  expect_equal(bc@irf$sig.se, ols@irf$sig.se, tolerance = 1e-12)
  expect_equal(vcov(bc), vcov(ols), tolerance = 1e-12)
  expect_equal(bc@critical, ols@critical, tolerance = 1e-12)
  a <- tidy(bc, significance = TRUE)
  b <- tidy(ols, significance = TRUE)
  expect_equal(a[c("sig.low", "sig.high")], b[c("sig.low", "sig.high")],
               tolerance = 1e-12)
  # Bands are centered on the corrected estimate
  expect_equal(a$conf.high - a$estimate, b$conf.high - b$estimate,
               tolerance = 1e-12)
})

test_that("the correction is linear in the outcome and invariant to the controls", {
  ir <- interest_rules_var_data
  fit <- function(d, ...) {
    lp(d, outcome = GDP_gap, shock = FF, controls = Infl, lags = 4,
       horizons = 12, estimator = "bias_corrected", ...)@irf$estimate
  }
  base <- fit(ir)
  scaled <- ir
  scaled$GDP_gap <- 10 * scaled$GDP_gap + 3
  expect_equal(fit(scaled), 10 * base, tolerance = 1e-12)
  # Rescaling a control leaves the autocovariance terms unchanged
  ctrl <- ir
  ctrl$Infl <- 100 * ctrl$Infl - 5
  expect_equal(fit(ctrl), base, tolerance = 1e-12)
  # The response of an outcome does not depend on the other outcomes
  all3 <- jorda_bc(estimator = "bias_corrected")
  one <- lp(ir, outcome = FF, lags = 4, horizons = 12,
            identify = recursive(order = c(GDP_gap, Infl, FF)),
            estimator = "bias_corrected")
  expect_equal(one@irf$estimate, all3@irf$estimate[all3@irf$outcome == "FF"],
               tolerance = 1e-14)
})

test_that("long_diff and cumulative correct the responses before summing", {
  ir <- interest_rules_var_data
  fit <- function(transform, lags = 4, data = ir) {
    lp(data, outcome = GDP_gap, shock = FF, lags = lags, horizons = 12,
       transform = transform, estimator = "bias_corrected")
  }
  # Long differences are the cumulative responses of the first difference
  d <- ir
  d$GDP_gap <- c(NA, diff(d$GDP_gap))
  for (p in c(1, 4)) {
    expect_equal(fit("long_diff", p)@irf$estimate,
                 fit("cumulative", p, d)@irf$estimate, tolerance = 1e-12)
  }
  level <- fit("level")
  cum <- fit("cumulative")
  M <- level@estimator_info$matrix[[1]]
  C <- lower.tri(M, diag = TRUE) * 1
  expect_equal(unname(cum@estimator_info$matrix[[1]]),
               unname(C %*% M %*% solve(C)), tolerance = 1e-12)
  expect_equal(cum@irf$estimate,
               unname(drop(cum@estimator_info$matrix[[1]] %*%
                      cum@estimator_info$ols$estimate)),
               tolerance = 1e-14)
})

# The weights a_j from pairs of dates, by brute force: autocovariances of
# the centered controls over the pairs (t, t + j) with both dates in the
# regression at h = 0, divided by the number of pairs minus one.
brute_force_weights <- function(W, time, H) {
  W <- sweep(W, 2, colMeans(W))
  S0 <- crossprod(W) / (nrow(W) - 1)
  vapply(seq_len(H), function(j) {
    later <- match(time + j, time)
    ok <- !is.na(later)
    Sj <- crossprod(W[ok, , drop = FALSE], W[later[ok], , drop = FALSE]) /
      (sum(ok) - 1)
    1 + sum(diag(solve(S0, Sj)))
  }, numeric(1))
}

test_that("gaps pair only dates in the sample, and n_h is the sample of h", {
  ir <- interest_rules_var_data
  ir$Infl[c(60, 61, 120)] <- NA
  H <- 8
  fit <- lp(ir, outcome = GDP_gap, shock = FF, controls = Infl, lags = 2,
            horizons = H, estimator = "bias_corrected")
  # Controls of the regression at h = 0: two lags of each variable
  lagged <- function(v, l) c(rep(NA, l), v[seq_len(length(v) - l)])
  reg <- data.frame(GDP_gap = ir$GDP_gap, FF = ir$FF)
  for (v in c("GDP_gap", "FF", "Infl")) {
    for (l in 1:2) reg[[paste0(v, "_", l)]] <- lagged(ir[[v]], l)
  }
  reg <- stats::na.omit(reg)
  time <- as.integer(rownames(reg))
  W <- as.matrix(reg[, -(1:2)])
  a <- brute_force_weights(W, time, H)
  n_h <- nobs(fit)
  L <- matrix(0, H + 1, H + 1)
  for (h in 1:H) L[h + 1, h:1] <- a[1:h] / n_h[h + 1]
  M <- solve(diag(H + 1) - L)
  expect_equal(unname(fit@estimator_info$matrix[[1]]), M, tolerance = 1e-12)
  ols <- stats::coef(stats::lm(GDP_gap ~ ., data = reg))[["FF"]]
  expect_equal(fit@irf$estimate[1], ols, tolerance = 1e-12)

  # With a sample fixed across horizons, n_h is the same at every horizon
  fixed <- lp(interest_rules_var_data, outcome = GDP_gap, shock = FF,
              lags = 2, horizons = H, estimator = "bias_corrected",
              options = lp_options(sample = "fixed"))
  expect_length(unique(nobs(fixed)), 1)
  # The first subdiagonal of M holds a_1 / n_h: constant with a fixed
  # sample, proportional to 1 / n_h with a varying one
  sub <- function(fit) {
    M <- fit@estimator_info$matrix[[1]]
    unname(M[cbind(2:(H + 1), 1:H)])
  }
  expect_equal(sub(fixed), rep(sub(fixed)[1], H), tolerance = 1e-12)
  varying <- lp(interest_rules_var_data, outcome = GDP_gap, shock = FF,
                lags = 2, horizons = H, estimator = "bias_corrected")
  scaled <- sub(varying) * nobs(varying)[-1]
  expect_equal(unname(scaled), rep(unname(scaled[1]), H), tolerance = 1e-12)
})

test_that("the shock size scales the corrected response", {
  sd <- jorda_bc(estimator = "bias_corrected", shock_size = "sd")
  unit <- jorda_bc(estimator = "bias_corrected")
  for (s in c("GDP_gap", "Infl", "FF")) {
    rows <- sd@irf$shock == s & unit@irf$estimate != 0
    ratio <- sd@irf$estimate[rows] / unit@irf$estimate[rows]
    expect_equal(ratio, rep(ratio[1], length(ratio)), tolerance = 1e-12)
  }
})


# Combinations --------------------------------------------------------------------

test_that("estimator = \"bias_corrected\" runs with every allowed setting", {
  ir <- interest_rules_var_data
  ir_na <- ir
  ir_na$GDP_gap[50] <- NA
  bc <- function(..., horizons = 8) {
    lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = horizons,
       estimator = "bias_corrected", ...)
  }
  fits <- list(
    controls = bc(controls = Infl),
    contemporaneous = lp(ir, outcome = FF, shock = Infl, lags = 2,
                         contemporaneous = GDP_gap, horizons = 8,
                         estimator = "bias_corrected"),
    recursive_contemporaneous = lp(ir, outcome = c(Infl, FF), lags = 2,
                                   contemporaneous = GDP_gap, horizons = 8,
                                   identify = recursive(order = c(Infl, FF)),
                                   estimator = "bias_corrected"),
    long_diff = bc(transform = "long_diff"),
    cumulative = bc(transform = "cumulative"),
    no_shock_lags = lp(ir, outcome = GDP_gap, shock = FF,
                       lags = lag_lengths(2, shock = 0), horizons = 8,
                       estimator = "bias_corrected"),
    lag_lengths = lp(ir, outcome = GDP_gap, shock = FF, controls = Infl,
                     lags = lag_lengths(3, controls = 1), horizons = 8,
                     estimator = "bias_corrected"),
    select_lags = lp(ir, outcome = GDP_gap, shock = FF,
                     lags = select_lags("BIC", max = 4), horizons = 8,
                     estimator = "bias_corrected"),
    fixed = bc(options = lp_options(sample = "fixed")),
    sd = bc(shock_size = "sd"),
    missing = lp(ir_na, outcome = GDP_gap, shock = FF, lags = 2,
                 horizons = 8, estimator = "bias_corrected"),
    hc0 = bc(vcov = "HC0"),
    iid = bc(vcov = "iid"),
    nw = bc(vcov = "NW", options = lp_options(nw_lag = 4)),
    supt = bc(bands = "supt"),
    horizon0 = bc(horizons = 0)
  )
  for (nm in names(fits)) {
    fit <- fits[[nm]]
    irf <- tidy(fit, significance = TRUE)
    expect_true(all(is.finite(irf$estimate)), label = nm)
    expect_true(all(is.finite(irf$std.error)), label = nm)
    expect_true(all(is.finite(irf$sig.low)), label = nm)
    expect_identical(fit@estimator_info$estimator, "bias_corrected")
  }
  expect_equal(fits$horizon0@irf$estimate, fits$horizon0@estimator_info$ols$estimate)
  expect_equal(nrow(fits$supt@critical), 2)
})

test_that("estimator = \"bias_corrected\" explains the settings it does not cover", {
  ir <- interest_rules_var_data
  expect_snapshot(error = TRUE, {
    lp(ir, outcome = c(GDP_gap, Infl, FF), lags = 4,
       identify = recursive(method = "jorda"), estimator = "bias_corrected")
    lp(ag_data, outcome = GDP, shock = Gov, lags = 4,
       identify = iv(Gov_shock_mean), estimator = "bias_corrected")
    lp(ir, outcome = GDP_gap, shock = FF, lags = 4,
       state = state(Infl, transition = "logistic", gamma = 3),
       estimator = "bias_corrected")
    lp(sim_panel, outcome = y, shock = x, lags = 2,
       panel = panel(id, year), estimator = "bias_corrected")
    lp(ir, outcome = GDP_gap, shock = FF, lags = 0,
       estimator = "bias_corrected")
    lp(ir, outcome = GDP_gap, shock = FF, lags = 4,
       estimator = "bias_corrected",
       options = lp_options(deterministic = "trend"))
    lp(ir, outcome = GDP_gap, shock = FF, lags = 4,
       estimator = "bias_corrected",
       options = lp_options(deterministic = "none"))
    lp(ir, outcome = GDP_gap, shock = FF, lags = 4,
       estimator = "bias_corrected",
       options = lp_options(smooth_order = 2))
    lp(ir, outcome = GDP_gap, shock = FF, lags = 4,
       estimator = c("bias_corrected", "smooth"))
  })
})


# Output ----------------------------------------------------------------------------

test_that("print(), summary() and glance() name the correction", {
  fit <- lp(
    interest_rules_var_data,
    outcome = c(GDP_gap, Infl, FF),
    shock = FF,
    lags = 4,
    horizons = 4,
    identify = recursive(),
    estimator = "bias_corrected"
  )
  expect_snapshot({
    fit
    summary(fit)
  })
  g <- glance(fit)
  expect_true("ols.estimate" %in% names(g))
  key <- paste(g$outcome, g$h)
  irf <- fit@estimator_info$ols
  expect_equal(g$ols.estimate, irf$estimate[match(key, paste(irf$outcome, irf$h))])
})


# Monte Carlo of Herbst and Johannsen (2024) ------------------------------------------

test_that("the stored AR(1) simulation meets the criteria of Figures 2 and 3", {
  # data-raw/sim_bias_correction.R: rho in {0.9, 0.95}, T in {100, 200},
  # 5000 replications, with y[t - 1] alone and with the default controls
  ar1 <- readRDS(test_path("fixtures", "bc_ar1.rds"))
  res <- ar1$results
  expect_equal(ar1$reps, 5000)
  expect_setequal(unique(res$spec), c("paper", "default"))
  k <- res$h >= 1
  expect_true(all(abs(res$bias_ols[k] - res$approx[k]) <=
                    0.25 * abs(res$approx[k]) + 3 * res$se_ols[k]))
  k <- res$h >= 2
  expect_true(all(abs(res$bias_bcc[k]) < abs(res$bias_ols[k])))
})

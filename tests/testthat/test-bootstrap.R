# The recursive VAR bootstrap of lp(inference = "bootstrap") against the
# code of Montiel Olea, Plagborg-Moller, Qian and Wolf (2026) and of Montiel
# Olea and Plagborg-Moller (2021), run unchanged in Octave with the random
# numbers of R (data-raw/make_boot_octave.R), and against a transcription of
# that code to R (data-raw/make_boot_reference.R).

boot_fixture <- function(file) readRDS(test_path("fixtures", file))

# lp() for each case of the fixtures, with the seed of the case
boot_case_fit <- function(name, case, bc = FALSE, reps = 200) {
  opts <- lp_options(boot_reps = reps)
  estimator <- if (bc) "bias_corrected" else "ols"
  set.seed(case$seed)
  switch(name,
    primer_recursive = lp(
      interest_rules_var_data,
      outcome = c(GDP_gap, Infl, FF),
      lags = 4,
      horizons = 12,
      identify = recursive(),
      vcov = "HC1",
      estimator = estimator,
      inference = "bootstrap",
      options = opts
    ),
    # One VAR per outcome; the shock first, then the outcome and the
    # remaining controls
    primer_observed = lp(
      interest_rules_var_data,
      outcome = c(GDP_gap, Infl, FF),
      shock = GDP_gap,
      controls = c(Infl, FF),
      lags = 4,
      horizons = 12,
      vcov = "HC1",
      estimator = estimator,
      inference = "bootstrap",
      options = opts
    ),
    mopm_jorda = lp(
      interest_rules_var_data,
      outcome = c(GDP_gap, Infl, FF),
      shock = FF,
      lags = 4,
      horizons = 12,
      identify = recursive(),
      vcov = "iid",
      inference = "bootstrap",
      options = opts
    ),
    mopm_ar1 = lp(
      case$data,
      outcome = y,
      lags = 1,
      horizons = 12,
      identify = recursive(),
      vcov = "iid",
      inference = "bootstrap",
      options = opts
    )
  )
}

# Rows of tidy() for one run, ordered by horizon
run_rows <- function(td, case, run) {
  sel <- which(td$outcome == case$vars[run$resp] &
                 td$shock == case$vars[run$innov])
  sel[base::order(td$h[sel])]
}

# Compares lp() with the runs of one reference. The impact responses that
# lp() sets to 0 or 1 are rounding noise in the reference (and zero at
# h = 0 in var_ir.m of Montiel Olea and Plagborg-Moller), so the comparison
# starts at h = 1.
expect_boot_reference <- function(ref, tolerance = 1e-10) {
  alphas <- ref$settings$alphas
  for (name in c("primer_recursive", "primer_observed", "mopm_jorda",
                 "mopm_ar1")) {
    case <- ref[[name]]
    for (bc in unique(vapply(case$runs, `[[`, logical(1), "bc"))) {
      fit <- boot_case_fit(name, case, bc, ref$settings$reps)
      td <- tidy(fit, conf.level = 1 - alphas)
      # glance() gives the pseudo-truth of each regression
      g <- glance(fit)
      expect_equal(g$boot.truth, fit@bootstrap$truth[match(
        paste(g$outcome, g$shock, g$h), paste(fit@irf$outcome, fit@irf$shock, fit@irf$h)
      )])
      for (run in Filter(function(r) r$bc == bc, case$runs)) {
        for (a in seq_along(alphas)) {
          tl <- td[abs(td$conf.level - (1 - alphas[a])) < 1e-12, ]
          rows <- run_rows(tl, case, run)
          width <- (run$upper[, a] - run$lower[, a])[-1]
          expect_lt(max(abs(tl$conf.low[rows][-1] - run$lower[-1, a]) / width),
                    tolerance)
          expect_lt(max(abs(tl$conf.high[rows][-1] - run$upper[-1, a]) / width),
                    tolerance)
        }
        rows <- run_rows(fit@irf, case, run)
        scale <- pmax(abs(run$estimate), run$std.error)[-1]
        expect_lt(max(abs(fit@irf$estimate[rows][-1] - run$estimate[-1]) / scale),
                  tolerance)
        expect_lt(max(abs(fit@irf$std.error[rows][-1] - run$std.error[-1]) / scale),
                  tolerance)
        expect_lt(max(abs(fit@bootstrap$truth[rows][-1] - run$pseudo[-1])) /
                    max(abs(run$pseudo)), tolerance)
      }
    }
  }
}

test_that("the bootstrap reproduces the code of both papers in Octave", {
  expect_boot_reference(boot_fixture("boot_octave.rds"))
})

test_that("the bootstrap reproduces the transcription of that code to R", {
  expect_boot_reference(boot_fixture("boot_transcription.rds"))
})

test_that("the draws, the bootstrap data and each replication match Octave", {
  ref <- boot_fixture("boot_octave.rds")
  keep <- ref$settings$keep
  B <- ref$settings$reps
  for (name in c("primer_recursive", "primer_observed", "mopm_jorda",
                 "mopm_ar1")) {
    case <- ref[[name]]
    for (bc in unique(vapply(case$runs, `[[`, logical(1), "bc"))) {
      fit <- boot_case_fit(name, case, bc, reps = 2)
      setup <- boot_setup(fit@spec, fit@lags)
      set.seed(case$seed)
      draws <- boot_draws(setup, B)
      expect_identical(
        lapply(draws, function(g) list(init = g$init, idx = colSums(g$idx))),
        case$draws
      )
      first <- lapply(draws, function(g) {
        list(init = g$init[1:keep], idx = g$idx[, 1:keep, drop = FALSE])
      })
      res <- boot_run(setup, first, threads = 1, keep_data = TRUE)
      for (run in Filter(function(r) r$bc == bc, case$runs)) {
        g <- run$group
        if (!is.null(run$data)) {
          ours <- res[[g]]$data[, match(case$vars, setup[[g]]$vars),
                                seq_len(dim(run$data)[3]), drop = FALSE]
          expect_lt(max(abs(ours - run$data) / max(abs(run$data))), 1e-10)
        }
        key <- paste(case$vars[run$resp], case$vars[run$innov], 1:12,
                     sep = "\r")
        cols <- match(key, setup[[g]]$keys)
        scale <- rep(pmax(abs(run$estimate), run$std.error)[-1], each = keep)
        expect_lt(max(abs(res[[g]]$est[, cols] - run$est[, -1]) / scale), 1e-10)
        expect_lt(max(abs(res[[g]]$se[, cols] - run$se[, -1]) / scale), 1e-10)
      }
    }
  }
})

# The C++ core against lp() itself, estimated on the bootstrap data of the
# same draws: differences relative to the scale of each response.
expect_core_equal <- function(fit, reps = 3) {
  setup <- boot_setup(fit@spec, fit@lags)
  set.seed(1)
  draws <- boot_draws(setup, reps)
  res <- boot_run(setup, draws, threads = 1, keep_data = TRUE)
  for (g in seq_along(setup)) {
    expect_true(all(res[[g]]$ok))
    for (b in seq_len(reps)) {
      ref <- boot_reference(setup[[g]], res[[g]]$data[, , b])
      # Responses set to zero have scale zero and agree exactly
      scale <- pmax(abs(ref$est), ref$se)
      scale[scale == 0] <- 1
      expect_lt(max(abs(res[[g]]$est[b, ] - ref$est) / scale), 1e-10)
      # Standard errors of responses that are set are rounding noise
      ok <- ref$se > 1e-10 * abs(ref$est)
      expect_lt(max(abs(res[[g]]$se[b, ok] - ref$se[ok]) / ref$se[ok]), 1e-10)
    }
  }
}

test_that("the C++ core repeats the estimation of lp() on bootstrap data", {
  d <- interest_rules_var_data
  fits <- list(
    lp(d, outcome = c(GDP_gap, Infl, FF), shock = FF, lags = 4, horizons = 6,
       identify = recursive(), estimator = "bias_corrected"),
    lp(d, outcome = c(GDP_gap, FF), lags = 2, horizons = 5,
       identify = recursive(order = c(GDP_gap, Infl, FF)), shock_size = "sd",
       transform = "cumulative", vcov = "NW"),
    lp(d, outcome = c(GDP_gap, Infl), lags = 2, horizons = 5,
       identify = recursive(order = c(GDP_gap, FF)), controls = Infl,
       vcov = "iid"),
    lp(d, outcome = c(Infl, FF), lags = 3, horizons = 5,
       identify = recursive(order = c(Infl, FF)), contemporaneous = GDP_gap,
       vcov = "HC0", options = lp_options(sample = "fixed"),
       estimator = "bias_corrected"),
    lp(d, outcome = c(GDP_gap, FF), shock = Infl, lags = 2, horizons = 6,
       shock_size = "sd", transform = "long_diff",
       estimator = "bias_corrected", vcov = "NW",
       options = lp_options(nw_lag = 3)),
    lp(d, outcome = GDP_gap, shock = FF, contemporaneous = Infl, lags = 2,
       horizons = 6, transform = "cumulative", vcov = "iid",
       options = lp_options(sample = "fixed")),
    lp(d, outcome = c(FF, GDP_gap), shock = FF, lags = 2, horizons = 4),
    lp(d, outcome = c(GDP_gap, Infl, FF), lags = 4, horizons = 6,
       identify = recursive(method = "jorda")),
    lp(d, outcome = c(GDP_gap, FF), lags = 2, horizons = 6,
       identify = recursive(order = c(GDP_gap, Infl, FF), method = "jorda"),
       shock_size = "sd", transform = "cumulative",
       options = lp_options(sample = "fixed")),
    lp(d, outcome = c(GDP_gap, FF), shock = FF, lags = 3, horizons = 5,
       identify = recursive(order = c(GDP_gap, FF), method = "jorda"),
       controls = Infl, vcov = "HC1"),
    lp(d, outcome = c(GDP_gap, Infl, FF), lags = select_lags(max = 4),
       horizons = 4, identify = recursive())
  )
  for (fit in fits) expect_core_equal(fit)
})

test_that("the results do not depend on the number of threads", {
  boot <- function(threads) {
    set.seed(7)
    lp(
      interest_rules_var_data,
      outcome = c(GDP_gap, Infl, FF),
      lags = 2,
      horizons = 6,
      identify = recursive(method = "jorda"),
      inference = "bootstrap",
      options = lp_options(boot_reps = 60, threads = threads)
    )
  }
  expect_identical(boot(1)@bootstrap, boot(2)@bootstrap)
})

test_that("quantile5() is quantile(type = 5)", {
  set.seed(3)
  probs <- c(0, 0.001, 0.025, 0.05, 0.16, 0.5, 0.84, 0.95, 0.975, 0.999, 1)
  for (n in c(1, 2, 7, 200)) {
    x <- sort(round(stats::rnorm(n), 1)) # ties included
    expect_equal(quantile5(x, probs),
                 stats::quantile(x, probs, type = 5, names = FALSE),
                 tolerance = 1e-14)
  }
})

test_that("boot_zeta() finds the largest level with joint coverage", {
  set.seed(4)
  B <- 400
  T <- matrix(stats::rnorm(B * 5), B) + stats::rnorm(B) # correlated columns
  alpha <- 0.1
  covered <- function(z) {
    lo <- apply(T, 2, stats::quantile, z, type = 5)
    hi <- apply(T, 2, stats::quantile, 1 - z, type = 5)
    mean(apply(T >= rep(lo, each = B) & T <= rep(hi, each = B), 1, all))
  }
  z <- boot_zeta(T, alpha)
  expect_gte(covered(z), 1 - alpha)
  expect_lt(covered(z + 1e-6), 1 - alpha)
  expect_true(z >= alpha / (2 * ncol(T)) && z < alpha / 2)
  # One column: the pointwise band
  expect_identical(boot_zeta(T[, 1, drop = FALSE], alpha), alpha / 2)
})

test_that("bootstrap bands are percentile-t bands around the estimate", {
  set.seed(5)
  fit <- lp(
    interest_rules_var_data,
    outcome = c(GDP_gap, Infl, FF),
    shock = FF,
    lags = 4,
    horizons = 8,
    identify = recursive(),
    inference = "bootstrap",
    options = lp_options(boot_reps = 100)
  )
  td <- tidy(fit)
  t <- fit@bootstrap$t
  j <- which(td$h == 3 & td$outcome == "GDP_gap")
  q <- stats::quantile(t[, j], c(0.95, 0.05), type = 5, names = FALSE)
  expect_equal(c(td$conf.low[j], td$conf.high[j]),
               td$estimate[j] - td$std.error[j] * q, tolerance = 1e-12)
  # The responses set at h = 0 have no t statistic and a band of width zero
  set0 <- td$h == 0 & td$outcome %in% c("GDP_gap", "Infl", "FF")
  expect_true(all(is.na(t[, set0])))
  expect_equal(td$conf.low[set0], td$estimate[set0])
  expect_equal(td$conf.high[set0], td$estimate[set0])
  expect_identical(fit@bootstrap$reps, 100L)
  expect_identical(fit@bootstrap$failed, 0L)

  # sup-t bands contain the pointwise bands
  set.seed(5)
  supt <- lp(
    interest_rules_var_data,
    outcome = c(GDP_gap, Infl, FF),
    shock = FF,
    lags = 4,
    horizons = 8,
    identify = recursive(),
    bands = "supt",
    inference = "bootstrap",
    options = lp_options(boot_reps = 100)
  )
  ts <- tidy(supt)
  expect_identical(supt@bootstrap$t, fit@bootstrap$t)
  expect_true(all(ts$conf.low <= td$conf.low + 1e-12))
  expect_true(all(ts$conf.high >= td$conf.high - 1e-12))
  expect_true(any(ts$conf.high > td$conf.high))
  ci <- confint(supt, level = 0.68)
  expect_equal(unname(ci[, 1]), tidy(supt, conf.level = 0.68)$conf.low)
})

test_that("bootstrap bands of long differences are those of the first difference", {
  # The VAR of the bootstrap holds the outcome as it enters the data, here
  # its first difference
  d <- interest_rules_var_data
  dd <- d
  dd$GDP_gap <- c(NA, diff(dd$GDP_gap))
  run <- function(data, transform) {
    set.seed(3)
    lp(data, outcome = GDP_gap, shock = FF, lags = 2, horizons = 6,
       transform = transform, inference = "bootstrap",
       options = lp_options(boot_reps = 99, threads = 1))
  }
  ld  <- run(d, "long_diff")
  cum <- run(dd, "cumulative")
  expect_equal(tidy(ld), tidy(cum), tolerance = 1e-12)
})

test_that("the bootstrap with the shock matrix of Jorda keeps the impact", {
  set.seed(6)
  fit <- lp(
    interest_rules_var_data,
    outcome = c(GDP_gap, Infl, FF),
    lags = 2,
    horizons = 4,
    identify = recursive(method = "jorda"),
    inference = "bootstrap",
    options = lp_options(boot_reps = 50)
  )
  td <- tidy(fit)
  h0 <- td$h == 0
  expect_equal(td$conf.low[h0], td$estimate[h0])
  expect_true(all(td$conf.high[!h0] > td$conf.low[!h0]))
  expect_true(all(is.finite(fit@bootstrap$truth)))
  # One regression for all shocks: glance() has no pseudo-truth per shock
  expect_true(all(is.na(glance(fit)$boot.truth)))
})

test_that("print(), summary() and autoplot() name the bootstrap", {
  set.seed(8)
  fit <- lp(
    interest_rules_var_data,
    outcome = c(GDP_gap, Infl),
    shock = FF,
    lags = 2,
    horizons = 3,
    inference = "bootstrap",
    options = lp_options(boot_reps = 50)
  )
  expect_snapshot({
    fit
    summary(fit)
  })
  skip_if_not_installed("ggplot2")
  p <- autoplot(fit)
  expect_match(p$labels$caption, "Bootstrap percentile-t bands")
})

test_that("failed replications are left out with a warning", {
  expect_snapshot(error = TRUE, check_failed_reps(100, 100))
  expect_snapshot(check_failed_reps(3, 100))
  expect_silent(check_failed_reps(0, 100))
  expect_silent(check_failed_reps(9, 1000))
})

test_that("the bootstrap rejects what its VAR cannot simulate", {
  ir <- interest_rules_var_data
  boot <- lp_options(boot_reps = 50)
  gap <- ir
  gap$FF[40] <- NA
  set.seed(9)
  explosive <- data.frame(y = cumprod(rep(1.03, 120)) + stats::rnorm(120),
                          s = stats::rnorm(120))
  expect_snapshot(error = TRUE, {
    lp(ag_data, outcome = GDP, shock = Gov, lags = 4,
       identify = iv(Gov_shock_mean), inference = "bootstrap")
    lp(ir, outcome = GDP_gap, shock = FF, lags = 4,
       state = state(Infl, transition = "logistic", gamma = 3),
       inference = "bootstrap")
    lp(ir, outcome = GDP_gap, shock = FF, lags = 4, estimator = "smooth",
       inference = "bootstrap")
    lp(ir, outcome = c(GDP_gap, FF), lags = 2,
       identify = recursive(order = c(GDP_gap, FF), method = "jorda"),
       contemporaneous = Infl, inference = "bootstrap")
    lp(ir, outcome = GDP_gap, shock = FF, lags = 0, inference = "bootstrap")
    lp(ir, outcome = GDP_gap, shock = FF, lags = lag_lengths(2, shock = 0),
       inference = "bootstrap")
    lp(ir, outcome = GDP_gap, shock = FF, controls = Infl,
       lags = lag_lengths(2, controls = 1), inference = "bootstrap")
    lp(ir, outcome = GDP_gap, shock = FF, lags = 2, inference = "bootstrap",
       options = lp_options(deterministic = "trend"))
    lp(ir, outcome = GDP_gap, shock = FF, lags = 2, options = boot)
    lp(ir, outcome = GDP_gap, shock = FF, lags = 2,
       options = lp_options(boot_reps = 50, threads = 2))
    lp(gap, outcome = GDP_gap, shock = FF, lags = 2, inference = "bootstrap",
       options = boot)
    lp(explosive, outcome = y, shock = s, lags = 1, shock_size = "sd",
       inference = "bootstrap", options = boot)
    lp(ir, outcome = GDP_gap, shock = FF, lags = 2, inference = "wild")
    lp_options(boot_reps = 0)
    lp_options(threads = 1.5)
  })
})

test_that("missing values at the start and the end are trimmed", {
  ir <- interest_rules_var_data
  ir$GDP_gap[1:3] <- NA
  ir$FF[nrow(ir)] <- NA
  set.seed(10)
  fit <- lp(
    ir,
    outcome = GDP_gap,
    shock = FF,
    lags = 2,
    horizons = 4,
    inference = "bootstrap",
    options = lp_options(boot_reps = 30)
  )
  setup <- boot_setup(fit@spec, fit@lags)
  expect_identical(nrow(setup[[1]]$Z), nrow(ir) - 4L)
  expect_true(all(is.finite(tidy(fit)$conf.low)))
})

test_that("the stored Monte Carlo meets the criteria", {
  # data-raw/sim_bootstrap.R: Table I of Montiel Olea and Plagborg-Moller
  # (2021, p. 1797), column LP-LA_b, coverage within 0.03 in every cell
  sim <- readRDS(test_path("fixtures", "boot_sim.rds"))
  t1 <- sim$table1
  expect_equal(sim$table1_reps, 5000)
  expect_equal(nrow(t1), 20)
  expect_true(all(abs(t1$coverage - t1$coverage_published) <= 0.03))
  # VAR(2) with i.i.d. shocks: pointwise and sup-t between 85% and 95%
  iid <- sim$var2[[1]]
  expect_identical(iid$innovations, "i.i.d. normal")
  expect_true(all(iid$pointwise$coverage > 0.85 & iid$pointwise$coverage < 0.95))
  expect_true(iid$supt_mean > 0.85 && iid$supt_mean < 0.95)
})

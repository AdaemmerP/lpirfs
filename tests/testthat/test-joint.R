ir <- interest_rules_var_data

# Stacked regression of all horizons (and outcomes): one block of
# coefficients per regression, observations indexed by the date of the shock.
stack_blocks <- function(blocks) {
  m <- length(blocks)
  p <- ncol(blocks[[1]]$X)
  X <- do.call(rbind, lapply(seq_len(m), function(i) {
    B <- blocks[[i]]$X
    Z <- matrix(0, nrow(B), m * p)
    Z[, (i - 1) * p + seq_len(p)] <- B
    Z
  }))
  list(y = unlist(lapply(blocks, `[[`, "y")), X = X,
       time = unlist(lapply(blocks, `[[`, "t")),
       block = rep(seq_len(m), vapply(blocks, function(b) length(b$y), 1L)),
       shock = (seq_len(m) - 1) * p + 2)
}

unnamed_cor <- function(V) unname(stats::cov2cor(V))


# vcov() -----------------------------------------------------------------------

test_that("the diagonal of vcov() equals the squared standard errors", {
  fits <- list(
    lp(ir, outcome = c(GDP_gap, Infl, FF), lags = 4, horizons = 6,
       identify = recursive()),
    lp(ir, outcome = c(GDP_gap, Infl, FF), lags = 4, horizons = 6,
       identify = recursive(method = "jorda")),
    lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 6,
       vcov = "iid"),
    lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 6,
       identify = iv(Infl)),
    lp(ag_data[-(1:6), ], outcome = GDP, shock = Gov_shock_mean, lags = 2,
       horizons = 6,
       state = state(GDP_MA - 0.8, transition = "logistic", gamma = 3,
                     difference = TRUE)),
    lp(sim_panel, outcome = y, shock = x, lags = 1, horizons = 4,
       panel = panel(id, year), vcov = "DK"),
    lp(sim_panel, outcome = y, shock = x, lags = 1, horizons = 4,
       panel = panel(id, year), vcov = "HC1")
  )
  for (fit in fits) {
    V <- vcov(fit)
    expect_identical(rownames(V), names(coef(fit)))
    expect_equal(sqrt(diag(V)), stats::setNames(fit@irf$std.error,
                                                names(coef(fit))),
                 tolerance = 1e-12)
  }
})

test_that("the correlation across horizons matches sandwich::vcovPL()", {
  skip_if_not_installed("sandwich")
  H <- 4
  fit <- lp(ir, outcome = c(GDP_gap, Infl), shock = FF, lags = 2,
            horizons = H)
  n <- nrow(ir)
  blocks <- list()
  for (k in c("GDP_gap", "Infl")) {
    for (h in 0:H) {
      t <- 3:(n - h)
      X <- cbind(1, ir$FF[t], ir[[k]][t - 1], ir$FF[t - 1], ir[[k]][t - 2],
                 ir$FF[t - 2])
      blocks[[length(blocks) + 1]] <- list(y = ir[[k]][t + h], X = X, t = t)
    }
  }
  s <- stack_blocks(blocks)
  m <- lm(s$y ~ 0 + s$X)
  # Scores summed per date of the shock, Newey-West with bandwidth H.
  V <- sandwich::vcovPL(m, cluster = s$block, order.by = s$time, lag = H,
                        adjust = FALSE, fix = FALSE)
  expect_equal(unnamed_cor(V[s$shock, s$shock]), unnamed_cor(vcov(fit)),
               tolerance = 1e-8)
})

test_that("the correlation across shocks of recursive() matches sandwich", {
  skip_if_not_installed("sandwich")
  H <- 3
  fit <- lp(ir, outcome = GDP_gap, lags = 1, horizons = H,
            identify = recursive(order = c(Infl, FF)))
  n <- nrow(ir)
  blocks <- list()
  for (s in c("Infl", "FF")) {
    for (h in 0:H) {
      t <- 2:(n - h)
      X <- cbind(1, ir[[s]][t], ir$Infl[t - 1], ir$FF[t - 1],
                 ir$GDP_gap[t - 1])
      if (s == "FF") X <- cbind(X, ir$Infl[t])
      blocks[[length(blocks) + 1]] <- list(y = ir$GDP_gap[t + h], X = X,
                                           t = t)
    }
  }
  # The blocks of FF have one regressor more; pad those of Infl.
  blocks[1:(H + 1)] <- lapply(blocks[1:(H + 1)], function(b) {
    b$X <- cbind(b$X, 0)
    b
  })
  s <- stack_blocks(blocks)
  keep <- colSums(s$X^2) > 0
  m <- lm(s$y ~ 0 + s$X[, keep])
  V <- sandwich::vcovPL(m, cluster = s$block, order.by = s$time, lag = H,
                        adjust = FALSE, fix = FALSE)
  idx <- match(s$shock, which(keep))
  expect_equal(unnamed_cor(V[idx, idx]), unnamed_cor(vcov(fit)),
               tolerance = 1e-8)
})

# Panel: stacked regressions with the fixed effects interacted with the
# horizon. Clusters and two-way clusters against fixest::feols(); fixest
# needs unique unit-period pairs for Newey-West and a single time variable
# for Driscoll-Kraay, so these use sandwich on the demeaned stacked
# regression.
panel_stack <- function(H) {
  d <- sim_panel[base::order(sim_panel$id, sim_panel$year), ]
  shift <- function(v, k) {
    stats::ave(v, d$id, FUN = function(x) {
      n <- length(x)
      if (k >= 0) c(rep(NA, k), x[seq_len(n - k)]) else
        c(x[(1 - k):n], rep(NA, -k))
    })
  }
  st <- do.call(rbind, lapply(0:H, function(h) {
    data.frame(id = d$id, year = d$year, hf = factor(h), yh = shift(d$y, -h),
               x = d$x, y1 = shift(d$y, 1), x1 = shift(d$x, 1))
  }))
  st[stats::complete.cases(st), ]
}

panel_fit <- function(vcov, H) {
  lp(sim_panel, outcome = y, shock = x, lags = 1, horizons = H,
     panel = panel(id, year, fe = "twoways"), vcov = vcov)
}

test_that("the correlation in a panel matches a stacked fixest::feols()", {
  skip_if_not_installed("fixest")
  H <- 3
  st <- panel_stack(H)
  m <- fixest::feols(yh ~ x:hf + y1:hf + x1:hf | id^hf + year^hf, st,
                     vcov = "iid")
  for (v in c("cluster", "twoway")) {
    f <- if (v == "cluster") ~id else ~id + year
    # Two-way clustering need not give a positive semidefinite matrix;
    # compared as computed.
    V <- suppressWarnings(stats::vcov(m, vcov = f, vcov_fix = FALSE))
    idx <- grep("^x:hf", colnames(V))
    expect_equal(unnamed_cor(V[idx, idx]),
                 unnamed_cor(vcov(panel_fit(v, H))), tolerance = 1e-8)
  }
})

test_that("Newey-West and Driscoll-Kraay in a panel match sandwich", {
  skip_if_not_installed("sandwich")
  H <- 3
  st <- panel_stack(H)
  X <- stats::model.matrix(~ 0 + x:hf + y1:hf + x1:hf, st)
  dm <- fixest::demean(cbind(yh = st$yh, X),
                       f = list(paste(st$id, st$hf), paste(st$year, st$hf)))
  m <- lm(dm[, 1] ~ 0 + dm[, -1])
  idx <- grep("^x:hf", colnames(X))

  # Driscoll-Kraay: scores summed per period, Newey-West with bandwidth H.
  V <- sandwich::vcovPL(m, cluster = st$id, order.by = st$year, lag = H,
                        adjust = FALSE, fix = FALSE)
  expect_equal(unnamed_cor(V[idx, idx]), unnamed_cor(vcov(panel_fit("DK", H))),
               tolerance = 1e-8)

  # Newey-West within units on the scores summed per unit and date of the
  # shock, so that the horizons of one date are paired at lag 0.
  ef <- sandwich::estfun(m)
  cell <- paste(st$id, st$year)
  scores <- structure(list(ef = rowsum(ef, cell, reorder = FALSE)),
                      class = "lp_test_scores")
  first <- match(rownames(scores$ef), cell)
  registerS3method("estfun", "lp_test_scores", function(x, ...) x$ef,
                   envir = asNamespace("sandwich"))
  meat <- sandwich::meatPL(scores, cluster = st$id[first],
                           order.by = st$year[first], lag = H, adjust = FALSE,
                           aggregate = FALSE)
  B <- solve(crossprod(dm[, -1]))
  V <- B %*% meat %*% B
  expect_equal(unnamed_cor(V[idx, idx]), unnamed_cor(vcov(panel_fit("NW", H))),
               tolerance = 1e-8)
})

test_that("vcov() explains when the influence functions are not stored", {
  fit <- lp(sim_panel, outcome = y, shock = x, lags = 1, horizons = 2,
            panel = panel(id, year), vcov = "HC1")
  fit@influence <- drop_influence(fit@influence)
  expect_snapshot(error = TRUE, vcov(fit))
})


# Sup-t critical values --------------------------------------------------------

# Monte Carlo standard error of the quantile of max |V_h| for independent
# components: sqrt(p (1 - p) / N) divided by the density of the maximum.
sidak <- function(level, k) stats::qnorm((1 + level^(1 / k)) / 2)
sidak_se <- function(level, k) {
  c <- sidak(level, k)
  dens <- k * (2 * stats::pnorm(c) - 1)^(k - 1) * 2 * stats::dnorm(c)
  sqrt(level * (1 - level) / supt_draws) / dens
}

test_that("the sup-t critical value is Sidak's for independent estimates", {
  for (k in c(2, 5, 13, 25)) {
    Z <- normal_draws(supt_draws, k)
    for (level in c(0.68, 0.9, 0.95)) {
      expect_lt(abs(supt_value(diag(k), level, Z) - sidak(level, k)),
                4 * sidak_se(level, k))
    }
  }
})

test_that("with correlation one the sup-t value is the pointwise one", {
  Z <- normal_draws(supt_draws, 4)
  R <- matrix(1, 4, 4)
  expect_identical(supt_value(R, c(0.68, 0.9), Z), z_value(c(0.68, 0.9)))
  s <- c(1, -1, 1, -1)
  expect_identical(supt_value(R * outer(s, s), 0.9, Z), z_value(0.9))
})

test_that("the sup-t critical value matches mvtnorm::qmvnorm()", {
  skip_if_not_installed("mvtnorm")
  fit <- lp(ir, outcome = c(GDP_gap, FF), shock = FF, lags = 4,
            horizons = 12, identify = recursive(), bands = "supt",
            level = c(0.68, 0.9, 0.95))
  irf <- fit@irf
  for (k in c("GDP_gap", "FF")) {
    cols <- which(irf$outcome == k & irf$std.error > 0)
    R <- stats::cov2cor(vcov(fit)[cols, cols])
    for (level in c(0.68, 0.9, 0.95)) {
      q <- withr::with_seed(1, {
        mvtnorm::qmvnorm(level, tail = "both.tails", corr = R)$quantile
      })
      crit <- fit@critical$critical[fit@critical$outcome == k &
                                      fit@critical$level == level]
      expect_lt(abs(crit - q), 0.03)
    }
  }
})

test_that("the sup-t value matches Montiel Olea and Plagborg-Moller's code", {
  ref <- readRDS(test_path("fixtures", "supt_gertler_karadi.rds"))
  for (id in c("iv", "recursive")) {
    r <- ref[[id]]
    keep <- diag(r$sigma) > .Machine$double.eps
    R <- correlation(r$sigma[keep, keep])
    crit <- supt_value(R, r$level, normal_draws(supt_draws, ncol(R)))
    # Monte Carlo error of 10,000 draws here and 100,000 for the authors.
    expect_lt(abs(crit - r$critical[["supt"]]), 0.03)
    # The value shown in the article "Replications" is the current one.
    expect_equal(r$lpirfs_supt, crit, tolerance = 1e-12)
  }
})

test_that("lp() stores one sup-t critical value per family and level", {
  fit <- lp(ir, outcome = c(GDP_gap, Infl, FF), lags = 4, horizons = 8,
            identify = recursive(), bands = "supt")
  crit <- fit@critical
  expect_named(crit, c("outcome", "shock", "state", "level", "critical"))
  expect_equal(nrow(crit), 3 * 3 * 2)
  expect_true(all(crit$critical > z_value(crit$level)))

  # Bands use the critical value of their family; set responses keep width 0.
  td <- tidy(fit)
  key <- paste(td$outcome, td$shock)
  c90 <- crit[crit$level == 0.9, ]
  half <- c90$critical[match(key, paste(c90$outcome, c90$shock))] *
    td$std.error
  expect_equal(td$conf.high - td$estimate, half)
  expect_true(all(td$conf.high[td$std.error == 0] ==
                    td$estimate[td$std.error == 0]))
  ci <- confint(fit)
  expect_equal(unname(ci[, 2]), td$conf.high)

  # A level that lp() did not compute is computed from the same draws.
  wide <- lp(ir, outcome = c(GDP_gap, Infl, FF), lags = 4, horizons = 8,
             identify = recursive(), bands = "supt", level = 0.95)
  expect_equal(confint(fit, level = 0.95), confint(wide, level = 0.95))
  expect_equal(tidy(fit, conf.level = 0.95), tidy(wide))

  pointwise <- lp(ir, outcome = c(GDP_gap, Infl, FF), lags = 4, horizons = 8,
                  identify = recursive())
  expect_equal(nrow(pointwise@critical), 0)
  expect_true(all(tidy(fit)$conf.high >= tidy(pointwise)$conf.high))
})

test_that("sup-t bands leave the random numbers of the session unchanged", {
  set.seed(1)
  before <- .Random.seed
  fit <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 6,
            bands = "supt")
  expect_identical(.Random.seed, before)

  withr::with_seed(2, {
    RNGkind("L'Ecuyer-CMRG")
    other <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 6,
                bands = "supt")
  })
  expect_identical(other@critical, fit@critical)
})

test_that("sup-t bands work with states, panels and the method of Jorda", {
  rz <- ag_data[-(1:6), ]
  fit <- lp(rz, outcome = GDP, shock = Gov_shock_mean, lags = 2, horizons = 6,
            state = state(GDP_MA - 0.8, transition = "logistic", gamma = 3,
                          difference = TRUE),
            bands = "supt", level = 0.9)
  expect_setequal(fit@critical$state, c("low", "high", "difference"))

  fit <- lp(ir, outcome = c(GDP_gap, FF), lags = 2, horizons = 6,
            identify = recursive(method = "jorda"), bands = "supt",
            level = 0.9)
  expect_equal(nrow(fit@critical), 4)

  fit <- lp(sim_panel, outcome = y, shock = x, lags = 1, horizons = 4,
            panel = panel(id, year), bands = "supt", level = 0.9)
  expect_true(fit@critical$critical > z_value(0.9))
})

test_that("sup-t bands stop if a panel's influence functions are too large", {
  local_mocked_bindings(influence_max_bytes = 1000)
  expect_snapshot(error = TRUE, {
    lp(sim_panel, outcome = y, shock = x, lags = 1, horizons = 4,
       panel = panel(id, year), vcov = "HC1", bands = "supt")
  })
  expect_no_error(lp(sim_panel, outcome = y, shock = x, lags = 1,
                     horizons = 4, panel = panel(id, year), bands = "supt"))
})

test_that("print() names sup-t bands", {
  fit <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 6,
            bands = "supt")
  expect_snapshot(print(fit))
})

test_that("bands must be pointwise or supt", {
  expect_snapshot(error = TRUE, {
    lp(ir, outcome = GDP_gap, shock = FF, lags = 2, bands = "simultaneous")
  })
})

# Transformations ---------------------------------------------------------------

test_that("shift() lags and leads on the full grid", {
  x <- c(1, 2, 3, 4, 5)
  expect_equal(shift(x, 0), x)
  expect_equal(shift(x, 2), c(NA, NA, 1, 2, 3))
  expect_equal(shift(x, -2), c(3, 4, 5, NA, NA))
  expect_equal(shift(x, 5), rep(NA_real_, 5))
  expect_equal(shift(x, -7), rep(NA_real_, 5))
})

test_that("transform_outcome() dates the outcome relative to t", {
  y <- c(1, 4, 9, 16, 25, 36)
  expect_equal(transform_outcome(y, 0, "level"), y)
  expect_equal(transform_outcome(y, 2, "level"), c(9, 16, 25, 36, NA, NA))

  # long_diff: y_{t+h} - y_{t-1} from the levels, or the sum of the first
  # differences that take the place of y; at h = 0 the first difference
  dy <- c(NA, diff(y))
  for (lv in list(y, NULL)) {
    expect_equal(transform_outcome(dy, 0, "long_diff", level = lv), dy)
    expect_equal(transform_outcome(dy, 2, "long_diff", level = lv),
                 c(NA, 16 - 1, 25 - 4, 36 - 9, NA, NA))
  }
  # With a missing value in between, the levels need only the end points,
  # the sum of the differences all values from t - 1 to t + h
  y_na <- replace(y, 3, NA)
  dy_na <- c(NA, diff(y_na))
  expect_equal(transform_outcome(dy_na, 2, "long_diff", level = y_na),
               c(NA, 16 - 1, 25 - 4, NA, NA, NA))
  expect_equal(transform_outcome(dy_na, 2, "long_diff"), rep(NA_real_, 6))

  # cumulative: y_t + ... + y_{t+h}
  expect_equal(transform_outcome(y, 0, "cumulative"), y)
  expect_equal(transform_outcome(y, 2, "cumulative"),
               c(1 + 4 + 9, 4 + 9 + 16, 9 + 16 + 25, 16 + 25 + 36, NA, NA))

  # Base period t - 1 for the method of Jorda (2005)
  expect_equal(transform_outcome(y, 1, "level", offset = -1), y)
  expect_equal(transform_outcome(y, 1, "cumulative", offset = -1),
               c(NA, 1 + 4, 4 + 9, 9 + 16, 16 + 25, 25 + 36))
})


# Designs -----------------------------------------------------------------------

d <- ts_data(80)

test_that("lag_spec() lists the regressors of each equation", {
  sp <- make_spec(d, c(y1, y2), s, controls = z, contemporaneous = w)
  ls <- lag_spec(sp, "y1", 2)
  expect_equal(regressor_names(ls),
               c("y1_l1", "s_l1", "z_l1", "w_l1", "y1_l2", "s_l2", "z_l2",
                 "w_l2", "w", "s"))
  expect_equal(ls$role, c(rep("lag", 8), "contemporaneous", "shock"))

  sp <- make_spec(d, c(y1, y2, z), identify = recursive(c(y1, y2)))
  expect_equal(regressor_names(lag_spec(sp, "z", 1)),
               c("y1_l1", "y2_l1", "z_l1", "y1", "y2"))

  sp <- make_spec(d, c(y1, y2), identify = recursive(method = "jorda"))
  expect_equal(regressor_names(lag_spec(sp, "y1", 2)),
               c("y1_l1", "y2_l1", "y1_l2", "y2_l2"))
})

test_that("an observed shock gives the regression of y_{t+h} on lags and s_t", {
  sp <- make_spec(d, y1, s, lags = 2L, controls = z, contemporaneous = w)
  h <- 3
  des <- build_designs(sp, h, 2)
  expect_length(des, 1)
  fit <- fit_design(des[[1]])

  n <- nrow(d)
  t <- 3:(n - h)
  ref <- lm(d$y1[t + h] ~ d$y1[t - 1] + d$s[t - 1] + d$z[t - 1] + d$w[t - 1] +
              d$y1[t - 2] + d$s[t - 2] + d$z[t - 2] + d$w[t - 2] +
              d$w[t] + d$s[t])
  expect_equal(unname(fit$estimate[1, 1]), unname(coef(ref)["d$s[t]"]))
  expect_equal(des[[1]]$time, t)
  expect_equal(fit$n, length(t))
})

test_that("each outcome enters only its own lags", {
  sp <- make_spec(d, c(y1, y2), s)
  des <- build_designs(sp, 2, 2)
  expect_length(des, 2)
  expect_equal(vapply(des, function(x) x$outcomes, character(1)), c("y1", "y2"))
  expect_false("y2_l1" %in% colnames(des[[1]]$X))

  # The response of y1 does not depend on the other outcomes.
  alone <- build_designs(make_spec(d, y1, s), 2, 2)
  expect_equal(fit_design(des[[1]])$estimate, fit_design(alone[[1]])$estimate)
})

test_that("outcomes that are also controls share one design", {
  sp <- make_spec(d, c(y1, y2, y3), s, controls = c(y1, y2, y3, z))
  des <- build_designs(sp, 2, 2)
  expect_length(des, 1)
  expect_equal(des[[1]]$outcomes, c("y1", "y2", "y3"))
  expect_length(build_designs(sp, 2, 2, frames = design_frames(sp, 2,
                                                         merge = FALSE)), 3)
  # Each response is that of its own regression
  shared <- lp(d, outcome = c(y1, y2, y3), shock = s,
               controls = c(y1, y2, y3, z), lags = 2, horizons = 4,
               vcov = "NW")
  for (k in c("y1", "y2", "y3")) {
    alone <- lp(d, outcome = !!rlang::sym(k), shock = s,
                controls = c(y1, y2, y3, z), lags = 2, horizons = 4,
                vcov = "NW")
    a <- tidy(alone)
    b <- tidy(shared)
    b <- b[b$outcome == k, ]
    expect_equal(b$estimate, a$estimate, tolerance = 1e-10)
    expect_equal(b$std.error, a$std.error, tolerance = 1e-10)
    expect_equal(b$nobs, a$nobs)
  }

  # An outcome missing in other rows keeps its own sample
  d2 <- d
  d2$y2[c(3, 40)] <- NA
  sp <- make_spec(d2, c(y1, y2, y3), s, controls = c(y1, y2, y3, z))
  des <- build_designs(sp, 2, 2)
  expect_equal(lapply(des, `[[`, "outcomes"), list(c("y1", "y3"), "y2"))
  # glance() keeps the order of the outcomes
  fit <- lp(d2, outcome = c(y1, y2, y3), shock = s,
            controls = c(y1, y2, y3, z), lags = 2, horizons = 1)
  expect_equal(glance(fit)$outcome, rep(c("y1", "y2", "y3"), 2))
  expect_equal(rownames(glance(fit)), as.character(1:6))
})

test_that("system outcomes share one design", {
  sp <- make_spec(d, c(y1, y2, y3), identify = recursive())
  expect_length(build_designs(sp, 1, 2), 1)
  sp <- make_spec(d, c(y1, y2, z), identify = recursive(c(y1, y2)))
  expect_length(build_designs(sp, 1, 2), 2)
})

test_that("recursive() with controls gives the nested design", {
  y <- ir_matrix()
  sp <- make_spec(as.data.frame(y), everything(), identify = recursive())
  for (h in c(0, 3)) {
    des <- build_designs(sp, h, 4)[[1]]
    ref <- nested_design(y, 4, h)
    expect_equal(fit_design(des)$estimate, fit_design(ref)$estimate)
  }
})

test_that("the method of Jorda (2005) projects on the first lags", {
  y <- ir_matrix()
  sp <- make_spec(as.data.frame(y), everything(),
                  identify = recursive(method = "jorda"))
  expect_equal(build_designs(sp, 0, 4), list())

  dmat <- diag(3)
  dmat[lower.tri(dmat)] <- c(0.2, -0.1, 0.4)
  colnames(dmat) <- colnames(y)
  for (h in c(1, 4)) {
    des <- build_designs(sp, h, 4, d = dmat)[[1]]
    # Horizon h of the method projects y_{t+h-1} on lags from t - 1.
    ref <- lag_design(y, 4, h - 1)
    B <- t(fit_design(ref)$estimate)
    expect_equal(fit_design(des)$estimate, t(B %*% dmat),
                 ignore_attr = TRUE)
    expect_equal(des$C[paste0(colnames(y), "_l1"), ], dmat,
                 ignore_attr = TRUE)
  }
})

test_that("a missing value removes only the regressions that need it", {
  gap <- d
  gap$y1[40] <- NA
  sp_full <- make_spec(d, y1, s)
  sp_gap  <- make_spec(gap, y1, s)
  h <- 2
  full <- build_designs(sp_full, h, 2)[[1]]
  part <- build_designs(sp_gap, h, 2)[[1]]

  # y1_40 is the outcome for t = 38 and a lag for t = 41, 42.
  expect_equal(setdiff(full$time, part$time), c(38, 41, 42))
  keep <- match(part$time, full$time)
  expect_equal(part$X, full$X[keep, ])
  expect_equal(part$Y, full$Y[keep, , drop = FALSE])
})

test_that("deterministic terms add a constant and scaled trends", {
  sp <- make_spec(d, y1, s, options = lp_options(deterministic = "trend2"))
  X <- build_designs(sp, 0, 1)[[1]]$X
  expect_equal(colnames(X)[1:3], c("const", "trend", "trend2"))
  expect_equal(X[, "trend"], (2:nrow(d)) / nrow(d))
  expect_equal(X[, "trend2"], X[, "trend"]^2)

  sp <- make_spec(d, y1, s, options = lp_options(deterministic = "none"))
  expect_false("const" %in% colnames(build_designs(sp, 0, 1)[[1]]$X))
})

test_that("fixed_rows() keeps the rows usable at every horizon", {
  gap <- d
  gap$s[20] <- NA
  sp <- make_spec(gap, y1, s, horizons = 5L)
  rows <- fixed_rows(sp, 2)
  for (h in 0:5) {
    des <- build_designs(sp, h, 2, rows = rows)[[1]]
    expect_equal(des$time, rows)
  }
  expect_equal(rows, setdiff(3:(nrow(d) - 5), c(20, 21, 22)))
})

test_that("panel designs shift within units", {
  p <- panel_data(n_units = 3, n_time = 6)
  sp <- make_spec(p, y, s, panel = panel(id, time), horizons = 1L)
  des <- build_designs(sp, 1, 1)[[1]]
  # Lag 1 and lead 1 leave periods 2001+1 to 2006-1 of each unit
  expect_equal(des$period, rep(2:5, 3))
  expect_equal(des$unit, rep(1:3, each = 4))
  sorted <- p[base::order(p$id, p$time), ]
  at <- function(v, k) sorted[[v]][match(paste(sorted$id, sorted$time + k),
                                         paste(sorted$id, sorted$time))]
  rows <- des$time
  expect_equal(unname(des$X[, "y_l1"]), at("y", -1)[rows])
  expect_equal(unname(des$Y[, "y"]), at("y", 1)[rows])
  # Fixed effects take the place of the constant
  expect_false("const" %in% colnames(des$X))
  sp <- make_spec(p, y, s, panel = panel(id, time, fe = "none"))
  expect_true("const" %in% colnames(build_designs(sp, 0, 1)[[1]]$X))
})

test_that("loadings prepared before the loop give the same designs", {
  for (id in list(recursive(), recursive(method = "jorda"), NULL)) {
    fit <- lp(interest_rules_var_data, outcome = c(GDP_gap, Infl, FF),
              shock = FF, lags = 2, horizons = 2, identify = id,
              state = state(Infl > 4.75))
    sp <- fit@spec
    p <- fit@lags
    frames <- design_frames(sp, p)
    ready <- frames
    for (g in seq_along(ready)) {
      ready[[g]]$loadings <- design_loadings(ready[[g]], sp, fit@shock_matrix)
    }
    expect_identical(
      build_designs(sp, 1, p, fit@shock_matrix, frames = ready),
      build_designs(sp, 1, p, fit@shock_matrix, frames = frames)
    )
  }
})

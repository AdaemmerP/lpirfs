ir <- interest_rules_var_data

ir_fit <- function(...) {
  lp(ir, outcome = c(GDP_gap, Infl, FF), lags = 4, horizons = 6, ...)
}

response <- function(fit, outcome, shock, h = NULL) {
  irf <- fit@irf
  rows <- irf$outcome == outcome & irf$shock == shock
  if (!is.null(h)) rows <- rows & irf$h %in% h
  irf[rows, , drop = FALSE]
}


# Estimates ---------------------------------------------------------------------

test_that("an observed shock matches lm() and sandwich", {
  skip_if_not_installed("sandwich")
  fit <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 3)
  n <- nrow(ir)
  for (h in c(0, 3)) {
    t <- 3:(n - h)
    d <- data.frame(y = ir$GDP_gap[t + h], s = ir$FF[t],
                    y1 = ir$GDP_gap[t - 1], s1 = ir$FF[t - 1],
                    y2 = ir$GDP_gap[t - 2], s2 = ir$FF[t - 2])
    m <- lm(y ~ s + y1 + s1 + y2 + s2, data = d)
    r <- response(fit, "GDP_gap", "FF", h)
    expect_equal(r$estimate, unname(coef(m)["s"]))
    expect_equal(r$std.error,
                 unname(sqrt(sandwich::vcovHC(m, type = "HC1")["s", "s"])))
    expect_equal(r$nobs, length(t))
  }
})

test_that("recursive() sets the impact on the shock and earlier variables", {
  fit <- ir_fit(identify = recursive())
  h0 <- fit@irf[fit@irf$h == 0, ]
  own    <- h0$outcome == h0$shock
  before <- match(h0$outcome, fit@spec@order) < match(h0$shock, fit@spec@order)
  expect_equal(h0$estimate[own], rep(1, 3))
  expect_equal(h0$estimate[before], rep(0, 3))
  expect_equal(h0$std.error[own | before], rep(0, 6))
  expect_true(all(h0$std.error[!(own | before)] > 0))
})

test_that("the method of Jorda (2005) starts from the shock matrix", {
  fit <- ir_fit(identify = recursive(method = "jorda"))
  h0 <- fit@irf[fit@irf$h == 0, ]
  expect_equal(h0$estimate,
               fit@shock_matrix[cbind(h0$outcome, h0$shock)])
  expect_equal(h0$std.error, rep(0, 9))
  expect_equal(fit$shock_matrix, fit@shock_matrix)
})

test_that("a subset of shocks gives the same responses as all shocks", {
  all <- ir_fit(identify = recursive())
  one <- ir_fit(shock = FF, identify = recursive())
  expect_equal(one@irf, all@irf[all@irf$shock == "FF", ], ignore_attr = TRUE)
})

test_that("shock_size = \"sd\" scales by the standard deviation of the shock", {
  unit <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 3)
  sd   <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 3,
             shock_size = "sd")
  expect_equal(sd@irf$estimate, unit@irf$estimate * stats::sd(ir$FF))
  expect_equal(sd@irf$std.error, unit@irf$std.error * stats::sd(ir$FF))

  # Recursive: the standard deviation of the orthogonalised innovation, the
  # residual of FF on the variables ordered before it and the lags.
  unit <- ir_fit(shock = FF, identify = recursive())
  sd   <- ir_fit(shock = FF, identify = recursive(), shock_size = "sd")
  n <- nrow(ir)
  t <- 5:n
  lags <- do.call(cbind, lapply(1:4, function(l) {
    as.matrix(ir[t - l, c("GDP_gap", "Infl", "FF")])
  }))
  sigma <- summary(lm(ir$FF[t] ~ ir$GDP_gap[t] + ir$Infl[t] + lags))$sigma
  expect_equal(sd@irf$estimate, unit@irf$estimate * sigma)
  expect_equal(response(sd, "FF", "FF", 0)$estimate, sigma)
})

test_that("the response of an outcome does not depend on the other outcomes", {
  alone <- lp(ir, outcome = Infl, shock = FF, lags = 3, horizons = 4)
  joint <- lp(ir, outcome = c(GDP_gap, Infl), shock = FF, lags = 3,
              horizons = 4)
  expect_equal(alone@irf, joint@irf[joint@irf$outcome == "Infl", ],
               ignore_attr = TRUE)

  # Outcomes outside the ordering of recursive()
  d <- ir
  set.seed(3)
  d$z <- cumsum(rnorm(nrow(d))) / 10
  alone <- lp(d, outcome = z, lags = 2, horizons = 3,
              identify = recursive(order = c(GDP_gap, Infl, FF)))
  joint <- lp(d, outcome = c(FF, z), lags = 2, horizons = 3,
              identify = recursive(order = c(GDP_gap, Infl, FF)))
  expect_equal(alone@irf, joint@irf[joint@irf$outcome == "z", ],
               ignore_attr = TRUE)
})

test_that("a missing value removes only the regressions that need it", {
  gap <- ir
  gap$GDP_gap[60] <- NA
  fit <- lp(gap, outcome = GDP_gap, shock = FF, lags = 2, horizons = 2)

  # GDP_gap[60] is the outcome for t = 58 and a lag for t = 61, 62.
  n <- nrow(ir)
  h <- 2
  t <- setdiff(3:(n - h), c(58, 61, 62))
  m <- lm(ir$GDP_gap[t + h] ~ ir$FF[t] + ir$GDP_gap[t - 1] + ir$FF[t - 1] +
            ir$GDP_gap[t - 2] + ir$FF[t - 2])
  r <- response(fit, "GDP_gap", "FF", h)
  expect_equal(r$estimate, unname(coef(m)[2]))
  expect_equal(r$nobs, length(t))
})

test_that("long differences have lags of the first difference on the right", {
  # y[t + h] - y[t - 1] on the shock, lags of the shock and lags of the first
  # difference of y (Jorda and Taylor 2025)
  skip_if_not_installed("sandwich")
  y  <- ir$GDP_gap
  s  <- ir$FF
  dy <- c(NA, diff(y))
  fit <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 4,
            transform = "long_diff")
  n <- nrow(ir)
  for (h in c(0, 4)) {
    t <- 4:(n - h)
    d <- data.frame(y = y[t + h] - y[t - 1], s = s[t],
                    dy1 = dy[t - 1], s1 = s[t - 1],
                    dy2 = dy[t - 2], s2 = s[t - 2])
    m <- lm(y ~ s + dy1 + s1 + dy2 + s2, data = d)
    r <- response(fit, "GDP_gap", "FF", h)
    expect_equal(r$estimate, unname(coef(m)["s"]))
    expect_equal(r$std.error,
                 unname(sqrt(sandwich::vcovHC(m, type = "HC1")["s", "s"])))
    expect_equal(r$nobs, length(t))
  }

  # The same as the cumulative response of the first difference
  d <- data.frame(dy = dy, s = s)
  cum <- lp(d, outcome = dy, shock = s, lags = 2, horizons = 4,
            transform = "cumulative")
  expect_equal(fit@irf$estimate, cum@irf$estimate, tolerance = 1e-12)
  expect_equal(fit@irf$std.error, cum@irf$std.error, tolerance = 1e-12)

  # Without lags of the outcome, only the left-hand side changes
  ld0 <- lp(ir, outcome = GDP_gap, shock = FF, lags = 0, horizons = 4,
            transform = "long_diff")
  t <- 2:(n - 4)
  m <- lm(I(y[t + 4] - y[t - 1]) ~ s[t])
  expect_equal(response(ld0, "GDP_gap", "FF", 4)$estimate,
               unname(coef(m)[2]))
})

test_that("long differences need an outcome that enters nowhere else", {
  expect_snapshot(error = TRUE, {
    lp(ir, outcome = c(GDP_gap, FF), lags = 2, identify = recursive(),
       transform = "long_diff")
    lp(ir, outcome = c(GDP_gap, Infl), shock = FF, controls = Infl, lags = 2,
       transform = "long_diff")
    lp(ir, outcome = FF, shock = FF, lags = 2, transform = "long_diff")
  })
})

test_that("cumulative responses add up the responses in a fixed sample", {
  opts <- lp_options(sample = "fixed")
  lvl <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 4,
            options = opts)
  cum <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 4,
            transform = "cumulative", options = opts)
  expect_equal(cum@irf$estimate, cumsum(lvl@irf$estimate))
})

test_that("a fixed sample uses the same observations at all horizons", {
  fit <- ir_fit(identify = recursive(), options = lp_options(sample = "fixed"))
  expect_equal(unname(nobs(fit)), rep(nrow(ir) - 4 - 6, 7))
  expect_match(capture.output(print(fit)), "Sample: fixed", all = FALSE)
})

test_that("select_lags() sets the lags of all regressions", {
  fit <- lp(ir, outcome = c(GDP_gap, Infl), shock = FF,
            lags = select_lags("BIC", max = 6), horizons = 2)
  ref <- lp(ir, outcome = c(GDP_gap, Infl), shock = FF,
            lags = fit@lags[["default"]], horizons = 2)
  expect_equal(fit@irf, ref@irf)
})

test_that("results do not depend on the column order or the data type", {
  fit <- ir_fit(identify = recursive())
  expect_equal(lp(ir[, 3:1], outcome = c(GDP_gap, Infl, FF), lags = 4,
                  horizons = 6, identify = recursive())@irf, fit@irf)

  skip_if_not_installed("tibble")
  skip_if_not_installed("data.table")
  for (d in list(tibble::as_tibble(ir), data.table::as.data.table(ir))) {
    expect_equal(lp(d, outcome = c(GDP_gap, Infl, FF), lags = 4,
                    horizons = 6, identify = recursive())@irf, fit@irf)
  }
})

test_that("the influence functions reproduce the standard errors", {
  fit <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 3,
            vcov = "HC0")
  for (h in 0:3) {
    psi <- fit@influence[[h + 1]][[1]]$psi[, "FF", "GDP_gap"]
    expect_equal(sqrt(sum(psi^2)), response(fit, "GDP_gap", "FF", h)$std.error)
  }
})


# Methods -----------------------------------------------------------------------

test_that("tidy() gives one block of bands per level", {
  fit <- ir_fit(identify = recursive(), level = c(0.68, 0.9))
  td <- tidy(fit)
  expect_named(td, c("outcome", "shock", "state", "h", "estimate",
                     "std.error", "conf.low", "conf.high", "conf.level"))
  expect_equal(unique(td$conf.level), 0.9)
  expect_equal(td$conf.high - td$estimate, qnorm(0.95) * td$std.error)

  both <- tidy(fit, conf.level = c(0.9, 0.68))
  expect_equal(nrow(both), 2 * nrow(td))
  expect_equal(unique(both$conf.level), c(0.68, 0.9))
  expect_equal(as.data.frame(fit), td)
  expect_equal(fit$irf, td)
})

test_that("coef(), confint() and nobs() follow the usual conventions", {
  fit <- ir_fit(shock = FF, identify = recursive())
  cf <- coef(fit)
  expect_equal(unname(cf), fit@irf$estimate)
  expect_equal(names(cf)[1:2], c("GDP_gap:FF:h0", "GDP_gap:FF:h1"))

  ci <- confint(fit, level = 0.95)
  expect_equal(colnames(ci), c("2.5 %", "97.5 %"))
  td <- tidy(fit, conf.level = 0.95)
  expect_equal(unname(ci[, 1]), td$conf.low)
  expect_equal(confint(fit, "Infl:FF:h3", level = 0.95),
               ci["Infl:FF:h3", , drop = FALSE])

  n <- nobs(fit)
  expect_equal(names(n), paste0("h", 0:6))
  expect_equal(unname(n), nrow(ir) - 4 - 0:6)
  expect_equal(fit$nobs, n)
  expect_equal(fit$coefficients, cf)
})

test_that("glance() has one row per regression", {
  fit <- ir_fit(identify = recursive())
  gl <- glance(fit)
  expect_equal(nrow(gl), 3 * 3 * 7)
  expect_equal(fit$diagnostics, gl)
  # The responses set at h = 0 have no regression diagnostics.
  fixed <- gl$h == 0 &
    match(gl$outcome, fit@spec@order) <= match(gl$shock, fit@spec@order)
  expect_true(all(is.na(gl$r.squared[fixed])))
  expect_true(all(gl$r.squared[!fixed] > 0 & gl$r.squared[!fixed] < 1))

  jorda <- glance(ir_fit(identify = recursive(method = "jorda")))
  expect_equal(nrow(jorda), 3 * 6)
  expect_true(all(is.na(jorda$shock)))
})

test_that("print() and summary() describe the estimation", {
  expect_snapshot({
    ir_fit(identify = recursive())
    ir_fit(shock = FF, identify = recursive(method = "jorda"),
           shock_size = "sd", transform = "cumulative")
    lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 3,
       transform = "long_diff")
    lp(ir, outcome = GDP_gap, shock = FF, lags = select_lags("BIC", max = 4),
       horizons = 3, vcov = "NW", options = lp_options(nw_lag = 2))
    lp(ir, outcome = GDP_gap, shock = FF, lags = 0, horizons = 0)
    summary(lp(ir, outcome = c(GDP_gap, Infl), shock = FF, lags = 2,
               horizons = 3))
  })
})

test_that("$ gives the accessor results and explains unknown names", {
  fit <- ir_fit(shock = FF, identify = recursive())
  expect_null(fit$shock_matrix)
  expect_setequal(utils:::.DollarNames(fit, ""),
                  c("irf", "diagnostics", "coefficients", "nobs",
                    "shock_matrix"))
  expect_snapshot(error = TRUE, fit$coef)
})

test_that("autoplot() draws the selected responses", {
  fit <- ir_fit(identify = recursive())
  p <- autoplot(fit)
  expect_s3_class(p, "ggplot")
  expect_equal(levels(p$data$outcome), c("GDP_gap", "Infl", "FF"))

  p <- autoplot(fit, outcome = c(FF, GDP_gap), shock = FF)
  expect_equal(levels(p$data$outcome), c("FF", "GDP_gap"))
  expect_equal(unique(as.character(p$data$shock)), "FF")
  # One ribbon per confidence level
  expect_equal(sum(vapply(p$layers, function(l) {
    inherits(l$geom, "GeomRibbon")
  }, logical(1))), 2)

  # Vertical grid lines at every whole horizon, none across
  b <- ggplot2::ggplot_build(autoplot(fit))
  x_minor <- b$layout$panel_params[[1]]$x$minor_breaks
  expect_true(all(0:max(b$plot$data$h) %in% x_minor))
  expect_true(all(x_minor[!is.na(x_minor)] == round(x_minor[!is.na(x_minor)])))
  expect_s3_class(ggplot2::calc_element("panel.grid.major.y", b$plot$theme),
                  "element_blank")

  expect_snapshot(error = TRUE, {
    autoplot(fit, outcome = GDP)
    autoplot(fit, shock = starts_with("x"))
  })
})


# Usage -------------------------------------------------------------------------

test_that("the examples run without warnings", {
  expect_no_warning({
    fit <- lp(interest_rules_var_data, outcome = c(GDP_gap, Infl, FF),
              lags = 4, horizons = 12, identify = recursive())
    capture.output(print(fit))
    tidy(fit)
    autoplot(fit)
    lp(interest_rules_var_data, outcome = c(GDP_gap, Infl, FF), shock = FF,
       lags = 4, horizons = 12, identify = recursive())
    lp(interest_rules_var_data, outcome = c(GDP_gap, Infl, FF),
       lags = 4, horizons = 12, identify = recursive(method = "jorda"))
  })
})

test_that("tidy(), glance() and autoplot() work after library(lpirfs) alone", {
  skip_if_not_installed_current()
  out <- callr::r(function() {
    suppressPackageStartupMessages(library(lpirfs))
    fit <- lp(interest_rules_var_data, outcome = GDP_gap, shock = FF,
              lags = 2, horizons = 2)
    c(nrow(tidy(fit)), nrow(glance(fit)), inherits(autoplot(fit), "ggplot"))
  })
  expect_equal(out, c(3, 3, 1))
})

test_that("lp() explains estimation problems", {
  short <- ir
  short$GDP_gap[8:188] <- NA
  expect_snapshot(error = TRUE, {
    lp(short, outcome = GDP_gap, shock = FF, lags = 4, horizons = 4)
  })
})

test_that("methods leave the generics of other packages in place", {
  ns <- asNamespace("lpirfs")
  generics <- c("print", "summary", "plot", "$", ".DollarNames", "tidy",
                "glance", "autoplot", "coef", "confint", "nobs",
                "as.data.frame")
  expect_false(any(vapply(generics, exists, logical(1), envir = ns,
                          inherits = FALSE)))
})

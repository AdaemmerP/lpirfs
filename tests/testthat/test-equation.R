# formula() and model.frame() give the regression behind each response. All
# comparisons run it with other packages: feols() forms the leads and lags of
# the printed equation from the original data.

ir <- interest_rules_var_data

test_that("recursive identification: every equation gives its response", {
  fit <- lp(ir, outcome = c(GDP_gap, Infl, FF), lags = 4, horizons = 5,
            identify = recursive())
  expect_formula_matches(fit, with_periods(ir))
  expect_frame_matches(fit)

  # An outcome outside the ordering and a subset of the shocks
  d <- ir
  set.seed(1)
  d$z <- d$FF + rnorm(nrow(d))
  fit <- lp(d, outcome = c(z, FF), shock = c(Infl, FF), lags = 2,
            horizons = 3, identify = recursive(order = c(GDP_gap, Infl, FF)))
  expect_formula_matches(fit, with_periods(d))
  expect_frame_matches(fit)
})

test_that("observed shock: controls, lag lengths and deterministic terms", {
  for (det in c("constant", "none", "trend", "trend2")) {
    fit <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 3,
              options = lp_options(deterministic = det))
    expect_formula_matches(fit, with_periods(ir))
    expect_frame_matches(fit)
  }
  fit <- lp(ag_data, outcome = c(GDP, Tax), shock = Gov_shock_mean,
            controls = GDP_MA, contemporaneous = Gov, horizons = 4,
            lags = lag_lengths(3, outcome = 1, shock = 0, controls = 2))
  expect_formula_matches(fit, with_periods(ag_data))
  expect_frame_matches(fit)
  fit <- lp(ir, outcome = c(GDP_gap, Infl), shock = FF, lags = 0,
            horizons = 2)
  expect_formula_matches(fit, with_periods(ir))
  expect_frame_matches(fit)
  fit <- lp(ir, outcome = GDP_gap, shock = FF, horizons = 2,
            lags = select_lags("BIC", max = 6))
  expect_formula_matches(fit, with_periods(ir))
})

test_that("instrumental variables", {
  d <- ag_data
  set.seed(1)
  d$z2 <- d$Gov_shock_mean + rnorm(nrow(d), sd = 0.1)
  fit <- lp(d, outcome = c(GDP, Tax), shock = Gov, lags = 2, horizons = 3,
            identify = iv(c(Gov_shock_mean, z2)))
  expect_formula_matches(fit, with_periods(d))
  expect_frame_matches(fit)
  fit <- lp(d, outcome = GDP, shock = Gov, lags = 0, horizons = 2,
            identify = iv(Gov_shock_mean))
  expect_formula_matches(fit, with_periods(d))
})

test_that("panels with each kind of fixed effects", {
  # Units that start later or end earlier, with missing values in between
  d <- sim_panel[!(sim_panel$id <= 5 & sim_panel$year < 1966) &
                   !(sim_panel$id >= 16 & sim_panel$year > 2015), ]
  d$y[d$id == 3 & d$year == 1990] <- NA
  d$x[d$id == 7 & d$year == 2000] <- NA
  d <- d[rev(seq_len(nrow(d))), ]
  for (fe in c("individual", "time", "twoways", "none")) {
    fit <- lp(d, outcome = y, shock = x, controls = w, lags = 2,
              horizons = 3, panel = panel(id, year, fe = fe))
    expect_formula_matches(fit, d, panel_id = ~ id + year)
    expect_frame_matches(fit)
  }
  fit <- lp(d, outcome = y, shock = x, lags = 1, horizons = 2,
            identify = iv(w), panel = panel(id, year, fe = "twoways"))
  expect_formula_matches(fit, d, panel_id = ~ id + year)
})

test_that("feols() runs the data of model.frame() with its own dot", {
  fit <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 4)
  m <- fixest::feols(GDP_gap_h4 ~ ..("."), model.frame(fit, h = 4),
                     nthreads = 1)
  expect_equal(coef(m)[["FF"]], coef(fit)[["GDP_gap:FF:h4"]],
               tolerance = 1e-8)
})

test_that("a Date as the period works with consecutive steps", {
  d <- sim_panel
  d$date <- as.Date(paste0(d$year, "-01-01"))
  fit <- lp(d, outcome = y, shock = x, lags = 2, horizons = 2,
            panel = panel(id, date))
  m <- equation_fits(formula(fit), d, ~ id + date,
                     panel.time.step = "consecutive")
  expect_equal(vapply(m, function(e) coef(e)[["x"]], numeric(1)),
               tidy(fit)$estimate, tolerance = 1e-8)
})

test_that("scaled and bias-corrected responses", {
  fit <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 3,
            shock_size = "sd")
  unit <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 3)
  size <- unname(coef(fit)[1] / coef(unit)[1])
  expect_formula_matches(fit, with_periods(ir), scale = size)
  expect_frame_matches(fit, scale = size)

  fit <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 3,
            estimator = "bias_corrected")
  m <- equation_fits(formula(fit), with_periods(ir), ~ id + t)
  expect_equal(vapply(m, function(e) coef(e)[["FF"]], numeric(1)),
               glance(fit)$ols.estimate, tolerance = 1e-8)
})

test_that("conditional asymmetry: the shock and its positive part", {
  fit <- lp(ag_data, outcome = GDP, shock = Gov_shock_mean, lags = 2,
            horizons = 3,
            asymmetry = asymmetry(response = "conditional", difference = TRUE))
  m <- equation_fits(formula(fit), with_periods(ag_data), ~ id + t)
  b <- vapply(m, function(e) unname(coef(e)[2:3]), numeric(2))
  r <- tidy(fit)
  expect_equal(b[1, ], r$estimate[r$asymmetry == "negative"], tolerance = 1e-8)
  expect_equal(b[2, ], r$estimate[r$asymmetry == "difference"],
               tolerance = 1e-8)
})

test_that("model.frame() covers models without a formula", {
  st <- state(GDP_MA - 0.8, transition = "logistic", gamma = 3)
  expect_frame_matches(
    lp(ag_data, outcome = c(GDP, Tax), shock = Gov_shock_mean, lags = 2,
       horizons = 3, state = st)
  )
  expect_frame_matches(
    lp(ag_data, outcome = c(Gov, GDP), lags = 2, horizons = 2,
       identify = recursive(), state = st)
  )
  expect_frame_matches(
    lp(ag_data, outcome = GDP, shock = Gov, lags = 2, horizons = 2,
       identify = iv(Gov_shock_mean), state = st)
  )
  for (tr in c("long_diff", "cumulative")) {
    expect_frame_matches(
      lp(ir, outcome = c(GDP_gap, Infl), shock = FF, lags = 2, horizons = 3,
         transform = tr)
    )
  }
  expect_frame_matches(
    lp(ir, outcome = c(GDP_gap, Infl, FF), lags = 2, horizons = 3,
       identify = recursive(), options = lp_options(sample = "fixed"))
  )
  d <- ir
  names(d) <- c("GDP gap", "Infl", "FF")
  fit <- lp(d, outcome = `GDP gap`, shock = FF, lags = 2, horizons = 2)
  expect_frame_matches(fit)
  expect_error(formula(fit), "need backticks")
})

test_that("missing values: a formula only if it uses the same rows", {
  # FF ends one period earlier: the shocks before it in the ordering share
  # its sample, which their own equations do not show.
  d <- ir
  d$FF[nrow(d)] <- NA
  fit <- lp(d, outcome = c(GDP_gap, Infl, FF), lags = 2, horizons = 2,
            identify = recursive())
  expect_error(formula(fit, outcome = GDP_gap, shock = Infl),
               "missing values in other variables")
  expect_frame_matches(fit)

  # Missing at the start only: the lags of FF remove the same rows
  d <- ir
  d$FF[1:3] <- NA
  fit <- lp(d, outcome = c(GDP_gap, Infl, FF), lags = 2, horizons = 2,
            identify = recursive())
  expect_formula_matches(fit, with_periods(d))

  # A gap in the variables of the equation itself
  d <- ir
  d$GDP_gap[80] <- NA
  fit <- lp(d, outcome = GDP_gap, shock = FF, lags = 2, horizons = 2)
  expect_formula_matches(fit, with_periods(d))
  expect_frame_matches(fit)
})

test_that("the printed equation is the one of formula()", {
  fits <- list(
    lp(ir, outcome = c(GDP_gap, Infl, FF), lags = 4, horizons = 3,
       identify = recursive()),
    lp(ag_data, outcome = GDP, shock = Gov, lags = 4, horizons = 3,
       identify = iv(Gov_shock_mean)),
    lp(sim_panel, outcome = y, shock = x, lags = 2, horizons = 3,
       panel = panel(id, year, fe = "twoways"))
  )
  printed <- function(out) {
    out <- out[-seq_len(grep("^Equation for", out))]
    as.formula(paste(out[seq_len(which(out == "")[1] - 1)], collapse = "\n"))
  }
  for (fit in fits) {
    f <- formula(fit)
    expect_equal(printed(capture.output(print(fit))), f, ignore_attr = TRUE)
    expect_equal(printed(capture.output(print(summary(fit)))), f,
                 ignore_attr = TRUE)
  }
})

test_that("print() describes the equation", {
  shown <- function(...) writeLines(equation_lines(lp(...)))
  expect_snapshot({
    shown(ir, outcome = c(GDP_gap, Infl, FF), lags = 12, horizons = 8,
          identify = recursive())
    shown(ag_data, outcome = GDP, shock = Gov, lags = 1, horizons = 0,
          identify = iv(Gov_shock_mean))
    shown(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 3,
          estimator = "bias_corrected", shock_size = "sd")
    shown(ag_data, outcome = GDP, shock = Gov_shock_mean, lags = 1,
          horizons = 2, asymmetry = asymmetry(response = "conditional"))
    shown(ag_data, outcome = GDP, shock = Gov_shock_mean, lags = 1,
          horizons = 2, asymmetry = asymmetry())
    shown(ir, outcome = GDP_gap, shock = FF, lags = 1, horizons = 2,
          transform = "cumulative")
    shown(ir, outcome = c(GDP_gap, FF), lags = 1, horizons = 2,
          identify = recursive(method = "jorda"))
  })

  # Longer equations are left to formula()
  set.seed(1)
  d <- as.data.frame(matrix(rnorm(300 * 30), 300))
  fit <- lp(d, outcome = V1, shock = V2, controls = V3:V30, lags = 2,
            horizons = 1)
  expect_identical(equation_lines(fit), "Equation for V1 and V2: see formula()")
  expect_formula_matches(fit, with_periods(d))
})

test_that("messages of formula() and model.frame()", {
  fit <- lp(ir, outcome = c(GDP_gap, Infl), shock = FF, lags = 2,
            horizons = 4)
  jorda <- lp(ir, outcome = c(GDP_gap, FF), lags = 2, horizons = 2,
              identify = recursive(method = "jorda"))
  smooth <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 6,
               estimator = "smooth", options = lp_options(smooth_lambda = 1))
  expect_snapshot(error = TRUE, {
    formula(fit, outcome = c(GDP_gap, Infl))
    formula(fit, shock = Infl)
    formula(smooth)
    formula(jorda)
    model.frame(fit)
    model.frame(fit, h = 5)
    model.frame(fit, h = 1.5)
    model.frame(jorda, h = 1)
  })
})

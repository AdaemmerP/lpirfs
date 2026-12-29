d <- ts_data()

test_that("resolve_spec() resolves the column selections", {
  sp <- make_spec(d, c(y1, y2), s, controls = starts_with("z"),
                  contemporaneous = w)
  expect_equal(sp@outcome, c("y1", "y2"))
  expect_equal(sp@shock, "s")
  expect_equal(sp@controls, "z")
  expect_equal(sp@contemporaneous, "w")
  expect_identical(lag_vector(sp@lags), lag_vector(2L))
  expect_identical(sp@horizons, 4L)
  expect_s3_class(sp@data, "data.frame")
  expect_true(S7::S7_inherits(sp@estimator, lp_ols))
})

test_that("level is sorted and duplicates are dropped", {
  sp <- make_spec(d, y1, s, level = c(0.9, 0.68, 0.9))
  expect_equal(sp@level, c(0.68, 0.9))
})

test_that("a variable in controls and contemporaneous enters contemporaneously", {
  expect_snapshot(sp <- make_spec(d, y1, s, controls = c(z, w),
                                  contemporaneous = w))
  expect_equal(sp@controls, "z")
  expect_equal(sp@contemporaneous, "w")
})

test_that("recursive() orders the shocks and defaults to the outcomes", {
  sp <- make_spec(d, c(y1, y2, y3), identify = recursive())
  expect_equal(sp@order, c("y1", "y2", "y3"))
  expect_equal(sp@shock, c("y1", "y2", "y3"))

  sp <- make_spec(d, c(y1, y2, y3), shock = c(y3, y1),
                  identify = recursive(order = c(y1, y2, y3)))
  expect_equal(sp@shock, c("y1", "y3"))

  # Outcomes outside the ordering enter with their own lags.
  sp <- make_spec(d, c(y1, z), shock = y2,
                  identify = recursive(order = c(y1, y2)))
  expect_equal(sp@order, c("y1", "y2"))
  expect_equal(sp@outcome, c("y1", "z"))
})

test_that("default standard errors follow lag augmentation", {
  vc <- function(...) S7::S7_class(make_spec(...)@vcov)@name
  hc <- function(...) make_spec(...)@vcov@type

  expect_equal(hc(d, y1, s), "HC1")
  expect_equal(hc(d, y1, s, transform = "long_diff"), "HC1")
  expect_equal(hc(d, y1, s, lags = select_lags("AIC", max = 3)), "HC1")
  expect_equal(hc(d, c(y1, y2), identify = recursive()), "HC1")
  expect_equal(hc(d, y1, s, transform = "cumulative"), "HC1")
  expect_equal(hc(d, y1, s, identify = iv(z)), "HC1")

  expect_equal(vc(d, y1, s, lags = 0L), "lp_vcov_nw")
  expect_equal(vc(d, c(y1, y2), identify = recursive(method = "jorda")),
               "lp_vcov_nw")
  expect_equal(vc(d, y1, s, identify = iv(z), lags = 0L), "lp_vcov_nw")
  expect_equal(vc(d, y1, s, state = state(f)), "lp_vcov_nw")

  p <- panel_data()
  expect_equal(vc(p, y, s, panel = panel(id, time)), "lp_vcov_cluster")
})

test_that("vcov and options set the standard errors", {
  sp <- make_spec(d, y1, s, vcov = "NW", options = lp_options(nw_lag = 3))
  expect_identical(sp@vcov@lag, 3L)
  expect_null(make_spec(d, y1, s, vcov = "NW")@vcov@lag)
  expect_equal(make_spec(d, y1, s, vcov = "HC0")@vcov@type, "HC0")
  expect_true(S7::S7_inherits(make_spec(d, y1, s, vcov = "iid")@vcov,
                              lp_vcov_iid))

  p <- panel_data()
  p$region <- ifelse(p$id %in% c("a", "b"), "north", "south")
  sp <- make_spec(p, y, s, panel = panel(id, time))
  expect_equal(sp@vcov@type, "one")
  expect_equal(sp@vcov@cluster, "id")
  sp <- make_spec(p, y, s, panel = panel(id, time),
                  options = lp_options(cluster = region))
  expect_equal(sp@vcov@cluster, "region")
  sp <- make_spec(p, y, s, panel = panel(id, time), vcov = "twoway")
  expect_equal(sp@vcov@type, "twoway")
  sp <- make_spec(p, y, s, panel = panel(id, time), vcov = "DK")
  expect_true(S7::S7_inherits(sp@vcov, lp_vcov_dk))
})

test_that("panels are sorted by unit and time", {
  p <- panel_data()
  sp <- make_spec(p, y, s, panel = panel(id, time))
  expect_equal(sp@id, "id")
  expect_equal(sp@time, "time")
  expect_false(is.unsorted(paste(sp@data$id, sp@data$time)))
  expect_equal(sp@time_index, sp@data$time - 2000L)
  expect_equal(sp@data$y, p$y[base::order(p$id, p$time)])
})

test_that("dates are ranked across the panel", {
  p <- panel_data()
  p$date <- as.Date(paste0(p$time, "-01-01"))
  p <- p[!(p$id == "b" & p$time == 2001), ]
  sp <- make_spec(p, y, s, panel = panel(id, date))
  expect_equal(sp@time_index, sp@data$time - 2000L)
})

test_that("aggregate shocks are allowed with unit fixed effects only", {
  p <- panel_data()
  expect_no_error(make_spec(p, y, agg, panel = panel(id, time)))
  expect_snapshot(error = TRUE, {
    make_spec(p, y, agg, panel = panel(id, time, fe = "twoways"))
  })
})

test_that("state weights are evaluated, transformed and lagged", {
  sp <- make_spec(d, y1, s, state = state(f, lag = 0))
  expect_equal(sp@state_weight, d$f)

  sp <- make_spec(d, y1, s, state = state(f))
  expect_equal(sp@state_weight, c(NA, d$f[-nrow(d)]))

  sp <- make_spec(d, y1, s, state = state(z, transition = "logistic",
                                          gamma = 3, lag = 2))
  expect_equal(sp@state_weight, shift(1 / (1 + exp(-3 * d$z)), 2))

  # Expressions are evaluated in the data.
  sp <- make_spec(d, y1, s, state = state(z > 0, lag = 0))
  expect_equal(sp@state_weight, as.numeric(d$z > 0))
})

test_that("state weights in panels are lagged within each unit", {
  p <- panel_data()
  sp <- make_spec(p, y, s, panel = panel(id, time), state = state(f))
  q <- sp@data
  ref <- unlist(lapply(split(q$f, factor(q$id, levels = unique(q$id))),
                       function(x) c(NA, x[-length(x)])), use.names = FALSE)
  expect_equal(sp@state_weight, ref)

  # Expressions of the unit's own series, such as its mean deviation
  sp <- make_spec(p, y, s, panel = panel(id, time),
                  state = state(y - mean(y), transition = "logistic",
                                gamma = 1, lag = 0))
  ref <- 1 / (1 + exp(-(q$y - ave(q$y, q$id))))
  expect_equal(sp@state_weight, ref)

  # External vectors follow the rows of the data as passed.
  ext <- p$f
  sp_ext <- make_spec(p, y, s, panel = panel(id, time), state = state(ext))
  expect_equal(sp_ext@state_weight,
               make_spec(p, y, s, panel = panel(id, time),
                         state = state(f))@state_weight)
})

test_that("resolve_spec() explains invalid arguments", {
  expect_snapshot(error = TRUE, {
    make_spec(list(y1 = 1), y1, s)
    make_spec(d[0, ], y1, s)
    make_spec(d, y1, s, identify = "recursive")
    make_spec(d, y1, s, state = 1)
    make_spec(d, y1, s, panel = "panel")
    make_spec(d, y1, s, options = list())
    make_spec(d, y1, s, transform = "growth")
    make_spec(d, y1, s, shock_size = "std")
    make_spec(d, y1, s, horizons = 2.5)
    make_spec(d, y1, s, horizons = c(4, 8))
    make_spec(d, y1, s, lags = -1)
    make_spec(d, y1, s, level = 90)
    make_spec(d, y1, s, level = numeric(0))
  })
})

test_that("lags must be given", {
  expect_snapshot(error = TRUE, {
    resolve_spec(d, rlang::quo(y1), rlang::quo(s), , rlang::quo(NULL),
                 rlang::quo(NULL), 4L, NULL, NULL, NULL, "level", "unit",
                 NULL, 0.9, lp_options(), call = quote(lp()))
  })
})

test_that("resolve_spec() explains invalid columns", {
  expect_snapshot(error = TRUE, {
    make_spec(d)
    make_spec(d, y1)
    make_spec(d, gdp, s)
    make_spec(d, y1, s, controls = c(z, inflation))
    make_spec(d, y1, txt)
    make_spec(d, txt, s)
    make_spec(d, y1, s, controls = s)
    make_spec(d, y1, s, contemporaneous = s)
  })
})

test_that("resolve_spec() explains invalid combinations", {
  p <- panel_data()
  expect_snapshot(error = TRUE, {
    # Observed shocks
    make_spec(d, y1, c(s, z))

    # Instruments
    make_spec(d, y1, c(s, w), identify = iv(z))
    make_spec(d, y1, s, identify = iv(c(z, y1)))
    make_spec(d, y1, s, identify = iv(z), shock_size = "sd")
    make_spec(d, y1, s, identify = iv(NULL))

    # Recursive identification
    make_spec(d, c(y1, y2), shock = z, identify = recursive(c(y1, y2)))
    make_spec(d, c(y1, z), identify = recursive(y1, method = "jorda"))
    make_spec(d, c(y1, y2), contemporaneous = y2, identify = recursive())
    make_spec(d, c(y1, y2), controls = y1, identify = recursive())
    make_spec(d, c(y1, y2), lags = 0L, identify = recursive(method = "jorda"))

    # Panels
    make_spec(p, y, identify = recursive(), panel = panel(id, time))
    make_spec(p, y, s, lags = select_lags("AIC", max = 2),
              panel = panel(id, time))
    make_spec(p, y, s, panel = panel(id, time),
              options = lp_options(deterministic = "trend"))
  })
})

test_that("infinite values are reported with the name of the column", {
  d$inf <- replace(d$z, 7, Inf)
  expect_snapshot(error = TRUE, make_spec(d, y1, s, controls = inf))
  d$inf <- replace(d$z, 7, NaN)
  expect_no_error(make_spec(d, y1, s, controls = inf))
})

test_that("every regressor has a name of its own", {
  d$const <- d$trend <- d$z
  d$s_l1 <- d$s_l3 <- d$w
  expect_snapshot(error = TRUE, {
    make_spec(d, y1, const)
    make_spec(d, y1, s, contemporaneous = trend,
              options = lp_options(deterministic = "trend"))
    make_spec(d, y1, s, contemporaneous = s_l1)
    make_spec(d, y1, s, identify = iv(s_l1))
    make_spec(d, c(y1, const), identify = recursive())
    make_spec(d, y1, s, contemporaneous = s_l3,
              lags = select_lags("AIC", max = 3))
  })
  # The names are free where no other regressor has them.
  expect_no_error(make_spec(d, const, s))
  expect_no_error(make_spec(d, y1, trend))
  expect_no_error(make_spec(d, y1, s, controls = s_l1))
  expect_no_error(make_spec(d, y1, s, contemporaneous = s_l3))
  p <- panel_data()
  p$const <- p$s
  expect_no_error(make_spec(p, y, const, panel = panel(id, time)))
  expect_snapshot(error = TRUE, {
    make_spec(p, y, const, panel = panel(id, time, fe = "none"))
  })
})

test_that("the names of allowed columns do not change the estimates", {
  d$const <- d$y2
  # `const` enters only with lags in the regressions of Jorda (2005).
  run <- function(...) {
    tidy(lp(d, ..., lags = 2, horizons = 3,
            identify = recursive(method = "jorda")))$estimate
  }
  expect_equal(run(outcome = c(y1, const)), run(outcome = c(y1, y2)))
  observed <- function(...) {
    tidy(lp(d, outcome = y1, shock = s, ..., lags = 2, horizons = 3))$estimate
  }
  expect_equal(observed(controls = const), observed(controls = y2))
})

test_that("resolve_spec() checks the panel structure", {
  p <- panel_data()
  dup <- rbind(p, p[p$id == "c" & p$time == 2005, ])
  gap <- p[!(p$id %in% c("b", "d") & p$time == 2007), ]
  na_time <- p
  na_time$time[3] <- NA
  na_id <- p
  na_id$id[3] <- NA
  chr_time <- p
  chr_time$time <- as.character(chr_time$time)
  expect_snapshot(error = TRUE, {
    make_spec(p, y, s, panel = panel(c(id, time), time))
    make_spec(p, y, s, panel = panel(id, NULL))
    make_spec(dup, y, s, panel = panel(id, time))
    make_spec(gap, y, s, panel = panel(id, time))
    make_spec(na_time, y, s, panel = panel(id, time))
    make_spec(na_id, y, s, panel = panel(id, time))
    make_spec(chr_time, y, s, panel = panel(id, time))
  })
})

test_that("a state given as a column or an expression gives the same weights", {
  p <- panel_data()
  weights <- function(x, lag = 1) {
    make_spec(p, y, s, panel = panel(id, time),
              state = state({{ x }}, lag = lag))@state_weight
  }
  p$m <- cbind(p$f, p$s)
  sorted <- p[base::order(p$id, p$time), ]
  first <- sorted$time == min(sorted$time)
  ref <- ifelse(first, NA, c(NA, sorted$f[-nrow(sorted)]))
  expect_equal(weights(f), ref)
  expect_equal(weights(f + 0), ref)
  expect_equal(weights(.data[["f"]]), ref)
  expect_equal(weights(m[, 1]), ref)
  # Expressions are evaluated within units
  expect_equal(weights(f / max(f), lag = 0),
               sorted$f / ave(sorted$f, sorted$id, FUN = max))
})

test_that("resolve_spec() checks the state variable", {
  expect_snapshot(error = TRUE, {
    make_spec(d, y1, s, state = state(z))
    make_spec(d, y1, s, state = state(1:3))
    make_spec(d, y1, s, state = state(txt, transition = "logistic", gamma = 1))
    make_spec(d, y1, s, state = state(unknown))
  })
})

test_that("resolve_spec() checks the standard errors", {
  p <- panel_data()
  expect_snapshot(error = TRUE, {
    make_spec(d, y1, s, vcov = "cluster")
    make_spec(d, y1, s, vcov = "HAC")
    make_spec(d, y1, s, vcov = c("HC0", "HC1"))
    make_spec(d, y1, s, options = lp_options(cluster = z))
    make_spec(p, y, s, panel = panel(id, time), vcov = "HC1",
              options = lp_options(cluster = id))
  })
})

test_that("resolve_spec() checks the sample size", {
  expect_snapshot(error = TRUE, {
    make_spec(d[1:12, ], c(y1, y2), s, lags = 2L, horizons = 4L,
              controls = c(z, w))
  })
  expect_no_error(make_spec(d[1:20, ], c(y1, y2), s, lags = 2L,
                            horizons = 4L, controls = c(z, w)))
})

test_that("plain column names select the same columns as tidyselect", {
  d <- data.frame(y = 1, x = 2, z = 3)
  by_tidyselect <- function(quo) {
    names(tidyselect::eval_select(quo, d, allow_rename = FALSE))
  }
  x <- "z"   # a variable of the caller never replaces a column
  for (quo in list(rlang::quo(x), rlang::quo(c(z, y)), rlang::quo(c(y, y)))) {
    expect_identical(plain_columns(quo, names(d)), by_tidyselect(quo))
  }
  # Everything else is left to tidyselect
  for (quo in list(rlang::quo(y:z), rlang::quo(-y), rlang::quo("y"),
                   rlang::quo(c(new = y)), rlang::quo(starts_with("y")),
                   rlang::quo(c(y, unknown)))) {
    expect_null(plain_columns(quo, names(d)))
  }
})

test_that("check_choice() agrees with rlang::arg_match()", {
  choices <- c("one", "two")
  f <- function(x = c("one", "two")) check_choice(x, choices)
  g <- function(x = c("one", "two")) rlang::arg_match(x, choices)
  expect_identical(f(), g())
  for (x in list("two", c("two", "one"))) expect_identical(f(x), g(x))
  for (x in list("three", c("one", "three"), 1, NA_character_)) {
    expect_identical(
      conditionMessage(expect_error(f(x))),
      conditionMessage(expect_error(g(x)))
    )
  }
})

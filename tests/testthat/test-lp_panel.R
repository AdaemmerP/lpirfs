# Panel local projections against lm() with dummies and fixest::feols(). The
# reference regressions build leads and lags by matching the time variable,
# independently of the row shifts in the package.

# sim_panel, unbalanced: units 1-5 start in 1966, units 16-20 end in 2015,
# some values are missing in the middle of a series, rows are shuffled. g
# groups the units into four clusters.
unbalanced_panel <- function() {
  d <- sim_panel
  d <- d[!(d$id <= 5 & d$year < 1966) & !(d$id >= 16 & d$year > 2015), ]
  d$y[d$id == 3 & d$year == 1990] <- NA
  d$x[d$id == 7 & d$year == 2000] <- NA
  d$w[d$id == 11 & d$year == 1980] <- NA
  d$g <- (d$id - 1) %/% 5
  set.seed(1)
  d <- d[sample(nrow(d)), ]
  rownames(d) <- NULL
  d
}

# Value of v in period year + k of the same unit.
at <- function(d, v, k) {
  d[[v]][match(paste(d$id, d$year + k), paste(d$id, d$year))]
}

# Outcome Y at horizon h and lags v_l1, ..., v_lp of the variables `lagged`;
# with long differences the lags of y are first differences.
ref_data <- function(d, h, p, lagged, transform = "level") {
  d$Y <- switch(transform,
    level      = at(d, "y", h),
    long_diff  = at(d, "y", h) - at(d, "y", -1),
    cumulative = Reduce(`+`, lapply(0:h, function(j) at(d, "y", j)))
  )
  for (v in lagged) for (l in seq_len(p)) {
    d[[paste0(v, "_l", l)]] <- if (transform == "long_diff" && v == "y") {
      at(d, v, -l) - at(d, v, -l - 1)
    } else {
      at(d, v, -l)
    }
  }
  d
}

lag_names <- function(vars, p) {
  if (p == 0) return(character(0))
  paste0(rep(vars, each = p), "_l", seq_len(p))
}

ref_formula <- function(rhs, fe, endo = NULL, instr = NULL) {
  fe_part <- switch(fe, individual = "id", time = "year",
                    twoways = "id + year", none = NULL)
  rhs <- if (length(rhs) == 0) "1" else paste(rhs, collapse = " + ")
  parts <- c(paste("Y ~", rhs), fe_part,
             if (!is.null(endo)) paste(endo, "~", paste(instr, collapse = " + ")))
  stats::as.formula(paste(parts, collapse = " | "))
}

ssc_off <- fixest::ssc(adj = FALSE, cluster.adj = FALSE)

# Compare the responses of a fit with feols() at each horizon. `vcov` is a
# function of h that returns the vcov argument of feols().
expect_feols <- function(fit, d, p, lagged, fe = "individual",
                         vcov = function(h) ~id, ssc = fixest::ssc(),
                         extra = character(0), transform = "level",
                         shock = "x", instr = NULL, subset = NULL) {
  irf <- tidy(fit)
  for (h in unique(irf$h)) {
    rd  <- ref_data(d, h, p, lagged, transform)
    if (!is.null(subset)) rd <- rd[subset, ]
    rhs <- c(if (is.null(instr)) shock, extra, lag_names(lagged, p))
    f <- fixest::feols(ref_formula(rhs, fe, if (!is.null(instr)) shock, instr),
                       rd, panel.id = ~ id + year, vcov = vcov(h), ssc = ssc,
                       notes = FALSE)
    nm  <- if (is.null(instr)) shock else paste0("fit_", shock)
    row <- irf[irf$h == h, ]
    expect_equal(row$estimate, unname(stats::coef(f)[nm]), tolerance = 1e-8)
    expect_equal(row$std.error, unname(fixest::se(f)[nm]), tolerance = 1e-8)
    expect_equal(nobs(fit)[[h + 1]], stats::nobs(f))
  }
}


# Fixed effects ------------------------------------------------------------------

test_that("demeaning equals the residuals of a regression on dummies", {
  d <- unbalanced_panel()
  d <- d[stats::complete.cases(d), ]
  M <- as.matrix(d[c("y", "x", "w")])
  for (fe in c("individual", "time", "twoways")) {
    f <- fe_vectors(fe, d$id, d$year)
    D <- stats::model.matrix(~ ., data.frame(lapply(f, factor)))
    expect_equal(unname(demean_columns(M, as.data.frame(f))),
                 unname(stats::lm.fit(D, M)$residuals), tolerance = 1e-9,
                 ignore_attr = TRUE)
    expect_equal(fe_count(f), qr(D)$rank)
  }
})

test_that("fixed effects count each connected set of units and periods", {
  # Units 1-3 in periods 1-10, units 4-6 in periods 11-20: two components
  d <- data.frame(id = rep(1:6, each = 10),
                  year = c(rep(1:10, 3), rep(11:20, 3)))
  f <- fe_vectors("twoways", d$id, d$year)
  D <- stats::model.matrix(~ factor(id) + factor(year), d)
  expect_equal(fe_components(d$id, d$year), 2)
  expect_equal(fe_count(f), qr(D)$rank)
})


# Estimates and standard errors against fixest ------------------------------------

test_that("rows alone in their fixed-effect group are dropped as in feols()", {
  # Unit 21 has three periods: with two lags, one complete row at h = 0,
  # alone in its unit; period 2016 has only unit 21.
  d <- unbalanced_panel()
  extra <- data.frame(id = 21L, year = 2014:2016, y = c(0.1, -0.4, 0.3),
                      x = c(-0.2, 0.5, 1.1), z = 0, w = 0, a = 0, g = 4)
  d <- rbind(d, extra)
  for (fe in c("individual", "time", "twoways")) {
    fit <- lp(d, outcome = y, shock = x, lags = 2, horizons = 2,
              panel = panel(id, year, fe = fe))
    expect_feols(fit, d, 2, c("y", "x"), fe = fe)
  }
})

test_that("lp() matches feols() for each kind of fixed effects", {
  d <- unbalanced_panel()
  for (fe in c("individual", "time", "twoways", "none")) {
    fit <- lp(d, outcome = y, shock = x, lags = 2, horizons = 4,
              panel = panel(id, year, fe = fe))
    expect_feols(fit, d, 2, c("y", "x"), fe = fe)
  }
})

test_that("lp() matches feols() for every variance estimator", {
  d <- unbalanced_panel()
  run <- function(vcov, fe, options = lp_options()) {
    lp(d, outcome = y, shock = x, lags = 2, horizons = 3,
       panel = panel(id, year, fe = fe), vcov = vcov, options = options)
  }
  for (fe in c("individual", "twoways")) {
    expect_feols(run("HC1", fe), d, 2, c("y", "x"), fe,
                 vcov = function(h) "hetero")
    expect_feols(run("HC0", fe), d, 2, c("y", "x"), fe,
                 vcov = function(h) "hetero", ssc = ssc_off)
    expect_feols(run("iid", fe), d, 2, c("y", "x"), fe,
                 vcov = function(h) "iid")
    expect_feols(run("twoway", fe), d, 2, c("y", "x"), fe,
                 vcov = function(h) ~ id + year)
    expect_feols(run("cluster", fe, lp_options(cluster = g)), d, 2,
                 c("y", "x"), fe, vcov = function(h) ~g)
    expect_feols(run("DK", fe), d, 2, c("y", "x"), fe,
                 vcov = function(h) fixest::DK(h), ssc = ssc_off)
    expect_feols(run("NW", fe), d, 2, c("y", "x"), fe,
                 vcov = function(h) fixest::NW(h), ssc = ssc_off)
    expect_feols(run("DK", fe, lp_options(nw_lag = 3)), d, 2, c("y", "x"), fe,
                 vcov = function(h) fixest::DK(3), ssc = ssc_off)
  }
})

test_that("lp() matches feols() with controls and transformations", {
  d <- unbalanced_panel()
  fit <- lp(d, outcome = y, shock = x, lags = 2, contemporaneous = w,
            horizons = 3, panel = panel(id, year, fe = "twoways"),
            transform = "long_diff")
  expect_feols(fit, d, 2, c("y", "x", "w"), "twoways", extra = "w",
               transform = "long_diff")

  fit <- lp(d, outcome = y, shock = x, lags = 1, controls = w, horizons = 3,
            panel = panel(id, year), transform = "cumulative")
  expect_feols(fit, d, 1, c("y", "x", "w"), transform = "cumulative")

  fit <- lp(d, outcome = y, shock = x, lags = 0, horizons = 3,
            panel = panel(id, year))
  expect_feols(fit, d, 0, character(0))
})

test_that("lp() matches feols() with instruments", {
  d <- unbalanced_panel()
  fit <- lp(d, outcome = y, shock = x, lags = 2, horizons = 3,
            identify = iv(z), panel = panel(id, year, fe = "twoways"))
  expect_feols(fit, d, 2, c("y", "x", "z"), "twoways", instr = "z")

  fit <- lp(d, outcome = y, shock = x, lags = 0, horizons = 2,
            identify = iv(z), panel = panel(id, year))
  expect_feols(fit, d, 0, character(0), instr = "z")

  # First-stage F statistic of the excluded instrument
  rd <- ref_data(d, 2, 0, character(0))
  f  <- fixest::feols(Y ~ 1 | id | x ~ z, rd, notes = FALSE)
  expect_equal(glance(fit)$first_stage_F[3],
               fixest::fitstat(f, "ivf")[[1]]$stat, tolerance = 1e-8)
})

test_that("glance() reports the within R-squared", {
  d <- unbalanced_panel()
  fit <- lp(d, outcome = y, shock = x, lags = 2, horizons = 2,
            panel = panel(id, year, fe = "twoways"))
  rd <- ref_data(d, 2, 2, c("y", "x"))
  f  <- fixest::feols(Y ~ x + y_l1 + y_l2 + x_l1 + x_l2 | id + year, rd,
                      notes = FALSE)
  g  <- glance(fit)[3, ]
  expect_equal(g$r.squared, unname(fixest::r2(f, "wr2")), tolerance = 1e-8)
  expect_equal(g$adj.r.squared, unname(fixest::r2(f, "war2")), tolerance = 1e-8)
})

test_that("states in panels match feols() with interacted regressors", {
  d <- unbalanced_panel()
  fit <- lp(d, outcome = y, shock = x, lags = 1, horizons = 2,
            state = state(w, transition = "logistic", gamma = 1,
                          difference = TRUE),
            panel = panel(id, year))
  irf <- tidy(fit)
  for (h in 0:2) {
    rd <- ref_data(d, h, 1, c("y", "x"))
    F  <- 1 / (1 + exp(-at(rd, "w", -1)))
    base <- c("x", "y_l1", "x_l1")
    for (v in base) {
      rd[[paste0(v, "_lo")]] <- rd[[v]] * (1 - F)
      rd[[paste0(v, "_hi")]] <- rd[[v]] * F
    }
    f <- fixest::feols(ref_formula(c(paste0(base, "_lo"), paste0(base, "_hi")),
                                   "individual"),
                       rd, vcov = ~id, notes = FALSE)
    V <- stats::vcov(f)[c("x_lo", "x_hi"), c("x_lo", "x_hi")]
    row <- irf[irf$h == h, ]
    expect_equal(row$estimate,
                 c(stats::coef(f)[["x_lo"]], stats::coef(f)[["x_hi"]],
                   stats::coef(f)[["x_hi"]] - stats::coef(f)[["x_lo"]]),
                 tolerance = 1e-8)
    expect_equal(row$std.error,
                 sqrt(c(V[1, 1], V[2, 2], V[1, 1] + V[2, 2] - 2 * V[1, 2])),
                 tolerance = 1e-8)
  }
})

test_that("a fixed sample uses the same observations at every horizon", {
  d <- unbalanced_panel()
  fit <- lp(d, outcome = y, shock = x, lags = 2, horizons = 3,
            panel = panel(id, year),
            options = lp_options(sample = "fixed"))
  ok <- Reduce(`&`, lapply(0:3, function(h) {
    stats::complete.cases(ref_data(d, h, 2, c("y", "x"))[
      c("Y", "x", lag_names(c("y", "x"), 2))])
  }))
  expect_equal(unname(nobs(fit)), rep(sum(ok), 4))
  expect_feols(fit, d, 2, c("y", "x"), subset = ok)
})


# Properties -------------------------------------------------------------------

test_that("results do not depend on the order of rows or the data class", {
  d <- unbalanced_panel()
  sorted <- d[base::order(d$id, d$year), ]
  args <- list(outcome = quote(y), shock = quote(x), lags = 2, horizons = 3,
               panel = panel(id, year, fe = "twoways"))
  fit_a <- do.call(lp, c(list(d), args))
  fit_b <- do.call(lp, c(list(sorted), args))
  expect_equal(tidy(fit_a), tidy(fit_b), tolerance = 1e-12)
  skip_if_not_installed("tibble")
  fit_c <- do.call(lp, c(list(tibble::as_tibble(d)), args))
  expect_equal(tidy(fit_a), tidy(fit_c), tolerance = 1e-12)
})

test_that("a shock of one standard deviation scales the response", {
  unit <- lp(sim_panel, outcome = y, shock = x, lags = 1, horizons = 2,
             panel = panel(id, year))
  sd1 <- lp(sim_panel, outcome = y, shock = x, lags = 1, horizons = 2,
            panel = panel(id, year), shock_size = "sd")
  expect_equal(tidy(sd1)$estimate, tidy(unit)$estimate * sd(sim_panel$x))
  expect_equal(tidy(sd1)$std.error, tidy(unit)$std.error * sd(sim_panel$x))
})

test_that("influence functions are stored at the level of the estimator", {
  dk <- lp(sim_panel, outcome = y, shock = x, lags = 1, horizons = 2,
           panel = panel(id, year), vcov = "DK",
           options = lp_options(nw_lag = 0))
  infl <- dk@influence$h2[[1]]
  expect_equal(infl$level, "period")
  expect_equal(nrow(infl$psi), length(unique(sim_panel$year)) - 3)
  expect_equal(sqrt(sum(infl$psi^2)), tidy(dk)$std.error[3])

  cl <- lp(sim_panel, outcome = y, shock = x, lags = 1, horizons = 2,
           panel = panel(id, year))
  expect_equal(cl@influence$h0[[1]]$level, "cluster")
  expect_equal(nrow(cl@influence$h0[[1]]$psi), 20)

  hc <- lp(sim_panel, outcome = y, shock = x, lags = 1, horizons = 0,
           panel = panel(id, year), vcov = "HC0")
  infl <- hc@influence$h0[[1]]
  expect_equal(infl$level, "observation")
  expect_equal(sqrt(sum(infl$psi^2)), tidy(hc)$std.error)
})

test_that("the time variable is mapped to a regular calendar", {
  idx <- function(time) panel_time_index(time, NULL)
  expect_equal(idx(c(1990L, 1995L, 2005L, 2000L)), c(1L, 2L, 4L, 3L))
  expect_equal(idx(as.Date(c("2001-03-31", "2001-06-30", "2001-12-31"))),
               c(1L, 2L, 4L))
  expect_equal(idx(as.Date(c("2001-01-31", "2001-02-28", "2001-03-31"))),
               1:3)
  expect_equal(idx(as.Date("2001-01-01") + 7 * c(0, 1, 3)), c(1L, 2L, 4L))
  expect_equal(idx(c(2001, 2001.25, 2001.75)), c(1L, 2L, 4L))
  # Date-times at midnight count as dates, others in their own steps
  for (tz in c("UTC", "Europe/Berlin")) {
    expect_equal(idx(as.POSIXct(c("1999-01-01", "2000-01-01", "2002-01-01"),
                                tz = tz)), c(1L, 2L, 4L))
    expect_equal(idx(as.POSIXct(c("2001-01-31", "2001-02-28", "2001-04-30"),
                                tz = tz)), c(1L, 2L, 4L))
  }
  expect_equal(idx(as.POSIXct("2001-01-01 06:00", tz = "UTC") +
                     3600 * c(0, 1, 3)), c(1L, 2L, 4L))
})

test_that("lp() explains problems with panel data", {
  d <- sim_panel
  d$fixed <- d$id / 10
  no_1990 <- sim_panel[sim_panel$year != 1990, ]
  dates <- sim_panel
  dates$date <- as.Date(paste0(dates$year, "-01-01"))
  dates <- dates[dates$year != 1990, ]
  odd <- sim_panel
  odd$t <- sim_panel$year + ifelse(sim_panel$year %% 2 == 0, 0.3, 0)
  expect_snapshot(error = TRUE, {
    # A shock that is constant within units
    lp(d, outcome = y, shock = fixed, lags = 1, panel = panel(id, year))
    # A period missing in every unit
    lp(no_1990, outcome = y, shock = x, lags = 1, panel = panel(id, year))
    lp(dates, outcome = y, shock = x, lags = 1, panel = panel(id, date))
    # No regular frequency
    lp(odd, outcome = y, shock = x, lags = 1, panel = panel(id, t))
    # Too few observations for the fixed effects
    lp(sim_panel[sim_panel$year <= 1964, ], outcome = y, shock = x, lags = 2,
       horizons = 1, panel = panel(id, year))
  })
})

test_that("lp() names the package whose panel() masks lpirfs::panel()", {
  panel <- fixest::panel
  expect_snapshot(error = TRUE, {
    lp(sim_panel, outcome = y, shock = x, lags = 1, panel = panel(id, year))
  })
  fit <- lp(sim_panel, outcome = y, shock = x, lags = 1, horizons = 2,
            panel = lpirfs::panel(id, year))
  expect_true(S7::S7_inherits(fit, lp_result))
})

test_that("regressors absorbed by the fixed effects are dropped", {
  d <- sim_panel
  d$trend <- d$year - 1960
  expect_snapshot({
    fit <- lp(d, outcome = y, shock = x, lags = 1, contemporaneous = trend,
              horizons = 0, panel = panel(id, year, fe = "twoways"))
  })
  expect_false(anyNA(tidy(fit)$estimate))
})

test_that("a negative two-way clustered variance gives NA with a warning", {
  set.seed(4)
  small <- expand.grid(time = 1:12, id = 1:6)
  for (i in 1:15) small[[paste0("x", i)]] <- rnorm(72)
  small$y <- rnorm(72)
  run <- function(x, vcov) {
    lp(
      small,
      outcome = y,
      shock = dplyr::all_of(x),
      lags = 0,
      horizons = 3,
      panel = panel(id, time, fe = "none"),
      vcov = vcov
    )
  }
  found <- vapply(paste0("x", 1:15), function(x) {
    anyNA(tidy(suppressWarnings(run(x, "twoway")))$std.error)
  }, logical(1))
  expect_true(any(found))
  x <- names(found)[found][1]
  expect_snapshot(fit <- run(x, "twoway"))
  na <- is.na(tidy(fit)$std.error)
  expect_false(anyNA(tidy(fit)$estimate))
  expect_equal(is.na(tidy(fit)$conf.low), na)
  expect_silent(run(x, "cluster"))
})

test_that("print() describes the panel", {
  expect_snapshot({
    lp(sim_panel, outcome = y, shock = x, lags = 2, horizons = 8,
       panel = panel(id, year, fe = "twoways"), vcov = "DK")
  })
})


# Simulation and examples ------------------------------------------------------

test_that("the responses in sim_panel are close to the true ones", {
  # y responds to x by 0.5^h (see ?sim_panel)
  for (fe in c("individual", "twoways")) {
    fit <- lp(sim_panel, outcome = y, shock = x, lags = 2, horizons = 8,
              panel = panel(id, year, fe = fe))
    irf <- tidy(fit)
    expect_true(all(abs(irf$estimate - 0.5^irf$h) < 3 * irf$std.error))
    expect_lt(abs(irf$estimate[1] - 1), 0.1)
  }
})

test_that("the panel example runs without warnings", {
  expect_no_warning(
    lp(sim_panel, outcome = y, shock = x, lags = 2,
       panel = panel(id, year, fe = "twoways"),
       transform = "long_diff", vcov = "DK")
  )
})

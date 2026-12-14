test_that("helpers capture column selections unevaluated", {
  r <- recursive(c(GDP_gap, FF))
  expect_true(rlang::is_quosure(r@order))
  expect_identical(rlang::as_label(r@order), "c(GDP_gap, FF)")
  expect_true(rlang::quo_is_null(recursive()@order))
  expect_identical(recursive(method = "jorda")@method, "jorda")

  expect_identical(rlang::as_label(iv(c(z1, z2))@instruments), "c(z1, z2)")

  p <- panel(country, year, fe = "twoways")
  expect_identical(rlang::as_label(p@id), "country")
  expect_identical(rlang::as_label(p@time), "year")
  expect_identical(p@fe, "twoways")
  expect_identical(panel(id, year)@fe, "individual")
})

test_that("state() stores the transition and its parameters", {
  s <- state(GDP_MA - 0.8, transition = "logistic", gamma = 3)
  expect_identical(rlang::as_label(s@x), "GDP_MA - 0.8")
  expect_identical(s@gamma, 3)
  expect_identical(s@lag, 1L)
  expect_identical(s@labels, c("low", "high"))
  expect_false(s@difference)

  s <- state(rec, lag = 0, labels = c("boom", "bust"), difference = TRUE)
  expect_identical(s@transition, "none")
  expect_null(s@gamma)
  expect_identical(s@lag, 0L)
  expect_true(s@difference)
})

test_that("select_lags() and lp_options() keep whole numbers as integers", {
  sl <- select_lags("BIC", max = 8)
  expect_identical(sl@criterion, "BIC")
  expect_identical(sl@max, 8L)

  o <- lp_options()
  expect_identical(o@deterministic, "constant")
  expect_identical(o@sample, "varying")
  expect_null(o@nw_lag)
  expect_true(rlang::quo_is_null(o@cluster))
  o <- lp_options(deterministic = "trend2", sample = "fixed", nw_lag = 4,
                  cluster = region)
  expect_identical(o@nw_lag, 4L)
  expect_identical(rlang::as_label(o@cluster), "region")
})

test_that("helpers explain invalid arguments", {
  expect_snapshot(error = TRUE, {
    recursive(method = "cholesky")
    iv()
    state()
    state(x, transition = "logistic")
    state(x, transition = "logistic", gamma = -1)
    state(x, gamma = 2)
    state(x, lag = 1.5)
    state(x, labels = c("a", "a"))
    state(x, labels = c("difference", "b"))
    state(x, difference = NA)
    panel()
    panel(id)
    panel(id, year, fe = "unit")
    select_lags()
    select_lags(max = 0)
    select_lags("HQ", max = 4)
    lp_options(deterministic = "quadratic")
    lp_options(sample = "rolling")
    lp_options(nw_lag = -1)
  })
})

test_that("helpers print their settings", {
  expect_snapshot({
    recursive()
    recursive(c(GDP_gap, Infl, FF), method = "jorda")
    iv(c(z1, z2))
    state(GDP_MA - 0.8, transition = "logistic", gamma = 3, difference = TRUE)
    state(recession, labels = c("expansion", "recession"))
    panel(id, year, fe = "twoways")
    select_lags("BIC", max = 8)
    lp_options()
    lp_options(deterministic = "trend", nw_lag = 4, cluster = region)
  })
})

test_that("no export masks a function from base R or the default packages", {
  base_pkgs <- c("base", "stats", "utils", "graphics", "grDevices", "methods",
                 "datasets")
  base_names <- unlist(lapply(base_pkgs, getNamespaceExports))
  expect_identical(intersect(getNamespaceExports("lpirfs"), base_names),
                   character(0))
})

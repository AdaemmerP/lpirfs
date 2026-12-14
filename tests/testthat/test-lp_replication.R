# Published results that lp() reproduces.

test_that("lp() reproduces the linear responses of Ramey and Zubairy (2018)", {
  # Response of government spending to itself in the evaluation of Auerbach
  # and Gorodnichenko (2012) in the supplementary appendix of Ramey and
  # Zubairy (2018), sample 1948:III-2008:III, from the authors' Matlab code
  # (table 'regg', rows 2 and 3).
  published <- c(1, 1.27, 1.40, 1.46, 1.38, 1.16, 1.05, 0.90, 0.85, 0.82,
                 0.73, 0.53, 0.45, 0.30, 0.27, 0.28, 0.31, 0.35, 0.36, 0.27)
  data <- as.data.frame(ag_data[8:nrow(ag_data), ])
  fit <- lp(data, outcome = Gov, shock = Gov, controls = c(Tax, GDP),
            lags = 4, horizons = 19)
  expect_equal(round(fit@irf$estimate, 2), published)
})

test_that("lp() matches feols() for the trilemma LP-IV of Jorda, Schularick and Taylor (2020)", {
  # Panel LP-OLS and LP-IV on the peg sample of Table 4, on release R6 of the
  # JST Macrohistory Database, which lpirfs does not ship (CC BY-NC-SA 4.0).
  # The stored values come from fixest::feols() on the same rows
  # (data-raw/make_jst_reference.R).
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("dplyr")
  skip_if_not_installed("haven")
  dir <- withr::local_tempdir()
  paths <- jst_download(dir)
  skip_if(length(paths) == 1, paths)
  env <- new.env()
  env$r6_file <- paths[["r6"]]
  env$iv_file <- paths[["iv"]]
  suppressPackageStartupMessages(
    sys.source(test_path("jst_trilemma_data.R"), envir = env)
  )
  ref <- readRDS(test_path("fixtures", "jst_trilemma_reference.rds"))$fixest
  data <- list(
    full = env$jst,
    postwar = transform(env$jst,
                        d_stir_peg = ifelse(year >= 1948, d_stir_peg, NA))
  )
  for (s in names(data)) {
    for (o in c("gdp", "cpi")) {
      outcome <- c(gdp = "d_lgdp", cpi = "d_lcpi")[[o]]
      for (m in c("ols", "iv")) {
        fit <- lp(
          data[[s]],
          outcome = all_of(outcome),
          shock = d_stir_peg,
          lags = 0,
          contemporaneous = all_of(env$jst_controls(outcome)),
          horizons = 4,
          identify = if (m == "iv") iv(z),
          panel = panel(iso, year, fe = "individual"),
          transform = "cumulative",
          vcov = "cluster",
          options = lp_options(sample = "fixed")
        )
        r <- ref[ref$sample == s & ref$outcome == o & ref$method == m, ]
        expect_equal(fit@irf$estimate, r$estimate, tolerance = 1e-8)
        expect_equal(fit@irf$std.error, r$std.error, tolerance = 1e-8)
        expect_equal(unname(nobs(fit)), r$n)
      }
    }
  }
})

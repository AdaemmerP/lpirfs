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

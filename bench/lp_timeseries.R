# Run time of lp() for time series, including column selection, checks and
# the result object.
#   Rscript bench/lp_timeseries.R
#
# Targets: the example of Jorda (2005), all shocks, H = 12, below 20 ms, and
# below 50 ms with sup-t bands (nine families); the standard errors under the
# null of the significance bands add less than 1 ms; a system with T = 1000,
# K = 8, p = 12, H = 24, all shocks, below 2 s.

suppressPackageStartupMessages(pkgload::load_all(quiet = TRUE))

jorda <- bench::mark(
  controls = lp(interest_rules_var_data, outcome = c(GDP_gap, Infl, FF),
                lags = 4, horizons = 12, identify = recursive()),
  jorda    = lp(interest_rules_var_data, outcome = c(GDP_gap, Infl, FF),
                lags = 4, horizons = 12,
                identify = recursive(method = "jorda")),
  supt     = lp(interest_rules_var_data, outcome = c(GDP_gap, Infl, FF),
                lags = 4, horizons = 12, identify = recursive(),
                bands = "supt"),
  check = FALSE, min_iterations = 50
)

# Smooth local projections (Barnichon and Brownlees 2019) for the same
# example: cross-validation over the default grid of lambda (5 folds), a
# fixed lambda, and the bands of the smooth response.
smooth <- bench::mark(
  smooth_cv    = lp(interest_rules_var_data, outcome = c(GDP_gap, Infl, FF),
                    lags = 4, horizons = 12, identify = recursive(),
                    estimator = "smooth"),
  smooth_fixed = lp(interest_rules_var_data, outcome = c(GDP_gap, Infl, FF),
                    lags = 4, horizons = 12, identify = recursive(),
                    estimator = "smooth",
                    options = lp_options(smooth_lambda = 1)),
  smooth_bands = lp(interest_rules_var_data, outcome = c(GDP_gap, Infl, FF),
                    lags = 4, horizons = 12, identify = recursive(),
                    estimator = "smooth",
                    options = lp_options(smooth_bands = "smooth")),
  check = FALSE, min_iterations = 20
)

# Bias correction (Herbst and Johannsen 2024) for the same example, next to
# OLS measured in the same run, and for the large system below.
bias <- bench::mark(
  ols            = lp(interest_rules_var_data, outcome = c(GDP_gap, Infl, FF),
                      lags = 4, horizons = 12, identify = recursive()),
  bias_corrected = lp(interest_rules_var_data, outcome = c(GDP_gap, Infl, FF),
                      lags = 4, horizons = 12, identify = recursive(),
                      estimator = "bias_corrected"),
  check = FALSE, min_iterations = 50
)

# The same call without the standard errors under the null.
jorda_ir <- function() {
  lp(interest_rules_var_data, outcome = c(GDP_gap, Infl, FF), lags = 4,
     horizons = 12, identify = recursive())
}
with_null <- bench::mark(jorda_ir(), min_iterations = 300)$median
without_null <- local({
  testthat::local_mocked_bindings(significance_available = function(spec) FALSE,
                                  .package = "lpirfs")
  bench::mark(jorda_ir(), min_iterations = 300)$median
})

set.seed(1)
big <- as.data.frame(matrix(rnorm(1000 * 8), 1000, 8))
large <- bench::mark(
  controls = lp(big, outcome = everything(), lags = 12, horizons = 24,
                identify = recursive()),
  supt     = lp(big, outcome = everything(), lags = 12, horizons = 24,
                identify = recursive(), bands = "supt"),
  bias_corrected = lp(big, outcome = everything(), lags = 12, horizons = 24,
                      identify = recursive(), estimator = "bias_corrected"),
  check = FALSE, min_iterations = 3
)

print(jorda[, c("expression", "min", "median", "mem_alloc")])
print(smooth[, c("expression", "min", "median", "mem_alloc")])
print(bias[, c("expression", "min", "median", "mem_alloc")])
print(large[, c("expression", "min", "median", "mem_alloc")])
cat("Standard errors under the null:", format(with_null - without_null), "\n")
cat("Median below target: Jorda",
    all(jorda$median[1:2] < bench::as_bench_time("20ms")),
    "| sup-t", jorda$median[3] < bench::as_bench_time("50ms"),
    "| null", with_null - without_null < bench::as_bench_time("1ms"),
    "| large system", large$median[1] < bench::as_bench_time("2s"), "\n")

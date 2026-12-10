# Run time of lp() for time series, including column selection, checks and
# the result object.
#   Rscript bench/lp_timeseries.R
#
# Targets: the example of Jorda (2005), all shocks, H = 12, below 20 ms; a
# system with T = 1000, K = 8, p = 12, H = 24, all shocks, below 2 s.

suppressPackageStartupMessages(pkgload::load_all(quiet = TRUE))

jorda <- bench::mark(
  controls = lp(interest_rules_var_data, outcome = c(GDP_gap, Infl, FF),
                lags = 4, horizons = 12, identify = recursive()),
  jorda    = lp(interest_rules_var_data, outcome = c(GDP_gap, Infl, FF),
                lags = 4, horizons = 12,
                identify = recursive(method = "jorda")),
  check = FALSE, min_iterations = 50
)

set.seed(1)
big <- as.data.frame(matrix(rnorm(1000 * 8), 1000, 8))
large <- bench::mark(
  controls = lp(big, outcome = everything(), lags = 12, horizons = 24,
                identify = recursive()),
  check = FALSE, min_iterations = 3
)

print(jorda[, c("expression", "min", "median", "mem_alloc")])
print(large[, c("expression", "min", "median", "mem_alloc")])
cat("Median below target: Jorda", all(jorda$median < bench::as_bench_time("20ms")),
    "| large system", all(large$median < bench::as_bench_time("2s")), "\n")

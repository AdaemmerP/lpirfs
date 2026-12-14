# Run time of lp_lin() from lpirfs 0.2.5 for the example of Jorda (2005), the
# reference for the time-series benchmarks. lpirfs 0.2.5 starts worker
# processes, which find the package only through R_LIBS:
#   R_LIBS=~/R/lpirfs-0.2.5 Rscript bench/lp_lin_0.2.5.R

suppressPackageStartupMessages(library(lpirfs))
stopifnot(packageVersion("lpirfs") == "0.2.5")

res <- bench::mark(
  lp_lin = lp_lin(interest_rules_var_data, lags_endog_lin = 4, trend = 0,
                  shock_type = 0, confint = 1.96, hor = 12, num_cores = 1),
  check = FALSE, min_iterations = 5
)
print(res[, c("expression", "min", "median", "mem_alloc")])

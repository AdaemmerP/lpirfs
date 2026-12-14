# Run time of lp(inference = "bootstrap") with B = 1000 for the example of
# Jorda (2005): interest_rules_var_data, 4 lags, all three shocks, H = 12.
# pkgload::load_all() compiles the C++ code without optimisation, so this
# script uses the installed package:
#
#   R CMD INSTALL --preclean .
#   Rscript bench/lp_bootstrap.R

library(lpirfs)

boot <- function(threads, ...) {
  set.seed(1)
  lp(
    interest_rules_var_data,
    outcome = c(GDP_gap, Infl, FF),
    lags = 4,
    horizons = 12,
    inference = "bootstrap",
    options = lp_options(boot_reps = 1000, threads = threads),
    ...
  )
}

print(bench::mark(
  controls_1 = boot(1, identify = recursive()),
  controls_2 = boot(2, identify = recursive()),
  jorda_2 = boot(2, identify = recursive(method = "jorda")),
  bias_corrected_2 = boot(2, identify = recursive(),
                          estimator = "bias_corrected"),
  supt_2 = boot(2, identify = recursive(), bands = "supt"),
  iterations = 5,
  check = FALSE
)[c("expression", "min", "median", "mem_alloc")])

# Run times of lp(), for the comparison with lpirfs 0.2.6 in compare_0.2.6.R,
# and of the methods added in 1.0. Each case of the first part estimates the
# same model as the case of the same name there; the calls follow the
# article "Migrating to lpirfs 1.0".
#
# pkgload::load_all() and devtools::test() compile the C++ code without
# optimization and leave the object files in src/, so this script uses a
# package installed from clean sources:
#   R CMD INSTALL --preclean .
#   Rscript bench/compare_1.0.R [results.rds]

suppressPackageStartupMessages(library(lpirfs))
stopifnot(packageVersion("lpirfs") >= "0.9.0")
source("bench/bench_data.R")

rz <- ag_data[7:248, ]

res <- rbind(
  time_case("jorda", function() {
    lp(interest_rules_var_data, outcome = c(GDP_gap, Infl, FF), lags = 4,
       horizons = 12, identify = recursive(method = "jorda"), level = 0.95)
  }, 50),
  time_case("jorda_state", function() {
    lp(interest_rules_var_data, outcome = c(GDP_gap, Infl, FF), lags = 4,
       horizons = 12, identify = recursive(method = "jorda"),
       state = state(as.numeric(scale(hp_cycle(Infl, lambda = 1600))),
                     transition = "logistic", gamma = 3),
       level = 0.95)
  }, 50),
  time_case("observed_shock", function() {
    lp(rz, outcome = c(Gov, Tax, GDP), shock = Gov, controls = c(Tax, GDP),
       lags = 4, horizons = 19, vcov = "NW", level = 0.95)
  }, 50),
  time_case("iv", function() {
    lp(rz, outcome = c(Gov, Tax, GDP), shock = Gov, controls = c(Tax, GDP),
       lags = 4, horizons = 19, identify = iv(Gov_shock_mean), level = 0.95)
  }, 50),
  time_case("observed_shock_state", function() {
    lp(rz, outcome = c(Gov, Tax, GDP), shock = Gov_shock_mean,
       controls = GDP_MA, lags = lag_lengths(3, shock = 0, controls = 4),
       horizons = 19,
       state = state(GDP_MA - 0.8, transition = "logistic", gamma = 3),
       level = 0.95)
  }, 50),
  time_case("panel", function() {
    lp(sim_panel, outcome = y, shock = x, lags = 0, horizons = 7,
       panel = panel(id, year, fe = "individual"), transform = "long_diff",
       vcov = "DK", level = 0.95, options = lp_options(nw_lag = 2))
  }, 50),
  time_case("panel_state", function() {
    lp(sim_panel, outcome = y, shock = x, lags = 0, horizons = 7,
       panel = panel(id, year),
       state = state(w, transition = "logistic", gamma = 3),
       vcov = "DK", level = 0.95, options = lp_options(nw_lag = 2))
  }, 50)
)

res <- rbind(
  res,
  time_case("large_ts", function() {
    lp(big_ts, outcome = everything(), lags = 12, horizons = 24,
       identify = recursive(method = "jorda"), level = 0.95)
  }, 10)
)

# nw_lag = 2 is the bandwidth plm chooses for 40 periods, floor(40^(1/4))
large_panel <- function(N) {
  d <- sim_big_panel(N)
  function() {
    lp(d, outcome = y, shock = x, controls = w,
       lags = lag_lengths(0, controls = 2), horizons = 20,
       panel = panel(id, year, fe = "twoways"), vcov = "DK", level = 0.95,
       options = lp_options(nw_lag = 2))
  }
}
res <- rbind(
  res,
  time_case("large_panel", large_panel(1000), 10),
  time_case("large_panel_10000", large_panel(10000), 3)
)

# Methods added in 1.0, for the example of Jorda (2005) with all three
# shocks and the default recursive(); "ols" is the reference in the same run
jorda <- function(...) {
  function() {
    lp(interest_rules_var_data, outcome = c(GDP_gap, Infl, FF), lags = 4,
       horizons = 12, identify = recursive(), ...)
  }
}
res <- rbind(
  res,
  time_case("new_ols", jorda(), 50),
  time_case("new_supt", jorda(bands = "supt"), 50),
  time_case("new_bias_corrected", jorda(estimator = "bias_corrected"), 50),
  time_case("new_smooth_cv", jorda(estimator = "smooth"), 20),
  time_case("new_smooth_fixed",
            jorda(estimator = "smooth",
                  options = lp_options(smooth_lambda = 1)), 20)
)

# Bootstrap: 1,000 samples, with one thread up to all cores; the seed is set inside,
# so each call draws the same samples
boot <- function(reps, threads, data = interest_rules_var_data,
                 outcome = c("GDP_gap", "Infl", "FF"), lags = 4,
                 horizons = 12, ...) {
  function() {
    set.seed(1)
    lp(data, outcome = tidyselect::all_of(outcome), lags = lags,
       horizons = horizons, identify = recursive(), inference = "bootstrap",
       options = lp_options(boot_reps = reps, threads = threads), ...)
  }
}
for (threads in core_counts) {
  res <- rbind(res, time_case(paste0("boot_threads_", threads),
                              boot(1000, threads), 5))
}
res <- rbind(
  res,
  time_case("boot_200", boot(200, 1), 10),
  time_case("boot_5000", boot(5000, 1), 3),
  time_case("boot_bias_corrected",
            boot(1000, 1, estimator = "bias_corrected"), 5),
  time_case("boot_supt", boot(1000, 1, bands = "supt"), 5),
  # The large system takes minutes per call, so it is timed once
  time_case("boot_large_ts_1",
            boot(1000, 1, data = big_ts, outcome = names(big_ts), lags = 12,
                 horizons = 24), 1),
  time_case(paste0("boot_large_ts_", max(core_counts)),
            boot(1000, max(core_counts), data = big_ts, outcome = names(big_ts), lags = 12,
                 horizons = 24), 1)
)

res$version <- as.character(packageVersion("lpirfs"))
print(res)
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 0) saveRDS(res, args[1])

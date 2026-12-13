# Run times of the functions of lpirfs 0.2.6, for the comparison with lp() in
# compare_1.0.R. Each case estimates the same model as the case of the same
# name there; the calls follow the article "Migrating to lpirfs 1.0".
#
# lpirfs 0.2.6 starts worker processes, which find the package only through
# R_LIBS. Install it into a separate library and run from the package root:
#   R_LIBS=~/R/lpirfs-0.2.6 Rscript bench/compare_0.2.6.R [results.rds]

suppressPackageStartupMessages(library(lpirfs))
stopifnot(packageVersion("lpirfs") == "0.2.6")
source("bench/bench_data.R")
# sim_panel comes with lpirfs 1.0, so it is loaded from the source package
load("data/sim_panel.rda")

endog_data <- ag_data[7:248, c("Gov", "Tax", "GDP")]

res <- rbind(
  time_case("jorda", function() {
    lp_lin(interest_rules_var_data, lags_endog_lin = 4, trend = 0,
           shock_type = 1, confint = 1.96, hor = 12)
  }, 10),
  time_case("jorda_state", function() {
    lp_nl(interest_rules_var_data, lags_endog_lin = 4, lags_endog_nl = 4,
          trend = 0, shock_type = 1, confint = 1.96, hor = 12,
          switching = interest_rules_var_data$Infl, use_hp = TRUE,
          lambda = 1600, gamma = 3)
  }, 10),
  time_case("observed_shock", function() {
    lp_lin_iv(endog_data, lags_endog_lin = 4, shock = ag_data[7:248, "Gov"],
              trend = 0, confint = 1.96, hor = 20)
  }, 10),
  time_case("iv", function() {
    lp_lin_iv(endog_data, lags_endog_lin = 4, shock = ag_data[7:248, "Gov"],
              instrum = ag_data[7:248, "Gov_shock_mean"], use_twosls = TRUE,
              trend = 0, confint = 1.96, hor = 20)
  }, 10),
  time_case("observed_shock_state", function() {
    lp_nl_iv(endog_data, lags_endog_nl = 3,
             shock = ag_data[7:248, "Gov_shock_mean"],
             exog_data = ag_data[7:248, "GDP_MA"], lags_exog = 4, trend = 0,
             confint = 1.96, hor = 20,
             switching = ag_data$GDP_MA[7:248] - 0.8, use_hp = FALSE,
             gamma = 3)
  }, 10),
  time_case("panel", function() {
    lp_lin_panel(data_set = sim_panel, endog_data = "y", cumul_mult = TRUE,
                 shock = "x", diff_shock = FALSE, panel_model = "within",
                 panel_effect = "individual", robust_cov = "vcovSCC",
                 confint = 1.96, hor = 8)
  }, 10),
  time_case("panel_state", function() {
    lp_nl_panel(data_set = sim_panel, endog_data = "y", cumul_mult = FALSE,
                shock = "x", diff_shock = FALSE, panel_model = "within",
                panel_effect = "individual", robust_cov = "vcovSCC",
                switching = "w", use_logistic = TRUE, use_hp = FALSE,
                lag_switching = TRUE, gamma = 3, confint = 1.96, hor = 8)
  }, 10)
)

# Larger data: a system of eight variables with 12 lags, and a panel with
# 1,000 units and 40 periods with two-way fixed effects
d <- sim_big_panel(1000)
res <- rbind(
  res,
  time_case("large_ts", function() {
    lp_lin(big_ts, lags_endog_lin = 12, trend = 0, shock_type = 1,
           confint = 1.96, hor = 24)
  }, 3),
  time_case("large_panel", function() {
    lp_lin_panel(data_set = d, endog_data = "y", cumul_mult = FALSE,
                 shock = "x", diff_shock = FALSE, panel_model = "within",
                 panel_effect = "twoways", robust_cov = "vcovSCC",
                 l_exog_data = "w", lags_exog_data = 2, confint = 1.96,
                 hor = 21)
  }, 3)
)

res$version <- "0.2.6"
print(res)
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 0) saveRDS(res, args[1])

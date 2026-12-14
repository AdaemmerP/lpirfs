# Responses of lp() without the lags of the shock, for the tests of
# lag_lengths(p, shock = 0).
#
# The values come from the implementation in which an option of
# lp_options() left the shock out of the lag specification (commit 2512d7f
# of release-1.0). Run from the package root of that commit:
#
#   Rscript data-raw/make_no_shock_lags.R
#
# Writes tests/testthat/fixtures/no_shock_lags.rds: per case, the columns
# outcome, shock, state, h, estimate, std.error, sig.se and nobs of the
# responses. tests/testthat/test-lag_lengths.R repeats each call with
# lags = lag_lengths(p, shock = 0).

devtools::load_all(quiet = TRUE)

ir <- interest_rules_var_data
ag <- ag_data[-(1:6), ]
opts <- lp_options(shock_lags = FALSE)
cols <- c("outcome", "shock", "state", "h", "estimate", "std.error", "sig.se",
          "nobs")

fits <- list(
  observed = lp(ir, outcome = c(GDP_gap, Infl), shock = FF, lags = 4,
                horizons = 8, options = opts),
  observed_controls = lp(ir, outcome = GDP_gap, shock = FF, lags = 2,
                         controls = Infl, horizons = 8,
                         transform = "cumulative", options = opts),
  observed_contemporaneous = lp(ir, outcome = FF, shock = GDP_gap, lags = 3,
                                contemporaneous = Infl, horizons = 6,
                                options = opts),
  observed_state = lp(ag, outcome = GDP, shock = Gov_shock_mean, lags = 4,
                      controls = GDP_MA, horizons = 8,
                      state = state(GDP_MA - 0.8, transition = "logistic",
                                    gamma = 3, difference = TRUE),
                      options = opts),
  iv = lp(ag, outcome = c(GDP, Tax), shock = Gov,
          identify = iv(Gov_shock_mean), lags = 4, horizons = 8,
          options = opts),
  iv_state = lp(ag, outcome = GDP, shock = Gov, identify = iv(Gov_shock_mean),
                lags = 2, horizons = 6,
                state = state(as.numeric(GDP_MA > 0.8)), options = opts),
  panel = lp(sim_panel, outcome = y, shock = x, lags = 2, controls = w,
             horizons = 4, panel = panel(id, year), options = opts),
  panel_iv = lp(sim_panel, outcome = y, shock = x, identify = iv(z), lags = 2,
                horizons = 4, panel = panel(id, year, fe = "twoways"),
                options = opts)
)

out <- lapply(fits, function(fit) fit@irf[cols])
saveRDS(out, "tests/testthat/fixtures/no_shock_lags.rds", version = 3)

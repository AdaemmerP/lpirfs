# Replication of Cameron, Gelbach and Miller (2008, Review of Economics and
# Statistics 90(3), 414-427), Table 2 (p. 419), rows 3 ("Cluster-robust")
# and 13 ("Wild cluster bootstrap-t"), with lp().
#
# Design (Section III.A, eq. 7): G groups of N_G = 30 observations,
#   y_ig = beta0 + beta1 x_ig + u_ig,  x_ig = z_g + z_ig,  u_ig = e_g + e_ig,
# with z_g, z_ig, e_g, e_ig independent N(0, 1), beta0 = 0, beta1 = 1.
# Two-sided tests of H0: beta1 = 1 at 5%, R = 1000 Monte Carlo replications,
# B = 399 bootstrap replications with Rademacher weights.
#
# In lp(), each group is a panel unit with 30 "periods", horizon 0, no lags
# and no fixed effects, so the regression is y on a constant and x with
# standard errors clustered by group. Row 3: H0 is rejected if 1 lies
# outside the 95% analytic band, estimate +- 1.96 se. Row 13: if 1 lies
# outside the 95% wild cluster bootstrap band, which inverts the
# equal-tailed test of Appendix B (reject if w < w*[0.025] or
# w > w*[0.975]). With G = 5, lp() uses all 32 sign vectors instead of 399
# random draws.
#
# Run from the package root (about 10 minutes):
#
#   Rscript data-raw/sim_wild_cgm.R
#
# Writes tests/testthat/fixtures/wild_cgm.rds.

devtools::load_all(quiet = TRUE)

published <- data.frame(
  G = c(5, 10, 15, 20, 25, 30),
  row3 = c(0.195, 0.132, 0.096, 0.093, 0.095, 0.069),
  row13 = c(0.054, 0.062, 0.056, 0.045, 0.060, 0.045)
)

cgm_data <- function(G, NG = 30) {
  g <- rep(seq_len(G), each = NG)
  zg <- stats::rnorm(G)
  eg <- stats::rnorm(G)
  x <- zg[g] + stats::rnorm(G * NG)
  u <- eg[g] + stats::rnorm(G * NG)
  data.frame(g = g, i = rep(seq_len(NG), G), x = x, y = x + u)
}

cgm_rep <- function(G, B = 399) {
  d <- cgm_data(G)
  fit <- lp(
    d,
    outcome = y,
    shock = x,
    lags = 0,
    horizons = 0,
    panel = panel(g, i, fe = "none"),
    level = 0.95,
    inference = "bootstrap",
    options = lp_options(boot_reps = B)
  )
  boot <- tidy(fit)
  se <- fit$irf$std.error
  est <- fit$irf$estimate
  c(row3 = abs(est - 1) / se > stats::qnorm(0.975),
    row13 = 1 < boot$conf.low | 1 > boot$conf.high)
}

R <- 1000
set.seed(20081)
reject <- lapply(published$G, function(G) {
  r <- t(vapply(seq_len(R), function(i) cgm_rep(G), logical(2)))
  message("G = ", G, ": ", paste(round(colMeans(r), 3), collapse = " "))
  r
})
names(reject) <- published$G
rates <- data.frame(
  G = published$G,
  row3 = vapply(reject, function(r) mean(r[, "row3"]), numeric(1)),
  row13 = vapply(reject, function(r) mean(r[, "row13"]), numeric(1))
)
saveRDS(list(published = published, lpirfs = rates, reject = reject,
             R = R, B = 399, seed = 20081),
        "tests/testthat/fixtures/wild_cgm.rds")

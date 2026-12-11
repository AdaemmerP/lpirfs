# Simulation of smooth local projections in DGP (A) of Barnichon and
# Brownlees (2019, Section III, pp. 526-528): a trivariate MA(20) whose
# response of GDP growth to the rate shock is smooth (see
# tests/testthat/helper-smooth-dgp.R). As in the paper: the response of GDP
# growth to the federal funds rate with the rate ordered last, 4 lags,
# horizons 1 to 20, penalty order r = 2, 5-fold cross-validation, 90% bands,
# Newey-West with 20 lags for the ordinary local projection; 1000
# replications for T = 100 and T = 200.
#
# Reported per T, like their Tables 1 and 2:
# * the mean squared error summed over horizons 1 to 20 of the ordinary and
#   the smooth local projection, and the reduction in percent;
# * at horizons 2, 4, ..., 18, the mean length and the coverage of the 90%
#   bands of the ordinary local projection and of `smooth_bands = "smooth"`
#   (the same lambda as the estimate; the paper uses a tenth of it).
#
# The MA(20) is not a VAR of finite order, so the local projection with 4
# lags has a bias that does not shrink with T. Coverage is therefore
# reported against the true response and against the limit of the ordinary
# local projection, taken from one sample of 10^6 periods.
#
# Run from the package root (about 5 minutes):
#
#   Rscript data-raw/sim_smooth_lp.R

suppressPackageStartupMessages(pkgload::load_all(quiet = TRUE))
source("tests/testthat/helper-smooth-dgp.R")

H <- 20
reps <- 1000
sizes <- c(100, 200)
dgp <- smooth_dgp(H)

fit_lp <- function(data, estimator) {
  lp(
    data,
    outcome = c(yg, pi, ir),
    shock = ir,
    lags = 4,
    horizons = H,
    identify = recursive(),
    vcov = "NW",
    level = 0.9,
    estimator = estimator,
    options = if (estimator == "smooth") {
      lp_options(nw_lag = H, smooth_order = 2, smooth_bands = "smooth")
    } else {
      lp_options(nw_lag = H)
    }
  )
}
gdp <- function(fit) {
  td <- tidy(fit)
  td[td$outcome == "yg" & td$h >= 1, ]
}

set.seed(20261211)
limit <- gdp(fit_lp(dgp$sim(1e6), "ols"))$estimate
truth <- dgp$true[-1]

results <- lapply(sizes, function(n) {
  draws <- replicate(reps, simplify = FALSE, {
    x <- dgp$sim(n)
    list(ols = gdp(fit_lp(x, "ols")),
         smooth = suppressWarnings(gdp(fit_lp(x, "smooth"))))
  })
  summarise <- function(est) {
    td <- lapply(draws, `[[`, est)
    estimate <- sapply(td, `[[`, "estimate")
    low <- sapply(td, `[[`, "conf.low")
    high <- sapply(td, `[[`, "conf.high")
    list(
      mse = mean(colSums((estimate - truth)^2)),
      length = rowMeans(high - low),
      cover_true = rowMeans(low <= truth & truth <= high),
      cover_limit = rowMeans(low <= limit & limit <= high)
    )
  }
  list(n = n, ols = summarise("ols"), smooth = summarise("smooth"))
})

show <- c(2, 4, 6, 8, 10, 12, 14, 16, 18)
for (r in results) {
  cat(sprintf(
    "\nT = %d: MSE ordinary %.3f, smooth %.3f, reduction %.1f%%\n",
    r$n, r$ols$mse, r$smooth$mse, 100 * (1 - r$smooth$mse / r$ols$mse)
  ))
  tab <- rbind(
    "ordinary length"         = r$ols$length[show],
    "ordinary coverage, true" = r$ols$cover_true[show],
    "ordinary coverage, limit" = r$ols$cover_limit[show],
    "smooth length"           = r$smooth$length[show],
    "smooth coverage, true"   = r$smooth$cover_true[show],
    "smooth coverage, limit"  = r$smooth$cover_limit[show]
  )
  colnames(tab) <- paste0("h", show)
  print(round(tab, 3))
}
cat("\nLargest distance between the limit of the ordinary local projection",
    "and the true response:", round(max(abs(limit - truth)), 3), "\n")

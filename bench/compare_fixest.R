# Run times of lp() and fixest::feols() for the same panel local projection:
# outcome y[t + h], h = 0, ..., 20, on the shock x and two lags of w, with
# unit and time fixed effects and Driscoll-Kraay standard errors with
# bandwidth 2. feols() estimates all horizons in one call (multiple
# estimation) or one horizon per call. Both use one and two fixest threads.
#   R CMD INSTALL --preclean .
#   Rscript bench/compare_fixest.R [results.rds]

# fixest is not attached: its panel() would mask lpirfs::panel()
suppressPackageStartupMessages(library(lpirfs))
source("bench/bench_data.R")

lp_panel <- function(d) {
  function() {
    lp(d, outcome = y, shock = x, controls = w,
       lags = lag_lengths(0, controls = 2), horizons = 20,
       panel = panel(id, year, fe = "twoways"), vcov = "DK", level = 0.95,
       options = lp_options(nw_lag = 2))
  }
}
feols_all <- function(d) {
  function() {
    fixest::feols(f(y, 0:20) ~ x + l(w, 1:2) | id + year, d,
                  panel.id = ~ id + year, vcov = fixest::DK(2))
  }
}
feols_each <- function(d) {
  function() {
    lapply(0:20, function(h) {
      fixest::feols(f(y, h) ~ x + l(w, 1:2) | id + year, d,
                    panel.id = ~ id + year, vcov = fixest::DK(2))
    })
  }
}

# The same estimates
d <- sim_big_panel(1000)
ours <- tidy(lp_panel(d)())
theirs <- sapply(feols_all(d)(), function(m) coef(m)[["x"]])
stopifnot(isTRUE(all.equal(unname(theirs), ours$estimate, tolerance = 1e-8)))

res <- NULL
for (N in c(1000, 10000)) {
  d <- sim_big_panel(N)
  for (nt in 1:2) {
    fixest::setFixest_nthreads(nt)
    it <- if (N == 1000) 10 else 3
    res <- rbind(
      res,
      cbind(time_case(paste("lp", N, nt), lp_panel(d), it),
            N = N, threads = nt),
      cbind(time_case(paste("feols_all", N, nt), feols_all(d), it),
            N = N, threads = nt),
      cbind(time_case(paste("feols_each", N, nt), feols_each(d), it),
            N = N, threads = nt)
    )
  }
}
res$fixest <- as.character(packageVersion("fixest"))
print(res)
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 0) saveRDS(res, args[1])

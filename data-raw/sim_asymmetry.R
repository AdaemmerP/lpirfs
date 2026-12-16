# Monte Carlo of the unconditional responses of asymmetry(): DGP 1 of
# Goncalves, Herrera, Kilian and Pesavento (2021, Journal of Econometrics
# 225(1), 107-130, Section 6.1, eq. 18),
#
#   x_t = e1_t,
#   y_t = 0.5 y_{t-1} + 0.5 x_t + 0.3 x_{t-1} - 0.4 max(0, x_t)
#         + 0.3 max(0, x_{t-1}) + e2_t,
#
# with independent standard normal e1, e2, one lag (the lag order of the
# DGP), shocks of +1 and -1 and T = 120, 240, 480. The true response is
# Theta_h delta + Gamma_h A(delta), A(delta) = E max(x + delta, 0) -
# E max(x, 0). Bias, standard deviation of the estimates, mean standard
# error and coverage of the 90% pointwise bands, for the default
# heteroskedasticity-robust standard errors (HC1) and for Newey-West with
# bandwidth h.
#
# Run from the package root:
#
#   Rscript data-raw/sim_asymmetry.R [replications]
#
# Writes tests/testthat/fixtures/asym_sim.rds, a data frame with one row per
# T, standard error, response (positive, negative, sum) and horizon.

suppressMessages(pkgload::load_all(".", quiet = TRUE))
args <- commandArgs(trailingOnly = TRUE)
reps <- if (length(args) > 0) as.integer(args[1]) else 5000L
H <- 12
sizes <- c(120, 240, 480)
cores <- max(1L, min(6L, parallel::detectCores() - 1L))

pos <- function(x) pmax(x, 0)

simulate <- function(n, burn = 200) {
  N <- n + burn
  x <- stats::rnorm(N)
  e <- stats::rnorm(N)
  y <- numeric(N)
  for (t in 2:N) {
    y[t] <- 0.5 * y[t - 1] + 0.5 * x[t] + 0.3 * x[t - 1] - 0.4 * pos(x[t]) +
      0.3 * pos(x[t - 1]) + e[t]
  }
  data.frame(x = x, y = y)[-seq_len(burn), ]
}

Theta <- Gamma <- numeric(H + 1)
Theta[1:2] <- c(0.5, 0.55)
Gamma[1:2] <- c(-0.4, 0.1)
for (h in 3:(H + 1)) {
  Theta[h] <- 0.5 * Theta[h - 1]
  Gamma[h] <- 0.5 * Gamma[h - 1]
}
A <- function(d) d * stats::pnorm(d) + stats::dnorm(d) - stats::dnorm(0)
truth <- list(
  positive = Theta + Gamma * A(1),
  negative = -Theta + Gamma * A(-1),
  sum      = Gamma * (A(1) + A(-1))
)

one <- function(n) {
  d <- simulate(n)
  out <- NULL
  for (vc in c("HC1", "NW")) {
    # The check of serial correlation is a 5% test; it warns in about one
    # in twenty i.i.d. samples.
    fit <- suppressWarnings(lp(d, outcome = y, shock = x, lags = 1,
                               horizons = H, vcov = vc, level = 0.9,
                               asymmetry = asymmetry(difference = TRUE)))
    r <- tidy(fit)
    r$vcov <- vc
    out <- rbind(out, r[c("vcov", "asymmetry", "h", "estimate", "std.error",
                          "conf.low", "conf.high")])
  }
  out
}

RNGkind("L'Ecuyer-CMRG")
set.seed(20261216)
res <- NULL
for (n in sizes) {
  draws <- parallel::mclapply(seq_len(reps), function(i) one(n),
                              mc.cores = cores, mc.set.seed = TRUE)
  all <- do.call(rbind, draws)
  all$truth <- unlist(Map(function(a, h) truth[[a]][h + 1], all$asymmetry,
                          all$h))
  all$cover <- all$conf.low <= all$truth & all$truth <= all$conf.high
  key <- list(vcov = all$vcov, response = all$asymmetry, h = all$h)
  s <- stats::aggregate(
    data.frame(estimate = all$estimate, std.error = all$std.error,
               cover = all$cover, truth = all$truth),
    key, mean
  )
  s$sd <- stats::aggregate(all$estimate, key, stats::sd)$x
  s$bias <- s$estimate - s$truth
  s$T <- n
  res <- rbind(res, s[c("T", "vcov", "response", "h", "truth", "bias", "sd",
                        "std.error", "cover")])
  cat("T =", n, "done\n")
}
attr(res, "reps") <- reps
saveRDS(res, "tests/testthat/fixtures/asym_sim.rds", version = 2)
print(stats::aggregate(cover ~ T + vcov, res, mean))

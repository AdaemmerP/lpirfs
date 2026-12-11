# Monte Carlo of the AR(1) example of Herbst and Johannsen (2024, Journal of
# Econometrics 240(1), 105655, Section 3.2, eq. 5):
#
#   y_t = alpha + theta_0 eps_t + rho y_{t-1} + nu_t,  eps_t, nu_t ~ N(0, 1),
#
# with theta_0 = 1 and alpha = 0, the start y_0 drawn from the stationary
# distribution, rho in {0.9, 0.95}, T in {100, 200} observations and 5000
# replications. lp() estimates the responses of y to the observed shock eps
# at horizons 0 to 20, as in their Figures 2 (p. 6) and 3 (p. 8), which show
# 1,000,000 replications and also rho = 0.99 and T = 50.
#
# Two specifications on the same draws:
#   paper:   lags = 1 and lp_options(shock_lags = FALSE), so that the only
#            control is y_{t-1}, as in the paper (p. 5);
#   default: lags = 1 with the default controls y_{t-1} and eps_{t-1}.
# The approximate bias B_h of their eq. (3) uses the population
# autocovariances of the controls; for y_{t-1} alone it is their eq. (6).
# With eps_{t-1} added, tr(Sigma_0^{-1} Sigma_j) is rho^j as well, so both
# specifications have the same B_h; the script computes it from the moments
# of each specification and checks that.
#
# Per specification, rho, T and horizon: B_h, the mean bias of the OLS
# response and of the corrected response (eq. 11) with their Monte Carlo
# standard errors, and the ratio of their mean squared errors.
#
# Run from the package root (about 15 minutes):
#
#   Rscript data-raw/sim_bias_correction.R
#
# Writes tests/testthat/fixtures/bc_ar1.rds, which the article
# "Replications" shows.

pkgload::load_all(quiet = TRUE)

H <- 20
reps <- 5000
grid <- expand.grid(T = c(100, 200), rho = c(0.9, 0.95))
specs <- list(paper = lp_options(shock_lags = FALSE), default = lp_options())

simulate_ar1 <- function(T, rho, theta0 = 1) {
  eps <- stats::rnorm(T)
  nu <- stats::rnorm(T)
  y <- numeric(T)
  prev <- stats::rnorm(1, sd = sqrt((theta0^2 + 1) / (1 - rho^2)))
  for (t in seq_len(T)) {
    y[t] <- theta0 * eps[t] + rho * prev + nu[t]
    prev <- y[t]
  }
  data.frame(y = y, eps = eps)
}

# Approximate bias of eq. (3) from the population autocovariances
# Sigma_j = E[c_{t-j} c_t'] of the controls c_t = (y_t) or (y_t, eps_t).
approx_bias <- function(T, rho, controls, theta0 = 1) {
  g0 <- (theta0^2 + 1) / (1 - rho^2)
  sigma <- function(j) {
    yy <- rho^j * g0
    if (controls == "paper") return(matrix(yy))
    matrix(c(yy, theta0 * rho^j, if (j == 0) theta0 else 0, j == 0), 2)
  }
  a <- vapply(seq_len(H), function(j) {
    1 + sum(diag(solve(sigma(0), sigma(j))))
  }, numeric(1))
  theta <- theta0 * rho^(0:H)
  c(0, vapply(seq_len(H), function(h) {
    -sum(a[seq_len(h)] * theta[h - seq_len(h) + 1]) / (T - h)
  }, numeric(1)))
}

# Closed form of eq. (6)
approx_bias_eq6 <- function(T, rho, theta0 = 1) {
  h <- 0:H
  -theta0 / (T - h) * ((1 - rho^h) / (1 - rho) + h * rho^h)
}

set.seed(20241101)
results <- list()
for (i in seq_len(nrow(grid))) {
  T <- grid$T[i]
  rho <- grid$rho[i]
  truth <- rho^(0:H)
  est <- lapply(specs, function(o) {
    list(ols = matrix(NA_real_, reps, H + 1), bcc = matrix(NA_real_, reps, H + 1))
  })
  for (r in seq_len(reps)) {
    d <- simulate_ar1(T, rho)
    for (s in names(specs)) {
      fit <- lp(
        d,
        outcome = y,
        shock = eps,
        lags = 1,
        horizons = H,
        estimator = "bias_corrected",
        options = specs[[s]]
      )
      est[[s]]$bcc[r, ] <- fit@irf$estimate
      est[[s]]$ols[r, ] <- fit@estimator_info$ols$estimate
    }
  }
  for (s in names(specs)) {
    e_ols <- sweep(est[[s]]$ols, 2, truth)
    e_bcc <- sweep(est[[s]]$bcc, 2, truth)
    b_h <- approx_bias(T, rho, s)
    stopifnot(isTRUE(all.equal(b_h, approx_bias_eq6(T, rho), tolerance = 1e-12)))
    results[[length(results) + 1]] <- data.frame(
      spec      = s,
      rho       = rho,
      T         = T,
      h         = 0:H,
      approx    = b_h,
      bias_ols  = colMeans(e_ols),
      se_ols    = apply(e_ols, 2, stats::sd) / sqrt(reps),
      bias_bcc  = colMeans(e_bcc),
      se_bcc    = apply(e_bcc, 2, stats::sd) / sqrt(reps),
      mse_ratio = colMeans(e_bcc^2) / colMeans(e_ols^2)
    )
  }
  message(sprintf("rho = %.2f, T = %d done", rho, T))
}
out <- do.call(rbind, results)
rownames(out) <- NULL

# Acceptance: mean OLS bias within 25% of B_h plus three Monte Carlo
# errors, and a smaller absolute bias after the correction for h >= 2.
k <- out$h >= 1
out$within <- NA
out$within[k] <- abs(out$bias_ols[k] - out$approx[k]) <=
  0.25 * abs(out$approx[k]) + 3 * out$se_ols[k]
out$smaller <- NA
out$smaller[out$h >= 2] <- abs(out$bias_bcc[out$h >= 2]) <
  abs(out$bias_ols[out$h >= 2])
print(stats::aggregate(cbind(within, smaller) ~ spec + rho + T, out,
                       function(x) mean(x, na.rm = TRUE),
                       na.action = stats::na.pass))

saveRDS(list(results = out, reps = reps, seed = 20241101,
             theta0 = 1, sigma_eps = 1, sigma_nu = 1),
        "tests/testthat/fixtures/bc_ar1.rds", version = 2)

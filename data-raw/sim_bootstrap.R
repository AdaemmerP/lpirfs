# Monte Carlo of lp(inference = "bootstrap"):
#
# 1. Table I of Montiel Olea and Plagborg-Moller (2021, Econometrica 89(4),
#    1789-1823, p. 1797), column LP-LA_b: AR(1) y_t = rho y_{t-1} + u_t
#    with i.i.d. standard normal u_t and y_0 = 0 (their run_sim_ar1.m),
#    rho in {0, 0.5, 0.95, 1}, T = 240, horizons 1, 6, 12, 36 and 60,
#    nominal 90% percentile-t intervals. lp() with lags = 1 regresses on
#    y_t and y_{t-1}, the lag-augmented local projection. Their table uses
#    the wild bootstrap with heteroskedasticity-robust standard errors and
#    5000 repetitions with 2000 draws; here the i.i.d. bootstrap with the
#    default HC1, 5000 repetitions and 1000 draws. Coverage and median
#    length per rho and horizon, next to the published values; the
#    criterion is a coverage within 0.03 of the table in every cell.
#
# 2. The VAR(2) of tests/testthat/test-lp_simulation.R (three variables,
#    T = 200, recursive identification, 4 lags, horizons 0 to 8), 500
#    repetitions with 999 draws: coverage of the 90% pointwise and sup-t
#    bootstrap bands, with i.i.d. normal structural shocks and with
#    GARCH(1,1) shocks, h_t = omega + 0.3 e_{t-1}^2 + 0.65 h_{t-1} with unit
#    unconditional variance (Goncalves and Kilian 2004, Journal of
#    Econometrics 123(1), 89-120, Table 2, p. 101). The i.i.d. bootstrap
#    does not reproduce conditional heteroskedasticity; the GARCH design
#    shows how far the bands are off then.
#
# The script needs the installed package, because pkgload compiles the C++
# code without optimisation. Run from the package root (about 30 minutes
# with four processes):
#
#   R CMD INSTALL .
#   Rscript data-raw/sim_bootstrap.R
#
# Writes tests/testthat/fixtures/boot_sim.rds, which the article
# "Replications" shows.

library(lpirfs)
stopifnot(packageVersion("lpirfs") >= "0.9.0.9000")
cores <- 4

# --- Table I ----------------------------------------------------------------

rhos <- c(0, 0.5, 0.95, 1)
horzs <- c(1, 6, 12, 36, 60)
reps <- 5000
B <- 1000
published <- data.frame(
  rho = rep(rhos, each = 5),
  h = rep(horzs, 4),
  coverage = c(0.902, 0.908, 0.909, 0.903, 0.898,
               0.906, 0.895, 0.906, 0.900, 0.905,
               0.892, 0.903, 0.889, 0.885, 0.892,
               0.895, 0.875, 0.843, 0.741, 0.642),
  median_length = c(0.218, 0.219, 0.222, 0.235, 0.252,
                    0.219, 0.252, 0.255, 0.271, 0.291,
                    0.220, 0.523, 0.678, 0.728, 0.731,
                    0.219, 0.564, 0.821, 1.338, 1.434)
)

table1_rho <- function(i) {
  rho <- rhos[i]
  set.seed(20210701 + i)
  truth <- rho^horzs
  out <- list()
  for (vc in "HC1") {
    out[[vc]] <- list(lower = matrix(NA_real_, reps, length(horzs)),
                      upper = matrix(NA_real_, reps, length(horzs)))
  }
  for (r in seq_len(reps)) {
    d <- data.frame(y = as.numeric(stats::filter(stats::rnorm(240), rho,
                                                 method = "recursive")))
    for (vc in names(out)) {
      fit <- lp(
        d,
        outcome = y,
        lags = 1,
        horizons = max(horzs),
        identify = recursive(),
        vcov = vc,
        level = 0.9,
        inference = "bootstrap",
        options = lp_options(boot_reps = B)
      )
      td <- tidy(fit)
      k <- match(horzs, td$h)
      out[[vc]]$lower[r, ] <- td$conf.low[k]
      out[[vc]]$upper[r, ] <- td$conf.high[k]
    }
  }
  do.call(rbind, lapply(names(out), function(vc) {
    lo <- out[[vc]]$lower
    up <- out[[vc]]$upper
    tr <- rep(truth, each = reps)
    data.frame(vcov = vc, rho = rho, h = horzs,
               coverage = colMeans(lo <= tr & tr <= up),
               median_length = apply(up - lo, 2, stats::median))
  }))
}

# --- VAR(2) -----------------------------------------------------------------

var2_model <- function(H, garch = FALSE) {
  K <- 3
  A1 <- matrix(c(0.5, 0.1, 0.0,
                 0.2, 0.4, 0.1,
                -0.1, 0.2, 0.3), K, byrow = TRUE)
  A2 <- diag(c(0.1, 0.1, 0.2))
  B <- matrix(c(1.0,  0.0, 0,
                0.5,  1.0, 0,
                0.3, -0.4, 1), K, byrow = TRUE)
  companion <- rbind(cbind(A1, A2), cbind(diag(K), matrix(0, K, K)))
  true <- array(NA_real_, c(K, H + 1, K))
  P <- diag(2 * K)
  for (h in 0:H) {
    true[, h + 1, ] <- P[1:K, 1:K] %*% B
    P <- P %*% companion
  }
  # Structural shocks: i.i.d. N(0, 1) or GARCH(1,1) with unit variance
  shocks <- function(n) {
    z <- matrix(stats::rnorm(n * K), n, K)
    if (!garch) return(z)
    alpha <- 0.3
    beta <- 0.65
    omega <- 1 - alpha - beta
    e <- z
    h <- rep(1, K)
    for (t in seq_len(n)) {
      if (t > 1) h <- omega + alpha * e[t - 1, ]^2 + beta * h
      e[t, ] <- sqrt(h) * z[t, ]
    }
    e
  }
  sim <- function(n, burn = 100) {
    e <- shocks(n + burn) %*% t(B)
    y <- matrix(0, n + burn, K)
    for (t in 3:(n + burn)) {
      y[t, ] <- A1 %*% y[t - 1, ] + A2 %*% y[t - 2, ] + e[t, ]
    }
    stats::setNames(as.data.frame(y[-seq_len(burn), ]), c("y1", "y2", "y3"))
  }
  list(true = true, sim = sim)
}

var2_design <- function(i) {
  garch <- i == 2
  H <- 8
  model <- var2_model(H, garch)
  vars <- c("y1", "y2", "y3")
  set.seed(20261213 + i)
  pointwise <- supt <- NULL
  for (r in seq_len(500)) {
    fit <- lp(
      model$sim(200),
      outcome = c(y1, y2, y3),
      lags = 4,
      horizons = H,
      identify = recursive(),
      level = 0.9,
      bands = "supt",
      inference = "bootstrap",
      options = lp_options(boot_reps = 999)
    )
    irf <- tidy(fit)
    tr <- model$true[cbind(match(irf$outcome, vars), irf$h + 1,
                           match(irf$shock, vars))]
    inside <- irf$conf.low <= tr & tr <= irf$conf.high
    supt <- rbind(supt, tapply(inside, paste(irf$outcome, irf$shock), all))
    band <- confint_pointwise(fit)
    est <- irf$std.error > 0
    pointwise <- rbind(pointwise, (band$low <= tr & tr <= band$high)[est])
  }
  h <- irf$h[irf$std.error > 0]
  list(
    innovations = if (garch) "GARCH(1,1)" else "i.i.d. normal",
    pointwise = data.frame(h = sort(unique(h)),
                           coverage = as.vector(tapply(colMeans(pointwise), h,
                                                       mean))),
    pointwise_mean = mean(pointwise),
    supt = colMeans(supt),
    supt_mean = mean(supt)
  )
}

# Pointwise bands of a fit with sup-t bands, from the same t statistics
confint_pointwise <- function(fit) {
  fit@spec@bands <- "pointwise"
  lpirfs:::boot_limits(fit, 0.9)
}

jobs <- c(lapply(seq_along(rhos), function(i) list("table1", i)),
          lapply(1:2, function(i) list("var2", i)))
res <- parallel::mclapply(jobs, function(j) {
  if (j[[1]] == "table1") table1_rho(j[[2]]) else var2_design(j[[2]])
}, mc.cores = cores, mc.preschedule = FALSE)
failed <- vapply(res, inherits, logical(1), "try-error")
if (any(failed)) stop(res[failed][[1]])

table1 <- do.call(rbind, res[seq_along(rhos)])
table1 <- merge(table1, published, by = c("rho", "h"),
                suffixes = c("", "_published"))
table1 <- table1[base::order(table1$vcov, table1$rho, table1$h), ]
rownames(table1) <- NULL
var2 <- res[length(rhos) + 1:2]

print(table1)
cat(sprintf("Table I: largest coverage difference %.3f\n",
            max(abs(table1$coverage - table1$coverage_published))))
for (v in var2) {
  cat(sprintf("VAR(2), %s: pointwise %.3f, sup-t %.3f\n", v$innovations,
              v$pointwise_mean, v$supt_mean))
}

saveRDS(list(table1 = table1, table1_reps = reps, table1_boot = B,
             var2 = var2, var2_reps = 500, var2_boot = 999,
             version = as.character(packageVersion("lpirfs"))),
        "tests/testthat/fixtures/boot_sim.rds", version = 2)

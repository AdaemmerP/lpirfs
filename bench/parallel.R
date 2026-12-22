# Run times of the Monte Carlo study in the article "Parallel computing":
# 400 calls of lp() on 1, 2, 4 and 8 mirai daemons (up to BENCH_CORES), each
# with one BLAS thread, and the coverage, which must not depend on the number of daemons.
#
#   R CMD INSTALL --preclean .
#   Rscript bench/parallel.R [results.rds]

suppressPackageStartupMessages({
  library(lpirfs)
  library(mirai)
})
source("bench/bench_data.R")

# VAR(1) with four variables and a recursive structure; the response at
# horizon h to a one standard deviation shock j is A^h P[, j]
A <- diag(0.5, 4)
A[lower.tri(A)] <- 0.1
P <- t(chol(diag(0.5, 4) + 0.5))

sim_var <- function(n = 300) {
  y <- matrix(0, n + 100, 4)
  for (t in 2:(n + 100)) y[t, ] <- A %*% y[t - 1, ] + P %*% stats::rnorm(4)
  as.data.frame(y[-(1:100), ])
}

# Whether the 90% band of the response of V4 to the first shock covers the
# true response at each horizon
one_rep <- function(i) {
  fit <- lp(sim_var(), outcome = everything(), shock = V1, lags = 4,
            horizons = 20, identify = recursive(), shock_size = "sd",
            level = 0.90)
  td <- tidy(fit)
  td <- td[td$outcome == "V4", ]
  truth <- sapply(0:20, function(h) {
    (Reduce(`%*%`, replicate(h, A, simplify = FALSE), diag(4)) %*% P)[4, 1]
  })
  td$conf.low <= truth & truth <= td$conf.high
}

# The daemons inherit the variable; OpenBLAS reads it when R starts
Sys.setenv(OPENBLAS_NUM_THREADS = 1, MKL_NUM_THREADS = 1,
           VECLIB_MAXIMUM_THREADS = 1)
res <- NULL
for (n in core_counts) {
  daemons(n, seed = 1)
  everywhere(library(lpirfs))
  t <- system.time(
    cover <- mirai_map(1:400, one_rep, A = A, P = P, sim_var = sim_var)[]
  )
  daemons(0)
  res <- rbind(res, data.frame(daemons = n, seconds = t[["elapsed"]],
                               coverage = mean(do.call(rbind, cover))))
  message(sprintf("%d daemons: %5.1f s", n, t[["elapsed"]]))
}
stopifnot(length(unique(res$coverage)) == 1)

print(res)
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 0) saveRDS(res, args[1])

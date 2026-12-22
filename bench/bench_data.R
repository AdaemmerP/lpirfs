# Simulated data shared by compare_0.2.6.R and compare_1.0.R, so that both
# versions estimate the same models on the same numbers.

# Time series: T = 1000 periods, K = 8 variables
set.seed(1)
big_ts <- as.data.frame(matrix(stats::rnorm(1000 * 8), 1000, 8))

# Panel with unit and time effects; id and year in the first two columns, as
# lp_lin_panel() expects
sim_big_panel <- function(N, Tt = 40) {
  set.seed(1)
  d <- data.frame(id = rep(seq_len(N), each = Tt),
                  year = rep(seq_len(Tt), N))
  a <- stats::rnorm(N)[d$id]
  b <- stats::rnorm(Tt)[d$year]
  d$x <- stats::rnorm(N * Tt)
  d$w <- stats::rnorm(N * Tt) + b
  d$y <- a + b + d$x + 0.5 * d$w + stats::rnorm(N * Tt)
  d
}

# Numbers of threads or daemons to time: 1, 2, 4 and 8, up to the number of
# cores in BENCH_CORES. On a processor with performance and efficiency
# cores, set it to the performance cores and pin R to them, e.g.
#   BENCH_CORES=4 taskset -c 0-3 Rscript bench/compare_1.0.R
core_counts <- c(1, 2, 4, 8)
core_counts <- core_counts[
  core_counts <= as.numeric(Sys.getenv("BENCH_CORES", "8"))
]

# Median run time of fun(), in seconds. Each case is printed when it finishes
# and, if BENCH_LOG names a file, appended to it
time_case <- function(case, fun, iterations) {
  res <- bench::mark(fun(), iterations = iterations, check = FALSE,
                     memory = FALSE)
  out <- data.frame(case = case, median = as.numeric(res$median),
                    iterations = iterations)
  message(sprintf("%-28s %9.3f s  (%d runs)", case, out$median, iterations))
  log <- Sys.getenv("BENCH_LOG")
  if (nzchar(log)) {
    utils::write.table(out, log, append = TRUE, sep = ",", row.names = FALSE,
                       col.names = FALSE)
  }
  out
}

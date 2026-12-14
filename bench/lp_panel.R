# Run time of lp() for a large panel, including column selection, checks,
# demeaning per horizon and the result object.
#   Rscript bench/lp_panel.R
#
# Target: N = 10,000 units, T = 40 periods, unit and time fixed effects,
# horizons 0-20, below 30 s.

suppressPackageStartupMessages(pkgload::load_all(quiet = TRUE))

set.seed(1)
N <- 10000
Tt <- 40
d <- data.frame(id = rep(seq_len(N), each = Tt), year = rep(seq_len(Tt), N))
a <- stats::rnorm(N)[d$id]
b <- stats::rnorm(Tt)[d$year]
d$x <- stats::rnorm(N * Tt)
d$w <- stats::rnorm(N * Tt) + b
d$y <- a + b + d$x + 0.5 * d$w + stats::rnorm(N * Tt)

# fixest::demean() runs with one thread and with the fixest default.
threads <- unique(c(1L, fixest::getFixest_nthreads()))
for (nt in threads) {
  fixest::setFixest_nthreads(nt)
  cat("\nfixest threads:", fixest::getFixest_nthreads(), "\n")
  res <- bench::mark(
    cluster = lp(d, outcome = y, shock = x, lags = 2, controls = w,
                 horizons = 20, panel = panel(id, year, fe = "twoways")),
    DK      = lp(d, outcome = y, shock = x, lags = 2, controls = w,
                 horizons = 20, panel = panel(id, year, fe = "twoways"),
                 vcov = "DK"),
    check = FALSE, min_iterations = 3
  )
  print(res[, c("expression", "min", "median", "mem_alloc")])
  cat("Median below target:", all(res$median < bench::as_bench_time("30s")), "\n")
}

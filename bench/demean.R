# Demeaning of a large panel: fixest::demean() against a base-R alternating
# projection, per horizon as lp() needs it.
#   Rscript bench/demean.R
#
# Panel with N = 10,000 units, T = 40 periods, two-way fixed effects, 6 columns
# (outcome, shock and four controls), horizons 0 to 20. For horizon h the
# outcome is y(t + h), so the last h periods of each unit drop out and the
# sample is demeaned anew. Besides the balanced panel there are two unbalanced
# ones: 10% of the rows missing at random, and unit-specific observation
# windows on top of that (slow to converge).

suppressMessages(library(fixest))

N <- 10000; Tt <- 40; H <- 20; K <- 6

# Alternating projections on unit and time means, written with rowsum().
demean_base <- function(M, id, tm, tol = 1e-10, maxit = 10000) {
  gm <- function(M, g) {
    s <- rowsum(M, g, reorder = FALSE)
    n <- as.vector(rowsum(rep(1, nrow(M)), g, reorder = FALSE))
    (s / n)[match(g, unique(g)), , drop = FALSE]
  }
  X <- M
  for (it in seq_len(maxit)) {
    X_old <- X
    X <- X - gm(X, id)
    X <- X - gm(X, tm)
    if (max(abs(X - X_old)) < tol) break
  }
  attr(X, "iterations") <- it
  X
}

make_panel <- function(type = c("balanced", "random", "staggered")) {
  type <- match.arg(type)
  set.seed(1)
  id <- rep(seq_len(N), each = Tt)
  tm <- rep(seq_len(Tt), times = N)
  a <- rnorm(N)[id]; b <- rnorm(Tt)[tm]
  M <- matrix(rnorm(N * Tt * K), N * Tt, K) + a + b
  keep <- rep(TRUE, N * Tt)
  if (type == "random") keep <- stats::runif(N * Tt) > 0.1
  if (type == "staggered") {
    # each unit is observed in one window of random start and length,
    # plus 10% missing rows; slows the alternating projections
    s0 <- sample.int(Tt - 9, N, replace = TRUE)
    len <- 10 + floor(stats::runif(N) * (Tt - s0 - 8))
    keep <- tm >= s0[id] & tm < s0[id] + len[id] & stats::runif(N * Tt) > 0.1
  }
  id <- id[keep]; tm <- tm[keep]; M <- M[keep, , drop = FALSE]
  list(M = M, id = id, tm = tm)
}

# Sample for horizon h: rows with t + h observed in the same unit.
horizon_rows <- function(p, h) {
  key <- p$id * 1000L + p$tm
  p$tm + h <= Tt & (key + h) %in% key
}

run <- function(p, demeaner) {
  for (h in 0:H) {
    r <- horizon_rows(p, h)
    demeaner(p$M[r, , drop = FALSE], p$id[r], p$tm[r])
  }
  invisible(NULL)
}

via_fixest <- function(nthreads, tol = 1e-8) {
  force(nthreads); force(tol)
  function(M, id, tm) {
    demean(M, data.frame(id = id, tm = tm), nthreads = nthreads, tol = tol)
  }
}

time_it <- function(f, reps = 3) {
  min(vapply(seq_len(reps), function(i) system.time(f())[["elapsed"]], 0))
}

cat("fixest", as.character(packageVersion("fixest")), "| cores",
    parallel::detectCores(), "| default fixest threads",
    getFixest_nthreads(), "\n\n")

for (type in c("balanced", "random", "staggered")) {
  p <- make_panel(type)
  cat(sprintf("%s panel: %d rows x %d columns\n", type, nrow(p$M), K))

  # Accuracy at horizon 0 against the base-R result and a tight tolerance
  ref <- demean_base(p$M, p$id, p$tm, tol = 1e-13)
  cat("  base-R iterations at 1e-13:", attr(ref, "iterations"), "\n")
  for (tol in c(1e-6, 1e-8, 1e-10)) {
    fx <- demean(p$M, data.frame(id = p$id, tm = p$tm), nthreads = 1, tol = tol)
    cat(sprintf("  fixest tol = %.0e: max abs deviation from 1e-13 reference %.1e\n",
                tol, max(abs(fx - ref[, ]))))
  }

  # Time for all 21 horizons
  res <- c(
    `base R, tol 1e-10`        = time_it(function() run(p, demean_base), 1),
    `fixest, 1 thread`         = time_it(function() run(p, via_fixest(1))),
    `fixest, 2 threads`        = time_it(function() run(p, via_fixest(2))),
    `fixest, default threads`  = time_it(function() run(p, via_fixest(getFixest_nthreads())))
  )
  print(round(res, 2))

  # One-sided as a reference point for the individual-only case
  r1 <- time_it(function() for (h in 0:H) {
    r <- horizon_rows(p, h)
    demean(p$M[r, , drop = FALSE], p$id[r], nthreads = 1)
  })
  cat(sprintf("  fixest, individual only, 1 thread: %.2f s\n\n", r1))
}

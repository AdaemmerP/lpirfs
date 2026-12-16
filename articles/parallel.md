# Parallel computing

One call of [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md)
takes milliseconds for most time series and a few seconds for large
panels. Heavy work arises from many calls: Monte Carlo studies, grids of
specifications, many countries or samples. This article explains why
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) starts no
worker processes of its own, where it uses several threads, and how to
run many calls in parallel with [mirai](https://mirai.r-lib.org).

## Why `lp()` starts no workers

Starting R worker processes and loading lpirfs in them takes about a
second, a hundred times as long as a typical call of
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md). Workers
inside [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md)
would therefore slow down the typical call.
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) also has no
side effects: it starts no processes, sets no options and leaves the
threads of other libraries as they are. You decide how to use the cores,
and [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) fits
into any parallel setup, on a laptop or on a cluster.

## Where threads run

| Part | Threads |
|----|----|
| Matrix products and Cholesky decompositions | automatically, as many as R’s BLAS library uses: one for R’s reference BLAS, several for optimised libraries such as OpenBLAS, Intel MKL or Apple’s Accelerate |
| Fixed effects in panels ([`fixest::demean()`](https://lrberge.github.io/fixest/reference/demean.html)) | automatically, half of the cores by default; set with [`fixest::setFixest_nthreads()`](https://lrberge.github.io/fixest/reference/setFixest_nthreads.html) |
| `inference = "bootstrap"` (C++) | one by default; set with `lp_options(threads = )` |

The QR decompositions of the regressions run in one thread. The
bootstrap gains the most from threads, since its replications are
independent: 1,000 replications of the example of Jordà
([2005](#ref-jorda2005)) take 0.63 s with one thread and 0.12 s with
eight
([Performance](https://adaemmerp.github.io/lpirfs/articles/performance.md)).
The number of threads does not change its results.

## Many calls in parallel with mirai

mirai runs R code in background processes, called daemons. Three steps:

1.  **One thread per daemon.** With several daemons, each should use one
    BLAS thread and one fixest thread, or the threads compete for the
    cores. BLAS libraries read their environment variable when R starts,
    so set it before
    [`daemons()`](https://mirai.r-lib.org/reference/daemons.html); the
    daemons inherit it.
2.  **A seed for the daemons.** With `daemons(seed = )`, each task gets
    its own random number stream, so the results are the same for any
    number of daemons.
3.  **lpirfs and fixest in each daemon,** set up once with
    [`everywhere()`](https://mirai.r-lib.org/reference/everywhere.html).

``` r

library(lpirfs)
library(mirai)

Sys.setenv(OPENBLAS_NUM_THREADS = 1, MKL_NUM_THREADS = 1,
           VECLIB_MAXIMUM_THREADS = 1)
daemons(8, seed = 1)
everywhere({
  library(lpirfs)
  fixest::setFixest_nthreads(1)
})
```

`daemons(0)` stops the daemons when you are done.

### A Monte Carlo study

How often does the 90% band of
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) cover the
true response? The data come from a VAR(1) with four variables, ordered
recursively, so the response at horizon `h` to a shock of one standard
deviation is `A^h P[, j]`.

``` r

A <- diag(0.5, 4)
A[lower.tri(A)] <- 0.1
P <- t(chol(diag(0.5, 4) + 0.5))

sim_var <- function(n = 300) {
  y <- matrix(0, n + 100, 4)
  for (t in 2:(n + 100)) y[t, ] <- A %*% y[t - 1, ] + P %*% rnorm(4)
  as.data.frame(y[-(1:100), ])
}

one_rep <- function(i) {
  fit <- lp(
    sim_var(),
    outcome = everything(),
    shock = V1,
    lags = 4,
    horizons = 20,
    identify = recursive(),
    shock_size = "sd",
    level = 0.90
  )
  td <- tidy(fit)
  td <- td[td$outcome == "V4", ]
  truth <- sapply(0:20, function(h) {
    (Reduce(`%*%`, replicate(h, A, simplify = FALSE), diag(4)) %*% P)[4, 1]
  })
  td$conf.low <= truth & truth <= td$conf.high
}

cover <- mirai_map(1:400, one_rep, A = A, P = P, sim_var = sim_var)[]
mean(do.call(rbind, cover))
```

[`mirai_map()`](https://mirai.r-lib.org/reference/mirai_map.html) sends
each replication to a free daemon; the named arguments (`A`, `P`,
`sim_var`) are available in every daemon. With
`purrr::map(1:400, in_parallel(...))`, purrr runs the same on the mirai
daemons.

| Daemons                    | 1     | 2     | 4     | 8     |
|----------------------------|-------|-------|-------|-------|
| Run time, 400 replications | 8.1 s | 4.5 s | 2.6 s | 2.4 s |

Measured on 16 December 2026 on a laptop with eight cores (Intel Core
Ultra 7 258V), R 4.6.0 and OpenBLAS 0.3.32 on Ubuntu 26.04. The gain is
less than eightfold because four of the eight cores are efficiency cores
and the clock rate falls when all cores are busy. The coverage is 0.889
with one, two, four and eight daemons: the same random numbers, whatever
the number of daemons.

## Large data

Each task receives a copy of its arguments. For data of hundreds of
megabytes, [mori](https://github.com/r-lib/mori) places them in shared
memory once, and the daemons on the same machine read them from there:

``` r

shared <- mori::share(big_data)
fits <- mirai_map(specs, one_spec, .args = list(d = shared))[]
```

Here `specs` is a list of specifications and `one_spec(spec, d)` a
function that calls
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) on `d` with
one of them.

Most data for local projections are small enough that copying them costs
nothing measurable.

## Running the benchmark

`bench/parallel.R` in the [source
repository](https://github.com/AdaemmerP/lpirfs/tree/master/bench) runs
the Monte Carlo study on 1, 2, 4 and 8 daemons.

## References

Jordà, Ò. 2005. “Estimation and Inference of Impulse Responses by Local
Projections.” *American Economic Review* 95 (1): 161–82.
<https://doi.org/10.1257/0002828053828518>.

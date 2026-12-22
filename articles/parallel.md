# Parallel computing

One call of [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md)
takes milliseconds for most time series and a few seconds for large
panels. Parallel computing pays off for many calls: Monte Carlo studies,
grids of specifications, many countries or samples.
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) starts no
worker processes itself, since starting them takes about a hundred times
as long as a typical call, so you decide how to use the cores.

## Threads within one call

| Part | Threads |
|----|----|
| Linear algebra | those of R’s BLAS library: one for the reference BLAS, several for OpenBLAS, Intel MKL, or Apple’s Accelerate |
| Fixed effects in panels ([`fixest::demean()`](https://lrberge.github.io/fixest/reference/demean.html)) | half of the cores by default, set with [`fixest::setFixest_nthreads()`](https://lrberge.github.io/fixest/reference/setFixest_nthreads.html) |
| `inference = "bootstrap"` | one by default, set with `lp_options(threads = )` |

The QR decompositions of the regressions run in one thread. The
bootstrap gains the most from threads, since its replications are
independent.

## Many calls with mirai

[mirai](https://mirai.r-lib.org) runs R code in background processes,
called daemons. Set them up once:

- **One thread per daemon,** or the threads compete for the cores. BLAS
  libraries read their environment variable when R starts, so set it
  before [`daemons()`](https://mirai.r-lib.org/reference/daemons.html).
- **A seed.** With `daemons(seed = )`, each task has its own random
  number stream, so the results do not depend on the number of daemons.
- **lpirfs in each daemon,** loaded with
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
true response? The data come from a recursive VAR(1) with four
variables, so the response at horizon h to a shock of one standard
deviation in variable j is A^h P\_{\cdot j}.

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
each replication to a free daemon and passes `A`, `P` and `sim_var`
along. [`purrr::map()`](https://purrr.tidyverse.org/reference/map.html)
with `in_parallel()` runs on the same daemons.

| Daemons                    | 1     | 2     | 4     |
|----------------------------|-------|-------|-------|
| Run time, 400 replications | 6.7 s | 4.2 s | 3.3 s |

The coverage is 0.889 for any number of daemons. The speedup is less
than fourfold because the clock rate falls when many cores are busy and
the daemons share memory bandwidth. Times measured on December 20, 2026
on a laptop with an Intel Core Ultra 7 258V, pinned to its four
performance cores, with R 4.6.0 and OpenBLAS 0.3.32 on Ubuntu 26.04. The
script is
[`bench/parallel.R`](https://github.com/AdaemmerP/lpirfs/tree/master/bench/parallel.R).

## Large data

Each task receives a copy of its arguments, which costs little for most
data in local projections. For hundreds of megabytes,
[mori](https://github.com/r-lib/mori) places the data in shared memory
once, and all daemons on the machine read them there:

``` r

shared <- mori::share(big_data)
fits <- mirai_map(specs, one_spec, .args = list(d = shared))[]
```

Here `specs` is a list of specifications and `one_spec(spec, d)` a
function that calls
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) on `d` with
one of them.

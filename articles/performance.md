# Performance

lpirfs is written to be read and extended, mostly in plain R. It is fast
because of a few choices in the design:

- [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) runs in
  the current session and starts no worker processes.
- The regressors do not depend on the horizon, so they are built once.
- With recursive identification, one QR decomposition per horizon gives
  the responses to all shocks.
- Standard errors come from the influence functions of the responses, in
  base R matrix algebra.
- C++ takes over only where R would be a bottleneck: the bootstraps, the
  Newey-West sums, and the HP filter.

Most of the computing time of a regression goes into linear algebra,
which R passes on to compiled libraries such as BLAS and LAPACK, so code
written in R can be very fast as long as it works with whole matrices.

[How the code is
organized](https://adaemmerp.github.io/lpirfs/articles/design.html#how-the-code-is-organized)
shows the steps.

This article reports run times of
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) compared
with lpirfs 0.2.6 and
[`fixest::feols()`](https://lrberge.github.io/fixest/reference/feols.html),
and of the methods added in 1.0. All times are medians from
`bench::mark()`, measured on December 29, 2026 with R 4.6.0 and OpenBLAS
0.3.32 (one thread) on Ubuntu 26.04, on a laptop with an Intel Core
Ultra 7 258V. R was pinned to its four performance cores, and lpirfs was
installed from clean sources.

## lpirfs 1.0 and 0.2.6

Both versions ran with their default number of cores, with the calls of
[Migrating to lpirfs
1.0](https://adaemmerp.github.io/lpirfs/articles/migration.md). The
point estimates agree.

| Model | 0.2.6 | 1.0 | Speedup |
|----|----|----|----|
| Jordà ([2005](#ref-jorda2005)): three variables, 4 lags, horizons 0-12 | 0.88 s | 5.4 ms | 163 |
| same, two states | 0.85 s | 6.4 ms | 134 |
| Observed shock, horizons 0-19 | 0.69 s | 7.3 ms | 94 |
| Panel (`sim_panel`), horizons 0-7 | 136 ms | 6.0 ms | 23 |
| 8 variables, 12 lags, T = 1,000, horizons 0-24, all shocks | 12.5 s | 0.13 s | 93 |
| Panel, 1,000 units and 40 periods, two-way fixed effects, Driscoll-Kraay, horizons 0-20 | 13.9 s | 0.26 s | 54 |

The time-series functions of 0.2.6 start worker processes in every call,
which dominates for small data sets. Its panel functions use plm.
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) runs in the
current session.

## `lp()` and `feols()`

A panel local projection, horizons 0 to 20, the shock and two lags of a
control, two-way fixed effects, Driscoll-Kraay standard errors, 40
periods. The estimates agree, and the standard errors differ by the
small-sample correction of `feols()`.

| Units | fixest threads | [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) | `feols()`, all horizons in one call | `feols()`, one call per horizon |
|----|----|----|----|----|
| 1,000 | 1 | 0.21 s | 0.23 s | 0.41 s |
| 1,000 | 2 | 0.19 s | 0.23 s | 0.41 s |
| 10,000 | 1 | 2.1 s | 1.4 s | 2.5 s |
| 10,000 | 2 | 1.6 s | 1.3 s | 2.4 s |

With 1,000 units
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) is as fast
as one `feols()` call for all horizons. With 10,000 units that call is
faster: [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md)
partials out the fixed effects horizon by horizon and also keeps the
influence functions for [`vcov()`](https://rdrr.io/r/stats/vcov.html)
and sup-t bands. One `feols()` call per horizon takes longer than
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) in all four
cases.

## Methods added in 1.0

The example of Jordà ([2005](#ref-jorda2005)) with all three shocks and
[`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md):

| Call                                                           | Run time |
|----------------------------------------------------------------|----------|
| Least squares                                                  | 8.0 ms   |
| `estimator = "bias_corrected"`                                 | 9.2 ms   |
| `bands = "supt"`                                               | 17 ms    |
| `estimator = "smooth"`, fixed `smooth_lambda`                  | 14 ms    |
| `estimator = "smooth"`, cross-validation over the default grid | 86 ms    |

## Bootstrap

`inference = "bootstrap"` runs in C++, and `lp_options(threads = )` sets
the threads. The example of Jordà ([2005](#ref-jorda2005)) with 1,000
samples:

| Threads  | 1      | 2      | 4      |
|----------|--------|--------|--------|
| Run time | 0.33 s | 0.17 s | 0.11 s |

The run time grows roughly in proportion to the samples: 0.09 s for 200
and 1.7 s for 5,000 with one thread. With 1,000 samples and one thread:

| Call                           | Run time |
|--------------------------------|----------|
| `bands = "supt"`               | 0.35 s   |
| `estimator = "bias_corrected"` | 0.57 s   |

8 variables with 12 lags, T = 1,000, horizons 0-24, and all shocks take
2.1 minutes with one thread and 51 s with four (single runs).

## Threads

[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) runs in one
thread, except for the linear algebra (as many threads as R’s BLAS
library),
[`fixest::demean()`](https://lrberge.github.io/fixest/reference/demean.html)
in panels
([`fixest::setFixest_nthreads()`](https://lrberge.github.io/fixest/reference/setFixest_nthreads.html))
and the bootstrap (`lp_options(threads = )`). [Parallel
computing](https://adaemmerp.github.io/lpirfs/articles/parallel.md)
shows how to run many calls of
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) in
parallel.

## Running the benchmarks

The scripts are in `bench/` of the [source
repository](https://github.com/AdaemmerP/lpirfs/tree/master/bench):

| Script | What it measures |
|----|----|
| `compare_0.2.6.R` | The functions of lpirfs 0.2.6 |
| `compare_1.0.R` | The same models with [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md), and the methods added in 1.0 |
| `compare_fixest.R` | [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) and [`fixest::feols()`](https://lrberge.github.io/fixest/reference/feols.html) for panels |

Install 1.0 with `R CMD INSTALL --preclean .`, since `devtools::test()`
leaves unoptimized C++ code in `src/`. Install 0.2.6 into a separate
library and put it on `R_LIBS`, where its worker processes find it:
`R_LIBS=~/R/lpirfs-0.2.6 Rscript bench/compare_0.2.6.R`.

## References

Jordà, Ò. 2005. “Estimation and Inference of Impulse Responses by Local
Projections.” *American Economic Review* 95 (1): 161–82.
<https://doi.org/10.1257/0002828053828518>.

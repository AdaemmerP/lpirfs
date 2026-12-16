# Performance

Run times of
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) compared
with lpirfs 0.2.6 and
[`fixest::feols()`](https://lrberge.github.io/fixest/reference/feols.html),
and of the methods added in 1.0. All times are medians from
`bench::mark()`, measured on 16 December 2026 with R 4.6.0 and OpenBLAS
0.3.32 (one thread) on Ubuntu 26.04, Intel Core Ultra 7 258V, with
lpirfs installed from clean sources.

## lpirfs 1.0 and 0.2.6

Both versions ran on two performance cores, with the calls of [Migrating
to lpirfs
1.0](https://adaemmerp.github.io/lpirfs/articles/migration.md). The
point estimates agree, except for two-stage least squares and the
observed shock with states, where the versions use different lags and
regime labels.

| Model | 0.2.6 | 1.0 | Times faster |
|----|----|----|----|
| Jordà ([2005](#ref-jorda2005)): three variables, 4 lags, horizons 0-12 | 0.90 s | 8.5 ms | 110 |
| same, two states | 0.88 s | 11 ms | 83 |
| Observed shock, horizons 0-19 | 0.70 s | 12 ms | 59 |
| Two-stage least squares, horizons 0-19 | 0.71 s | 14 ms | 50 |
| Observed shock, two states, horizons 0-19 | 0.71 s | 25 ms | 28 |
| Panel (`sim_panel`), horizons 0-7 | 131 ms | 9.7 ms | 14 |
| same, two states | 165 ms | 11 ms | 14 |
| 8 variables, 12 lags, T = 1,000, horizons 0-24, all shocks | 12.4 s | 0.18 s | 68 |
| Panel, 1,000 units and 40 periods, two-way fixed effects, Driscoll-Kraay, horizons 0-20 | 13.2 s | 0.30 s | 44 |

The time-series functions of 0.2.6 start worker processes in every call,
which dominates for small data sets; its panel functions use plm.
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) runs in the
current session.

## `lp()` and `feols()`

A panel local projection, horizons 0 to 20, the shock and two lags of a
control, two-way fixed effects, Driscoll-Kraay standard errors, 40
periods. The estimates agree; the standard errors differ by the
small-sample correction of `feols()`.

| Units | fixest threads | [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) | `feols()`, all horizons in one call | `feols()`, one call per horizon |
|----|----|----|----|----|
| 1,000 | 1 | 0.25 s | 0.24 s | 0.42 s |
| 1,000 | 2 | 0.22 s | 0.24 s | 0.43 s |
| 10,000 | 1 | 2.9 s | 1.4 s | 2.6 s |
| 10,000 | 2 | 2.1 s | 1.3 s | 2.4 s |

With 1,000 units
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) is as fast
as one `feols()` call for all horizons. With 10,000 units that call is
faster: [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md)
partials out the fixed effects horizon by horizon and also keeps the
influence functions for [`vcov()`](https://rdrr.io/r/stats/vcov.html)
and sup-t bands. One `feols()` call per horizon is about as fast as
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md).

## Methods added in 1.0

The example of Jordà ([2005](#ref-jorda2005)) with all three shocks and
[`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md):

| Call                                                           | Run time |
|----------------------------------------------------------------|----------|
| Least squares                                                  | 11 ms    |
| `estimator = "bias_corrected"`                                 | 13 ms    |
| `bands = "supt"`                                               | 22 ms    |
| `estimator = "smooth"`, fixed `smooth_lambda`                  | 17 ms    |
| `estimator = "smooth"`, cross-validation over the default grid | 92 ms    |

## Bootstrap

`inference = "bootstrap"` runs in C++; `lp_options(threads = )` sets the
threads. The example of Jordà ([2005](#ref-jorda2005)) with 1,000
samples:

| Threads  | 1      | 2      | 4      | 8      |
|----------|--------|--------|--------|--------|
| Run time | 0.63 s | 0.32 s | 0.20 s | 0.12 s |

The run time grows in proportion to the samples: 0.13 s for 200 and 3.2
s for 5,000 with one thread. With 1,000 samples and one thread:

| Call                           | Run time |
|--------------------------------|----------|
| `bands = "supt"`               | 0.62 s   |
| `estimator = "bias_corrected"` | 1.0 s    |

8 variables with 12 lags, T = 1,000, horizons 0-24 and all shocks take
almost 4 minutes with one thread and 66 s with eight (single runs).

## Threads

[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) runs in one
thread, except for the linear algebra (as many threads as R’s BLAS
library),
[`fixest::demean()`](https://lrberge.github.io/fixest/reference/demean.html)
in panels
([`fixest::setFixest_nthreads()`](https://lrberge.github.io/fixest/reference/setFixest_nthreads.html))
and the bootstrap (`lp_options(threads = )`). [Parallel
computing](https://adaemmerp.github.io/lpirfs/articles/parallel.md)
shows how these threads affect the run time and how to run many calls of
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
leaves unoptimised C++ code in `src/`. Install 0.2.6 into a separate
library and put it on `R_LIBS`, where its worker processes find it:
`R_LIBS=~/R/lpirfs-0.2.6 Rscript bench/compare_0.2.6.R`.

## References

Jordà, Ò. 2005. “Estimation and Inference of Impulse Responses by Local
Projections.” *American Economic Review* 95 (1): 161–82.
<https://doi.org/10.1257/0002828053828518>.

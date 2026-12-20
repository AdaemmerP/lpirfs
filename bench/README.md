# Benchmarks

Run times of `lp()` and its estimation core. The scripts are not part of the
package build; run them from the package root with the development version
loaded by `pkgload::load_all()`.

| Script | What it measures |
|---|---|
| `core_jorda.R` | Estimation core only (designs, fits, variances) for the example of Jordà (2005) |
| `lp_timeseries.R` | `lp()` for time series, including column selection, checks and the result object; with sup-t bands, without the standard errors under the null, with `estimator = "smooth"` and with `estimator = "bias_corrected"` |
| `lp_panel.R` | `lp()` for a large panel with two-way fixed effects, with one and with the default number of fixest threads |
| `demean.R` | `fixest::demean()` against alternating projections in base R, per horizon |
| `lp_bootstrap.R` | `lp(inference = "bootstrap")` with B = 1000 for the example of Jordà (2005), with one and two threads; needs the installed package, since `pkgload::load_all()` compiles the C++ code without optimization |
| `compare_0.2.6.R` | The functions of lpirfs 0.2.6, for the comparison with `compare_1.0.R`; run with `R_LIBS=~/R/lpirfs-0.2.6` |
| `compare_1.0.R` | `lp()` for the same models as `compare_0.2.6.R`, and the methods added in 1.0, including the bootstrap for a large system (about half an hour in total); needs the installed package |
| `compare_fixest.R` | `lp()` against `fixest::feols()` for panel local projections |
| `parallel.R` | The Monte Carlo study of the article "Parallel computing" (400 calls of `lp()`) on 1, 2, 4 and 8 mirai daemons; needs the installed package |
| `lp_lin_0.2.5.R` | `lp_lin()` from lpirfs 0.2.5 for the example of Jordà (2005); run with `R_LIBS=~/R/lpirfs-0.2.5` |

`bench_data.R` holds the data and the timing function of the `compare_*`
scripts. `BENCH_CORES` (default 8) limits the numbers of threads and daemons
they time. On a processor with performance and efficiency cores, pin R to the
performance cores, e.g. `BENCH_CORES=4 taskset -c 0-3 Rscript
bench/compare_1.0.R`. With `BENCH_LOG` set to a file name, they append each case to it as
soon as it finishes.

`devtools::load_all()` and `devtools::test()` compile the C++ code without
optimization and leave the object files in `src/`. Install with
`R CMD INSTALL --preclean .` before timing, which compiles them again.

## Results

The results of the `compare_*` scripts are reported in the article
"Performance" of the website.

Medians from `bench::mark()`, 10 December 2026: R 4.6.0 on Ubuntu 26.04,
Intel Core Ultra 7 258V (8 cores), OpenBLAS 0.3.32 (pthreads).

| Case | Target | Result |
|---|---|---|
| Jordà (2005): `interest_rules_var_data`, 4 lags, all three shocks, H = 12, `recursive()` | < 20 ms | 9.7 ms |
| same, `recursive(method = "jorda")` | < 20 ms | 8.5 ms |
| same, `recursive()` with `bands = "supt"` (nine families) | < 50 ms | 21.2 ms |
| same, standard errors under the null of the significance bands | < 1 ms | 0.8 ms |
| same, estimation core only, `"controls"` / `"jorda"` | < 10 ms | 5.5 ms / 4.9 ms |
| same, `lp_lin()` in lpirfs 0.2.5, `num_cores = 1` | | 1.39 s |
| Time series T = 1000, K = 8, p = 12, H = 24, all shocks | < 2 s | 0.29 s |
| same, `bands = "supt"` (64 families) | | 0.47 s |
| Panel N = 10,000, T = 40, two-way fixed effects, H = 20, clustered / Driscoll-Kraay, 1 fixest thread | < 30 s | 6.1 s / 5.1 s |
| same, 4 fixest threads | < 30 s | 5.7 s / 4.8 s |

Smooth local projections (`estimator = "smooth"`) for the example of Jordà
(2005), measured on 11 December 2026 on the same machine, on which the
first row of the table above took 15.5 ms that day:

| Case | Result |
|---|---|
| Cross-validation over the default grid of 35 values of `lambda`, 5 folds | 138 ms |
| Fixed `lambda` | 25 ms |
| Cross-validation, `smooth_bands = "smooth"` | 159 ms |

The bias correction of Herbst and Johannsen (2024) (`estimator =
"bias_corrected"`), measured on 11 December 2026 on the same machine, next
to OLS in the same run:

| Case | OLS | Bias-corrected |
|---|---|---|
| Jordà (2005), all three shocks, H = 12, `recursive()` | 16.4 ms | 18.1 ms |
| Time series T = 1000, K = 8, p = 12, H = 24, all shocks | 447 ms | 604 ms |

The bootstrap (`inference = "bootstrap"`, B = 1000), measured on 11 December
2026 on the same machine with the installed package, Jordà (2005), all three
shocks, H = 12:

| Case | Target | Result |
|---|---|---|
| `recursive()`, 1 thread | | 0.97 s |
| `recursive()`, 2 threads | < 2 s | 0.52 s |
| `recursive(method = "jorda")`, 2 threads | < 2 s | 0.39 s |
| `recursive()`, `estimator = "bias_corrected"`, 2 threads | | 0.84 s |
| `recursive()`, `bands = "supt"`, 2 threads | | 0.51 s |

The replications do their linear algebra without BLAS, so the run time does
not depend on the number of BLAS threads.

`bench::mark()` reports the memory allocated over the whole call: about 8 GB
for the panel runs over 21 horizons and 0.5 GB for the large time series.

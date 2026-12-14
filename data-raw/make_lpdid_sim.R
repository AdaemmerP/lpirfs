# LP-DiD on the simulated data of Dube, Girardi, Jorda and Taylor (2025,
# Journal of Applied Econometrics 40(7), 741-758): the main simulation of
# Section 5 and the simulation with endogenous treatment timing of
# Appendix D, 200 data sets each, against the authors' stored estimates and
# the published RMSE tables (Table 1 and Table D.1).
#
# The data and the stored estimates come from the authors' replication
# package (JAE Data Archive, doi:10.15456/jae.2025155.1159719289); they are
# not part of lpirfs. Give the folder `dgjt_replication_package`:
#
#   Rscript data-raw/make_lpdid_sim.R <path to dgjt_replication_package>
#
# from the package root. Writes tests/testthat/fixtures/lpdid_sim.rds, a
# list with
#   cells    per simulation and estimator: the largest difference to the
#            stored estimates, relative to max(1, |stored|), the number of
#            estimates beyond the tolerance 2.5e-7 max(1, |stored|), and the
#            number of stored estimates that are missing
#   rmse     per simulation, estimator and horizon: the RMSE of lp(), of
#            the stored estimates and as published
#   timing   median time of one lp() call per estimator (main simulation)
#
# The do-files build the long differences with Stata's `gen`, which stores
# floats (precision 2^-24, about 6e-8 relative); differences of a few float
# units remain. The do-files store 0 at h = -1 for the reweighted estimator
# with pre-mean differencing, which lp() estimates. In Appendix D, the
# pre-mean-differenced estimators of lp() require, as the Stata command
# lpdid, that the periods of the mean are free of changes in the L periods
# before them (k + L - 1 periods before t); the do-files require this for
# L - 1 periods only. These columns differ, and their difference is
# reported.

suppressMessages(pkgload::load_all(".", quiet = TRUE))
args <- commandArgs(TRUE)
if (length(args) != 1) stop("give the path of dgjt_replication_package")
processed <- file.path(args[1], "processed")

reps <- 200
tol <- 2.5e-7
variants <- c("lp_did", "rw_lp_did", "pmd_lpdid", "rw_pmd_lpdid")

fit_main <- function(d, weights, baseline) {
  lp(
    d,
    outcome = ln_y,
    shock = treat,
    horizons = 5,
    panel = panel(stateid, year, fe = "time"),
    identify = diff_in_diff(
      pre = 5,
      weights = weights,
      baseline = baseline
    )
  )
}

# Appendix D: the controls are the lagged first difference of the outcome,
# the treatment switches on and off with effects stable after nine periods,
# and a status before the first period counts as unchanged, as in the
# do-files.
fit_appendix <- function(d, weights, baseline) {
  lp(
    d,
    outcome = y,
    shock = treat,
    controls = dy,
    lags = lag_lengths(0, controls = 1),
    horizons = 10,
    panel = panel(unit, time, fe = "time"),
    identify = diff_in_diff(
      pre = 10,
      weights = weights,
      baseline = baseline,
      stable_after = 9,
      unknown_history = "clean"
    )
  )
}

settings <- list(
  main = list(fit = fit_main, pmd = "all", dir = "main_simulation",
              prepare = identity),
  appendix = list(fit = fit_appendix, pmd = 9, dir = "appendix_simulation",
                  prepare = function(d) {
                    d <- d[base::order(d$unit, d$time), ]
                    d$dy <- stats::ave(d$y, d$unit,
                                       FUN = function(v) c(NA, diff(v)))
                    d
                  })
)

estimate_sim <- function(s) {
  out <- lapply(seq_len(reps), function(i) {
    d <- as.data.frame(haven::read_dta(file.path(
      processed, s$dir, sprintf("dataset_%d.dta", i))))
    d <- s$prepare(d)
    fits <- suppressMessages(list(
      lp_did       = s$fit(d, "variance", 1),
      rw_lp_did    = s$fit(d, "equal", 1),
      pmd_lpdid    = s$fit(d, "variance", s$pmd),
      rw_pmd_lpdid = s$fit(d, "equal", s$pmd)
    ))
    do.call(rbind, lapply(names(fits), function(v) {
      irf <- tidy(fits[[v]])
      data.frame(variant = v, dataset_id = i, event_time = irf$h,
                 estimate = irf$estimate)
    }))
  })
  do.call(rbind, out)
}

stored_sim <- function(s) {
  do.call(rbind, lapply(variants, function(v) {
    x <- as.data.frame(haven::read_dta(file.path(processed, s$dir,
                                                 paste0(v, ".dta"))))
    data.frame(variant = v, dataset_id = x$dataset_id,
               event_time = x$event_time,
               stored = x[[grep("^b_", names(x), value = TRUE)]])
  }))
}

# Table 1 (multiplied by 100) and Table D.1 as published.
published <- list(
  main = utils::read.table(header = TRUE, text = "
event_time lp_did rw_lp_did pmd_lpdid rw_pmd_lpdid
-5 1.43 1.44 0.99 1.01
-4 1.31 1.37 0.98 1.02
-3 1.23 1.25 0.99 0.98
-2 0.94 0.97 0.96 0.96
0 0.89 0.94 1.23 1.27
1 1.36 1.40 1.64 1.67
2 2.08 1.99 2.32 2.20
3 2.96 2.65 3.04 2.69
4 3.59 3.20 3.60 3.11
5 4.61 4.32 4.44 3.96"),
  appendix = utils::read.table(header = TRUE, text = "
event_time lp_did rw_lp_did pmd_lpdid rw_pmd_lpdid
-10 1.05 1.04 0.85 0.85
-9 1.06 1.06 0.75 0.75
-8 1.10 1.10 0.71 0.71
-7 1.03 1.04 0.64 0.65
-6 1.00 1.00 0.68 0.68
-5 1.01 1.01 0.66 0.66
-4 1.01 1.00 0.67 0.67
-3 0.73 0.73 0.70 0.71
-2 NA NA 0.88 0.88
0 0.81 0.81 1.22 1.21
1 1.37 1.37 1.75 1.74
2 1.20 1.20 1.48 1.47
3 1.35 1.35 1.73 1.72
4 1.41 1.40 1.80 1.77
5 1.54 1.51 1.89 1.85
6 1.39 1.36 1.70 1.66
7 1.45 1.41 1.73 1.67
8 1.41 1.36 1.64 1.57
9 1.43 1.38 1.64 1.57
10 1.49 1.44 1.72 1.65")
)
scale <- c(main = 100, appendix = 1)

cells <- rmse <- list()
for (sim in names(settings)) {
  s <- settings[[sim]]
  m <- merge(estimate_sim(s), stored_sim(s))
  # The tables report h = -2, ..., -pre and 0, ..., H; h = -1 is the
  # reference period.
  m <- m[m$event_time != -1, ]
  rel <- abs(m$estimate - m$stored) / pmax(1, abs(m$stored))
  # Where the regressors reproduce the outcome (Appendix D, h = -2), the
  # do-files store a missing value and lp() sets the estimate to 0.
  cells[[sim]] <- do.call(rbind, lapply(variants, function(v) {
    k <- m$variant == v & !is.na(m$stored)
    data.frame(simulation = sim, variant = v, n = sum(k),
               max_rel_diff = max(rel[k]), beyond_tol = sum(rel[k] > tol),
               stored_missing = sum(m$variant == v & is.na(m$stored)))
  }))

  truth <- as.data.frame(haven::read_dta(file.path(processed, s$dir,
                                                   "true_effects.dta")))
  m <- merge(m, truth[c("dataset_id", "event_time", "true_att")])
  err <- function(x) scale[[sim]] * sqrt(mean(x^2))
  r <- stats::aggregate(
    cbind(lpirfs = estimate - true_att, stored = stored - true_att) ~
      variant + event_time, m, err)
  pub <- stats::reshape(published[[sim]], direction = "long",
                        varying = variants, v.names = "published",
                        timevar = "variant", times = variants,
                        idvar = "event_time")
  r <- merge(r, pub[c("variant", "event_time", "published")])
  r$simulation <- sim
  rmse[[sim]] <- r[base::order(match(r$variant, variants), r$event_time),
                   c("simulation", "variant", "event_time", "lpirfs",
                     "stored", "published")]
}

d1 <- as.data.frame(haven::read_dta(file.path(processed, "main_simulation",
                                              "dataset_1.dta")))
timing <- vapply(list(c("variance", 1), c("equal", 1),
                      c("variance", "all"), c("equal", "all")), function(a) {
  b <- if (a[2] == "all") "all" else 1
  f <- function() suppressMessages(fit_main(d1, a[1], b))
  for (i in 1:3) f()
  stats::median(vapply(1:50, function(i) system.time(f())[["elapsed"]],
                       numeric(1))) * 1000
}, numeric(1))
names(timing) <- variants

ref <- list(cells = do.call(rbind, cells), rmse = do.call(rbind, rmse),
            timing = timing, tolerance = tol)
rownames(ref$cells) <- rownames(ref$rmse) <- NULL
saveRDS(ref, "tests/testthat/fixtures/lpdid_sim.rds", version = 2)
print(ref$cells)
print(ref$timing)

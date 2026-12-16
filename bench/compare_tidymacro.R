# Run times of lp() and of the local projections of tidyMacro, for the same
# models. The first three cases are the workloads on the speed page of
# tidyMacro (https://tidymacro.netlify.app/speed), on its data; the other two
# are the simulated data of bench_data.R. Before timing, each pair must give
# the same estimates, and for the time series the same standard errors.
#
# tidyMacro comes from a separate library and lpirfs from clean sources:
#   R CMD INSTALL --preclean .
#   Rscript -e 'install.packages("tidyMacro", lib = "~/R/tidyMacro")'
#   OPENBLAS_NUM_THREADS=1 R_LIBS=~/R/tidyMacro Rscript bench/compare_tidymacro.R

suppressPackageStartupMessages({
  library(lpirfs)
  library(tidyMacro)
})
stopifnot(packageVersion("lpirfs") >= "0.9.0")
source("bench/bench_data.R")

e <- new.env()
data(list = c("JordaTaylor2025", "JordaTaylor2025IV", "MianSufiVerner2017"),
     package = "tidyMacro", envir = e)

# Largest differences of the responses and standard errors, outcome by
# outcome in the column order of tidyMacro
agree <- function(fit, tm, outcomes, tol_se = 1e-8) {
  td <- tidy(fit, level = 0.90)
  for (j in seq_along(outcomes)) {
    x <- td[td$outcome == outcomes[j], ]
    x <- x[order(x$h), ]
    stopifnot(
      max(abs(x$estimate - tm$irfs[, j])) < 1e-8,
      max(abs(x$std.error - tm$irfs_se[, j])) < tol_se
    )
  }
  invisible(TRUE)
}

# Both sides in one thread, then tidyMacro with the threads it uses by
# default on a laptop
pair <- function(case, f_lp, f_tm, iterations) {
  rbind(
    time_case(paste0(case, ":lp"), f_lp, iterations),
    time_case(paste0(case, ":tidyMacro_1"), function() f_tm(1), iterations),
    time_case(paste0(case, ":tidyMacro_4"), function() f_tm(4), iterations)
  )
}

## Jordà and Taylor (2025): quarterly, observed shock --------------------------

# lp() puts the lags of the outcome itself in each equation; the lags of the
# other two come in as controls, as in the formula of fLP()
jt <- as.data.frame(e$JordaTaylor2025)
jt <- jt[jt$Date >= "1985Q1" & jt$Date <= "2007Q4", ]
v <- c("dLogGDP", "dLogCPI", "dSTIR")
lp_jt <- function() {
  lp(jt, outcome = c(dLogGDP, dLogCPI, dSTIR), shock = RRShock,
     controls = c(dLogGDP, dLogCPI, dSTIR),
     lags = lag_lengths(4, shock = 0), horizons = 17, vcov = "NW")
}
tm_jt <- function(threads) {
  fLP(c(dLogGDP, dLogCPI, dSTIR) ~ RRShock + l(..v, 1:4), data = jt,
      horizons = 17, shock = "RRShock", nw_lags = 0, nw_offset = 0,
      n_threads = threads)
}
agree(lp_jt(), suppressMessages(tm_jt(1)), v)

## Jordà and Taylor (2025): monthly, LP-IV -------------------------------------

# iv() also controls for the lags of the instrument
jiv <- as.data.frame(e$JordaTaylor2025IV)
w <- c("Unemployment", "Inflation", "FFRates")
jiv <- jiv[stats::complete.cases(jiv[c(w, "RRShock")]), ]
lp_jiv <- function() {
  lp(jiv, outcome = c(Unemployment, Inflation, FFRates), shock = FFRates,
     controls = c(Unemployment, Inflation), identify = iv(RRShock),
     lags = 12, horizons = 48, vcov = "NW")
}
tm_jiv <- function(threads) {
  fLPIV(c(Unemployment, Inflation, FFRates) ~ FFRates + l(..w, 1:12) +
          l(RRShock, 1:12),
        instruments = ~RRShock, data = jiv, endog = "FFRates",
        horizons = 48, nw_lags_iv = 0, cumulative = FALSE,
        n_threads = threads)
}
agree(lp_jiv(), suppressMessages(tm_jiv(1)), w)

## Mian, Sufi and Verner (2017): panel ------------------------------------------

# The standard errors differ in the fourth digit: the two small-sample
# corrections count the absorbed fixed effects differently
msv <- as.data.frame(e$MianSufiVerner2017)
msv <- msv[msv$c_mainsmp %in% 1,
           c("country", "year", "lnGDP_d3", "L1D3HHD_GDP", "L1D3NFD_GDP")]
lp_msv <- function() {
  lp(msv, outcome = lnGDP_d3, shock = L1D3HHD_GDP,
     contemporaneous = L1D3NFD_GDP, lags = 0, horizons = 6,
     panel = panel(country, year, fe = "individual"), vcov = "cluster")
}
tm_msv <- function(threads) {
  fLPPanel(lnGDP_d3 ~ L1D3HHD_GDP + L1D3NFD_GDP | country, data = msv,
           panel_id = c("country", "year"), horizons = 6,
           shock = "L1D3HHD_GDP", cluster = ~country, ssc = "CR1",
           n_threads = threads)
}
agree(lp_msv(), tm_msv(1), "lnGDP_d3", tol_se = 1e-3)

## Simulated: time series, T = 1000, 8 variables, 12 lags ---------------------

big <- big_ts
names(big) <- paste0("y", 1:8)
y <- names(big)[-1]
lp_big <- function() {
  lp(big, outcome = y2:y8, shock = y1, controls = y2:y8,
     lags = lag_lengths(12, shock = 0), horizons = 24, vcov = "NW")
}
tm_big <- function(threads) {
  fLP(c(y2, y3, y4, y5, y6, y7, y8) ~ y1 + l(..y, 1:12), data = big,
      horizons = 24, shock = "y1", nw_lags = 0, nw_offset = 0,
      n_threads = threads)
}
agree(lp_big(), suppressMessages(tm_big(1)), y)

## Simulated: panel, 1,000 units, 40 periods, two-way fixed effects -----------

pan <- sim_big_panel(1000)
lp_pan <- function() {
  lp(pan, outcome = y, shock = x, contemporaneous = w, lags = 0,
     horizons = 20, panel = panel(id, year, fe = "twoways"),
     vcov = "cluster")
}
tm_pan <- function(threads) {
  fLPPanel(y ~ x + w | id + year, data = pan, panel_id = c("id", "year"),
           horizons = 20, shock = "x", cluster = ~id, ssc = "CR1",
           n_threads = threads)
}
agree(lp_pan(), tm_pan(1), "y", tol_se = 1e-3)

## Timing ------------------------------------------------------------------------

res <- rbind(
  pair("jt_observed", lp_jt, function(k) suppressMessages(tm_jt(k)), 50),
  pair("jt_iv", lp_jiv, function(k) suppressMessages(tm_jiv(k)), 50),
  pair("msv_panel", lp_msv, tm_msv, 50),
  pair("large_ts", lp_big, function(k) suppressMessages(tm_big(k)), 20),
  pair("large_panel", lp_pan, tm_pan, 20)
)

args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 0) saveRDS(res, args[1])

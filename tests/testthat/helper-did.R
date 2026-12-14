# Reference computations for LP-DiD (Dube, Girardi, Jorda and Taylor 2025),
# written from the paper and independent of R/did.R: the clean samples by
# their definitions, the long differences by shifting within units, and the
# regressions with fixest::feols().

# x shifted by k periods within units (k > 0: lag, k < 0: lead); rows must
# be sorted by unit and time in a balanced panel.
did_shift <- function(x, unit, k) {
  stats::ave(x, unit, FUN = function(v) {
    n <- length(v)
    if (k == 0) v else if (k > 0) c(rep(NA, min(k, n)), v[seq_len(max(n - k, 0))])
    else c(v[-seq_len(min(-k, n))], rep(NA, min(-k, n)))
  })
}

# TRUE where the treatment did not change in t + a, ..., t + b (changes
# observed); with `unknown = TRUE` an unobserved change counts as none.
did_no_change <- function(dD, unit, a, b, unknown = FALSE) {
  ok <- rep(TRUE, length(dD))
  if (a > b) return(ok)
  for (j in a:b) {
    v <- did_shift(dD, unit, -j)
    ok <- ok & (if (unknown) is.na(v) | v == 0 else !is.na(v) & v == 0)
  }
  ok
}

# Treated and control rows at horizon h.
#   absorbing: eq. 8 of the paper; controls not yet treated in t + h.
#   stable_after = L: eq. 13; no change in t - L, ..., t - 1 and, depending
#   on `future`, in t + 1, ..., t + h; before the treatment (h <= -2) no
#   change in t + h - L + 1, ..., t - 1.
did_groups <- function(d, D, h, stable_after = NULL, control = "clean",
                       future = "both", unknown = FALSE) {
  unit <- d$unit
  Dv <- d[[D]]
  dD <- Dv - did_shift(Dv, unit, 1)
  if (is.null(stable_after)) {
    later <- if (h >= 0) did_shift(Dv, unit, -h) else Dv
    treated <- dD %in% 1
    ctrl <- dD %in% 0 & later %in% 0
    if (control == "never") {
      ctrl <- ctrl & stats::ave(Dv, unit, FUN = max) == 0
    }
    return(list(treated = treated, control = ctrl & !treated))
  }
  L <- stable_after
  before <- if (h >= 0) did_no_change(dD, unit, -L, -1, unknown) else
    did_no_change(dD, unit, h - L + 1, -1, unknown)
  after <- if (h > 0) did_no_change(dD, unit, 1, h, unknown) else TRUE
  treated <- dD %in% 1 & before & (if (future == "both") after else TRUE)
  ctrl <- dD %in% 0 & before & (if (future != "none") after else TRUE)
  if (control == "untreated") ctrl <- ctrl & Dv %in% 0
  list(treated = treated, control = ctrl)
}

# The long difference y[t + h] - mean(y[t - k], ..., y[t - 1]).
did_long_diff <- function(d, y, h, k = 1) {
  b <- Reduce(`+`, lapply(seq_len(k), function(j) did_shift(d[[y]], d$unit, j))) / k
  did_shift(d[[y]], d$unit, -h) - b
}

# feols() of the long difference on the treatment indicator with time
# effects on the clean sample; `rhs` are extra regressors in d.
did_feols <- function(d, y, D, h, rhs = character(0), k = 1, ...) {
  g <- did_groups(d, D, h, ...)
  d$dy <- did_long_diff(d, y, h, k)
  d$treated <- as.numeric(g$treated)
  s <- d[g$treated | g$control, ]
  f <- stats::as.formula(paste("dy ~", paste(c("treated", rhs), collapse = " + "),
                               "| time"))
  fixest::feols(f, s, cluster = ~unit, notes = FALSE)
}

# Equally weighted effect by regression adjustment (Dube et al. 2025,
# Section 3.3): mean over the treated of y minus the controls' prediction
# from lm() on time effects and `rhs`, fitted on the clean controls.
did_ra <- function(d, y, D, h, rhs = character(0), k = 1, ...) {
  g <- did_groups(d, D, h, ...)
  d$dy <- did_long_diff(d, y, h, k)
  d$period <- factor(d$time)
  ok <- stats::complete.cases(d[c("dy", rhs)])
  ctrl <- d[g$control & ok, ]
  trt <- d[g$treated & ok & d$time %in% ctrl$time, ]
  f <- stats::as.formula(paste("dy ~", paste(c("period", rhs), collapse = " + ")))
  m <- stats::lm(f, ctrl)
  mean(trt$dy - stats::predict(m, trt))
}

# The reweighted regression of Dube et al. (2025, Section 3.3): weights
# that undo the variance weights of OLS, from the residuals of the
# treatment indicator on time effects among the treated.
did_reweighted <- function(d, y, D, h, ...) {
  g <- did_groups(d, D, h, ...)
  d$dy <- did_long_diff(d, y, h)
  d$treated <- as.numeric(g$treated)
  s <- d[(g$treated | g$control) & !is.na(d$dy), ]
  r <- stats::resid(fixest::feols(treated ~ 1 | time, s, notes = FALSE))
  w <- ifelse(s$treated == 1, r, NA)
  w <- w / sum(w, na.rm = TRUE)
  s$weight <- 1 / stats::ave(w, s$time, FUN = function(v) {
    if (all(is.na(v))) NA else max(v, na.rm = TRUE)
  })
  s <- s[!is.na(s$weight), ]
  unname(stats::coef(fixest::feols(dy ~ treated | time, s, weights = ~weight,
                                   notes = FALSE))["treated"])
}

# One data set of the absorbing design of sim_did (data-raw/make_sim_did.R):
# 40 units, 30 periods, cohorts 8, 12, 16, 20 and never, AR(1) errors.
did_sim_absorbing <- function(n_units = 40, n_time = 30) {
  first <- sample(rep(c(8, 12, 16, 20, Inf), each = n_units / 5))
  alpha <- stats::rnorm(n_units)
  delta <- cumsum(stats::rnorm(n_time, sd = 0.3))
  rows <- lapply(seq_len(n_units), function(i) {
    t <- seq_len(n_time)
    e <- stats::filter(stats::rnorm(n_time + 30), 0.6, method = "recursive")
    g <- first[i]
    size <- if (is.finite(g)) 1 + (20 - g) / 12 else 0
    data.frame(unit = i, time = t, treat = as.integer(t >= g),
               y = alpha[i] + delta + e[30 + t] +
                 ifelse(t >= g, -size * pmin(t - g + 1, 4) / 4, 0))
  })
  do.call(rbind, rows)
}

# The simulated data of the LP-DiD examples on SSC (lpdidtestdata1.dta),
# not part of lpirfs. Path of the downloaded file, or a message why it is
# not available.
lpdid_testdata <- function(dir) {
  path <- file.path(dir, "lpdidtestdata1.dta")
  ok <- tryCatch(
    utils::download.file("http://fmwww.bc.edu/repec/bocode/l/lpdidtestdata1.dta",
                         path, mode = "wb", quiet = TRUE) == 0,
    error = function(e) FALSE, warning = function(w) FALSE
  )
  if (!ok) return("download of lpdidtestdata1.dta failed")
  if (unname(tools::md5sum(path)) != "5173d70c09018e56f82fd4bf2fc47244") {
    return("lpdidtestdata1.dta differs from the file of the stored results")
  }
  path
}

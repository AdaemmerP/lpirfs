# The equation of each response against the estimates of lp(): formula() with
# fixest::feols(), which forms leads and lags itself, and model.frame() with
# lm(), or AER::ivreg() for instruments, at every horizon.

# Data with the columns that feols() needs for a time series.
with_periods <- function(d) {
  d <- as.data.frame(d)
  d$id <- 1
  d$t <- seq_len(nrow(d))
  d
}

# Rows of one response, in the order of the horizons.
response_rows <- function(fit, outcome, shock) {
  irf <- fit@irf
  irf <- irf[irf$outcome == outcome & irf$shock == shock, ]
  irf[order(irf$h), ]
}

# One regression per horizon as a list.
equation_fits <- function(f, d, panel_id, ...) {
  m <- fixest::feols(f, d, panel.id = panel_id, notes = FALSE, warn = FALSE,
                     nthreads = 1, ...)
  if (inherits(m, "fixest")) return(list(m))
  lapply(seq_along(m), function(i) m[[i]])
}

expect_formula_matches <- function(fit, d, panel_id = ~ id + t, scale = 1,
                                   tolerance = 1e-8) {
  sp <- fit@spec
  for (k in sp@outcome) for (s in sp@shock) {
    f <- formula(fit, outcome = tidyselect::all_of(k),
                 shock = tidyselect::all_of(s))
    m <- equation_fits(f, d, panel_id)
    name <- if (length(sp@instruments) > 0) paste0("fit_", s) else s
    est <- vapply(m, function(e) unname(stats::coef(e)[name]), numeric(1))
    ref <- response_rows(fit, k, s)
    expect_equal(est * scale, ref$estimate, tolerance = tolerance,
                 label = paste("feols():", k, s))
    expect_equal(vapply(m, stats::nobs, numeric(1)), ref$nobs,
                 label = paste("nobs of feols():", k, s))
  }
}

# Columns of the variables v, one per regime with state().
frame_cols <- function(v, sp) {
  if (is.null(sp@state)) return(v)
  paste0(rep(v, each = 2), "[", sp@state@labels, "]")
}

# Coefficients of the shock in the data of model.frame(), one per regime.
frame_coef <- function(d, sp, shock) {
  quoted <- function(v) paste0("`", v, "`", collapse = " - ")
  y <- quoted(names(d)[1])
  cols <- frame_cols(shock, sp)
  m <- if (length(sp@instruments) == 0) {
    int <- if (sp@options@deterministic == "none") " - 1" else ""
    stats::lm(stats::as.formula(paste0(y, " ~ .", int)), data = d)
  } else {
    AER::ivreg(stats::as.formula(paste0(
      y, " ~ . - ", quoted(frame_cols(sp@instruments, sp)), " | . - ",
      quoted(cols))), data = d)
  }
  b <- stats::coef(m)
  names(b) <- gsub("`", "", names(b))
  unname(b[cols])
}

expect_frame_matches <- function(fit, scale = 1, tolerance = 1e-8) {
  sp <- fit@spec
  for (k in sp@outcome) for (s in sp@shock) for (h in 0:sp@horizons) {
    d <- model.frame(fit, outcome = tidyselect::all_of(k),
                     shock = tidyselect::all_of(s), h = h)
    ref <- response_rows(fit, k, s)
    ref <- ref[ref$h == h, ]
    if (!is.null(sp@state)) ref <- ref[match(sp@state@labels, ref$state), ]
    expect_equal(frame_coef(d, sp, s) * scale, ref$estimate,
                 tolerance = tolerance, label = paste("lm():", k, s, "h =", h))
    expect_equal(nrow(d), ref$nobs[1])
  }
}

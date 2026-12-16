# Lags, leads and transformations of the outcome on the full time grid.
# Shifting first and selecting complete rows afterwards means that a missing
# value in the middle of a series removes only the regressions that need it
# and never moves other observations into its place.
#
# In a panel the rows are sorted by unit and time and each unit has one row
# per period between its first and last (checked in resolve_spec()), so a
# shift by k rows is a shift by k periods as long as it stays within the
# unit; `unit` holds the unit of each row as an integer code.

# x_{t-k}: k > 0 lags, k < 0 leads.
shift <- function(x, k, unit = NULL) {
  n <- length(x)
  if (k == 0) return(x)
  if (abs(k) >= n) return(rep(NA_real_, n))
  out <- if (k > 0) c(rep(NA_real_, k), x[seq_len(n - k)]) else
    c(x[(1 - k):n], rep(NA_real_, -k))
  if (!is.null(unit)) {
    other <- shift(unit, k)
    out[is.na(other) | other != unit] <- NA_real_
  }
  out
}

# Outcome at horizon h for base period tau = t + offset:
#   level       y_{tau+h}
#   long_diff   y_{tau+h} - y_{tau-1}; y holds the first differences
#               (resolve_spec()), `level` the levels. Without levels, as on
#               bootstrap data without gaps, the sum dy_tau + ... + dy_{tau+h}.
#   cumulative  y_tau + ... + y_{tau+h}
# The offset is -1 for the method of Jorda (2005), whose regressions use the
# lags from t - 1 on and date the shock in t - 1.
transform_outcome <- function(y, h, transform, offset = 0, unit = NULL,
                              level = NULL) {
  if (transform == "long_diff" && !is.null(level)) {
    return(shift(level, -(h + offset), unit) - shift(level, 1 - offset, unit))
  }
  switch(transform,
    level = shift(y, -(h + offset), unit),
    Reduce(`+`, lapply(0:h, function(j) shift(y, -(j + offset), unit)))
  )
}

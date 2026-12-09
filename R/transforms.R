# Lags, leads and transformations of the outcome on the full time grid.
# Shifting first and selecting complete rows afterwards means that a missing
# value in the middle of a series removes only the regressions that need it
# and never moves other observations into its place.

# x_{t-k}: k > 0 lags, k < 0 leads.
shift <- function(x, k) {
  n <- length(x)
  if (k == 0) return(x)
  if (abs(k) >= n) return(rep(NA_real_, n))
  if (k > 0) c(rep(NA_real_, k), x[seq_len(n - k)]) else
    c(x[(1 - k):n], rep(NA_real_, -k))
}

# Outcome at horizon h for base period tau = t + offset:
#   level       y_{tau+h}
#   long_diff   y_{tau+h} - y_{tau-1}
#   cumulative  y_tau + ... + y_{tau+h}
# The offset is -1 for the method of Jorda (2005), whose regressions use the
# lags from t - 1 on and date the shock in t - 1.
transform_outcome <- function(y, h, transform, offset = 0) {
  switch(transform,
    level      = shift(y, -(h + offset)),
    long_diff  = shift(y, -(h + offset)) - shift(y, 1 - offset),
    cumulative = Reduce(`+`, lapply(0:h, function(j) shift(y, -(j + offset))))
  )
}

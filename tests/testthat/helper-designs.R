# Designs for the tests of the estimation core, built directly from data.

# Rows t = p + 1, ..., n: [y_{t-1}, ..., y_{t-p}]
lagmat <- function(y, p) {
  n <- nrow(y)
  out <- do.call(cbind, lapply(seq_len(p), function(l) {
    y[(p + 1 - l):(n - l), , drop = FALSE]
  }))
  colnames(out) <- paste0(rep(colnames(y), p), "_l", rep(seq_len(p), each = ncol(y)))
  out
}

# Local projection of all variables on a constant and p lags, horizon h.
# Targets: the coefficients on the first lag.
lag_design <- function(y, p, h) {
  K  <- ncol(y)
  L  <- lagmat(y, p)
  Y0 <- y[(p + 1):nrow(y), , drop = FALSE]
  rows <- seq_len(nrow(L) - h)
  X  <- cbind(const = 1, L[rows, , drop = FALSE])
  C  <- matrix(0, ncol(X), K, dimnames = list(colnames(X), colnames(y)))
  C[cbind(1 + seq_len(K), seq_len(K))] <- 1
  list(X = X, Y = Y0[rows + h, , drop = FALSE], C = C, h = h)
}

# Recursive identification with controls: X = [1, lags, y_1,t, ..., y_K,t].
nested_design <- function(y, p, h) {
  K  <- ncol(y)
  L  <- lagmat(y, p)
  Y0 <- y[(p + 1):nrow(y), , drop = FALSE]
  rows <- seq_len(nrow(L) - h)
  X  <- cbind(const = 1, L[rows, , drop = FALSE], Y0[rows, , drop = FALSE])
  m0 <- 1 + ncol(L)
  list(X = X, Y = Y0[rows + h, , drop = FALSE], h = h,
       nested = list(shock_cols = m0 + seq_len(K),
                     outcome_cols = m0 + seq_len(K)))
}

ir_matrix <- function() as.matrix(interest_rules_var_data)

# Data frame with the columns of a design, for lm() and friends.
design_frame <- function(X, y) {
  d <- as.data.frame(X[, -1, drop = FALSE])
  d$.y <- y
  d
}

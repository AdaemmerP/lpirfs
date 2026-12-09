# Shock sizes and the shock matrix of the method of Jorda (2005).

# Shock matrix d for the method of Jorda (2005): the lower Cholesky factor A
# of the residual covariance of the VAR(p) in the ordered variables, with the
# same regressors as the projections. Column s is the impact response to
# shock s: A[, s] / A[s, s] for a unit shock, A[, s] for a shock of one
# standard deviation of the orthogonalised innovation. Its sampling
# uncertainty is not part of the standard errors.
shock_matrix <- function(spec, p, call = rlang::caller_env()) {
  order <- spec@order
  X <- regressor_matrix(spec@data, lag_spec(spec, order[1], p),
                        spec@options@deterministic)
  Y <- as.matrix(spec@data[order])
  keep <- stats::complete.cases(X, Y)
  X <- X[keep, , drop = FALSE]
  Y <- Y[keep, , drop = FALSE]
  if (nrow(X) <= ncol(X)) {
    cli_abort(c(
      "Too few complete observations for the VAR of the shock matrix.",
      "x" = "{nrow(X)} observation{?s} for {ncol(X)} regressors.",
      "i" = "Reduce {.arg lags}."
    ), call = call)
  }

  resid <- qr.resid(qr(X), Y)
  A <- tryCatch(t(chol(stats::cov(resid))), error = function(e) NULL)
  if (is.null(A)) {
    cli_abort(c(
      "The residual covariance of the VAR is not positive definite.",
      "i" = "Check the ordering of {.fn recursive} for variables that are
             linear combinations of others."
    ), call = call)
  }
  d <- if (spec@shock_size == "unit") sweep(A, 2, diag(A), "/") else A
  dimnames(d) <- list(order, order)
  d <- d[, spec@shock, drop = FALSE]
  attr(d, "nobs") <- nrow(X)
  d
}

# Size of one shock for each identified shock, in units of the shock variable.
#   observed, unit or iv   1
#   observed, sd           standard deviation of the shock variable
#   recursive controls, sd standard deviation of the orthogonalised
#                          innovation, |R_jj| / sqrt(n - j + 1) from the
#                          nested regression at h = 0 without the outcomes'
#                          own lags, so that it is the same for all outcomes
# The method of Jorda (2005) scales its shock matrix instead.
shock_scale <- function(spec, p, rows) {
  ones <- stats::setNames(rep(1, length(spec@shock)), spec@shock)
  if (spec@shock_size == "unit") return(ones)
  type <- identification_type(spec@identify)
  if (type == "observed") {
    return(stats::setNames(stats::sd(spec@data[[spec@shock]], na.rm = TRUE),
                           spec@shock))
  }
  if (type != "recursive_controls") return(ones)

  ls <- lag_spec(spec, spec@order[1], p)
  X  <- regressor_matrix(spec@data, ls, spec@options@deterministic)
  keep <- stats::complete.cases(X)
  if (!is.null(rows)) keep <- keep & seq_len(nrow(X)) %in% rows
  X <- X[keep, , drop = FALSE]
  q <- qr(X)
  j <- match(match(spec@shock, colnames(X)), q$pivot)
  stats::setNames(abs(diag(qr.R(q))[j]) / sqrt(nrow(X) - j + 1), spec@shock)
}

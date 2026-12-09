# Estimation for one horizon.
#
# A design is a list with
#   X      n x m regressor matrix with column names, constant included
#   Y      n x k matrix of outcomes that share X and the sample
#   C      m x q target matrix; column c defines the target theta = c' beta
#   Z      optional n x l instrument matrix for 2SLS, exogenous regressors
#          included, l >= m
#   h      horizon
#   nested optional list for recursive identification with controls:
#          shock_cols, the columns of X that hold the shocks y_s,t, and
#          outcome_cols, the column of X that holds y_k,t for each outcome
#          (NA if the outcome is not part of the ordering)
#
# Every fit returns the targets as a q x k matrix `estimate` and the influence
# functions as an n x q x k array `psi`, with psi_t = c' (X'X)^{-1} x_t u_t
# for OLS, so that the variance estimators in inference.R only need psi.

# Above this many rows, X'X and its Cholesky factor replace the QR of X.
chol_min_rows <- 20000

# Smallest reciprocal condition number of the Cholesky factor that is
# accepted before falling back to QR; the factor squares the condition of X.
chol_min_rcond <- 1e-5

fit_design <- function(design, method = c("auto", "qr", "chol")) {
  method <- match.arg(method)
  if (!is.null(design$nested)) {
    return(fit_nested(design))
  }
  if (!is.null(design$Z)) {
    return(fit_2sls(design))
  }
  if (method == "auto") {
    method <- if (nrow(design$X) >= chol_min_rows) "chol" else "qr"
  }
  fit <- if (method == "chol") fit_ols_chol(design) else NULL
  if (is.null(fit)) fit <- fit_ols_qr(design)
  fit
}


# OLS ---------------------------------------------------------------------------

fit_ols_qr <- function(design) {
  kept <- drop_collinear(design$X, design$C)
  X <- kept$X
  q <- qr(X)
  Q <- qr.Q(q)
  R <- qr.R(q)
  QtY <- crossprod(Q, design$Y)

  coef  <- backsolve(R, QtY)
  resid <- design$Y - Q %*% QtY
  # (X'X)^{-1} x_t = R^{-1} q_t, so psi_t = (C' R^{-1}) q_t u_t.
  A <- t(backsolve(R, kept$C, transpose = TRUE))
  ols_result(design, X, kept, coef, resid, W = Q, A = A)
}

fit_ols_chol <- function(design) {
  X <- design$X
  R <- tryCatch(chol(crossprod(X)), error = function(e) NULL)
  if (is.null(R) || rcond(R, triangular = TRUE) < chol_min_rcond) {
    return(NULL)
  }
  XtX_inv <- chol2inv(R)
  coef  <- XtX_inv %*% crossprod(X, design$Y)
  resid <- design$Y - X %*% coef
  kept  <- list(X = X, C = design$C, keep = seq_len(ncol(X)),
                na_targets = rep(FALSE, ncol(design$C)))
  ols_result(design, X, kept, coef, resid, W = X, A = t(XtX_inv %*% design$C))
}

ols_result <- function(design, X, kept, coef, resid, W, A) {
  n <- nrow(X)
  m <- ncol(X)
  estimate <- crossprod(kept$C, coef)
  G   <- W %*% t(A)
  psi <- compute_influence(G, resid, colnames(design$C))
  # Classical variance sigma^2 c' (X'X)^{-1} c, with sum_t g_t g_t' = C'(X'X)^{-1}C.
  iid <- outer(crossprod(G), colSums(resid^2) / (n - m))
  estimate[kept$na_targets, ] <- NA_real_
  psi[, kept$na_targets, ] <- NA_real_
  iid[kept$na_targets, , ] <- NA_real_
  iid[, kept$na_targets, ] <- NA_real_

  rownames(coef) <- colnames(X)
  colnames(coef) <- colnames(design$Y)
  dimnames(estimate) <- list(colnames(design$C), colnames(design$Y))
  dimnames(iid) <- dimnames(psi)[c(2, 2, 3)]
  list(
    estimate = estimate,
    psi      = psi,
    vcov_iid = iid,
    n        = n,
    m        = rep(m, ncol(design$C)),
    coef     = coef,
    resid    = resid,
    stats    = fit_stats(design$Y, resid, m)
  )
}

# Influence functions psi[t, j, k] = G[t, j] * u[t, k], where
# G = W A' holds c_j' (X'X)^{-1} x_t (W = Q and A = C' R^{-1} after a QR).
compute_influence <- function(G, resid, target_names = NULL) {
  n <- nrow(G)
  q <- ncol(G)
  k <- ncol(resid)
  psi <- array(NA_real_, c(n, q, k))
  for (j in seq_len(k)) psi[, , j] <- G * resid[, j]
  dimnames(psi) <- list(NULL, target_names, colnames(resid))
  psi
}


# 2SLS --------------------------------------------------------------------------

# beta = (Xh'Xh)^{-1} Xh'y with Xh = P_Z X, and psi_t = c' (Xh'Xh)^{-1} xh_t u_t
# with the structural residuals u = y - X beta (not those of the second stage).
fit_2sls <- function(design) {
  kept <- drop_collinear(design$X, design$C)
  X <- kept$X
  Z <- drop_collinear(design$Z, NULL, what = "instrument")$X
  Xh <- qr.fitted(qr(Z), X)
  colnames(Xh) <- colnames(X)

  qh <- qr(Xh)
  if (qh$rank < ncol(X)) {
    cli_abort(c(
      "The instruments do not identify all coefficients.",
      "i" = "Use at least as many instruments as endogenous variables, each
             correlated with the variable it instruments."
    ), call = NULL)
  }
  Q <- qr.Q(qh)
  R <- qr.R(qh)
  coef  <- backsolve(R, crossprod(Q, design$Y))
  resid <- design$Y - X %*% coef
  A <- t(backsolve(R, kept$C, transpose = TRUE))
  ols_result(design, X, kept, coef, resid, W = Q, A = A)
}


# Nested QR for recursive identification ----------------------------------------

# X = [1, lags, contemporaneous controls, y_1,t, ..., y_K,t] in the order of
# identification. The regression for shock s uses the first j columns, where
# j is the column of y_s,t. One QR of X gives all of them: the coefficient on
# y_s,t is (Q'Y)_j / R_jj, the residuals are Y - Q_{1..j} (Q'Y)_{1..j} and the
# influence function is Q_{t,j} u_t / R_jj (Plagborg-Moller and Wolf 2021).
fit_nested <- function(design) {
  X <- design$X
  shock_cols   <- design$nested$shock_cols
  outcome_cols <- design$nested$outcome_cols

  q <- qr(X)
  if (q$rank < ncol(X)) {
    dropped <- sort(setdiff(seq_len(ncol(X)), q$pivot[seq_len(q$rank)]))
    if (any(dropped >= min(shock_cols))) {
      vars <- colnames(X)[dropped[dropped >= min(shock_cols)]]
      cli_abort(c(
        "Shock {.var {vars}} {?is/are} collinear with the variables ordered
         before {?it/them}.",
        "i" = "{cli::qty(vars)}Remove {?it/them} from the ordering or check the
               data."
      ), call = NULL)
    }
    warn_collinear(colnames(X)[dropped])
    keep <- setdiff(seq_len(ncol(X)), dropped)
    X <- X[, keep, drop = FALSE]
    shock_cols   <- match(shock_cols, keep)
    outcome_cols <- match(outcome_cols, keep)
    q <- qr(X)
  }

  Y <- design$Y
  n <- nrow(X)
  k <- ncol(Y)
  ns <- length(shock_cols)
  Q <- qr.Q(q)
  R <- qr.R(q)
  QtY <- crossprod(Q, Y)

  estimate <- matrix(NA_real_, ns, k)
  psi   <- array(NA_real_, c(n, ns, k))
  # The shocks come from different nested regressions, so the classical
  # variance has no cross-shock terms; only the diagonal is filled.
  iid   <- array(NA_real_, c(ns, ns, k))
  sigma <- numeric(ns)
  stats <- vector("list", ns)

  for (s in seq_len(ns)) {
    j  <- shock_cols[s]
    U  <- Y - Q[, seq_len(j), drop = FALSE] %*% QtY[seq_len(j), , drop = FALSE]
    estimate[s, ] <- QtY[j, ] / R[j, j]
    psi[, s, ] <- (Q[, j] / R[j, j]) * U
    sigma[s] <- abs(R[j, j]) / sqrt(n - j + 1)
    stats[[s]] <- fit_stats(Y, U, j)
    iid[s, s, ] <- colSums(U^2) / (n - j) / R[j, j]^2

    # At h = 0 the shock moves itself one for one and cannot move the
    # variables ordered before it. These values hold by construction and are
    # set exactly, with zero influence.
    if (design$h == 0) {
      own    <- which(outcome_cols == j)
      before <- which(outcome_cols < j)
      estimate[s, own]    <- 1
      estimate[s, before] <- 0
      psi[, s, c(own, before)] <- 0
      iid[s, s, c(own, before)] <- 0
    }
  }

  shock_names <- colnames(X)[shock_cols]
  dimnames(estimate) <- list(shock_names, colnames(Y))
  dimnames(psi) <- list(NULL, shock_names, colnames(Y))
  dimnames(iid) <- list(shock_names, shock_names, colnames(Y))
  names(sigma) <- shock_names
  names(stats) <- shock_names

  list(estimate = estimate, psi = psi, vcov_iid = iid, n = n, m = shock_cols,
       sigma = sigma, stats = stats)
}


# Checks and diagnostics --------------------------------------------------------

# Drop columns that are linear combinations of earlier ones. Targets that put
# weight on a dropped column cannot be estimated and become NA.
drop_collinear <- function(X, C, what = "regressor") {
  q <- qr(X)
  if (q$rank == ncol(X)) {
    return(list(X = X, C = C, keep = seq_len(ncol(X)),
                na_targets = rep(FALSE, NCOL(C))))
  }
  keep <- sort(q$pivot[seq_len(q$rank)])
  warn_collinear(colnames(X)[-keep], what)
  na_targets <- if (is.null(C)) logical(0) else
    colSums(abs(C[-keep, , drop = FALSE])) > 0
  list(X = X[, keep, drop = FALSE],
       C = if (is.null(C)) NULL else C[keep, , drop = FALSE],
       keep = keep, na_targets = na_targets)
}

warn_collinear <- function(vars, what = "regressor", call = NULL) {
  cli::cli_warn(
    c("Dropped {length(vars)} collinear {what}{?s}: {.var {vars}}.",
      "i" = "{cli::qty(vars)}{?It is a linear combination/They are linear
             combinations} of other columns in the regression."),
    call = call
  )
}

# R^2, adjusted R^2 and F statistic for each outcome from the residuals of
# the fit; m counts all regressors including the constant.
fit_stats <- function(Y, resid, m) {
  n   <- nrow(Y)
  ssr <- colSums(resid^2)
  tss <- colSums(sweep(Y, 2, colMeans(Y))^2)
  r2  <- 1 - ssr / tss
  adj <- 1 - (1 - r2) * (n - 1) / (n - m)
  f   <- ((tss - ssr) / (m - 1)) / (ssr / (n - m))
  p   <- stats::pf(f, m - 1, n - m, lower.tail = FALSE)
  out <- cbind(r2 = r2, adj_r2 = adj, f = f, p_value = p)
  rownames(out) <- colnames(Y)
  out
}

# Estimation for one horizon.
#
# A design is a list with
#   X      n x m regressor matrix with column names, constant included
#   Y      n x k matrix of outcomes that share X and the sample
#   C      m x q target matrix; column c defines the target theta = c' beta
#   Z      optional n x l instrument matrix for 2SLS, exogenous regressors
#          included, l >= m
#   h      horizon
#   k_fe   optional number of parameters absorbed by fixed effects, which
#          count in the degrees of freedom; `absorbed` names the columns
#          they absorbed (set to zero and dropped without another warning)
#   nested optional list for recursive identification with controls:
#          shock_cols, the columns of X that hold the shocks y_s,t, and
#          outcome_cols, the column of X that holds y_k,t for each outcome
#          (NA if the outcome is not part of the ordering); with states, the
#          last column of the block of regime columns of each variable, and
#          contrasts, the block x r matrix of targets per shock
#
# Every fit returns the targets as a q x k matrix `estimate` and the influence
# functions as an n x q x k array `psi`, with psi_t = c' (X'X)^{-1} x_t u_t
# for OLS, so that the variance estimators in inference.R only need psi. The
# n x q matrix `G` holds the weights c' (X'X)^{-1} x_t themselves; for a
# target on one regressor they are s_t / sum(s^2), with s the regressor net
# of the others (Frisch-Waugh-Lovell). 2SLS adds `first_stage_resid`, the
# first-stage residual of that regressor.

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

# Q is applied through its Householder reflections and never formed: the
# fit needs Q'Y and Q times the few columns of A', which cost O(n m) per
# column instead of the O(n m^2) of the explicit n x m factor.
fit_ols_qr <- function(design) {
  kept <- drop_collinear(design$X, design$C, quiet = design$absorbed)
  X <- kept$X
  q <- kept$qr
  m <- ncol(X)
  R <- qr.R(q)
  QtY <- qr.qty(q, design$Y)

  coef  <- backsolve(R, QtY[seq_len(m), , drop = FALSE])
  resid <- qr.resid(q, design$Y)
  # (X'X)^{-1} x_t = R^{-1} q_t, so psi_t = (C' R^{-1}) q_t u_t.
  A <- t(backsolve(R, kept$C, transpose = TRUE))
  ols_result(design, X, kept, coef, resid, G = apply_q(q, A))
}

# Q_cols A' for columns `cols` of the factor Q of a full-rank QR and a
# matrix A with one column per element of `cols`, from the reflections.
apply_q <- function(q, A, cols = seq_len(ncol(A))) {
  B <- matrix(0, nrow(q$qr), nrow(A))
  B[cols, ] <- t(A)
  qr.qy(q, B)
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
  ols_result(design, X, kept, coef, resid, G = X %*% (XtX_inv %*% design$C))
}

# G holds c' (X'X)^{-1} x_t, one column per target.
ols_result <- function(design, X, kept, coef, resid, G) {
  n <- nrow(X)
  m <- ncol(X)
  k_fe <- design$k_fe %||% 0L
  estimate <- crossprod(kept$C, coef)
  psi <- compute_influence(G, resid, colnames(design$C))
  # Classical variance sigma^2 c' (X'X)^{-1} c, with sum_t g_t g_t' = C'(X'X)^{-1}C.
  iid <- outer(crossprod(G), colSums(resid^2) / (n - m - k_fe))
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
    G        = G,
    vcov_iid = iid,
    n        = n,
    m        = rep(m, ncol(design$C)),
    k_fe     = k_fe,
    coef     = coef,
    resid    = resid,
    stats    = fit_stats(design$Y, resid, m, k_fe,
                         constant = k_fe == 0)
  )
}

# Influence functions psi[t, j, k] = G[t, j] * u[t, k], where G holds
# c_j' (X'X)^{-1} x_t.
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
#
# The exogenous regressors are instruments and project onto themselves, so
# only the endogenous columns E (those not in Z) are projected. Xh has full
# rank only if X has, so the QR of X is needed only when Xh is singular, to
# tell collinear regressors from instruments that fail to identify.
#
# With E last, as lp() builds the designs, the first stage of each
# endogenous regressor follows from R_EE of the QR of Xh: its residual on
# the exogenous regressors splits into M_exo xh_e and the first-stage
# residual x_e - xh_e, which is orthogonal to all instruments. The sum of
# squares explained by the excluded instruments is therefore
# colSums(R_EE^2).
fit_2sls <- function(design) {
  zk <- drop_collinear(design$Z, NULL, what = "instrument",
                       quiet = design$absorbed)
  fit <- fit_2sls_partial(design, zk$qr)
  if (!is.null(fit)) return(fit)
  X <- design$X
  m0 <- ncol(X)
  e <- which(!colnames(X) %in% colnames(zk$X))
  Xh <- X
  if (length(e) > 0) {
    Xh[, e] <- qr.fitted(zk$qr, X[, e, drop = FALSE])
  }

  qh <- qr(Xh)
  kept <- list(X = X, C = design$C, keep = seq_len(m0),
               na_targets = rep(FALSE, ncol(design$C)))
  if (qh$rank < m0) {
    kept <- drop_collinear(X, design$C, quiet = design$absorbed)
    X <- kept$X
    Xh <- Xh[, kept$keep, drop = FALSE]
    qh <- qr(Xh)
  }
  if (qh$rank < ncol(X)) {
    cli_abort(c(
      "The instruments do not identify all coefficients.",
      "i" = "Use at least as many instruments as endogenous variables, each
             correlated with the variable it instruments."
    ), call = NULL)
  }
  m <- ncol(X)
  R <- qr.R(qh)
  coef  <- backsolve(R, qr.qty(qh, design$Y)[seq_len(m), , drop = FALSE])
  resid <- design$Y - X %*% coef
  A <- t(backsolve(R, kept$C, transpose = TRUE))
  fit <- ols_result(design, X, kept, coef, resid, G = apply_q(qh, A))
  fit$first_stage_resid <- (X - Xh) %*% kept$C

  if (m == m0 && length(e) > 0 && identical(e, seq.int(m - length(e) + 1, m))) {
    fit$first_stage <- list(
      ssr_excluded = colSums(R[e, e, drop = FALSE]^2),
      ssr_all = colSums((X[, e, drop = FALSE] - Xh[, e, drop = FALSE])^2),
      rank_z  = zk$qr$rank
    )
  }
  fit
}


# 2SLS from the QR of Z alone, when X = [W, E] and Z = [W, Z2]: the
# exogenous regressors W come first in both and the targets load only on
# the endogenous columns E, as in the designs of lp(). With Q = [Q_W, Q_2]
# and A = Q_2' E, M_W xh_E = Q_2 A (Frisch-Waugh-Lovell), so
#   beta_E = (A'A)^{-1} A' Q_2' Y,   G = Q_2 A (A'A)^{-1} C_E,
# and colSums(A^2) is the sum of squares the excluded instruments explain
# in the first stage. NULL when the layout differs or the second stage is
# close to singular, which fit_2sls() handles.
fit_2sls_partial <- function(design, qz) {
  X <- design$X
  Z <- design$Z
  C <- design$C
  m <- ncol(X)
  r <- ncol(Z)
  e <- which(!colnames(X) %in% colnames(Z))
  nw <- m - length(e)
  if (qz$rank < r || length(e) == 0 || !identical(e, seq.int(nw + 1, m)) ||
      !identical(colnames(Z)[seq_len(nw)], colnames(X)[seq_len(nw)]) ||
      any(C[seq_len(nw), ] != 0) || r <= nw) {
    return(NULL)
  }
  w  <- seq_len(nw)
  z2 <- seq.int(nw + 1, r)
  QtE <- qr.qty(qz, X[, e, drop = FALSE])
  A <- QtE[z2, , drop = FALSE]
  # Second stage singular at the tolerance of qr(): the excluded
  # instruments explain too little of an endogenous column
  if (any(colSums(A^2) < 1e-14 * colSums(QtE[seq_len(r), , drop = FALSE]^2)) ||
      qr(A)$rank < length(e)) {
    return(NULL)
  }
  QtY <- qr.qty(qz, design$Y)
  AtA_inv <- chol2inv(chol(crossprod(A)))
  beta_e <- AtA_inv %*% crossprod(A, QtY[z2, , drop = FALSE])
  beta_w <- if (nw == 0) matrix(0, 0, ncol(QtY)) else {
    backsolve(qr.R(qz)[w, w, drop = FALSE],
              QtY[w, , drop = FALSE] - QtE[w, , drop = FALSE] %*% beta_e)
  }
  coef  <- rbind(beta_w, beta_e)
  resid <- design$Y - X %*% coef
  B <- matrix(0, nrow(X), ncol(C))
  B[z2, ] <- A %*% (AtA_inv %*% C[e, , drop = FALSE])
  G <- qr.qy(qz, B)
  kept <- list(X = X, C = C, keep = seq_len(m),
               na_targets = rep(FALSE, ncol(C)))
  fit <- ols_result(design, X, kept, coef, resid, G = G)
  V <- qr.resid(qz, X[, e, drop = FALSE])
  fit$first_stage_resid <- V %*% C[e, , drop = FALSE]
  fit$first_stage <- list(ssr_excluded = colSums(A^2),
                          ssr_all = colSums(V^2), rank_z = r)
  fit
}

# Nested QR for recursive identification ----------------------------------------

# X = [1, lags, contemporaneous controls, y_1,t, ..., y_K,t] in the order of
# identification. The regression for shock s uses the first j columns, where
# j is the column of y_s,t. One QR of X gives all of them: the coefficient on
# y_s,t is (Q'Y)_j / R_jj, the residuals are Y - Q_{1..j} (Q'Y)_{1..j} and the
# influence function is Q_{t,j} u_t / R_jj (Plagborg-Moller and Wolf 2021).
#
# With states, each variable has a block B of columns, one per regime, and
# the coefficients of the last block are R_BB^{-1} (Q'Y)_B, with influence
# functions R_BB^{-1} Q_{t,B}' u_t. The targets are contrasts of the block:
# the response in each regime and their difference.
fit_nested <- function(design) {
  X <- design$X
  shock_cols   <- design$nested$shock_cols
  outcome_cols <- design$nested$outcome_cols
  K <- design$nested$contrasts %||% matrix(1, 1, 1)
  b <- nrow(K)

  q <- qr(X)
  if (q$rank < ncol(X)) {
    dropped <- sort(setdiff(seq_len(ncol(X)), q$pivot[seq_len(q$rank)]))
    first <- min(shock_cols) - b + 1
    if (any(dropped >= first)) {
      vars <- colnames(X)[dropped[dropped >= first]]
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
  r  <- ncol(K)
  nt <- ns * r
  R <- qr.R(q)
  QtY <- qr.qty(q, Y)

  estimate <- matrix(NA_real_, nt, k)
  psi   <- array(NA_real_, c(n, nt, k))
  weights <- matrix(NA_real_, n, nt)
  # The shocks come from different nested regressions, so the classical
  # variance has no cross-shock terms; only the blocks of each shock are
  # filled.
  iid   <- array(NA_real_, c(nt, nt, k))
  sigma <- numeric(ns)
  stats <- vector("list", ns)
  tss   <- total_ss(Y)

  for (s in seq_len(ns)) {
    j  <- shock_cols[s]
    B  <- (j - b + 1):j
    tg <- (s - 1) * r + seq_len(r)
    # Residuals of the regression on the first j columns: Q applied to Q'Y
    # with its first j rows set to zero
    QtU <- QtY
    QtU[seq_len(j), ] <- 0
    U  <- qr.qy(q, QtU)
    # Rows of G: c' R_BB^{-1} for each contrast c
    G  <- t(backsolve(R[B, B, drop = FALSE], K, transpose = TRUE))
    estimate[tg, ] <- G %*% QtY[B, , drop = FALSE]
    W <- apply_q(q, G, B)
    weights[, tg] <- W
    for (i in seq_len(k)) psi[, tg, i] <- W * U[, i]
    sigma[s] <- abs(R[j, j]) / sqrt(n - j + 1)
    stats[[s]] <- fit_stats(Y, U, j, tss = tss)
    s2 <- colSums(U^2) / (n - j)
    GG <- tcrossprod(G)
    for (i in seq_len(k)) iid[tg, tg, i] <- GG * s2[i]

    # At h = 0 the shock moves itself one for one and cannot move the
    # variables ordered before it. These values hold by construction and are
    # set exactly, with zero influence.
    if (design$h == 0) {
      own    <- which(outcome_cols == j)
      before <- which(outcome_cols < j)
      estimate[tg, own]    <- colSums(K)
      estimate[tg, before] <- 0
      psi[, tg, c(own, before)] <- 0
      iid[tg, tg, c(own, before)] <- 0
    }
  }

  shock_names <- sub("\\[.*\\]$", "", colnames(X)[shock_cols])
  no_state <- is.null(colnames(K)) || is.na(colnames(K)[1])
  target_names <- if (no_state) {
    shock_names
  } else {
    paste(rep(shock_names, each = r), rep(colnames(K), ns), sep = ":")
  }
  dimnames(estimate) <- list(target_names, colnames(Y))
  dimnames(psi) <- list(NULL, target_names, colnames(Y))
  dimnames(iid) <- list(target_names, target_names, colnames(Y))
  names(sigma) <- shock_names
  names(stats) <- shock_names

  colnames(weights) <- target_names
  list(estimate = estimate, psi = psi, G = weights, vcov_iid = iid, n = n,
       m = rep(shock_cols, each = r), sigma = sigma, stats = stats)
}


# Checks and diagnostics --------------------------------------------------------

# Drop columns that are linear combinations of earlier ones. Targets that put
# weight on a dropped column cannot be estimated and become NA. Columns in
# `quiet` have been reported already. `qr` is the QR of the columns kept.
drop_collinear <- function(X, C, what = "regressor", quiet = NULL) {
  q <- qr(X)
  if (q$rank == ncol(X)) {
    return(list(X = X, C = C, keep = seq_len(ncol(X)),
                na_targets = rep(FALSE, NCOL(C)), qr = q))
  }
  keep <- sort(q$pivot[seq_len(q$rank)])
  dropped <- setdiff(colnames(X)[-keep], quiet)
  if (length(dropped) > 0) warn_collinear(dropped, what)
  na_targets <- if (is.null(C)) logical(0) else
    colSums(abs(C[-keep, , drop = FALSE])) > 0
  X <- X[, keep, drop = FALSE]
  list(X = X,
       C = if (is.null(C)) NULL else C[keep, , drop = FALSE],
       keep = keep, na_targets = na_targets, qr = qr(X))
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
# the fit; m counts the regressors, including the constant if there is one.
# With fixed effects (k_fe absorbed parameters, no constant), Y is demeaned
# and these are the within statistics, adjusted as in fixest.
fit_stats <- function(Y, resid, m, k_fe = 0, constant = TRUE,
                      tss = total_ss(Y)) {
  n   <- nrow(Y)
  ssr <- colSums(resid^2)
  r2  <- 1 - ssr / tss
  m0  <- if (constant) 1 else 0
  df  <- n - m - k_fe
  adj <- 1 - (1 - r2) * (n - k_fe - m0) / df
  f   <- ((tss - ssr) / (m - m0)) / (ssr / df)
  out <- cbind(r2 = r2, adj_r2 = adj, f = f)
  rownames(out) <- colnames(Y)
  out
}

# Sum of squares around the column means.
total_ss <- function(Y) {
  colSums((Y - rep(colMeans(Y), each = nrow(Y)))^2)
}

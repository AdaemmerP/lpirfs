# Bias correction of Herbst and Johannsen (2024).
#
# For an observed shock and controls dated t - 1 and earlier, the OLS
# response at horizon h has the approximate bias
#
#   B_h = -1 / (T - h) sum_{j=1..h} (1 + tr(Sigma_0^{-1} Sigma_j)) theta_{h-j}
#
# (their Analytical Result 1, eq. 3), with Sigma_j = E[c_{t-j} c_t'] the
# autocovariances of the controls. The iterated estimator of their eq. (11)
# plugs in the corrected responses of the earlier horizons:
#
#   theta_BCC,0 = theta_0,
#   theta_BCC,h = theta_h + 1 / n_h sum_{j=1..h} a_j theta_BCC,h-j,
#   a_j = 1 + tr(Sigma_0^{-1} Sigma_j),
#
# with n_h the observations of the regression at horizon h. The recursion is
# linear, theta_BCC = M theta with M = (I - L)^{-1} and L[h, h - j] = a_j / n_h,
# a unit lower triangular matrix that depends only on the controls. The
# moments follow lp_biascorr.m in the code of Montiel Olea, Plagborg-Moller,
# Qian and Wolf (2026): the controls of the regression at h = 0, centered,
# Sigma_0 with divisor n - 1 and Sigma_j with divisor n - j - 1, where n - j
# is the number of pairs of dates t and t + j. Pairs count only when both
# dates are in the sample, so that gaps do not pair distant periods. With
# recursive identification the controls include the variables ordered
# before the shock in t, as in ir_estim.m of the same code.
#
# The correction is of order 1/T and leaves the asymptotic distribution
# unchanged; standard errors, influence functions and significance bands
# are those of OLS, as in the code of the Primer.

bias_correct_responses <- function(result, kept, call) {
  spec <- result@spec
  irf <- result@irf
  ols <- irf[c("outcome", "shock", "state", "h", "estimate", "std.error")]
  key <- paste(irf$outcome, irf$shock, irf$h, sep = "\r")
  H <- spec@horizons
  # Long differences are sums of the responses of the first difference
  cumulative <- spec@transform %in% c("cumulative", "long_diff")

  families <- list()
  matrices <- list()
  for (g in seq_along(kept[[1]])) {
    des <- kept[[1]][[g]]$des
    # With recursive() the controls of each shock are leading columns of
    # the same matrix, so the autocovariances are computed once per design.
    cols <- lapply(seq_along(spec@shock), function(si) bias_controls(des, si))
    all_cols <- sort(unique(unlist(cols)))
    moments <- bias_moments(des$X[, all_cols, drop = FALSE], des$time, H)
    for (si in seq_along(spec@shock)) {
      shock <- spec@shock[si]
      a <- bias_weights(moments, match(cols[[si]], all_cols))
      for (k in des$outcomes) {
        rows <- match(paste(k, shock, 0:H, sep = "\r"), key)
        theta <- irf$estimate[rows]
        if (anyNA(theta)) {
          h_na <- (0:H)[is.na(theta)][1]
          cli_abort(c(
            "{.code estimator = \"bias_corrected\"} needs the response at
             every horizon.",
            "x" = "The response of {.var {k}} at horizon {h_na} cannot be
                   estimated.",
            "i" = "Check the regressors for collinearity."
          ), call = call)
        }
        M <- bias_matrix(a, irf$nobs[rows])
        # The cumulative response sums the responses of the outcome as it
        # enters the data: correct those and cumulate again.
        if (cumulative) M <- cumulate_matrix(H) %*% M %*% difference_matrix(H)
        irf$estimate[rows] <- drop(M %*% theta)
        dimnames(M) <- list(paste0("h", 0:H), paste0("h", 0:H))
        matrices[[length(matrices) + 1]] <- M
        families[[length(families) + 1]] <- list(outcome = k, shock = shock)
      }
    }
  }

  dg <- result@diagnostics
  dkey <- paste(dg$outcome, dg$shock, dg$h, sep = "\r")
  dg$ols.estimate <- ols$estimate[match(dkey, key)]
  result@diagnostics <- dg
  result@irf <- irf
  fam <- data.frame(
    outcome = vapply(families, `[[`, character(1), "outcome"),
    shock   = vapply(families, `[[`, character(1), "shock")
  )
  names(matrices) <- paste(fam$outcome, fam$shock, sep = ":")
  result@estimator_info <- list(
    estimator = "bias_corrected",
    families  = fam,
    matrix    = matrices,
    ols       = ols
  )
  result
}

# Columns of the controls of the regression at h = 0 for shock si: every
# regressor except the shock and the constant. With recursive() these are
# the columns before the shock in the nested design; otherwise all columns
# but the shock's.
bias_controls <- function(des, si) {
  X <- des$X
  cols <- if (!is.null(des$nested)) {
    seq_len(des$nested$shock_cols[si] - 1)
  } else {
    setdiff(seq_len(ncol(X)), which(des$C[, si] != 0))
  }
  setdiff(cols, match("const", colnames(X)))
}

# Autocovariances of the centered controls W on the dates `time`: Sigma_0 with
# divisor n - 1 and Sigma_j, j = 1, ..., H, summed over the pairs of dates
# t and t + j that are both in the sample, with divisor pairs - 1. Lags with
# fewer than two pairs carry no information and give NULL.
bias_moments <- function(W, time, H) {
  n <- nrow(W)
  W <- W - rep(colMeans(W), each = n)
  t0 <- min(time) - 1
  grid <- matrix(0, max(time) - t0, ncol(W))
  grid[time - t0, ] <- W
  present <- seq_len(nrow(grid)) %in% (time - t0)
  N <- nrow(grid)
  S <- lapply(seq_len(H), function(j) {
    if (j >= N) return(NULL)
    pairs <- sum(present[seq_len(N - j)] & present[(j + 1):N])
    if (pairs < 2) return(NULL)
    crossprod(grid[seq_len(N - j), , drop = FALSE],
              grid[(j + 1):N, , drop = FALSE]) / (pairs - 1)
  })
  list(W = W, S0 = crossprod(W) / (n - 1), S = S)
}

# Weights a_j = 1 + tr(Sigma_0^{-1} Sigma_j) for the controls in columns
# `idx` of the moments. The trace is invariant to invertible
# transformations of the controls, so collinear columns, which the
# regression drops as well, are left out.
bias_weights <- function(moments, idx) {
  H <- length(moments$S)
  if (H == 0) return(numeric(0))
  if (length(idx) > 0) {
    q <- qr(moments$W[, idx, drop = FALSE])
    if (q$rank < length(idx)) idx <- idx[q$pivot[seq_len(q$rank)]]
  }
  if (length(idx) == 0) return(rep(1, H))
  S0 <- moments$S0[idx, idx, drop = FALSE]
  vapply(moments$S, function(Sj) {
    if (is.null(Sj)) return(1)
    1 + sum(diag(solve(S0, Sj[idx, idx, drop = FALSE])))
  }, numeric(1))
}

# M = (I - L)^{-1} with L[h, h - j] = a_j / n_h, for horizons 0..H; `nobs`
# holds n_h.
bias_matrix <- function(a, nobs) {
  H <- length(a)
  L <- matrix(0, H + 1, H + 1)
  for (h in seq_len(H)) {
    L[h + 1, h:1] <- a[seq_len(h)] / nobs[h + 1]
  }
  forwardsolve(diag(H + 1) - L, diag(H + 1))
}

cumulate_matrix <- function(H) {
  M <- matrix(0, H + 1, H + 1)
  M[lower.tri(M, diag = TRUE)] <- 1
  M
}

difference_matrix <- function(H) {
  D <- diag(H + 1)
  if (H > 0) D[cbind(2:(H + 1), 1:H)] <- -1
  D
}

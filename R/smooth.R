# Smooth local projections (Barnichon and Brownlees 2019).
#
# For one family (an outcome and a shock) and the estimated horizons
# h1, ..., H, the fit of horizon h gives, by Frisch-Waugh-Lovell, the shock
# net of the controls, x~_h, with S_h = sum_t x~_ht^2 and
# g_h = sum_t x~_ht y~_ht; the ordinary response is g_h / S_h. With the cubic
# B-spline basis b_h of the horizons and the penalty P = D_r' D_r on the r-th
# differences of the spline coefficients, the smooth response is b_h' theta,
#
#   theta = (sum_h S_h b_h b_h' + lambda s TS P)^{-1} sum_h g_h b_h,
#
# with TS = sum_h n_h and s = sum_h S_h / TS. This is the generalised ridge
# estimator of the authors (their eq. 5) in which only the response is
# smoothed and the controls keep a free coefficient at each horizon (their
# Section III and R code), computed from the fits of the horizons instead of
# a stacked design matrix. With two regimes, x~_h has two columns, S_h is
# 2 x 2, and each regime has its own spline coefficients under the same
# penalty. With iv(), x~ is the first-stage fitted value net of the
# controls, as in the authors' two-stage procedure.
#
# The fits deliver all of this: the weights G of a fit are x~ S^{-1}, so
# S = (G'G)^{-1} and x~ = G S, and the influence functions are
# psi = x~ u S^{-1}, so x~ u = psi S without the residuals themselves.

smooth_responses <- function(estimator, result, kept, call) {
  spec <- result@spec
  type <- identification_type(spec@identify)
  K <- regime_contrasts(spec)
  b <- nrow(K)
  grid <- estimator@lambda
  cv <- length(grid) > 1
  smooth_se <- estimator@bands == "smooth"
  L <- if (smooth_se) spec@vcov@lag else NULL

  irf <- result@irf
  ols <- irf[c("outcome", "shock", "state", "h", "estimate", "std.error")]
  key <- paste(irf$outcome, irf$shock, irf$state, irf$h, sep = "\r")
  influence <- result@influence

  groups <- seq_along(kept[[1]])
  families <- list()
  for (g in groups) {
    times <- lapply(kept, function(k) k[[g]]$des$time)
    dates <- sort(unique(unlist(times)))
    fit0 <- kept[[1]][[g]]$fit
    targets <- dimnames(fit0$psi)[[2]]
    outcomes <- dimnames(fit0$psi)[[3]]
    rK <- ncol(K)
    if (smooth_se) {
      smoothed <- lapply(kept, function(k) {
        array(0, c(length(dates), length(targets), length(outcomes)),
              dimnames = list(NULL, targets, outcomes))
      })
    }

    for (si in seq_along(spec@shock)) {
      tg <- (si - 1) * rK + seq_len(rK)
      regimes <- tg[seq_len(b)]
      folds <- if (cv) {
        smooth_cv_stats(kept, g, si, regimes, dates, estimator@folds, call)
      }

      for (k in seq_along(outcomes)) {
        fam <- smooth_family(kept, g, si, k, regimes, type, call)
        B <- smooth_basis(fam$h)
        P <- smooth_penalty(ncol(B), estimator@order, b)
        data_part <- smooth_data(fam, B)
        pen <- sum(vapply(fam$S, function(S) sum(diag(S)), numeric(1))) / b

        errors <- if (cv) {
          smooth_cv_errors(folds, k, fam$h, B, P, pen, grid,
                           estimator@folds)
        }
        pick <- if (cv) max(which(errors == min(errors))) else 1L
        lambda <- grid[pick]

        scale <- kept[[1]][[g]]$scale[tg[1]]
        path <- vapply(grid, function(l) {
          smooth_solve(data_part, P, pen, l, fam, B)$irf %*% K
        }, matrix(0, length(fam$h), rK)) * scale
        path <- array(path, c(length(fam$h), rK, length(grid)))
        est <- path[, , pick]

        rows <- match(paste(outcomes[k], spec@shock[si],
                            rep(colnames(K), each = length(fam$h)),
                            rep(fam$h, rK), sep = "\r"), key)
        irf$estimate[rows] <- as.vector(est)

        if (smooth_se) {
          fit <- smooth_solve(data_part, P, pen, lambda, fam, B)
          # One column per target and horizon, horizons first; the targets
          # are linear combinations of the regimes.
          psi <- smooth_influence(fit, fam, B, dates) %*%
            kronecker(K, diag(length(fam$h))) * scale
          se <- sqrt(as.vector(nw_diag(time_grid(psi, dates, L), L)))
          irf$std.error[rows] <- se
          for (i in seq_along(fam$h)) {
            cols <- i + (seq_len(rK) - 1) * length(fam$h)
            smoothed[[fam$h[i] + 1]][, tg, k] <- psi[, cols, drop = FALSE]
          }
        }

        families[[length(families) + 1]] <- list(
          outcome = outcomes[k], shock = spec@shock[si], h = fam$h,
          lambda = lambda, scale = pen / sum(fam$n), ts = sum(fam$n),
          cv = errors, path = path
        )
      }
    }
    if (smooth_se) {
      for (h in seq_along(kept)) {
        influence[[h]][[g]] <- list(time = dates, psi = smoothed[[h]])
      }
    }
  }

  # Nothing lies beyond no smoothing (0) or the polynomial limit (Inf).
  edge <- if (cv) vapply(families, function(f) {
    f$lambda %in% range(grid) && is.finite(f$lambda) && f$lambda > 0
  }, logical(1)) else FALSE
  if (any(edge)) warn_lambda_edge(families[edge], grid, call)

  result@irf <- irf
  result@influence <- influence
  lambdas <- smooth_lambda_table(families, K)
  dg <- result@diagnostics
  dg$lambda <- lambdas$lambda[match(paste(dg$outcome, dg$shock, sep = "\r"),
                                    paste(lambdas$outcome, lambdas$shock,
                                          sep = "\r"))]
  result@diagnostics <- dg
  result@estimator_info <- list(
    estimator = "smooth",
    order     = estimator@order,
    lambda    = grid,
    folds     = if (cv) estimator@folds else NA_integer_,
    bands     = estimator@bands,
    families  = lambdas,
    cv        = lapply(families, `[[`, "cv"),
    path      = lapply(families, `[[`, "path"),
    ols       = ols
  )
  result
}

# What the smoothing of one family needs from the fit of each estimated
# horizon: the shock net of the controls (A, n x b), the regressor of the
# structural residual (X; A plus the first-stage residual with iv()),
# S = A'A, the ordinary responses (beta), the influence functions (psi,
# n x b) and the shock dates. Responses that are set rather than estimated,
# the impact response of the shock itself and of the variables ordered
# before it with recursive(), are not smoothed.
smooth_family <- function(kept, g, si, k, regimes, type, call) {
  out <- list(h = integer(0), time = list(), A = list(), X = list(),
              S = list(), beta = list(), psi = list(), n = integer(0))
  for (i in seq_along(kept)) {
    des <- kept[[i]][[g]]$des
    fit <- kept[[i]][[g]]$fit
    nested <- des$nested
    if (!is.null(nested) && des$h == 0 &&
        isTRUE(nested$outcome_cols[k] <= nested$shock_cols[si])) {
      next
    }
    beta <- fit$estimate[regimes, k]
    G <- fit$G[, regimes, drop = FALSE]
    if (anyNA(beta) || anyNA(G)) {
      cli_abort(c(
        "{.code estimator = \"smooth\"} needs the response at every horizon.",
        "x" = "The response of {.var {des$outcomes[k]}} at horizon {des$h}
               cannot be estimated.",
        "i" = "Check the regressors for collinearity."
      ), call = call)
    }
    S <- solve(crossprod(G))
    A <- G %*% S
    v <- fit[["first_stage_resid"]]
    out$h <- c(out$h, des$h)
    out$time[[length(out$h)]] <- des$time
    out$A[[length(out$h)]] <- A
    out$X[[length(out$h)]] <- if (is.null(v)) A else A + v[, regimes, drop = FALSE]
    out$S[[length(out$h)]] <- S
    out$beta[[length(out$h)]] <- beta
    out$psi[[length(out$h)]] <- matrix(fit$psi[, regimes, k], ncol = length(regimes))
    out$n <- c(out$n, length(des$time))
  }
  out
}

# Cubic B-splines with knots one horizon apart from h1 - 3 to H + 3,
# evaluated at the horizons, as in the R code of Barnichon and Brownlees
# (2019): H - h1 + 3 basis functions.
smooth_basis <- function(h) {
  splines::splineDesign(knots = seq(min(h) - 3, max(h) + 3), x = h, ord = 4,
                        outer.ok = TRUE)
}

# P = D_r' D_r for each of b regimes, on the stacked spline coefficients.
smooth_penalty <- function(nb, r, b = 1) {
  D <- diff(diag(nb), differences = r)
  structure(kronecker(diag(b), crossprod(D)), order = r)
}

# sum_h S_h (x) b_h b_h' and sum_h g_h (x) b_h, with g_h = S_h beta_h, for
# the spline coefficients stacked by regime.
smooth_data <- function(fam, B) {
  nb <- ncol(B)
  b <- ncol(fam$S[[1]])
  M <- matrix(0, b * nb, b * nb)
  rhs <- numeric(b * nb)
  for (i in seq_along(fam$h)) {
    S <- fam$S[[i]]
    M <- M + kronecker(S, tcrossprod(B[i, ]))
    rhs <- rhs + kronecker(S %*% fam$beta[[i]], B[i, ])
  }
  list(M = M, rhs = rhs)
}

# Smooth responses for one lambda: a horizons x regimes matrix. Without
# smoothing (lambda = 0) the responses are the ordinary ones; the spline
# system itself is then singular, since there are two more basis functions
# than horizons. In the limit lambda = Inf the spline coefficients lie in
# the null space of P, polynomials of degree r - 1 in their index, and the
# response is the polynomial of degree r - 1 in h fitted to the ordinary
# responses with weights S_h (Almon 1965). `Minv` is the matrix that maps
# the scores to the spline coefficients.
smooth_solve <- function(data_part, P, pen, lambda, fam, B) {
  b <- ncol(fam$S[[1]])
  if (lambda == 0) {
    irf <- matrix(unlist(fam$beta), ncol = b, byrow = TRUE)
    return(list(irf = irf, Minv = NULL, lambda = 0))
  }
  if (is.infinite(lambda)) {
    N <- kronecker(diag(b), smooth_null(ncol(B), attr(P, "order")))
    Minv <- N %*% solve(crossprod(N, data_part$M %*% N), t(N))
  } else {
    Minv <- solve(data_part$M + lambda * pen * P)
  }
  theta <- matrix(Minv %*% data_part$rhs, ncol = b)
  list(irf = B %*% theta, Minv = Minv, lambda = lambda)
}

# Orthonormal basis of the null space of the r-th differences of nb
# coefficients: polynomials of degree r - 1 in the index.
smooth_null <- function(nb, r) {
  k <- seq_len(nb) / nb
  qr.Q(qr(outer(k, 0:(r - 1), `^`)))
}

# Influence functions of the smooth responses on the shock dates `dates`:
# psi_theta_t = M^{-1} sum_h (I (x) b_h) x~_ht e_ht with the residuals of
# the smooth fit e_ht = y~_ht - x_ht' irf_h = u_ht + x_ht' (beta_h - irf_h)
# (Barnichon and Brownlees 2019, Section II.A; with iv(), the structural
# residual times the fitted value). Returns a dates x (horizons * regimes)
# matrix, horizons first.
smooth_influence <- function(fit, fam, B, dates) {
  nh <- length(fam$h)
  b <- ncol(fam$S[[1]])
  out <- matrix(0, length(dates), nh * b)
  if (fit$lambda == 0) {
    for (i in seq_len(nh)) {
      rows <- match(fam$time[[i]], dates)
      out[rows, i + (seq_len(b) - 1) * nh] <- fam$psi[[i]]
    }
    return(out)
  }
  nb <- ncol(B)
  scores <- matrix(0, length(dates), b * nb)
  for (i in seq_len(nh)) {
    rows <- match(fam$time[[i]], dates)
    gap <- drop(fam$X[[i]] %*% (fam$beta[[i]] - fit$irf[i, ]))
    Z <- fam$psi[[i]] %*% fam$S[[i]] + fam$A[[i]] * gap
    for (j in seq_len(b)) {
      cols <- (j - 1) * nb + seq_len(nb)
      scores[rows, cols] <- scores[rows, cols] + outer(Z[, j], B[i, ])
    }
  }
  theta <- scores %*% fit$Minv
  for (j in seq_len(b)) {
    out[, (j - 1) * nh + seq_len(nh)] <-
      theta[, (j - 1) * nb + seq_len(nb)] %*% t(B)
  }
  out
}


# Cross-validation --------------------------------------------------------------

# Cross-validation as in lproj.cv() of Barnichon and Brownlees (2019): the
# shock dates t = 1, ..., T of the sample are split into blocks
# ceiling(t / T * K), and all horizons of a date fall into the same block.
# For each block, the controls and the smoothing use only the other blocks;
# the prediction for the block is w' gamma_y + (x - w' gamma_x)' irf_h. The
# statistics per block and horizon below are those that the prediction
# errors of every lambda need, for all outcomes of a design at once.
smooth_cv_stats <- function(kept, g, si, regimes, dates, folds, call) {
  t0 <- min(dates) - 1
  n_dates <- max(dates) - t0
  lapply(kept, function(kh) {
    des <- kh[[g]]$des
    parts <- smooth_cv_design(des, si, regimes)
    block <- ceiling(((des$time - t0) / n_dates) * folds)
    lapply(seq_len(folds), function(i) {
      inside <- block != i
      W <- parts$W[inside, , drop = FALSE]
      x <- parts$x[inside, , drop = FALSE]
      Y <- des$Y[inside, , drop = FALSE]
      if (nrow(W) <= ncol(W) + ncol(x)) {
        cli_abort(c(
          "Too few observations for the cross-validation of
           {.arg smooth_lambda}.",
          "x" = "Without block {i} of {folds}, horizon {des$h} has
                 {nrow(W)} observation{?s} for {ncol(W) + ncol(x)}
                 regressors.",
          "i" = "Use more {.arg smooth_folds}, so that each block is
                 smaller, reduce {.arg horizons} or {.arg lags}, or fix
                 {.arg smooth_lambda}."
        ), call = call)
      }
      q <- qr(W)
      rx <- qr.resid(q, x)
      ry <- qr.resid(q, Y)
      coef_x <- qr.coef(q, x)
      coef_y <- qr.coef(q, Y)
      coef_x[is.na(coef_x)] <- 0
      coef_y[is.na(coef_y)] <- 0
      Wo <- parts$W[!inside, , drop = FALSE]
      ox <- parts$x[!inside, , drop = FALSE] - Wo %*% coef_x
      oy <- des$Y[!inside, , drop = FALSE] - Wo %*% coef_y
      list(S = crossprod(rx), g = crossprod(rx, ry),
           syy = colSums(oy^2), sxy = crossprod(ox, oy), sxx = crossprod(ox),
           n = sum(!inside))
    })
  })
}

# Controls W and shock x of a design for shock si: the columns before the
# block of the shock with recursive(), the other columns otherwise. With
# iv(), x is the first-stage fitted value, as in the authors' two-stage
# procedure.
smooth_cv_design <- function(des, si, regimes) {
  X <- des$X
  if (!is.null(des$nested)) {
    j <- des$nested$shock_cols[si]
    B <- (j - length(regimes) + 1):j
    return(list(W = X[, seq_len(min(B) - 1), drop = FALSE],
                x = X[, B, drop = FALSE]))
  }
  C <- des$C[, regimes, drop = FALSE]
  cols <- apply(C != 0, 2, which)
  x <- X[, cols, drop = FALSE]
  if (!is.null(des$Z)) x <- qr.fitted(qr(des$Z), x)
  list(W = X[, -cols, drop = FALSE], x = x)
}

# Mean over the blocks of the mean squared prediction error over all
# horizons, for each lambda. In each block the penalty is that of the full
# sample times (K - 1) / K, as in lproj.cv().
smooth_cv_errors <- function(stats, k, h, B, P, pen, grid, folds) {
  rows <- h + 1
  b <- nrow(stats[[1]][[1]]$S)
  nb <- ncol(B)
  per_fold <- vapply(seq_len(folds), function(i) {
    st <- lapply(stats[rows], `[[`, i)
    fam <- list(h = h, S = lapply(st, `[[`, "S"),
                beta = lapply(st, function(s) solve(s$S, s$g[, k])))
    data_part <- smooth_data(fam, B)
    n_out <- sum(vapply(st, `[[`, numeric(1), "n"))
    # Out-of-block squared errors of all horizons at once, from the cross
    # products of the held-out block: sum_h syy - 2 f'sxy + f'sxx f.
    syy <- sum(vapply(st, function(s) s$syy[k], numeric(1)))
    sxy <- t(vapply(st, function(s) s$sxy[, k], numeric(b)))
    sxx <- vapply(st, `[[`, matrix(0, b, b), "sxx")
    dim(sxy) <- c(length(st), b)
    dim(sxx) <- c(b, b, length(st))
    vapply(grid, function(l) {
      f <- smooth_solve(data_part, P, pen * (folds - 1) / folds, l, fam,
                        B)$irf
      quad <- 0
      for (a in seq_len(b)) for (c in seq_len(b)) {
        quad <- quad + sum(f[, a] * f[, c] * sxx[a, c, ])
      }
      (syy - 2 * sum(f * sxy) + quad) / n_out
    }, numeric(1))
  }, numeric(length(grid)))
  rowMeans(matrix(per_fold, nrow = length(grid)))
}


# Reporting -----------------------------------------------------------------------

# One row per family: the chosen unit-free lambda, the mean square s of the
# shock net of the controls (lambda * s is the value in the R code of
# Barnichon and Brownlees 2019) and the horizons smoothed.
smooth_lambda_table <- function(families, K) {
  data.frame(
    outcome = vapply(families, `[[`, character(1), "outcome"),
    shock   = vapply(families, `[[`, character(1), "shock"),
    lambda  = vapply(families, `[[`, numeric(1), "lambda"),
    shock_ms = vapply(families, `[[`, numeric(1), "scale"),
    h_first = vapply(families, function(f) min(f$h), integer(1)),
    h_last  = vapply(families, function(f) max(f$h), integer(1)),
    cv_error = vapply(families, function(f) {
      if (is.null(f$cv)) NA_real_ else min(f$cv)
    }, numeric(1))
  )
}

warn_lambda_edge <- function(families, grid, call) {
  at <- vapply(families, function(f) {
    paste0(f$outcome, " to ", f$shock, " (",
           if (f$lambda == min(grid)) "smallest" else "largest", ")")
  }, character(1))
  cli::cli_warn(c(
    "Cross-validation chose {.arg smooth_lambda} at the end of the grid.",
    "x" = "{cli::qty(length(at))}Response{?s}: {at}.",
    "i" = "A value beyond the grid may predict better. Extend the grid with
           {.code lp_options(smooth_lambda = )}."
  ), call = call)
}

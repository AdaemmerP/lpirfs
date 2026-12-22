# Wild cluster bootstrap for panels.
#
# The wild cluster bootstrap-t with the null hypothesis imposed (Cameron,
# Gelbach and Miller 2008), with bands from inverting the bootstrap test
# (Roodman, Nielsen, MacKinnon and Webb 2019, Section 3.5). It keeps the
# regressors and multiplies the residuals of the model under the null by one
# random weight per cluster, so that the bootstrap reproduces how the
# clustered standard errors behave when few clusters drive the estimate,
# such as few treated units (MacKinnon and Webb 2017). Imposing the null
# makes the tests more reliable than resampling the unrestricted residuals
# (MacKinnon, Nielsen and Webb 2023, Section 5).
#
# For a test of beta = beta0 on the coefficient of the shock, everything the
# bootstrap needs is linear in the weights and in beta0 (Roodman et al.
# 2019, Appendix A). Per regression, R computes the cluster sums that do
# not depend on the weights; C++ (src/wild_boot.cpp) turns each replication
# into five numbers, from which the p-value at any beta0 follows. The same
# weights serve all horizons, so the replications keep the joint
# distribution of the responses.


# Weights ------------------------------------------------------------------------

# Rademacher weights (Cameron, Gelbach and Miller 2008) and the six-point
# weights of Webb (2023, eq. 7), as values indexed by the codes 0, 1, ...
wild_values <- function(weights) {
  switch(weights,
    rademacher = c(-1, 1),
    webb = c(-sqrt(1.5), -1, -sqrt(0.5), sqrt(0.5), 1, sqrt(1.5))
  )
}

# Codes of the weights, a G x B raw matrix. With Rademacher weights and
# 2^G <= B, all 2^G sign vectors are used once instead of random draws, as
# boottest does (MacKinnon, Nielsen and Webb 2023, p. 288). Otherwise column
# b holds the draws of replication b from the user's random number stream:
# the same numbers as matrix(sample.int(k, G * B, TRUE), G, B), drawn in
# blocks of columns to limit memory.
wild_draws <- function(G, B, weights) {
  values <- wild_values(weights)
  k <- length(values)
  if (weights == "rademacher" && G <= 30 && 2^G <= B) {
    B <- as.integer(2^G)
    codes <- vapply(seq_len(G), function(g) {
      as.integer(((seq_len(B) - 1L) %/% 2^(g - 1L)) %% 2L)
    }, integer(B))
    W <- matrix(as.raw(t(codes)), G, B)
    return(list(W = W, values = values, reps = B, enumerated = TRUE))
  }
  W <- matrix(as.raw(0), G, B)
  block <- max(1L, floor(1e7 / G))
  for (from in seq(1L, B, by = block)) {
    cols <- from:min(B, from + block - 1L)
    W[, cols] <- as.raw(sample.int(k, G * length(cols), replace = TRUE) - 1L)
  }
  list(W = W, values = values, reps = B, enumerated = FALSE)
}


# Pieces of one regression ----------------------------------------------------------

# The sums of one regression that do not depend on the weights. With the
# demeaned regressors X = [d, Z], the shock d and the outcomes Y, the
# residuals under beta = beta0 are u0 - beta0 u1 with u0 = M_Z Y and
# u1 = M_Z d, and a = u1 / u1'u1 gives the estimate a'Y. For cluster g,
#   lambda_g = sum_{i in g} a_i u_i,
# and the scores of the bootstrap residuals are K w with
#   K = diag(lambda) - SQa SQu' - CTa Q CTu'
# (Roodman et al. 2019, eq. 62): SQ are cluster sums of a or u times an
# orthonormal basis of X, and CT cross-tabulations of a or u by cluster and
# fixed-effect group, needed when that group cuts across the clusters. Q is
# the inverse of the group sizes, or with two-way fixed effects the
# generalized inverse of D_T' M_U D_T; the unit effects drop out because
# they lie within the clusters.
#
# Returns NULL when the shock has no variation net of the other regressors.
# `keys` name the outcomes, `scale` converts to the reported units.
wild_regression <- function(des, fit, V, spec, keys, scale = 1) {
  X <- des$X
  Y <- des$Y
  j <- which(des$C[, 1] != 0)
  d <- X[, j]
  Z <- X[, -j, drop = FALSE]
  if (ncol(Z) > 0) {
    qz <- qr(Z)
    u1 <- qr.resid(qz, d)
    U0 <- qr.resid(qz, Y)
    Qz <- qr.Q(qz)[, seq_len(qz$rank), drop = FALSE]
  } else {
    u1 <- d
    U0 <- Y
    Qz <- matrix(0, nrow(X), 0)
  }
  U0 <- as.matrix(U0)
  ss <- sum(u1^2)
  if (!(ss > 1e-14 * sum(d^2)) || ss == 0) return(NULL)
  a <- u1 / ss
  Qx <- cbind(Qz, u1 / sqrt(ss))

  values <- sort(unique(des$cluster))
  loc <- match(des$cluster, values)
  G <- length(values)
  k <- ncol(Y)
  r <- ncol(Qx)

  # All cluster sums in one pass: SQ of a, u1 and each outcome, then the
  # lambdas
  S <- rowsum(cbind(a * Qx, u1 * Qx, U0[, rep(seq_len(k), each = r)] *
                      Qx[, rep(seq_len(r), k)], a * u1, a * U0),
              loc, reorder = TRUE)
  block <- function(i) S[, (i - 1) * r + seq_len(r), drop = FALSE]
  lam <- S[, (2 + k) * r + seq_len(1 + k), drop = FALSE]

  ft <- wild_fe_term(des, spec, loc, G)
  CT <- if (!is.null(ft)) crosstab(cbind(a, u1, U0), loc, ft$level, G, ft$L)
  ct <- function(i) if (is.null(ft)) NULL else CT[[i]]
  LA <- cbind(block(1), if (!is.null(ft)) CT[[1]] %*% ft$Q)
  RU1 <- cbind(block(2), ct(2))
  RU0 <- array(0, c(G, ncol(LA), k))
  for (o in seq_len(k)) RU0[, , o] <- cbind(block(2 + o), ct(2 + o))

  n <- nrow(X)
  m <- fit$m[1]
  f <- (n - 1) / (n - m - (des$k_fe_cluster %||% 0)) * G / (G - 1)
  list(
    cpp = list(lam1 = unname(lam[, 1]), LA = unname(LA), RU1 = unname(RU1),
               lam0 = unname(lam[, -1, drop = FALSE]), RU0 = RU0),
    clusters = values,
    keys = keys,
    est = unname(fit$estimate[1, ]),
    se = sqrt(unname(V[1, 1, ])),
    f = f,
    scale = scale
  )
}

# The fixed-effect group that cuts across the clusters, with its matrix Q,
# or NULL when the fixed effects lie within the clusters (or there are
# none). Two-way fixed effects need clusters that contain whole units,
# which resolve_spec() checks.
wild_fe_term <- function(des, spec, loc, G) {
  fe <- spec@panel@fe
  if (fe == "none") return(NULL)
  group <- switch(fe, individual = des$unit, time = , twoways = des$period)
  if (fe != "twoways" && is_nested(group, des$cluster)) return(NULL)
  level <- match(group, sort(unique(group)))
  L <- max(level)
  size <- tabulate(level, L)
  if (fe != "twoways") {
    return(list(level = level, L = L, Q = diag(1 / size, L)))
  }
  # D_T' M_U D_T = diag(n_t) - B' diag(1 / n_j) B, with B the counts of
  # unit j in period t.
  unit <- match(des$unit, unique(des$unit))
  Bm <- crosstab(rep(1, length(unit)), unit, level, max(unit), L)[[1]]
  M <- diag(size, L) - crossprod(Bm, Bm / tabulate(unit))
  e <- eigen(M, symmetric = TRUE)
  keep <- e$values > 1e-10 * max(e$values)
  Q <- e$vectors[, keep, drop = FALSE] %*%
    (t(e$vectors[, keep, drop = FALSE]) / e$values[keep])
  list(level = level, L = L, Q = Q)
}

# Sums of the columns of v by row group g (1..G) and column group l (1..L):
# a G x L matrix for a vector v.
crosstab <- function(v, g, l, G, L) {
  v <- as.matrix(v)
  cell <- g + (l - 1L) * G
  present <- sort(unique(cell))
  s <- rowsum(v, match(cell, present), reorder = TRUE)
  lapply(seq_len(ncol(v)), function(i) {
    out <- matrix(0, G, L)
    out[present] <- s[, i]
    out
  })
}


# Replications ---------------------------------------------------------------------

# Bootstrap of a fitted lp() from the pieces of its regressions (and of the
# pooled windows of diff_in_diff()): one set of weights for all clusters,
# the replications in C++, the variance pieces scaled like the analytic
# variance.
wild_inference <- function(fit, regs, pooled = list(), call = rlang::caller_env()) {
  spec <- fit@spec
  all <- c(regs, pooled)
  all <- all[!vapply(all, is.null, logical(1))]
  clusters <- sort(unique(unlist(lapply(all, `[[`, "clusters"))))
  B <- spec@options@boot_reps
  dr <- wild_draws(length(clusters), B, spec@options@boot_weights)

  cpp <- lapply(all, function(r) {
    c(list(idx = match(r$clusters, clusters) - 1L), r$cpp)
  })
  res <- if (length(cpp) > 0) {
    wild_boot_cpp(cpp, dr$W, dr$values, spec@options@threads)
  } else {
    list()
  }
  pieces <- list()
  for (j in seq_along(all)) {
    r <- all[[j]]
    for (o in seq_along(r$keys)) {
      P <- matrix(res[[j]][, , o], ncol = 5)
      P[, 3:5] <- P[, 3:5] * r$f
      pieces[[r$keys[o]]] <- list(P = P, est = r$est[o], se = r$se[o],
                                  scale = r$scale)
    }
  }
  fit@bootstrap <- list(scheme = "wild_cluster",
                        weights = spec@options@boot_weights, reps = dr$reps,
                        enumerated = dr$enumerated,
                        clusters = length(clusters), pieces = pieces,
                        failed = 0L)
  note_wild_sets(fit)
  fit
}

wild_key <- function(outcome, h) paste(outcome, h, sep = "\r")


# Bands ------------------------------------------------------------------------------

# Band of one response at level 1 - alpha, in reported units: the values not
# rejected by the bootstrap test, with a flag for a rejected value inside.
wild_interval <- function(pc, alpha) {
  ci <- wild_confint_cpp(pc$P, pc$est, pc$se, alpha)
  c(ci[1:2] * pc$scale, ci[3])
}

# Lower and upper limits of the bands of all responses. Responses set rather
# than estimated keep the estimate as their band, as with analytic bands.
wild_limits <- function(x, level) {
  irf <- x@irf
  low <- high <- irf$estimate
  pieces <- x@bootstrap$pieces
  key <- wild_key(irf$outcome, irf$h)
  for (i in seq_len(nrow(irf))) {
    pc <- pieces[[key[i]]]
    if (is.na(irf$estimate[i]) || is.na(irf$std.error[i])) {
      low[i] <- high[i] <- NA_real_
    } else if (!is.null(pc) && irf$std.error[i] > 0) {
      ci <- wild_interval(pc, 1 - level)
      low[i] <- ci[1]
      high[i] <- ci[2]
    }
  }
  list(low = low, high = high)
}

# Bands of the pooled windows of diff_in_diff().
wild_pooled_limits <- function(x, pooled, level) {
  low <- high <- pooled$estimate
  pieces <- x@bootstrap$pieces
  key <- wild_key(pooled$outcome, paste("pooled", pooled$window))
  for (i in seq_len(nrow(pooled))) {
    pc <- pieces[[key[i]]]
    if (is.na(pooled$estimate[i]) || is.na(pooled$std.error[i])) {
      low[i] <- high[i] <- NA_real_
    } else if (!is.null(pc) && pooled$std.error[i] > 0) {
      ci <- wild_interval(pc, 1 - level)
      low[i] <- ci[1]
      high[i] <- ci[2]
    }
  }
  list(low = low, high = high)
}

# Bands at the levels of lp() that are unbounded or contain rejected values.
# Unbounded bands arise when the bootstrap cannot rule out any value, as
# with very few treated clusters (MacKinnon and Webb 2017); a rejected value
# inside means the band is the smallest interval around the accepted set.
note_wild_sets <- function(x) {
  irf <- x@irf
  pieces <- x@bootstrap$pieces
  key <- wild_key(irf$outcome, irf$h)
  unbounded <- gaps <- character(0)
  for (l in x@spec@level) {
    for (i in seq_len(nrow(irf))) {
      pc <- pieces[[key[i]]]
      if (is.null(pc) || is.na(irf$std.error[i]) || irf$std.error[i] <= 0) next
      ci <- wild_interval(pc, 1 - l)
      label <- paste0(irf$outcome[i], " at h = ", irf$h[i])
      if (any(is.infinite(ci[1:2]))) unbounded <- c(unbounded, label)
      if (ci[3] > 0) gaps <- c(gaps, label)
    }
  }
  unbounded <- unique(unbounded)
  gaps <- unique(gaps)
  if (length(unbounded) > 0) {
    cli::cli_inform(c(
      "i" = "The bootstrap band{?s} of {unbounded} {?is/are} unbounded.",
      " " = "The wild cluster bootstrap rejects no value there, which
             happens with very few treated or control clusters."
    ))
  }
  if (length(gaps) > 0) {
    cli::cli_inform(c(
      "i" = "The bootstrap band{?s} of {gaps} {?contains/contain} values
             that the bootstrap test rejects.",
      " " = "{cli::qty(length(gaps))}The band{?s} shown {?is/are} the
             smallest interval around the values the test does not reject."
    ))
  }
  invisible()
}

# The line of print(): scheme, weights, replications and clusters.
wild_label <- function(bt) {
  w <- if (bt$weights == "webb") "Webb weights" else "Rademacher weights"
  reps <- if (isTRUE(bt$enumerated)) {
    sprintf("all %d sign vectors", bt$reps)
  } else {
    sprintf("%d replications", bt$reps)
  }
  sprintf("Bootstrap: wild cluster bootstrap-t with the null imposed, %s, %s, %d clusters",
          w, reps, bt$clusters)
}

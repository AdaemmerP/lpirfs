# Bootstrap bands for local projections.
#
# Percentile-t bands from a recursive VAR bootstrap (Kilian 1998; Montiel
# Olea and Plagborg-Moller 2021, Section 5; Montiel Olea, Plagborg-Moller,
# Qian and Wolf 2026, Supplemental Appendix B):
#
# 1. For each group of outcomes that share an equation, a VAR(p) with a
#    constant in the variables of the equation, in the order of
#    identification. Its slopes get the bias correction of Pope (1990).
# 2. The responses of this VAR are the true values in the bootstrap world.
# 3. Bootstrap data from the VAR with residual vectors drawn i.i.d. with
#    replacement and an initial block of p rows of the data (Kilian 1998,
#    Section III.B and footnote 9).
# 4. The same lp() specification on each bootstrap sample, with the bias
#    correction, the shock matrix of Jorda (2005) and the standard deviation
#    of the shock estimated again; t statistics centered at the VAR response.
# 5. Bands estimate - std.error * quantiles of the t statistics.
#
# The random numbers come from the user's stream, drawn in R; the
# replications run in C++ (src/lp_boot.cpp) and do not depend on the number
# of threads. Whole residual vectors keep the correlation of the residuals
# within a period, on which responses to orthogonalized and observed shocks
# depend; scaling each period's residuals by a random weight (the wild
# bootstrap) covers responses to reduced-form innovations only (Montiel
# Olea, Plagborg-Moller, Qian and Wolf 2026, Section VI.A, p. 140).


# Bootstrap setup ----------------------------------------------------------------

# Variables of the VAR for the outcomes of one design group, in the order of
# identification: contemporaneous controls, the shock or the ordering, the
# outcomes not yet included, the controls. Only the order up to the shock
# matters for its response.
boot_variables <- function(type, outcomes, shock, order, controls,
                           contemporaneous) {
  system <- if (type == "observed") shock else order
  unique(c(contemporaneous, system, outcomes, controls))
}

# One VAR and its plan per group of outcomes with the same equation.
boot_setup <- function(spec, p, call = rlang::caller_env()) {
  lapply(design_frames(spec, p, merge = FALSE), function(g) {
    boot_group(spec, p, g, call)
  })
}

boot_group <- function(spec, p, g, call) {
  # resolve_spec() requires the same lag length for all groups.
  p <- lag_vector(p)[["default"]]
  type <- identification_type(spec@identify)
  vars <- boot_variables(type, g$outcomes, spec@shock, spec@order,
                         spec@controls, spec@contemporaneous)
  # Leading and trailing missing values are cut; resolve_spec() has checked
  # that none lie in between.
  complete <- which(stats::complete.cases(spec@data[vars]))
  span <- complete[1]:complete[length(complete)]
  Z <- as.matrix(spec@data[span, vars, drop = FALSE])
  dimnames(Z) <- list(NULL, vars)

  gspec <- spec
  gspec@data <- as.data.frame(Z)
  # Bootstrap data have no gaps: long differences are sums of the first
  # differences of the VAR
  gspec@outcome_level <- character(0)
  gspec@outcome <- g$outcomes
  gspec@lags <- lag_lengths(p)
  gspec@inference <- "analytic"
  gspec@bands <- "pointwise"

  var <- var_fit(Z, p, call)
  A <- var_pope(var$A, var$sigma, nrow(Z))
  plan <- boot_plan(gspec, p, vars, type)
  truth <- boot_truth(A, var$res, vars, gspec, type, call)
  list(spec = gspec, vars = vars, Z = Z, A = A, c = var$c,
       U = sweep(var$res, 2, colMeans(var$res)), plan = plan,
       keys = plan$keys, truth = truth)
}

# VAR(p) with a constant by least squares, as var_estim.m of the Primer's
# code: regressors (z[t-1], ..., z[t-p], 1), residual covariance with the
# divisor T - p - (np + 1) for the bias correction.
var_fit <- function(Z, p, call) {
  T <- nrow(Z)
  n <- ncol(Z)
  lags <- lapply(seq_len(p), function(l) Z[(p + 1 - l):(T - l), , drop = FALSE])
  X <- cbind(do.call(cbind, lags), 1)
  Y <- Z[(p + 1):T, , drop = FALSE]
  q <- qr(X)
  if (q$rank < ncol(X) || nrow(X) <= ncol(X)) {
    cli_abort(c(
      "The VAR of the bootstrap cannot be estimated.",
      "x" = "Its {ncol(X)} regressors are collinear or exceed the
             {nrow(X)} observations.",
      "i" = "Check the variables for linear dependence, or reduce
             {.arg lags}."
    ), call = call)
  }
  coef <- qr.coef(q, Y)
  res <- qr.resid(q, Y)
  list(A = t(coef[seq_len(n * p), , drop = FALSE]),
       c = unname(coef[n * p + 1, ]),
       res = unname(res),
       sigma = crossprod(res) / (nrow(res) - ncol(X)))
}

companion <- function(A) {
  n <- nrow(A)
  np <- ncol(A)
  rbind(A, cbind(diag(np - n), matrix(0, np - n, n)))
}

spectral_radius <- function(M) {
  max(Mod(eigen(M, only.values = TRUE)$values))
}

# Bias correction of the VAR slopes A (n x np) for the least-squares
# estimator with a constant (Pope 1990, Theorem 2, eq. 9, p. 253), applied
# to the companion form as in var_biascorr.m of the Primer's code:
#
#   b = G [(I - A')^{-1} + A' (I - A'^2)^{-1} + sum_l l (I - l A')^{-1}]
#         Gamma_0^{-1},
#
# with l the eigenvalues of A, G the covariance of the companion
# innovation and Gamma_0 that of the companion state; the corrected slopes
# are A + b / T. As in Kilian (1998, Section III.B, step 1b, p. 220), a VAR
# that is not stationary is left uncorrected, and a correction that would
# make it nonstationary is shrunk in steps of 0.01 until it is not.
var_pope <- function(A, sigma, T) {
  n <- nrow(A)
  np <- ncol(A)
  comp <- companion(A)
  if (spectral_radius(comp) > 1) return(A)
  G <- matrix(0, np, np)
  G[seq_len(n), seq_len(n)] <- sigma
  gamma0 <- lyapunov(comp, G)
  I <- diag(np)
  At <- t(comp)
  # X / Y in Matlab is X Y^{-1}
  aux <- solve(I - At) + t(solve(t(I - At %*% At), t(At)))
  for (l in eigen(comp, only.values = TRUE)$values) {
    aux <- aux + l * solve(I - l * At)
  }
  b <- Re(G %*% t(solve(t(gamma0), t(aux))))
  corr <- comp + b / T
  delta <- 1
  while (spectral_radius(corr) > 1 && delta > 0) {
    delta <- delta - 0.01
    corr <- comp + delta * b / T
  }
  corr[seq_len(n), , drop = FALSE]
}

# Solution of Gamma = A Gamma A' + G for a stable A: the sum of
# A^j G A'^j over j >= 0, accumulated by repeated squaring of A.
lyapunov <- function(A, G) {
  X <- G
  Ak <- A
  for (i in seq_len(100)) {
    inc <- Ak %*% X %*% t(Ak)
    X <- X + inc
    if (max(abs(inc)) <= .Machine$double.eps * max(abs(X))) break
    Ak <- Ak %*% Ak
  }
  X
}

# Reduced-form responses Theta_0, ..., Theta_H of the VAR with slopes A.
var_responses <- function(A, H) {
  n <- nrow(A)
  p <- ncol(A) / n
  Theta <- vector("list", H + 1)
  Theta[[1]] <- diag(n)
  for (h in seq_len(H)) {
    S <- matrix(0, n, n)
    for (l in seq_len(min(h, p))) {
      S <- S + A[, (l - 1) * n + seq_len(n), drop = FALSE] %*% Theta[[h - l + 1]]
    }
    Theta[[h + 1]] <- S
  }
  Theta
}

# Responses of the bootstrap VAR, the true values in the bootstrap world,
# in the order of the plan's targets (horizon, shock, outcome). The shock
# is column s of the lower Cholesky factor P of the residual covariance
# u'u / (T - p), in the order of identification. When the VAR is the true
# process, the local projection estimates this response (Plagborg-Moller
# and Wolf 2021). Its size follows lp(): one unit of the shock variable,
# P[s, s] for the orthogonalized innovation of recursive(), or the
# population standard deviation of an observed shock in the VAR.
boot_truth <- function(A, res, vars, spec, type, call) {
  H <- spec@horizons
  P <- t(chol(crossprod(res) / nrow(res)))
  Theta <- var_responses(A, H)
  js <- match(spec@shock, vars)
  size <- 1 / diag(P)[js]
  if (spec@shock_size == "sd") {
    size <- rep(1, length(js))
    if (type == "observed") {
      comp <- companion(A)
      if (spectral_radius(comp) >= 1) {
        cli_abort(c(
          "{.code shock_size = \"sd\"} with an observed shock needs a
           stationary VAR for the bootstrap.",
          "x" = "The VAR of the bootstrap is not stationary, so the standard
                 deviation of {.var {spec@shock}} is not defined in it.",
          "i" = "Use {.code shock_size = \"unit\"}."
        ), call = call)
      }
      np <- ncol(A)
      n <- nrow(A)
      G <- matrix(0, np, np)
      G[seq_len(n), seq_len(n)] <- crossprod(res) / nrow(res)
      size <- sqrt(lyapunov(comp, G)[js, js]) / P[js, js]
    }
  }
  ks <- match(spec@outcome, vars)
  out <- array(NA_real_, c(length(ks), length(js), H + 1))
  for (h in 0:H) {
    R <- Theta[[h + 1]] %*% P[, js, drop = FALSE]
    out[, , h + 1] <- R[ks, , drop = FALSE] * rep(size, each = length(ks))
  }
  if (spec@transform %in% c("cumulative", "long_diff") && H > 0) {
    out <- aperm(apply(out, c(1, 2), cumsum), c(2, 3, 1))
  }
  as.vector(out)
}


# Plan of the replications ------------------------------------------------------

# Everything the C++ core needs to repeat lp() on bootstrap data of one
# group, taken from the designs that lp() builds on the data of the group:
# the columns of the regressors (variable and lag), the rows per horizon,
# the position of the shocks, the variance estimator, the size of the shock
# and the controls of the bias correction. Indices are 0-based.
boot_plan <- function(gspec, p, vars, type) {
  H <- gspec@horizons
  fr <- design_frames(gspec, p)
  X <- fr[[1]]$X
  cols <- colnames(X)
  ls <- fr[[1]]$ls
  xvar <- c(-1L, match(ls$var, vars) - 1L)
  xlag <- c(0L, as.integer(ls$lag))
  shocks <- gspec@shock
  outcomes <- gspec@outcome
  order <- gspec@order

  d <- if (type == "recursive_jorda") {
    matrix(1, length(order), length(shocks), dimnames = list(order, shocks))
  }
  rows <- if (gspec@options@sample == "fixed") fixed_rows(gspec, p, d, fr)
  lo <- hi <- rep(-1L, H + 1)
  des0 <- NULL
  for (h in 0:H) {
    des <- build_designs(gspec, h, p, d, rows, fr)
    if (length(des) == 0) next
    tm <- des[[1]]$time
    lo[h + 1] <- tm[1] - 1L
    hi[h + 1] <- tm[length(tm)] - 1L
    if (h == 0) des0 <- des[[1]]
  }

  plan <- list(
    p = as.integer(p), H = as.integer(H), xvar = xvar, xlag = xlag,
    out = match(outcomes, vars) - 1L,
    # Long differences sum the first differences in the data (transforms.R)
    transform = if (gspec@transform == "level") 0L else 2L,
    offset = if (type == "recursive_jorda") -1L else 0L,
    lo = lo, hi = hi, ns = length(shocks), nk = length(outcomes),
    type = 0L, shock_col = integer(0), out_col = integer(0),
    lag1_col = integer(0), ord = integer(0), shock_ord = integer(0),
    out_ord = integer(0), d_lo = -1L, d_hi = -1L,
    scale = 0L, scale_var = -1L, sxvar = integer(0), sxlag = integer(0),
    s_shock_col = integer(0), s_lo = -1L, s_hi = -1L,
    bias = S7::S7_inherits(gspec@estimator, lp_bias_corrected),
    controls = list()
  )
  plan[c("vcov", "nw_lag")] <- boot_vcov_code(gspec@vcov)

  if (type == "observed") {
    # The shock as the last column: its coefficient is then the last
    # element of the nested QR.
    j <- match(shocks, cols)
    perm <- c(setdiff(seq_along(cols), j), j)
    plan$xvar <- xvar[perm]
    plan$xlag <- xlag[perm]
    plan$shock_col <- length(cols) - 1L
    plan$out_col <- rep(-1L, length(outcomes))
    if (plan$bias) {
      plan$controls <- list(match(bias_controls(des0, 1), perm) - 1L)
    }
  } else if (type == "recursive_controls") {
    plan$shock_col <- as.integer(des0$nested$shock_cols) - 1L
    oc <- des0$nested$outcome_cols
    plan$out_col <- ifelse(is.na(oc), -1L, as.integer(oc) - 1L)
    if (plan$bias) {
      plan$controls <- lapply(seq_along(shocks), function(si) {
        as.integer(bias_controls(des0, si)) - 1L
      })
    }
  } else {
    plan$type <- 1L
    plan$lag1_col <- match(paste0(order, "_l1"), cols) - 1L
    plan$ord <- match(order, vars) - 1L
    plan$shock_ord <- match(shocks, order) - 1L
    plan$out_ord <- match(outcomes, order) - 1L
    # The VAR of the shock matrix has the regressors of the projections.
    Xd <- regressor_matrix(gspec@data, lag_spec(gspec, order[1], p),
                           "constant")
    keep <- which(stats::complete.cases(Xd, gspec@data[order]))
    plan$d_lo <- keep[1] - 1L
    plan$d_hi <- keep[length(keep)] - 1L
  }

  if (gspec@shock_size == "sd") {
    if (type == "observed") {
      plan$scale <- 1L
      plan$scale_var <- match(shocks, vars) - 1L
    } else if (type == "recursive_controls") {
      plan$scale <- 2L
      ls_s <- lag_spec(gspec, order[1], p)
      Xs <- regressor_matrix(gspec@data, ls_s, "constant")
      keep <- stats::complete.cases(Xs)
      if (!is.null(rows)) keep <- keep & seq_len(nrow(Xs)) %in% rows
      keep <- which(keep)
      plan$sxvar <- c(-1L, match(ls_s$var, vars) - 1L)
      plan$sxlag <- c(0L, as.integer(ls_s$lag))
      plan$s_shock_col <- match(shocks, colnames(Xs)) - 1L
      plan$s_lo <- keep[1] - 1L
      plan$s_hi <- keep[length(keep)] - 1L
    } else {
      plan$scale <- 3L
    }
  }

  plan$keys <- paste(rep(outcomes, times = (H + 1) * length(shocks)),
                     rep(rep(shocks, each = length(outcomes)), times = H + 1),
                     rep(0:H, each = length(shocks) * length(outcomes)),
                     sep = "\r")
  plan
}

boot_vcov_code <- function(vcov) {
  if (S7::S7_inherits(vcov, lp_vcov_hc)) {
    return(list(if (vcov@type == "HC0") 0L else 1L, -1L))
  }
  if (S7::S7_inherits(vcov, lp_vcov_iid)) return(list(2L, -1L))
  list(3L, if (is.null(vcov@lag)) -1L else as.integer(vcov@lag))
}


# Replications ------------------------------------------------------------------

# Random numbers for B replications from the user's stream, per group: the
# first row of the initial block among the T - p + 1 blocks of p rows, and
# T - p residual indices per replication. 0-based.
boot_draws <- function(setup, B) {
  lapply(setup, function(g) {
    n_res <- nrow(g$U)
    init <- sample.int(n_res + 1L, B, replace = TRUE) - 1L
    idx <- sample.int(n_res, n_res * B, replace = TRUE) - 1L
    list(init = init, idx = matrix(idx, n_res, B))
  })
}

boot_run <- function(setup, draws, threads = 1L, keep_data = FALSE) {
  B <- length(draws[[1]]$init)
  groups <- Map(function(g, d) {
    c(g$plan[setdiff(names(g$plan), "keys")],
      list(Z = g$Z, A = g$A, c = g$c, U = g$U, init = d$init, idx = d$idx))
  }, setup, draws)
  lp_boot_cpp(groups, as.integer(B), as.integer(threads), keep_data)
}

# The same estimates and standard errors from lp() itself on bootstrap data
# Y of group g, in the order of the plan's targets. The C++ core is checked
# against this.
boot_reference <- function(g, Y) {
  gs <- g$spec
  gs@data <- stats::setNames(as.data.frame(Y), g$vars)
  fit <- estimate_lp(gs, quote(lp()))
  irf <- fit@irf
  i <- match(g$keys, paste(irf$outcome, irf$shock, irf$h, sep = "\r"))
  list(est = irf$estimate[i], se = irf$std.error[i])
}

# Bootstrap of a fitted lp(): t statistics of all replications, centered at
# the responses of the bootstrap VAR. Replications in which a regression is
# rank deficient are left out.
boot_inference <- function(fit, p, call = rlang::caller_env()) {
  spec <- fit@spec
  B <- spec@options@boot_reps
  setup <- boot_setup(spec, p, call)
  draws <- boot_draws(setup, B)
  res <- boot_run(setup, draws, spec@options@threads)

  ok <- Reduce(`&`, lapply(res, `[[`, "ok"))
  failed <- sum(!ok)
  check_failed_reps(failed, B, call)

  irf <- fit@irf
  key <- paste(irf$outcome, irf$shock, irf$h, sep = "\r")
  tstat <- matrix(NA_real_, sum(ok), nrow(irf))
  truth <- rep(NA_real_, nrow(irf))
  for (g in seq_along(setup)) {
    i <- match(setup[[g]]$keys, key)
    truth[i] <- setup[[g]]$truth
    est <- res[[g]]$est[ok, , drop = FALSE]
    se  <- res[[g]]$se[ok, , drop = FALSE]
    tstat[, i] <- (est - rep(setup[[g]]$truth, each = nrow(est))) / se
  }
  # Responses that are set rather than estimated have no t statistic. With
  # an observed shock that is also the outcome, the impact response is one
  # and its standard error rounding noise.
  set <- !in_family(irf) | irf$std.error <= 1e-10 * abs(irf$estimate)
  tstat[, set] <- NA_real_

  fit@bootstrap <- list(t = tstat, truth = truth, scheme = "iid", reps = B,
                        failed = failed)
  dg <- fit@diagnostics
  dkey <- paste(dg$outcome, dg$shock, dg$h, sep = "\r")
  dg$boot.truth <- truth[match(dkey, key)]
  fit@diagnostics <- dg
  fit
}

check_failed_reps <- function(failed, B, call = rlang::caller_env()) {
  if (failed == B) {
    cli_abort(c(
      "All {B} bootstrap replications failed.",
      "x" = "A regression was rank deficient in every bootstrap sample.",
      "i" = "Check the variables for linear dependence, or reduce
             {.arg lags} or {.arg horizons}."
    ), call = call)
  }
  if (failed >= 0.01 * B) {
    cli::cli_warn(c(
      "{failed} of {B} bootstrap replications failed and {?is/are} left out.",
      "i" = "A regression was rank deficient in {?this/these} bootstrap
             sample{?s}; the bands use the other {B - failed}."
    ), call = call)
  }
  invisible()
}


# Bands -------------------------------------------------------------------------

# Quantile of type 5 of the sorted values s (Hyndman and Fan 1996), as
# stats::quantile(type = 5) and quantile() in Matlab and Octave.
quantile5 <- function(s, prob) {
  n <- length(s)
  fuzz <- 4 * .Machine$double.eps
  pos <- 0.5 + prob * n
  j <- floor(pos + fuzz)
  g <- pos - j
  g[abs(g) < fuzz] <- 0
  x <- c(s[1], s, s[n])
  lower <- x[pmin(pmax(j, 0), n + 1) + 1]
  upper <- x[pmin(pmax(j + 1, 0), n + 1) + 1]
  ifelse(g == 0 | lower == upper, lower, (1 - g) * lower + g * upper)
}

# Calibrated tail probability of Montiel Olea and Plagborg-Moller (2019,
# Algorithm 2), applied to the t statistics T (draws x horizons) of one
# family: the largest zeta in [alpha / (2k), alpha / 2] such that at least
# a share 1 - alpha of the draws lie within the zeta and 1 - zeta quantiles
# at all k horizons. The share falls with zeta, so bisection finds it.
boot_zeta <- function(T, alpha) {
  k <- ncol(T)
  B <- nrow(T)
  S <- apply(T, 2, sort)
  need <- (1 - alpha) * B - 1e-8
  covered <- function(z) {
    lo <- vapply(seq_len(k), function(h) quantile5(S[, h], z), numeric(1))
    hi <- vapply(seq_len(k), function(h) quantile5(S[, h], 1 - z), numeric(1))
    inside <- T >= rep(lo, each = B) & T <= rep(hi, each = B)
    sum(rowSums(inside) == k)
  }
  upper <- alpha / 2
  lower <- alpha / (2 * k)
  if (covered(upper) >= need) return(upper)
  if (covered(lower) < need) return(lower)
  for (i in seq_len(60)) {
    mid <- (lower + upper) / 2
    if (covered(mid) >= need) lower <- mid else upper <- mid
  }
  lower
}

# Percentile-t bands: estimate - std.error * q_{1 - zeta} to
# estimate - std.error * q_zeta, with q the quantiles of the t statistics
# (Montiel Olea and Plagborg-Moller 2021, Section 5, step 6). zeta is
# (1 - level) / 2 for pointwise bands and calibrated per family for sup-t
# bands. Responses that are set rather than estimated have no band.
boot_limits <- function(x, level) {
  irf <- x@irf
  tstat <- x@bootstrap$t
  alpha <- 1 - level
  ok <- in_family(irf) & colSums(!is.na(tstat)) > 0
  zeta <- rep(alpha / 2, nrow(irf))
  if (x@spec@bands == "supt") {
    fam <- irf_family(irf)
    for (f in levels(fam)) {
      cols <- which(fam == f & ok)
      if (length(cols) > 1) zeta[cols] <- boot_zeta(tstat[, cols, drop = FALSE], alpha)
    }
  }
  low <- high <- irf$estimate
  for (j in which(ok)) {
    s <- sort(tstat[, j])
    low[j]  <- irf$estimate[j] - irf$std.error[j] * quantile5(s, 1 - zeta[j])
    high[j] <- irf$estimate[j] - irf$std.error[j] * quantile5(s, zeta[j])
  }
  list(low = low, high = high)
}

# Second check for the bootstrap: a line-by-line transcription to R of the
# code that data-raw/make_boot_octave.R runs in Octave, with the same random
# numbers.
#
# Montiel Olea, Plagborg-Moller, Qian and Wolf (2026, NBER Macroeconomics
# Annual 40, 111-152), github.com/ckwolf92/lp_var_nberma (MIT license),
# _estim: var_estim.m, var_biascorr.m, var_ir.m, var_ir_estim.m, var_boot.m
# (block length 1), var_sim.m, linreg.m, lp_ir_estim.m, lp_biascorr.m,
# ir_estim.m (local projections without shrinkage) and boot_ci.m.
#
# Montiel Olea and Plagborg-Moller (2021, Econometrica 89(4), 1789-1823),
# github.com/jm4474/Lag-augmented_LocalProjections (MIT license, commit
# 02e8e65), functions: lp.m, var_ir.m, var_ir_estim.m, var_boot.m
# (homosk = true) and ir_estim.m (lag_aug = true, se_homosk = true).
#
# Run from the package root after make_boot_octave.R:
#
#   Rscript data-raw/make_boot_reference.R
#
# Writes tests/testthat/fixtures/boot_transcription.rds with the layout of
# boot_octave.rds, without the bootstrap data.

octave <- readRDS("tests/testthat/fixtures/boot_octave.rds")
B <- octave$settings$reps
H <- octave$settings$horizons
alphas <- octave$settings$alphas
keep <- octave$settings$keep
horzs <- 0:H

# Draws as in make_boot_octave.R
draws <- function(seed, n_res, groups) {
  set.seed(seed)
  lapply(seq_len(groups), function(g) {
    init <- sample.int(n_res + 1L, B, replace = TRUE) - 1L
    idx <- sample.int(n_res, n_res * B, replace = TRUE) - 1L
    list(init = init, idx = matrix(idx, n_res, B))
  })
}

# --- Shared ---------------------------------------------------------------

# lagmatrix() of Matlab's Econometrics Toolbox
lagmatrix <- function(Y, lags) {
  Y <- as.matrix(Y)
  T <- nrow(Y)
  n <- ncol(Y)
  out <- matrix(NA_real_, T, n * length(lags))
  for (j in seq_along(lags)) {
    L <- lags[j]
    cols <- (j - 1) * n + seq_len(n)
    if (L > 0) out[(L + 1):T, cols] <- Y[1:(T - L), ] else out[, cols] <- Y
  }
  out
}

# linreg.m; the variance only for one equation
linreg <- function(Y, X, se_homosk, no_const = FALSE) {
  Y <- as.matrix(Y)
  T <- nrow(Y)
  X_expand <- if (no_const) X else cbind(X, 1)
  k <- ncol(X_expand)
  betahat <- t(qr.coef(qr(X_expand), Y))
  res <- Y - X_expand %*% t(betahat)
  varcov <- NULL
  if (ncol(Y) == 1) {
    XpXi <- solve(crossprod(X_expand))
    if (se_homosk) {
      varcov <- XpXi * sum(res^2) / T
    } else {
      scores <- X_expand * as.vector(res)
      varcov <- XpXi %*% crossprod(scores) %*% XpXi
    }
    varcov <- T / (T - k) * varcov
  }
  list(betahat = betahat, varcov = varcov, res = res)
}

# var_biascorr.m (identical in both repositories), with Gamma0 from the
# formula in its comment
var_biascorr <- function(A, Sigma, T) {
  n <- nrow(A)
  np <- ncol(A)
  A_comp <- rbind(A, cbind(diag(np - n), matrix(0, np - n, n)))
  if (max(Mod(eigen(A_comp, only.values = TRUE)$values)) > 1) return(A)
  G <- matrix(0, np, np)
  G[1:n, 1:n] <- Sigma
  Gamma0 <- matrix(solve(diag(np^2) - kronecker(A_comp, A_comp), as.vector(G)),
                   np, np)
  I <- diag(np)
  At <- t(A_comp)
  # X / M in Matlab is X M^{-1}
  aux <- solve(I - At) + At %*% solve(I - At %*% At)
  for (lamb in eigen(A_comp, only.values = TRUE)$values) {
    aux <- aux + lamb * solve(I - lamb * At)
  }
  b <- Re(G %*% aux %*% solve(Gamma0))
  A_corr <- A_comp + b / T
  delta <- 1
  while (max(Mod(eigen(A_corr, only.values = TRUE)$values)) > 1 &&
         delta > 0) {
    delta <- delta - 0.01
    A_corr <- A_comp + delta * b / T
  }
  A_corr[1:n, , drop = FALSE]
}

# var_sim.m
var_sim <- function(A, c, U, Y_init) {
  T <- nrow(U)
  n <- ncol(U)
  p <- ncol(A) / n
  Y <- matrix(0, T + p, n)
  Y[1:p, ] <- Y_init[(nrow(Y_init) - p + 1):nrow(Y_init), ]
  for (t in (p + 1):(T + p)) {
    lagged <- as.vector(t(Y[(t - 1):(t - p), , drop = FALSE]))
    Y[t, ] <- c + A %*% lagged + U[t - p, ]
  }
  Y[(p + 1):(T + p), , drop = FALSE]
}

# boot_ci.m, Hall percentile-t interval; quantile() of Matlab and Octave
# is R's type 5 and leaves out NaN (here t = 0 / 0 at h = 0 where the
# response is set)
boot_ci_t <- function(pseudo_truth, estim_data, ses_data, estims_boot,
                      ses_boot, alpha) {
  tstats <- sweep(estims_boot, 2, pseudo_truth) / ses_boot
  q <- apply(tstats, 2, stats::quantile, probs = c(1 - alpha / 2, alpha / 2),
             type = 5, names = FALSE, na.rm = TRUE)
  rbind(estim_data - ses_data * q[1, ], estim_data - ses_data * q[2, ])
}

# --- Primer ---------------------------------------------------------------

# var_estim.m
primer_var_estim <- function(Y, num_lags) {
  T <- nrow(Y)
  Y_lag <- lagmatrix(Y, 0:(num_lags - 1))
  X <- Y_lag[num_lags:(T - 1), , drop = FALSE]
  fit <- linreg(Y[(num_lags + 1):T, , drop = FALSE], X, FALSE)
  Sigmahat <- crossprod(fit$res) / (nrow(fit$res) - ncol(fit$betahat))
  list(A = fit$betahat, Sigma = Sigmahat, res = fit$res)
}

# var_ir.m, responses only
primer_var_ir <- function(A, nu, horzs) {
  n <- nrow(A)
  p <- ncol(A) / n
  irs <- matrix(0, n, length(horzs))
  ir_p <- rbind(diag(n), matrix(0, n * (p - 1), n))
  for (h in 0:max(horzs)) {
    if (h > 0) {
      the_A <- A[, 1:(n * min(h, p)), drop = FALSE]
      the_past_ir <- ir_p[1:(n * min(h, p)), , drop = FALSE]
      the_ir <- the_A %*% the_past_ir
      ir_p <- rbind(the_ir, ir_p[seq_len(nrow(ir_p) - n), , drop = FALSE])
    } else {
      the_ir <- diag(n)
    }
    i <- match(h, horzs)
    if (!is.na(i)) irs[, i] <- the_ir %*% nu
  }
  irs
}

# var_ir_estim.m, responses, coefficients and residuals
primer_var_ir_estim <- function(Y, innov_ind, p, horzs, bias_corr) {
  T <- nrow(Y)
  n <- ncol(Y)
  v <- primer_var_estim(Y, p)
  A <- v$A
  if (bias_corr) A[, 1:(n * p)] <- var_biascorr(A[, 1:(n * p)], v$Sigma, T)
  coef <- linreg(v$res, v$res[, 1:innov_ind, drop = FALSE], TRUE,
                 no_const = TRUE)$betahat
  nu <- coef[, innov_ind]
  list(irs = primer_var_ir(A[, 1:(n * p), drop = FALSE], nu, horzs), A = A,
       res = v$res)
}

# var_boot.m with block length 1: indices drawn as randi([0, T_res - 1])
# plus one, residuals recentred by their mean
primer_var_boot <- function(A, res, Y, p, init, idx) {
  T <- nrow(Y)
  n <- ncol(Y)
  T_res <- nrow(res)
  ind_init <- init + 1
  Y_init <- Y[ind_init:(ind_init + T - T_res - 1), , drop = FALSE]
  c <- A[, ncol(A)]
  res_boot <- sweep(res[idx + 1, , drop = FALSE], 2, colMeans(res))
  rbind(Y_init, var_sim(A[, 1:(n * p), drop = FALSE], c, res_boot, Y_init))
}

# lp_ir_estim.m with EHW standard errors
primer_lp_ir_estim <- function(Y, num_lags, horz, resp_ind, innov_ind) {
  n <- ncol(Y)
  T <- nrow(Y)
  Y_lag <- lagmatrix(Y, 0:num_lags)
  rows <- (num_lags + 1):(T - horz)
  X <- cbind(Y_lag[rows, 1:innov_ind, drop = FALSE],
             Y_lag[rows, (n + 1):ncol(Y_lag), drop = FALSE])
  fit <- linreg(Y[(num_lags + horz + 1):T, resp_ind], X, FALSE)
  c(fit$betahat[1, innov_ind], sqrt(fit$varcov[innov_ind, innov_ind]))
}

# lp_biascorr.m
lp_biascorr <- function(irs, w) {
  irs_hor <- length(irs) - 1
  T <- nrow(w)
  acf_corr <- rep(NA_real_, irs_hor)
  w <- sweep(w, 2, colMeans(w))
  Sigma_0 <- stats::cov(w)
  for (j in seq_len(irs_hor)) {
    Sigma_j <- crossprod(w[1:(T - j), , drop = FALSE],
                         w[(j + 1):T, , drop = FALSE]) / (T - j - 1)
    acf_corr[j] <- 1 + sum(diag(solve(Sigma_0, Sigma_j)))
  }
  irs_corr <- irs
  for (h in seq_len(irs_hor)) {
    irs_corr[h + 1] <- irs[h + 1] +
      (1 / (T - h)) * sum(acf_corr[1:h] * irs_corr[h:1])
  }
  irs_corr
}

# ir_estim.m, local projections without shrinkage: responses and s.e.
primer_ir_estim <- function(Y, p, horzs, resp_ind, innov_ind, bias_corr) {
  out <- vapply(horzs, function(h) {
    primer_lp_ir_estim(Y, p, h, resp_ind, innov_ind)
  }, numeric(2))
  irs <- out[1, ]
  if (bias_corr) {
    w <- cbind(Y[, seq_len(innov_ind - 1), drop = FALSE], lagmatrix(Y, 1:p))
    w <- w[(p + 1):nrow(Y), , drop = FALSE]
    irs <- lp_biascorr(irs, w)
  }
  list(irs = irs, ses = out[2, ])
}

primer_case <- function(Y, p, run, d) {
  v <- primer_var_ir_estim(Y, run$innov, p, horzs, TRUE)
  data <- primer_ir_estim(Y, p, horzs, run$resp, run$innov, run$bc)
  boot <- lapply(seq_len(B), function(b) {
    Yb <- primer_var_boot(v$A, v$res, Y, p, d$init[b], d$idx[, b])
    primer_ir_estim(Yb, p, horzs, run$resp, run$innov, run$bc)
  })
  list(pseudo = v$irs[run$resp, ], estimate = data$irs, std.error = data$ses,
       est = t(vapply(boot, `[[`, numeric(H + 1), "irs")),
       se = t(vapply(boot, `[[`, numeric(H + 1), "ses")))
}

# --- Montiel Olea and Plagborg-Moller (2021) ------------------------------

# lp.m: regression of Y_{t+horz} on Y_t, ..., Y_{t-num_lags} and a constant
mopm_lp <- function(Y, num_lags, horz, resp_ind, se_setting) {
  T <- nrow(Y)
  Y_lag <- lagmatrix(Y, 0:num_lags)
  X <- Y_lag[(num_lags + 1):(T - horz), , drop = FALSE]
  linreg(Y[(num_lags + horz + 1):T, resp_ind, drop = FALSE], X, se_setting)
}

# var_ir.m, reduced form, from horizon 1 (zero at h = 0)
mopm_var_ir <- function(A, horzs) {
  n <- nrow(A)
  p <- ncol(A) / n
  irs <- array(0, c(n, n, length(horzs)))
  ir_p <- rbind(diag(n), matrix(0, n * (p - 1), n))
  for (h in seq_len(max(horzs))) {
    the_A <- A[, 1:(n * min(h, p)), drop = FALSE]
    the_past_ir <- ir_p[1:(n * min(h, p)), , drop = FALSE]
    the_ir <- the_A %*% the_past_ir
    ir_p <- rbind(the_ir, ir_p[seq_len(nrow(ir_p) - n), , drop = FALSE])
    i <- match(h, horzs)
    if (!is.na(i)) irs[, , i] <- the_ir
  }
  irs
}

# var_ir_estim.m with p_estim = p, bias_corr = true
mopm_var_ir_estim <- function(Y, p, horzs) {
  T <- nrow(Y)
  n <- ncol(Y)
  fit <- mopm_lp(Y, p - 1, 1, 1:n, TRUE)
  A <- fit$betahat
  Sigmahat <- crossprod(fit$res) / (nrow(fit$res) - n * p - 1)
  A[, 1:(n * p)] <- var_biascorr(A[, 1:(n * p), drop = FALSE], Sigmahat, T)
  list(irs = mopm_var_ir(A[, 1:(n * p), drop = FALSE], horzs), A = A,
       res = fit$res)
}

# var_boot.m with homosk = true: indices drawn as randi(T_res), no
# recentring
mopm_var_boot <- function(A, res, Y, p, init, idx) {
  T <- nrow(Y)
  n <- ncol(Y)
  T_res <- nrow(res)
  ind_init <- init + 1
  Y_init <- Y[ind_init:(ind_init + T - T_res - 1), , drop = FALSE]
  c <- A[, ncol(A)]
  res_boot <- res[idx + 1, , drop = FALSE]
  rbind(Y_init, var_sim(A[, 1:(n * p), drop = FALSE], c, res_boot, Y_init))
}

# ir_estim.m, local projection with lag_aug = true and se_homosk = true
mopm_ir_estim <- function(Y, p, horzs, resp_var, innov) {
  out <- vapply(horzs, function(h) {
    fit <- mopm_lp(Y, p - 1 + 1, h, resp_var, TRUE)
    c(fit$betahat[1, innov], sqrt(fit$varcov[innov, innov]))
  }, numeric(2))
  list(irs = out[1, ], ses = out[2, ])
}

mopm_case <- function(Y, p, run, d) {
  v <- mopm_var_ir_estim(Y, p, horzs)
  data <- mopm_ir_estim(Y, p, horzs, run$resp, run$innov)
  boot <- lapply(seq_len(B), function(b) {
    Yb <- mopm_var_boot(v$A, v$res, Y, p, d$init[b], d$idx[, b])
    mopm_ir_estim(Yb, p, horzs, run$resp, run$innov)
  })
  list(pseudo = v$irs[run$resp, run$innov, ], estimate = data$irs,
       std.error = data$ses,
       est = t(vapply(boot, `[[`, numeric(H + 1), "irs")),
       se = t(vapply(boot, `[[`, numeric(H + 1), "ses")))
}

# --- Cases ----------------------------------------------------------------

env <- new.env()
load("data/interest_rules_var_data.RData", envir = env)

out <- list()
for (name in c("primer_recursive", "primer_observed", "mopm_jorda",
               "mopm_ar1")) {
  case <- octave[[name]]
  data <- if (name == "mopm_ar1") case$data else env$interest_rules_var_data
  Y <- as.matrix(data[case$vars])
  p <- case$lags
  groups <- max(vapply(case$runs, `[[`, numeric(1), "group"))
  d <- draws(case$seed, nrow(Y) - p, groups)
  stopifnot(identical(lapply(d, function(g) {
    list(init = g$init, idx = colSums(g$idx))
  }), case$draws))
  one <- if (startsWith(name, "primer")) primer_case else mopm_case
  runs <- lapply(case$runs, function(run) {
    r <- one(Y, p, run, d[[run$group]])
    ci <- lapply(alphas, function(a) {
      boot_ci_t(r$pseudo, r$estimate, r$std.error, r$est, r$se, a)
    })
    lower <- sapply(ci, function(x) x[1, ])
    upper <- sapply(ci, function(x) x[2, ])
    colnames(lower) <- colnames(upper) <- paste0("alpha", alphas)
    ref <- run
    # Relative to the scale of each response; the responses at h = 0 that
    # are 0 or 1 by construction differ by rounding.
    s <- pmax(abs(ref$estimate), ref$std.error)
    w <- ref$upper - ref$lower
    diffs <- c(
      pseudo = max(abs(r$pseudo - ref$pseudo)[-1] / max(abs(ref$pseudo))),
      estimate = max(abs(r$estimate - ref$estimate)[-1] / s[-1]),
      boot = max(abs(r$est[1:keep, -1] - ref$est[, -1]) /
                   rep(s[-1], each = keep)),
      se = max(abs(r$se[1:keep, -1] - ref$se[, -1]) /
                 rep(s[-1], each = keep)),
      bands = max(abs(cbind(lower, upper)[-1, ] - cbind(ref$lower, ref$upper)[-1, ]) /
                    cbind(w, w)[-1, ])
    )
    cat(sprintf("%-16s resp %d innov %d bc %-5s %s\n", name, run$resp,
                run$innov, run$bc,
                paste(sprintf("%s %.1e", names(diffs), diffs),
                      collapse = "  ")))
    list(resp = run$resp, innov = run$innov, bc = run$bc, group = run$group,
         pseudo = r$pseudo, estimate = r$estimate, std.error = r$std.error,
         est = r$est[1:keep, , drop = FALSE],
         se = r$se[1:keep, , drop = FALSE], lower = lower, upper = upper)
  })
  out[[name]] <- case[intersect(c("vars", "lags", "seed", "data", "draws"),
                               names(case))]
  out[[name]]$runs <- runs
}
out$settings <- octave$settings[c("horizons", "reps", "alphas", "keep")]
saveRDS(out, "tests/testthat/fixtures/boot_transcription.rds", version = 2)

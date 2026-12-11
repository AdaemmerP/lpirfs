# Second check for the bias correction of Herbst and Johannsen (2024): a
# line-by-line transcription to R of the code of Montiel Olea,
# Plagborg-Moller, Qian and Wolf (2026), github.com/ckwolf92/lp_var_nberma
# (MIT license): the branch of _estim/ir_estim.m for local projections
# without shrinkage, lp_ir_estim.m, linreg.m (point estimates only) and
# lp_biascorr.m. The reference itself is the original code, run in Octave
# by data-raw/make_bc_octave.R; this script repeats the cases there and
# compares.
#
# Run from the package root after make_bc_octave.R:
#
#   Rscript data-raw/make_bc_reference.R
#
# Writes tests/testthat/fixtures/bc_transcription.rds with the same layout
# as bc_octave.rds.

# lagmatrix() of Matlab's Econometrics Toolbox: the lags of all columns,
# grouped by lag, padded with NA.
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

# linreg.m: betahat = (X_expand \ Y)', with the intercept appended
linreg <- function(Y, X, no_const = FALSE) {
  X_expand <- if (no_const) X else cbind(X, 1)
  t(qr.coef(qr(X_expand), Y))
}

# lp_ir_estim.m: X = [Y_lag(p+1:end-horz, 1:innov_ind),
#                     Y_lag(p+1:end-horz, n+1:end)]
lp_ir_estim <- function(Y, num_lags, horz, resp_ind, innov_ind,
                        no_const = FALSE) {
  n <- ncol(Y)
  T <- nrow(Y)
  Y_lag <- lagmatrix(Y, 0:num_lags)
  rows <- (num_lags + 1):(T - horz)
  X <- cbind(Y_lag[rows, 1:innov_ind, drop = FALSE],
             Y_lag[rows, (n + 1):ncol(Y_lag), drop = FALSE])
  betahat <- linreg(Y[(num_lags + horz + 1):T, resp_ind], X, no_const)
  betahat[, innov_ind]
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

# ir_estim.m, estimator 'lp' without shrinkage
ir_estim <- function(Y, p, horzs, resp_ind, innov_ind, bias_corr = TRUE) {
  irs <- vapply(horzs, function(h) {
    lp_ir_estim(Y, p, h, resp_ind, innov_ind)
  }, numeric(1))
  if (bias_corr) {
    w <- cbind(Y[, seq_len(innov_ind - 1), drop = FALSE],
               lagmatrix(Y, 1:p))
    w <- w[(p + 1):nrow(Y), , drop = FALSE]
    irs <- lp_biascorr(irs, w)
  }
  irs
}

octave <- readRDS("tests/testthat/fixtures/bc_octave.rds")
env <- new.env()
load("data/interest_rules_var_data.RData", envir = env)
load("data/us_macro.rda", envir = env)
data <- list(jorda = env$interest_rules_var_data, us_macro = env$us_macro)
p <- octave$settings$lags
H <- octave$settings$horizons

out <- list()
for (name in names(data)) {
  vars <- octave[[name]]$vars
  Y <- as.matrix(data[[name]][vars])
  one <- function(bc) {
    m <- t(vapply(seq_len(9), function(r) {
      resp <- (r - 1) %/% 3 + 1
      innov <- (r - 1) %% 3 + 1
      ir_estim(Y, p, 0:H, resp, innov, bc)
    }, numeric(H + 1)))
    dimnames(m) <- dimnames(octave[[name]]$corrected)
    m
  }
  out[[name]] <- list(vars = vars, corrected = one(TRUE), ols = one(FALSE))
  for (what in c("corrected", "ols")) {
    ref <- octave[[name]][[what]]
    scale <- apply(abs(ref), 1, max)
    cat(sprintf("%-8s %-9s largest difference to Octave, relative to each response: %.2e\n",
                name, what, max(abs(out[[name]][[what]] - ref) / scale)))
  }
}
out$settings <- octave$settings[c("lags", "horizons")]
saveRDS(out, "tests/testthat/fixtures/bc_transcription.rds", version = 2)

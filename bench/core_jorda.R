# Runtime of the estimation core for the example of Jorda (2005):
# interest_rules_var_data, 4 lags, all three shocks, horizons 0 to 12.
#
# Run from the package root:
#   Rscript bench/core_jorda.R
#
# Covers building the designs, the fits and the variances; the user-facing
# lp() adds argument handling and the result object.

suppressPackageStartupMessages(pkgload::load_all(quiet = TRUE))

y <- as.matrix(interest_rules_var_data)
p <- 4
H <- 12
K <- ncol(y)
n <- nrow(y)

lags <- do.call(cbind, lapply(seq_len(p), function(l) y[(p + 1 - l):(n - l), ]))
colnames(lags) <- paste0(rep(colnames(y), p), "_l", rep(seq_len(p), each = K))
y0 <- y[(p + 1):n, ]

# recursive("controls"): one nested QR per horizon, HC1.
run_controls <- function() {
  lapply(0:H, function(h) {
    rows <- seq_len(nrow(lags) - h)
    X <- cbind(const = 1, lags[rows, ], y0[rows, ])
    m0 <- 1 + ncol(lags)
    des <- list(X = X, Y = y0[rows + h, ], h = h,
                nested = list(shock_cols = m0 + 1:K, outcome_cols = m0 + 1:K))
    fit <- fit_design(des)
    list(estimate = fit$estimate, se = se_targets(vcov_targets(fit, "HC1")))
  })
}

# recursive("jorda"): shock matrix from the VAR residuals, targets d_s on the
# first-lag block, Newey-West with bandwidth h.
run_jorda <- function() {
  X0 <- cbind(const = 1, lags)
  u  <- qr.resid(qr(X0), y0)
  d  <- t(chol(crossprod(u) / (nrow(u) - ncol(X0))))
  d  <- sweep(d, 2, diag(d), "/")
  lapply(0:H, function(h) {
    rows <- seq_len(nrow(lags) - h)
    X <- X0[rows, ]
    C <- matrix(0, ncol(X), K)
    C[1 + 1:K, ] <- d
    des <- list(X = X, Y = y0[rows + h, ], C = C, h = h)
    fit <- fit_design(des)
    list(estimate = fit$estimate, se = se_targets(vcov_targets(fit, "NW", L = h)))
  })
}

res <- bench::mark(controls = run_controls(), jorda = run_jorda(),
                   check = FALSE, min_iterations = 50)
print(res[, c("expression", "min", "median", "mem_alloc")])

target <- 0.010
ok <- as.numeric(res$median) < target
cat(sprintf("\nMedian below %.0f ms: %s\n", target * 1000,
            paste(res$expression, ifelse(ok, "yes", "no"), sep = " ", collapse = ", ")))

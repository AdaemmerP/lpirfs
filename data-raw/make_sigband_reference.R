# Reference values for the significance bands of Inoue, Jorda and Kuersteiner
# (2024, Section 6), application of Section 6.2: response of shelter PCE
# prices to a Bauer and Swanson (2023) monetary policy shock.
#
# Source: replication code of the authors, github.com/ojorda/Econometrics-Journal
# (CC0), "Replication Code.zip": Figure4.do and sigband_shelterinf.dta. The
# authors' code is Stata; the analytic part of Figure4.do is transcribed here.
# The transcription is an additional check; the reference that does not come
# from lpirfs is sandwich::NeweyWest() in the tests.
#
# Specification as described in the text of Section 6.2: the long difference
# 100 (y[t+h] - y[t-1]) of the log shelter PCE price index on 12 lags of
# shelter inflation, the unemployment rate and the federal funds rate, with
# the shock in t, horizons 0 to 48, Newey-West with 48 lags. Figure4.do as
# published uses housing completions, smoothed, as the outcome and two more
# controls; the text of the paper is followed here. The point estimates of
# this specification agree with Figure 4 of the paper. The analytic
# significance bands of Figure 4 come close to those of the specification
# with the two further controls of Figure4.do (12 lags of the growth rates of
# housing starts and completions), which are therefore kept as variants.
#
# Run from the package root:
#
#   Rscript data-raw/make_sigband_reference.R <path>/sigband_shelterinf.dta
#
# Writes
#   tests/testthat/fixtures/sigband_shelter.rds
#     The data of the application, restricted to the months with a Bauer and
#     Swanson shock (January 1988 to December 2019), as in Figure4.do.
#   tests/testthat/fixtures/sigband_reference.rds
#     Per variant and horizon: the LP estimate with its Newey-West standard
#     error, the standard error under the null of no effect and the bands
#     at 95% with and without the Bonferroni adjustment. Variants:
#       authors           as Figure4.do: no lags of the shock, the shock is
#                         partialled out on its own sample and the second
#                         moment of the shock comes from that sample
#       horizon           as lp(): partialling out and the second moment on
#                         the sample of each horizon, no lags of the shock
#       horizon_shocklags as "horizon", with 12 lags of the shock among the
#                         controls, which lp() always includes
#       script_controls   as "authors", with the further controls of
#                         Figure4.do
#       script_controls_horizon
#                         as "horizon", with the further controls of
#                         Figure4.do
#       script_controls_horizon_shocklags
#                         as "horizon_shocklags", with the further controls
#                         of Figure4.do
#     Standard errors use the factor n / (n - k) of Stata's newey (k = 1 for
#     the regression of eta on a constant).
#
# lp() partials out and takes the second moment of the shock on the sample
# of each horizon. Its estimates and Newey-West standard errors are those of
# every variant; its standard errors under the null are those of the
# variants per horizon. In "authors" and "script_controls" they differ by
# the sample of h = 0 that Figure4.do uses for the shock.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1 || !file.exists(args[1])) {
  stop("Usage: Rscript data-raw/make_sigband_reference.R <path to sigband_shelterinf.dta>")
}

H     <- 48
lags  <- 12
alpha <- 0.05


# Data ------------------------------------------------------------------------

raw <- haven::read_dta(args[1])
raw <- as.data.frame(lapply(raw, as.numeric))
raw <- raw[base::order(raw$date), ]
stopifnot(all(diff(raw$date) == 1))

# Figure4.do replaces the shock by the Bauer and Swanson shock and drops the
# months without it, so that lags and leads stay within these months.
raw <- raw[!is.na(raw$BSmonshock), ]
stopifnot(all(diff(raw$date) == 1))

# Stata monthly dates count months since January 1960.
month <- function(d) {
  as.Date(sprintf("%d-%02d-01", 1960 + d %/% 12, d %% 12 + 1))
}

# The log price index as stored by the authors (in single precision), times
# 100 as in Figure4.do.
y <- 100 * raw$lpcepi_house
stopifnot(max(abs(y - 100 * log(raw$pcepi_house))) < 1e-4)

# Further controls of Figure4.do: the stored growth rate of housing starts
# and 100 times the log difference of housing completions, formed after
# dropping the months without a shock.
completions <- 100 * log(raw$tot_complete)

shelter <- data.frame(
  date          = month(raw$date),
  shelter       = y,
  d_shelter     = c(NA, diff(y)),
  urate         = raw$urate,
  stir          = raw$stir,
  d_starts      = raw$dlunitstart,
  d_completions = c(NA, diff(completions)),
  shock         = raw$BSmonshock
)
stopifnot(min(shelter$date) == as.Date("1988-01-01"),
          max(shelter$date) == as.Date("2019-12-01"))


# Transcription of the analytic part of Figure4.do -----------------------------

n_t  <- nrow(shelter)
lagm <- function(x, k) c(rep(NA, k), x[seq_len(n_t - k)])
lead <- function(x, k) c(x[seq_len(n_t - k) + k], rep(NA, k))

lag_block <- function(vars) {
  out <- lapply(vars, function(v) {
    sapply(seq_len(lags), function(k) lagm(shelter[[v]], k))
  })
  do.call(cbind, out)
}

text_controls   <- c("d_shelter", "urate", "stir")
script_controls <- c(text_controls, "d_starts", "d_completions")
controls_lags <- cbind(1, lag_block(c(text_controls, "shock")))

# 100 (y[t+h] - y[t-1])
lhs <- function(h) lead(shelter$shelter, h) - lagm(shelter$shelter, 1)

# Residuals on the rows where all variables are observed, NA elsewhere, as
# Stata's predict after regress.
resid_na <- function(v, X) {
  ok <- stats::complete.cases(v, X)
  r <- rep(NA_real_, length(v))
  r[ok] <- stats::lm.fit(X[ok, , drop = FALSE], v[ok])$residuals
  r
}

# Standard error of the constant in newey v, lag(L): Bartlett weights, the
# residuals of the regression on a constant and the factor n / (n - 1). The
# observed rows of v are consecutive months.
newey_mean <- function(v, L) {
  ok <- which(!is.na(v))
  stopifnot(all(diff(ok) == 1))
  e <- v[ok] - mean(v[ok])
  n <- length(e)
  s <- sum(e^2)
  for (l in seq_len(min(L, n - 1))) {
    s <- s + 2 * (1 - l / (L + 1)) * sum(e[(l + 1):n] * e[1:(n - l)])
  }
  sqrt(s * n / (n - 1)) / n
}

# Newey-West standard errors of newey y x, lag(L) with regressors X, the
# coefficient of interest in column j.
newey_coef <- function(v, X, j, L) {
  ok <- which(stats::complete.cases(v, X))
  stopifnot(all(diff(ok) == 1))
  Xo <- X[ok, , drop = FALSE]
  fit <- stats::lm.fit(Xo, v[ok])
  n <- nrow(Xo)
  k <- ncol(Xo)
  XtXi <- solve(crossprod(Xo))
  S <- Xo * fit$residuals
  meat <- crossprod(S)
  for (l in seq_len(min(L, n - 1))) {
    G <- crossprod(S[(l + 1):n, , drop = FALSE], S[1:(n - l), , drop = FALSE])
    meat <- meat + (1 - l / (L + 1)) * (G + t(G))
  }
  V <- XtXi %*% meat %*% XtXi * n / (n - k)
  c(estimate = unname(fit$coefficients[j]), std.error = sqrt(V[j, j]),
    nobs = n)
}

bands <- function(sig_se, k) {
  data.frame(
    sig.high      = stats::qnorm(1 - alpha / 2) * sig_se,
    sig.high.bonf = stats::qnorm(1 - alpha / (2 * k)) * sig_se
  )
}

# authors: partialling out as in Figure4.do; otherwise per horizon as lp().
variant <- function(authors, controls, shock_lags) {
  W <- cbind(1, lag_block(c(controls, if (shock_lags) "shock")))
  z <- shelter$shock

  if (authors) {
    # One regression of the shock on the controls; its mean square is the
    # second moment for all horizons.
    rz <- resid_na(z, W)
    gamma <- mean(rz^2, na.rm = TRUE)
  }

  rows <- lapply(0:H, function(h) {
    yh <- lhs(h)
    lp <- newey_coef(yh, cbind(z, W), 1, H)
    if (authors) {
      ry  <- resid_na(yh, W)
      eta <- ry * rz
      g   <- gamma
    } else {
      # Sample of horizon h: the rows of the regression of y[t+h].
      ok  <- stats::complete.cases(yh, z, W)
      ry  <- rz_h <- rep(NA_real_, n_t)
      ry[ok]   <- stats::lm.fit(W[ok, ], yh[ok])$residuals
      rz_h[ok] <- stats::lm.fit(W[ok, ], z[ok])$residuals
      eta <- ry * rz_h
      g   <- mean(rz_h^2, na.rm = TRUE)
    }
    data.frame(h = h, estimate = lp[["estimate"]],
               std.error = lp[["std.error"]], nobs = lp[["nobs"]],
               n_eta = sum(!is.na(eta)), gamma = g,
               sig.se = newey_mean(eta, H) / g)
  })
  out <- do.call(rbind, rows)
  cbind(out, bands(out$sig.se, H + 1))
}

reference <- list(
  authors           = variant(TRUE,  text_controls, FALSE),
  horizon           = variant(FALSE, text_controls, FALSE),
  horizon_shocklags = variant(FALSE, text_controls, TRUE),
  script_controls   = variant(TRUE,  script_controls, FALSE),
  script_controls_horizon = variant(FALSE, script_controls, FALSE),
  script_controls_horizon_shocklags = variant(FALSE, script_controls, TRUE)
)
variants <- names(reference)


# Checks against sandwich ---------------------------------------------------------

# The Newey-West standard error of the mean equals sandwich::NeweyWest() on a
# regression on a constant, up to the factor n / (n - 1).
local({
  yh <- lhs(10)
  ok <- stats::complete.cases(yh, shelter$shock, controls_lags)
  ry <- stats::lm.fit(controls_lags[ok, ], yh[ok])$residuals
  rz <- stats::lm.fit(controls_lags[ok, ], shelter$shock[ok])$residuals
  eta <- ry * rz
  n <- length(eta)
  v <- sandwich::NeweyWest(stats::lm(eta ~ 1), lag = H, prewhite = FALSE,
                           adjust = FALSE)
  se <- sqrt(v[1, 1] * n / (n - 1)) / mean(rz^2)
  stopifnot(isTRUE(all.equal(se, reference$horizon_shocklags$sig.se[11],
                             tolerance = 1e-10)))
})


# Write -------------------------------------------------------------------------

saveRDS(shelter, "tests/testthat/fixtures/sigband_shelter.rds", version = 2)
saveRDS(
  list(
    source = paste("Inoue, Jorda and Kuersteiner (2024), Section 6.2;",
                   "Figure4.do, github.com/ojorda/Econometrics-Journal"),
    horizons = H, lags = lags, nw_lag = H, alpha = alpha,
    variants = reference
  ),
  "tests/testthat/fixtures/sigband_reference.rds", version = 2
)

for (v in variants) {
  r <- reference[[v]]
  cat(sprintf("%-34s nobs %d-%d  sig.se[h=0] %.5f  sig.se[h=48] %.5f  share of h outside Bonferroni band %.2f\n",
              v, min(r$nobs), max(r$nobs), r$sig.se[1], r$sig.se[H + 1],
              mean(abs(r$estimate) > r$sig.high.bonf)))
}

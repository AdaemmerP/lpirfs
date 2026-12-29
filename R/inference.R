# Inference from influence functions.
#
# A fit carries psi, an n x q x k array with the influence function of each
# target (q) for each outcome (k), such that theta_hat - theta is
# approximately sum_t psi_t. Every variance estimator is a quadratic form in
# psi, so estimation and inference stay separate and one kernel serves all
# designs.

vcov_types <- c("HC0", "HC1", "iid", "NW", "cluster", "twoway", "DK")

# Covariance matrices of the targets, a q x q x k array.
#   time     time index of the rows (NW, twoway, DK); NULL means the rows are
#            consecutive periods
#   cluster  cluster of each row (cluster; the unit for twoway)
#   L        Bartlett bandwidth (NW, DK)
#   unit     unit of each row for Newey-West in a panel, which sums the
#            autocovariances within units
#   k_fe     parameters absorbed by fixed effects that count in the
#            small-sample factor (HC1, cluster, twoway); the classical
#            variance includes them already
vcov_targets <- function(fit, type = vcov_types, time = NULL, cluster = NULL,
                         L = NULL, unit = NULL, k_fe = 0) {
  if (length(type) != 1 || !type %in% vcov_types) type <- match.arg(type)
  if (type == "iid") {
    return(iid_variance(fit))
  }
  psi  <- fit$psi
  n    <- fit$n
  q    <- dim(psi)[2]
  k    <- dim(psi)[3]

  if (type %in% c("NW", "DK") && (is.null(L) || L < 0)) {
    cli_abort("{type} needs a non-negative bandwidth {.arg L}.", .internal = TRUE)
  }
  if (type %in% c("cluster", "twoway") && is.null(cluster)) {
    cli_abort("{type} needs {.arg cluster}.", .internal = TRUE)
  }
  if (type %in% c("twoway", "DK") && is.null(time)) {
    cli_abort("{type} needs {.arg time}.", .internal = TRUE)
  }

  # Degrees-of-freedom factors per target; m can differ between targets in
  # the nested regressions of recursive identification.
  scale <- switch(type,
    HC0 = rep(1, q),
    HC1 = n / (n - fit$m - k_fe),
    NW  = rep(1, q),
    cluster = ,
    twoway  = (n - 1) / (n - fit$m - k_fe),
    DK  = rep(1, q)
  )
  scale <- sqrt(outer(scale, scale))

  out <- array(NA_real_, c(q, q, k),
               dimnames = list(dimnames(psi)[[2]], dimnames(psi)[[2]],
                               dimnames(psi)[[3]]))
  for (j in seq_len(k)) {
    P <- matrix(psi[, , j], ncol = q)
    S <- switch(type,
      HC0 = ,
      HC1 = crossprod(P),
      NW  = nw_meat(time_grid(P, time, L, unit), L),
      cluster = meat_cluster(P, cluster),
      twoway  = meat_twoway(P, cluster, time),
      DK  = meat_dk(P, time, L)
    )
    out[, , j] <- S * scale
  }
  out
}

# Standard errors of the targets, a q x k matrix. The two-way clustered
# variance is a difference of matrices and can be negative in small panels
# (Cameron, Gelbach and Miller 2011), which gives NA.
se_targets <- function(V) {
  q <- dim(V)[1]
  k <- dim(V)[3]
  # Positions of the k diagonals in the q x q x k array
  at <- rep((seq_len(k) - 1) * q^2, each = q) +
    rep((seq_len(q) - 1) * (q + 1) + 1, k)
  v <- V[at]
  v[v < 0] <- NA_real_
  matrix(sqrt(v), nrow = q,
         dimnames = list(dimnames(V)[[1]], dimnames(V)[[3]]))
}

# Say which responses have no standard error because their two-way clustered
# variance is negative. `h` is NULL for the pooled effects of diff_in_diff().
warn_negative_variance <- function(estimate, se, vcov, h = NULL) {
  if (!S7::S7_inherits(vcov, lp_vcov_cluster) || vcov@type != "twoway") {
    return(invisible())
  }
  bad <- !is.na(estimate) & is.na(se)
  if (!any(bad)) return(invisible())
  at <- as.character(sort(unique(h[bad])))
  what <- if (is.null(h)) "{sum(bad)} pooled effect{?s}" else
    "{sum(bad)} response{?s} (horizon{cli::qty(length(at))}{?s} {at})"
  cli::cli_warn(c(
    paste("The two-way clustered variance of", what, "is negative."),
    "x" = "{cli::qty(sum(bad))}The standard error{?s} {?is/are} {.code NA}.",
    "i" = "The estimator subtracts one variance from the sum of two others,
           which can turn negative with few units or periods. Cluster by unit
           with {.code vcov = \"cluster\"} instead."
  ), call = NULL)
}

# Sum influence functions within groups (time periods or clusters), sorted by
# group. This is the level at which the variance estimators use them and at
# which they are stored.
aggregate_influence <- function(P, by) {
  rowsum(P, by, reorder = TRUE)
}

# Rows of P on the time grid, with zero rows for periods without an
# observation, so that lag l pairs observations l periods apart (Parzen
# 1963). In a panel each unit gets its own stretch of the grid, followed by
# L zero rows, so that no product crosses units.
time_grid <- function(P, time, L, unit = NULL) {
  if (is.null(time)) return(P)
  if (is.null(unit)) {
    pos  <- time - min(time) + 1
    size <- max(pos)
  } else {
    first <- tapply(time, unit, min)
    span  <- tapply(time, unit, max) - first + 1 + L
    start <- cumsum(span) - span
    u     <- as.character(unit)
    pos   <- start[u] + time - first[u] + 1
    size  <- sum(span)
  }
  G <- matrix(0, size, ncol(P))
  G[pos, ] <- P
  G
}

# Driscoll-Kraay: Newey-West on the influence functions summed per period.
meat_dk <- function(P, time, L) {
  S <- aggregate_influence(P, time)
  nw_meat(time_grid(S, as.numeric(rownames(S)), L), L)
}

# Cluster-robust meat with the small-sample factor G / (G - 1).
meat_cluster <- function(P, cluster) {
  G <- length(unique(cluster))
  crossprod(aggregate_influence(P, cluster)) * G / (G - 1)
}

# Two-way clustering by unit and time (Cameron, Gelbach and Miller 2011):
# V_unit + V_time - V_unit x time, each with the factor G / (G - 1) of the
# smaller dimension, as in fixest. A unit has one row per period, so the
# groups of the last term are single rows.
meat_twoway <- function(P, unit, time) {
  g_min <- min(length(unique(unit)), length(unique(time)))
  S <- crossprod(aggregate_influence(P, unit)) +
    crossprod(aggregate_influence(P, time)) -
    crossprod(P)
  S * g_min / (g_min - 1)
}

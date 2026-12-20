# Inference across horizons.
#
# The influence function of a response at horizon h is indexed by the date t
# of the shock: row t of the regression of y[t + h]. Placed on one grid of
# shock dates, the influence functions of all responses form a matrix Psi
# with one column per response. A HAC estimator on Psi is the covariance of
# the stacked system of all horizons (Inoue, Jorda and Kuersteiner 2026,
# eq. 5.1). The scores of different horizons at the same date are
# correlated, and so are those up to H periods apart, which share shocks;
# hence Newey-West with bandwidth H. Its correlation R, scaled
# by the reported standard errors D, gives vcov() = D R D, whose diagonal
# matches std.error and which is positive semidefinite whenever Omega is
# (always except for two-way clustering, Cameron, Gelbach and Miller 2011).

# Normal draws for the sup-t critical value and the internal seed that keeps
# them fixed without touching the user's random numbers.
supt_draws <- 10000L
supt_seed  <- 20261210L


# Influence functions on a common grid -----------------------------------------

# Psi with one column per row of x@irf. The rows depend on the level at which
# the influence functions are stored: shock dates for a time series, periods
# (Driscoll-Kraay), clusters, or unit and period of each observation.
# Responses that are set rather than estimated have zero columns.
aligned_influence <- function(x, call = rlang::caller_env()) {
  infl <- x@influence
  if (isTRUE(attr(infl, "dropped"))) {
    cli_abort(c(
      "The influence functions per observation are not stored for this
       model.",
      "i" = "They would take more than 50 MB. With {.code vcov = \"cluster\"}
             or {.code vcov = \"DK\"} they are stored per cluster or period."
    ), call = call)
  }
  irf <- x@irf
  target <- ifelse(is.na(irf$state), irf$shock,
                   paste(irf$shock, irf$state, sep = ":"))
  key <- paste(irf$outcome, target, irf$h, sep = "\r")

  pieces <- list()
  # Pieces carry their horizon when it is not the position in the list, as
  # for the horizons before the treatment of diff_in_diff().
  for (i in seq_along(infl)) {
    for (p in infl[[i]]) {
      if (is.null(p$h)) p$h <- i - 1
      pieces[[length(pieces) + 1]] <- p
    }
  }
  level <- if (length(pieces) == 0) "time" else pieces[[1]]$level %||% "time"
  ids <- lapply(pieces, function(p) {
    switch(level,
      time        = p$time,
      period      = as.integer(rownames(p$psi)),
      cluster     = rownames(p$psi),
      observation = paste(p$unit, p$period, sep = "\r")
    )
  })
  rows <- unique(unlist(ids))
  if (level %in% c("time", "period")) rows <- sort(rows)

  M <- matrix(0, length(rows), nrow(irf))
  unit <- period <- integer(length(rows))
  for (i in seq_along(pieces)) {
    psi <- pieces[[i]]$psi
    d <- dim(psi)
    cols <- match(paste(rep(dimnames(psi)[[3]], each = d[2]),
                        rep(dimnames(psi)[[2]], times = d[3]),
                        pieces[[i]]$h, sep = "\r"), key)
    r <- match(ids[[i]], rows)
    P <- matrix(psi, d[1])
    P[is.na(P)] <- 0
    M[r, cols] <- P
    if (level == "observation") {
      unit[r]   <- pieces[[i]]$unit
      period[r] <- pieces[[i]]$period
    }
  }
  out <- list(psi = M, level = level)
  if (level %in% c("time", "period")) out$time <- as.numeric(rows)
  if (level == "observation") {
    out$unit <- unit
    out$period <- period
  }
  out
}

# A function of column indices that returns the joint covariance Omega of
# these responses, before small-sample factors, which cancel in R. Time
# series and Driscoll-Kraay: Newey-West with bandwidth H on the shock dates
# or periods; clusters: the cluster sums; per observation: two-way
# clustering for "twoway", otherwise Newey-West with bandwidth H within units.
joint_covariance <- function(x, call = rlang::caller_env()) {
  a <- aligned_influence(x, call)
  H <- x@spec@horizons
  vcov <- x@spec@vcov
  if (a$level %in% c("time", "period")) {
    G <- time_grid(a$psi, a$time, H)
    return(function(cols) nw_meat(G[, cols, drop = FALSE], H))
  }
  if (a$level == "cluster") {
    return(function(cols) crossprod(a$psi[, cols, drop = FALSE]))
  }
  if (S7::S7_inherits(vcov, lp_vcov_cluster) && vcov@type == "twoway") {
    return(function(cols) {
      meat_twoway(a$psi[, cols, drop = FALSE], a$unit, a$period)
    })
  }
  G <- time_grid(a$psi, a$period, H, a$unit)
  function(cols) nw_meat(G[, cols, drop = FALSE], H)
}

# Correlation matrix of a covariance matrix; components without variance are
# uncorrelated with the others.
correlation <- function(S) {
  d <- sqrt(pmax(diag(S), 0))
  inv <- ifelse(d > 0, 1 / d, 0)
  R <- S * outer(inv, inv)
  diag(R) <- 1
  R
}


# Families of responses --------------------------------------------------------

# A family is the response of one outcome to one shock in one state (or the
# difference between states) across horizons. Horizons whose response is set
# rather than estimated (standard error 0) do not belong to it.
irf_family <- function(irf) {
  key <- paste(irf$outcome, irf$shock, irf$state, sep = "\r")
  factor(key, levels = unique(key))
}

in_family <- function(irf) is.finite(irf$std.error) & irf$std.error > 0

# Number of horizons in the family of each response.
family_size <- function(irf) {
  fam <- irf_family(irf)
  k <- tapply(in_family(irf), fam, sum)
  as.vector(k[as.integer(fam)])
}


# Sup-t critical values --------------------------------------------------------

# Critical values of Montiel Olea and Plagborg-Moller (2019, Algorithm 1) for
# each family and level: the quantile of max_h |V_h| with V ~ N(0, R_F).
# Returns a data frame with outcome, shock, state, level and critical.
supt_critical <- function(x, levels, call = rlang::caller_env()) {
  irf <- x@irf
  fam <- irf_family(irf)
  ok  <- in_family(irf)
  first <- match(levels(fam), fam)
  k_max <- max(c(0L, tabulate(fam[ok], nlevels(fam))))
  omega <- if (k_max > 1) joint_covariance(x, call)
  Z <- if (k_max > 1) normal_draws(supt_draws, k_max)

  crit <- vapply(seq_along(levels(fam)), function(f) {
    cols <- which(as.integer(fam) == f & ok)
    if (length(cols) == 0) return(rep(NA_real_, length(levels)))
    if (length(cols) == 1) return(z_value(levels))
    supt_value(correlation(omega(cols)), levels, Z)
  }, numeric(length(levels)))
  crit <- matrix(crit, nrow = length(levels))

  data.frame(
    outcome  = rep(irf$outcome[first], each = length(levels)),
    shock    = rep(irf$shock[first], each = length(levels)),
    state    = rep(irf$state[first], each = length(levels)),
    level    = rep(levels, times = length(first)),
    critical = as.vector(crit)
  )
}

# Draws V = Z R^{1/2} with the symmetric root from the eigendecomposition,
# which exists for a singular R as well. The symmetric root is unique, so the
# draws do not depend on the signs of the eigenvectors that LAPACK returns.
# If R has rank one, max_h |V_h| = |V_1| and the critical value is the
# pointwise one.
supt_value <- function(R, levels, Z) {
  e <- eigen(R, symmetric = TRUE)
  lambda <- pmax(e$values, 0)
  if (lambda[2] <= 1e-10 * lambda[1]) return(z_value(levels))
  k <- ncol(R)
  root <- e$vectors %*% (sqrt(lambda) * t(e$vectors))
  V <- abs(Z[, seq_len(k), drop = FALSE] %*% root)
  m <- V[cbind(seq_len(nrow(V)), max.col(V, ties.method = "first"))]
  stats::quantile(m, levels, names = FALSE)
}

normal_draws <- function(n, k) {
  withr::with_seed(
    supt_seed,
    matrix(stats::rnorm(n * k), n, k),
    .rng_kind = "Mersenne-Twister",
    .rng_normal_kind = "Inversion",
    .rng_sample_kind = "Rejection"
  )
}

# Critical value of each response for one level: the pointwise normal
# quantile, or the sup-t value of its family.
critical_values <- function(x, level, call = rlang::caller_env()) {
  irf <- x@irf
  if (x@spec@bands == "pointwise") return(rep(z_value(level), nrow(irf)))
  crit <- x@critical
  stored <- abs(crit$level - level) < 1e-10
  if (!any(stored)) {
    crit <- supt_critical(x, level, call)
    stored <- rep(TRUE, nrow(crit))
  }
  crit <- crit[stored, , drop = FALSE]
  key <- function(d) paste(d$outcome, d$shock, d$state, sep = "\r")
  crit$critical[match(key(irf), key(crit))]
}

# Lower and upper limit of the band of each response: symmetric around the
# estimate with a normal or sup-t critical value, from the t statistics of
# the VAR bootstrap, or by inverting the wild cluster bootstrap test.
band_limits <- function(x, level, call = rlang::caller_env()) {
  if (!is.null(x@bootstrap)) {
    if (identical(x@bootstrap$scheme, "wild_cluster")) {
      return(wild_limits(x, level))
    }
    return(boot_limits(x, level))
  }
  half <- band_halfwidth(x, level, call)
  list(low = x@irf$estimate - half, high = x@irf$estimate + half)
}

# Half-width of the band of each response; responses set rather than
# estimated have none.
band_halfwidth <- function(x, level, call = rlang::caller_env()) {
  se <- x@irf$std.error
  ifelse(!is.na(se) & se == 0, 0,
         critical_values(x, level, call) * se)
}


# Joint covariance -------------------------------------------------------------

joint_vcov <- function(x, call = rlang::caller_env()) {
  irf <- x@irf
  omega <- joint_covariance(x, call)
  R <- correlation(omega(seq_len(nrow(irf))))
  se <- irf$std.error
  V <- R * outer(se, se)
  dimnames(V) <- list(irf_names(irf), irf_names(irf))
  V
}


# Significance bands -----------------------------------------------------------

# Significance bands of Inoue, Jorda and Kuersteiner (2026, Section 6) need
# the projection of a single coefficient of a linear model: an observed
# shock, recursive() with method "controls" or iv(), without states or
# asymmetry, whose responses combine several coefficients, for a
# time series. They describe the spread of the ordinary estimate under the
# null, not that of a smooth estimate, which shrinks across horizons. The
# bias correction keeps the standard errors of OLS (Herbst and Johannsen
# 2024; the correction is of order 1/T), and with them the significance
# bands.
significance_available <- function(spec) {
  type <- identification_type(spec@identify)
  type %in% c("observed", "recursive_controls", "iv") &&
    is.null(spec@state) && is.null(spec@asymmetry) &&
    is.null(spec@panel) &&
    (S7::S7_inherits(spec@estimator, lp_ols) ||
       S7::S7_inherits(spec@estimator, lp_bias_corrected))
}

# Standard errors under the null of no effect at any horizon. Under the
# null the outcome net of the controls, y~, is the residual, so the influence
# function is psi0_t = z~_t y~_t / sum(z~ s~), with s~ the shock and z~ its
# instrument net of the controls (z~ = s~ for an observed shock). Since
# y~ = u + beta s~, psi0 = psi + beta G s~ with the weights G of the fit.
# As in the regression of eta = z~ y~ on a constant (Inoue, Jorda and
# Kuersteiner 2026, Section 6.1), psi0 is centered; Newey-West with bandwidth
# L on the shock dates, without small-sample factor.
#
# `pieces` holds one block of responses per fit, in the order of the rows
# of the result before sorting: the number of responses and, for fits with
# significance bands, null_piece(); the other responses get NA. All blocks
# share one time grid, so that the work per horizon stays small.
null_se <- function(pieces, L) {
  width <- vapply(pieces, `[[`, integer(1), "rows")
  avail <- !vapply(pieces, function(p) is.null(p$psi), logical(1))
  out <- rep(NA_real_, sum(width))
  if (!any(avail)) return(out)
  time <- unlist(lapply(pieces[avail], `[[`, "time"))
  t0 <- min(time) - 1L
  nr <- max(time) - t0
  start <- (cumsum(width) - width)[avail]
  width <- width[avail]
  pieces <- pieces[avail]
  nc <- sum(width)
  P <- W <- matrix(0, nr, nc)
  obs <- matrix(FALSE, nr, nc)
  beta <- scale <- numeric(nc)
  for (i in seq_along(pieces)) {
    p <- pieces[[i]]
    r <- p$time - t0
    j <- sum(width[seq_len(i - 1)]) + seq_len(width[i])
    P[r, j] <- p$psi
    W[r, j] <- p$Gs        # recycled over the outcomes
    obs[r, j] <- TRUE
    beta[j]  <- p$estimate
    scale[j] <- p$scale
  }
  P <- P + W * rep(beta, each = nr)
  P <- P - obs * rep(colSums(P) / colSums(obs), each = nr)
  se <- sqrt(as.vector(nw_diag(P, L))) * scale
  out[unlist(lapply(seq_along(start), function(i) {
    start[i] + seq_len(width[i])
  }))] <- se
  out
}

# What null_se() needs from a fit: the time index, the influence functions,
# the estimates, the scale of the shock per response and G s~, n x q.
null_piece <- function(fit, time, scale) {
  G <- fit$G
  s <- G * rep(1 / colSums(G^2), each = nrow(G))
  v <- fit[["first_stage_resid"]]
  if (!is.null(v)) s <- s + v
  k <- ncol(fit$estimate)
  list(rows = length(fit$estimate), time = time, psi = fit$psi,
       Gs = G * s, estimate = as.vector(fit$estimate),
       scale = rep(scale, k))
}

# Bonferroni critical value for each response (Dunn 1961): the level is
# split across the horizons of its family.
significance_critical <- function(irf, level) {
  k <- pmax(family_size(irf), 1)
  stats::qnorm(1 - (1 - level) / (2 * k))
}

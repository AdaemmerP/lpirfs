# Reference values for the wild cluster bootstrap of lp() in panels: a
# transcription of the algorithm of Cameron, Gelbach and Miller (2008,
# Appendix B, "wild cluster bootstrap-t" with H0 imposed), written without
# any code of lpirfs.
#
# For each regression and each null value beta0:
#   1. restricted fit: regress y - beta0 d on the other regressors and the
#      fixed-effect dummies; fitted values and residuals u~;
#   2. bootstrap samples y* = beta0 d + fitted + u~ * w_g, one weight per
#      cluster g;
#   3. refit y* on all regressors and dummies with lm(), clustered standard
#      error from sandwich::vcovCL();
#   4. t* = (beta* - beta0) / se*, equal-tailed p-value 2 min(#{t* < t},
#      #{t* > t}) / B (Roodman et al. 2019, eqs. 18 and 19), with
#      statistics within a relative 1e-10 of t counted on neither side;
#   5. confidence set: the beta0 with p-value at least alpha (Roodman et al.
#      2019, Section 3.5), its ends found by stepping out from the estimate
#      and bisection. For speed, step 5 evaluates steps 1-4 with the dummy
#      regressions in matrix form (qr() on the full dummy design), which the
#      script checks against lm() and vcovCL() at the null values of step 4.
#
# The samples follow the documented rules of lp(): LP-DiD of Dube, Girardi,
# Jorda and Taylor (2025) with absorbing treatment (treated: first treated
# in t; controls: not treated in t + h; outcome y[t + h] - y[t - 1]),
# panel local projections with lags 1 of outcome and shock, and singleton
# fixed-effect groups dropped repeatedly. Weights: the clusters sorted by
# value, then matrix(sample.int(k, G * B, TRUE), G, B) after set.seed(),
# with values -1, 1 (Rademacher) or -sqrt(1.5), -1, -sqrt(0.5), sqrt(0.5),
# 1, sqrt(1.5) (Webb 2023, eq. 7); with Rademacher weights and 2^G <= B all
# sign vectors instead.
#
# Run from the package root (needs sandwich):
#
#   Rscript data-raw/make_wild_reference.R
#
# Writes tests/testthat/fixtures/wild_transcription.rds.

library(sandwich)
load("data/sim_did.rda")
load("data/sim_panel.rda")

values <- list(rademacher = c(-1, 1),
               webb = c(-sqrt(1.5), -1, -sqrt(0.5), sqrt(0.5), 1, sqrt(1.5)))

weights_matrix <- function(G, B, type, seed) {
  if (type == "rademacher" && 2^G <= B) {
    B <- 2^G
    W <- sapply(0:(B - 1), function(b) (b %/% 2^(0:(G - 1))) %% 2)
    return(matrix(values$rademacher[W + 1], G, B))
  }
  set.seed(seed)
  matrix(values[[type]][sample.int(length(values[[type]]), G * B, TRUE)], G, B)
}

lead <- function(x, unit, k) {
  # x[t + k] within units; panels are balanced and sorted by unit and time
  out <- rep(NA_real_, length(x))
  for (u in unique(unit)) {
    i <- which(unit == u)
    n <- length(i)
    if (k >= 0 && k < n) out[i[1:(n - k)]] <- x[i[(1 + k):n]]
    if (k < 0 && -k < n) out[i[(1 - k):n]] <- x[i[1:(n + k)]]
  }
  out
}

drop_singletons <- function(d, fe) {
  repeat {
    single <- rep(FALSE, nrow(d))
    for (v in fe) single <- single | ave(rep(1, nrow(d)), d[[v]], FUN = sum) == 1
    if (!any(single)) return(d)
    d <- d[!single, , drop = FALSE]
  }
}

# Regression samples -------------------------------------------------------------

did_sample <- function(data, h, fe) {
  unit <- data$unit
  D <- data$treat
  d <- data.frame(
    y = lead(data$y, unit, h) - lead(data$y, unit, -1),
    treat = as.numeric(D == 1 & lead(D, unit, -1) == 0),
    control = lead(D, unit, h) == 0,
    unit = unit, time = data$time
  )
  keep <- (d$treat == 1 | d$control) & !is.na(d$y) & !is.na(d$control) &
    !is.na(d$treat)
  d <- d[keep, c("y", "treat", "unit", "time")]
  d$cluster <- d$unit
  drop_singletons(d, fe)
}

panel_sample <- function(data, h, fe, cluster = data$id) {
  unit <- data$id
  d <- data.frame(
    y = lead(data$y, unit, h), x = data$x,
    y_l1 = lead(data$y, unit, -1), x_l1 = lead(data$x, unit, -1),
    unit = unit, time = data$year, cluster = cluster
  )
  d <- d[stats::complete.cases(d), ]
  drop_singletons(d, fe)
}

# One regression -----------------------------------------------------------------

# Formula of the regression with dummies; the coefficient of interest first.
regression <- function(d, target, others, fe) {
  rhs <- c(target, others, paste0("factor(", fe, ")"))
  stats::as.formula(paste("y ~", paste(rhs, collapse = " + ")))
}

fit_lm <- function(d, f, target) {
  m <- lm(f, data = d)
  V <- vcovCL(m, cluster = d$cluster, type = "HC1")
  c(est = unname(coef(m)[target]), se = sqrt(V[target, target]))
}

# Steps 1-4 with lm() and vcovCL() at one beta0: numerator beta* - beta0 and
# se* of every replication.
literal <- function(d, f, target, beta0, Wd) {
  d0 <- d
  d0$y <- d$y - beta0 * d[[target]]
  r <- lm(stats::update(f, paste(". ~ . -", target)), data = d0)
  base <- beta0 * d[[target]] + fitted(r)
  u <- residuals(r)
  num <- se <- numeric(ncol(Wd))
  for (b in seq_len(ncol(Wd))) {
    d$y <- base + u * Wd[, b]
    s <- fit_lm(d, f, target)
    num[b] <- s[["est"]] - beta0
    se[b] <- s[["se"]]
  }
  list(num = num, se = se)
}

# Steps 1-4 in matrix form: all replications at once with the dummy design.
matrix_form <- function(d, f, target, Wd) {
  X <- model.matrix(f, d)
  j <- match(target, colnames(X))
  q_full <- qr(X)
  q_res <- qr(X[, -j, drop = FALSE])
  n <- nrow(X)
  k <- q_full$rank
  G <- length(unique(d$cluster))
  factor <- (n - 1) / (n - k) * G / (G - 1)
  # c'(X'X)^-1 x_i for the target
  e_j <- numeric(ncol(X))
  e_j[j] <- 1
  arow <- drop(X %*% solve(crossprod(X), e_j))
  function(beta0) {
    y0 <- d$y - beta0 * d[[target]]
    u <- qr.resid(q_res, y0)
    base <- d$y - u                                  # beta0 d + fitted
    Ys <- base + u * Wd
    est <- drop(crossprod(arow, Ys))
    res <- qr.resid(q_full, Ys)
    S <- rowsum(arow * res, d$cluster)
    list(num = est - beta0, se = sqrt(factor * colSums(S^2)))
  }
}

pvalue <- function(t, tstar) {
  tol <- 1e-10 * max(1, abs(t))
  2 * min(sum(tstar > t + tol), sum(tstar < t - tol)) / length(tstar)
}

confset <- function(mf, est, se, alpha) {
  p <- function(b0) {
    s <- mf(b0)
    pvalue((est - b0) / se, s$num / s$se)
  }
  end <- function(sign) {
    inner <- est
    step <- se
    repeat {
      outer <- est + sign * step
      if (p(outer) < alpha) break
      inner <- outer
      step <- 2 * step
      if (step > 2^30 * se) return(sign * Inf)
    }
    for (i in 1:200) {
      mid <- (inner + outer) / 2
      if (abs(outer - inner) <= 1e-12 * (abs(est) + se)) break
      if (p(mid) >= alpha) inner <- mid else outer <- mid
    }
    (inner + outer) / 2
  }
  c(end(-1), end(1))
}

one_case <- function(name, samples, target, others, fe, type, B, seed,
                     levels = c(0.68, 0.90)) {
  clusters <- sort(unique(unlist(lapply(samples, `[[`, "cluster"))))
  W <- weights_matrix(length(clusters), B, type, seed)
  out <- lapply(names(samples), function(h) {
    d <- samples[[h]]
    f <- regression(d, target, others, fe)
    s <- fit_lm(d, f, target)
    Wd <- W[match(d$cluster, clusters), , drop = FALSE]
    beta0 <- c(0, s[["est"]] + s[["se"]] * c(-3, -1.5, -0.5, 0, 0.7, 2))
    lit <- lapply(beta0, function(b0) literal(d, f, target, b0, Wd))
    mf <- matrix_form(d, f, target, Wd)
    # The matrix form must reproduce lm() and vcovCL()
    for (i in seq_along(beta0)) {
      m <- mf(beta0[i])
      stopifnot(isTRUE(all.equal(m$num, lit[[i]]$num, tolerance = 1e-9)),
                isTRUE(all.equal(m$se, lit[[i]]$se, tolerance = 1e-9)))
    }
    p <- vapply(seq_along(beta0), function(i) {
      pvalue((s[["est"]] - beta0[i]) / s[["se"]], lit[[i]]$num / lit[[i]]$se)
    }, numeric(1))
    ci <- t(vapply(levels, function(l) confset(mf, s[["est"]], s[["se"]], 1 - l),
                   numeric(2)))
    list(h = as.integer(h), est = s[["est"]], se = s[["se"]], beta0 = beta0,
         num = sapply(lit, `[[`, "num"),
         se_ratio = sapply(lit, `[[`, "se") / s[["se"]],
         p = p, levels = levels, ci = ci)
  })
  message(name, " done")
  list(name = name, type = type, B = ncol(W), seed = seed, G = length(clusters),
       horizons = out)
}

# Cases ----------------------------------------------------------------------------

B <- 199
cases <- list()

hs <- c(0, 2, 4)
cases$did_time <- one_case(
  "did_time",
  setNames(lapply(hs, function(h) did_sample(sim_did, h, "time")), hs),
  "treat", character(0), "time", "rademacher", B, seed = 101
)

hs <- c(0, 3)
cases$did_twoways_webb <- one_case(
  "did_twoways_webb",
  setNames(lapply(hs, function(h) did_sample(sim_did, h, c("unit", "time"))), hs),
  "treat", character(0), c("unit", "time"), "webb", B, seed = 102
)

hs <- c(0, 2)
cases$panel_individual <- one_case(
  "panel_individual",
  setNames(lapply(hs, function(h) panel_sample(sim_panel, h, "unit")), hs),
  "x", c("y_l1", "x_l1"), "unit", "rademacher", B, seed = 103
)

hs <- c(1)
cases$panel_time <- one_case(
  "panel_time",
  setNames(lapply(hs, function(h) panel_sample(sim_panel, h, "time")), hs),
  "x", c("y_l1", "x_l1"), "time", "webb", B, seed = 104
)

# Two-way fixed effects with clusters of two units each
hs <- c(0, 1)
cases$panel_twoways_grouped <- one_case(
  "panel_twoways_grouped",
  setNames(lapply(hs, function(h) {
    panel_sample(sim_panel, h, c("unit", "time"), (sim_panel$id - 1) %/% 2)
  }), hs),
  "x", c("y_l1", "x_l1"), c("unit", "time"), "rademacher", B, seed = 106
)

# Unit fixed effects with clusters that cut across units (five groups of
# years): all 32 sign vectors
hs <- c(0, 1)
cases$panel_individual_crossed <- one_case(
  "panel_individual_crossed",
  setNames(lapply(hs, function(h) {
    panel_sample(sim_panel, h, "unit", sim_panel$year %% 5)
  }), hs),
  "x", c("y_l1", "x_l1"), "unit", "webb", B, seed = 107
)

# Eight units: all 256 sign vectors with B = 999
units <- c(1, 2, 3, 6, 10, 12, 14, 20)
small <- sim_did[sim_did$unit %in% units, ]
hs <- c(0, 2)
cases$did_enumerated <- one_case(
  "did_enumerated",
  setNames(lapply(hs, function(h) did_sample(small, h, "time")), hs),
  "treat", character(0), "time", "rademacher", 999, seed = 105
)
cases$did_enumerated$units <- units

saveRDS(cases, "tests/testthat/fixtures/wild_transcription.rds")

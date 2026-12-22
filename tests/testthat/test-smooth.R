# Smooth local projections (Barnichon and Brownlees 2019).
#
# Reference values come from the authors' code, run unchanged by
# data-raw/make_slp_reference.R: lproj.R for the demonstration (responses,
# cross-validation, shock size), locproj_conf.m in Octave and the stacked
# sandwich of their p. 525 for the standard errors. For states and iv(),
# which the authors' code does not cover, the tests below compare with a
# generalized ridge regression on the stacked regressions of all horizons.

slp_ref <- function() {
  readRDS(test_path("fixtures", "slp_reference.rds"))
}

# Mean square of the interest rate net of the controls of the demonstration
# (yg and pi in t, 4 lags of yg, pi and ir) over horizons 1 to 20: the
# factor s between the unit-free lambda of lp() and that of lproj.R.
bb_shock_ms <- function() {
  d <- us_macro
  n <- nrow(d)
  lagged <- function(v, k) c(rep(NA, k), v[seq_len(n - k)])
  reg <- data.frame(ir = d$ir, yg = d$yg, pi = d$pi)
  for (k in 1:4) {
    reg[[paste0("yg", k)]] <- lagged(d$yg, k)
    reg[[paste0("pi", k)]] <- lagged(d$pi, k)
    reg[[paste0("ir", k)]] <- lagged(d$ir, k)
  }
  ssr <- obs <- 0
  for (h in 1:20) {
    rows <- 5:(n - h)
    ssr <- ssr + sum(stats::resid(stats::lm(ir ~ ., data = reg[rows, ]))^2)
    obs <- obs + length(rows)
  }
  ssr / obs
}

bb_fit <- function(lambda, shock_size = "unit", bands = "ols", ...) {
  lp(
    us_macro,
    outcome = yg,
    shock = ir,
    lags = 4,
    horizons = 20,
    identify = recursive(order = c(yg, pi, ir)),
    shock_size = shock_size,
    estimator = "smooth",
    options = lp_options(smooth_order = 2, smooth_lambda = lambda,
                         smooth_bands = bands, ...)
  )
}

# Penalized least squares by QR on the design augmented with the rows
# sqrt(penalty) * D: the stacked design alone has two more spline columns
# than horizons per regime, so X'X is close to singular and an explicit
# inverse of X'X + penalty loses digits. Returns the coefficients and the
# bread (X'X + D'D penalty)^{-1}.
penalized_ls <- function(X, Y, Dpen) {
  q <- qr(rbind(X, Dpen))
  R <- qr.R(q)
  bread <- matrix(0, ncol(X), ncol(X))
  bread[q$pivot, q$pivot] <- chol2inv(R)
  list(coef = qr.coef(q, c(Y, rep(0, nrow(Dpen)))), bread = bread)
}

# Generalized ridge on the stacked regressions of all horizons (Barnichon
# and Brownlees 2019, eq. 5 and p. 525), with the controls of each horizon
# unpenalized. `pieces` holds per horizon the outcome y, the shock x
# (n x b), its first-stage fitted value xhat (x itself without iv()), the
# controls W and the shock dates. The penalty is lambda * s * TS * P with
# s * TS the sum over horizons of the squared fitted shock net of W,
# averaged over regimes. Standard errors: Newey-West with L lags on the
# scores summed per shock date, with the structural residuals.
stacked_smooth <- function(pieces, lambda, r, L, K = diag(ncol(pieces[[1]]$x))) {
  b  <- ncol(pieces[[1]]$x)
  h  <- vapply(pieces, `[[`, numeric(1), "h")
  B  <- splines::splineDesign(seq(min(h) - 3, max(h) + 3), h, 4,
                              outer.ok = TRUE)
  nb <- ncol(B)
  mw <- vapply(pieces, function(p) ncol(p$W), numeric(1))
  nc <- b * nb + sum(mw)
  rows <- function(i, x) {
    cbind(do.call(cbind, lapply(seq_len(b), function(j) outer(x[, j], B[i, ]))),
          matrix(0, nrow(x), sum(mw[seq_len(i - 1)])), pieces[[i]]$W,
          matrix(0, nrow(x), sum(mw) - sum(mw[seq_len(i)])))
  }
  Xf <- do.call(rbind, lapply(seq_along(pieces), function(i) rows(i, pieces[[i]]$xhat)))
  Xa <- do.call(rbind, lapply(seq_along(pieces), function(i) rows(i, pieces[[i]]$x)))
  Y  <- unlist(lapply(pieces, `[[`, "y"))
  tt <- unlist(lapply(pieces, `[[`, "time"))
  pen <- sum(vapply(pieces, function(p) {
    sum(qr.resid(qr(p$W), p$xhat)^2)
  }, numeric(1))) / b
  D <- kronecker(diag(b), diff(diag(nb), differences = r))
  Dpen <- sqrt(lambda * pen) * cbind(D, matrix(0, nrow(D), nc - ncol(D)))
  fit <- penalized_ls(Xf, Y, Dpen)
  bread <- fit$bread
  theta <- fit$coef
  # Loadings of target r at horizon i on the coefficients
  load <- function(i, k) {
    g <- numeric(nc)
    for (j in seq_len(b)) g[(j - 1) * nb + seq_len(nb)] <- K[j, k] * B[i, ]
    g
  }
  G <- do.call(cbind, lapply(seq_len(ncol(K)), function(k) {
    vapply(seq_along(pieces), function(i) load(i, k), numeric(nc))
  }))
  u <- drop(Y - Xa %*% theta)
  scores <- rowsum(Xf * u, tt)
  dates <- as.integer(rownames(scores))
  S <- matrix(0, max(dates) - min(dates) + 1, nc)
  S[dates - min(dates) + 1, ] <- scores
  meat <- crossprod(S)
  for (l in seq_len(L)) {
    Gl <- crossprod(S[(l + 1):nrow(S), , drop = FALSE],
                    S[seq_len(nrow(S) - l), , drop = FALSE])
    meat <- meat + (1 - l / (L + 1)) * (Gl + t(Gl))
  }
  V <- bread %*% meat %*% bread
  list(estimate = drop(crossprod(G, theta)),
       std.error = sqrt(diag(t(G) %*% V %*% G)))
}

# Pieces for stacked_smooth() from the designs of lp() for the first shock,
# horizons `hs`.
stacked_pieces <- function(spec, hs, outcome = 1) {
  K <- regime_contrasts(spec)
  b <- nrow(K)
  frames <- design_frames(spec, spec@lags)
  lapply(hs, function(h) {
    des <- build_designs(spec, h, spec@lags, frames = frames)[[1]]
    cols <- apply(des$C[, seq_len(b), drop = FALSE] != 0, 2, which)
    x <- des$X[, cols, drop = FALSE]
    xhat <- if (is.null(des$Z)) x else qr.fitted(qr(des$Z), x)
    list(h = h, y = des$Y[, outcome], x = x, xhat = xhat,
         W = des$X[, -cols, drop = FALSE], time = des$time)
  })
}


# Replication of the authors' code -------------------------------------------------

test_that("lp() reproduces the demonstration of Barnichon and Brownlees", {
  ref <- slp_ref()$demo
  s <- bb_shock_ms()
  fit <- bb_fit(ref$lambda / s, shock_size = "sd")
  info <- fit@estimator_info

  # Responses to one standard deviation for each lambda, horizons 1 to 20
  expect_equal(info$path[[1]][, 1, ], ref$ir[-1, ], tolerance = 1e-8)
  # Cross-validation errors and the chosen lambda
  expect_equal(info$cv[[1]], ref$rss, tolerance = 1e-8)
  expect_identical(which(info$lambda == info$families$lambda), ref$idx_opt)
  expect_equal(info$families$lambda * info$families$shock_ms,
               ref$lambda[ref$idx_opt], tolerance = 1e-8)
  expect_equal(info$families$shock_ms, s, tolerance = 1e-10)
  # The response at the chosen lambda, with the impact set to zero
  irf <- tidy(fit)
  expect_equal(irf$estimate, ref$ir[, ref$idx_opt], tolerance = 1e-8)
  # Size of the shock: one standard deviation of the orthogonalized shock
  unit <- bb_fit(ref$lambda[ref$idx_opt] / s)
  expect_equal(irf$estimate[-1] / tidy(unit)$estimate[-1],
               rep(ref$delta, 20), tolerance = 1e-8)
})

test_that("smooth standard errors match locproj_conf.m and the stacked sandwich", {
  ref <- slp_ref()
  s <- bb_shock_ms()
  fit <- bb_fit(ref$stacked$lambda / s, bands = "smooth")
  irf <- tidy(fit)

  # Barnichon and Brownlees (2019, p. 525) on lproj()'s stacked matrix,
  # Newey-West with 20 lags over all shock dates
  expect_equal(irf$estimate[-1], ref$stacked$mul, tolerance = 1e-8)
  expect_equal(irf$std.error[-1], ref$stacked$se, tolerance = 1e-8)

  # locproj_conf.m in Octave sums the scores of the dates t <= T - HR - 1
  expect_equal(irf$estimate[-1], ref$octave$mul, tolerance = 1e-8)
  a <- aligned_influence(fit)
  keep <- a$time - min(a$time) + 1 <= ref$octave$last_date
  se <- sqrt(as.vector(nw_diag(a$psi[keep, -1, drop = FALSE], 20)))
  expect_equal(se, ref$octave$ster, tolerance = 1e-8)
})


# Properties ------------------------------------------------------------------------

test_that("lambda = 0 gives the ordinary local projection", {
  ols <- lp(
    interest_rules_var_data,
    outcome = c(GDP_gap, Infl, FF),
    lags = 4,
    horizons = 12,
    identify = recursive()
  )
  smooth <- lp(
    interest_rules_var_data,
    outcome = c(GDP_gap, Infl, FF),
    lags = 4,
    horizons = 12,
    identify = recursive(),
    estimator = "smooth",
    options = lp_options(smooth_lambda = 0)
  )
  expect_equal(tidy(smooth), tidy(ols), tolerance = 1e-12)

  # With smooth bands the influence functions are those of OLS, with
  # Newey-West over the horizons
  nw <- lp(
    interest_rules_var_data,
    outcome = c(GDP_gap, Infl, FF),
    lags = 4,
    horizons = 12,
    identify = recursive(),
    vcov = "NW",
    options = lp_options(nw_lag = 12)
  )
  smooth_nw <- lp(
    interest_rules_var_data,
    outcome = c(GDP_gap, Infl, FF),
    lags = 4,
    horizons = 12,
    identify = recursive(),
    estimator = "smooth",
    options = lp_options(smooth_lambda = 0, smooth_bands = "smooth")
  )
  expect_equal(tidy(smooth_nw), tidy(nw), tolerance = 1e-12)
})

test_that("a large lambda gives a polynomial of degree r - 1", {
  for (r in 1:3) {
    fits <- lapply(c(1e7, Inf), function(l) {
      lp(
        interest_rules_var_data,
        outcome = GDP_gap,
        shock = FF,
        lags = 4,
        horizons = 12,
        estimator = "smooth",
        options = lp_options(smooth_order = r, smooth_lambda = l)
      )
    })
    est <- lapply(fits, function(f) tidy(f)$estimate)
    h <- 0:12
    poly_fit <- if (r == 1) stats::lm(est[[2]] ~ 1) else
      stats::lm(est[[2]] ~ stats::poly(h, r - 1))
    expect_lt(max(abs(stats::resid(poly_fit))), 1e-10)
    expect_equal(est[[1]], est[[2]], tolerance = 1e-5)
  }

  # The limit is the polynomial fitted to the ordinary responses with the
  # weights S_h, which for an observed shock without missing values are
  # the squared shock net of the controls
  ols <- lp(
    interest_rules_var_data,
    outcome = GDP_gap,
    shock = FF,
    lags = 4,
    horizons = 12
  )
  spec <- make_spec(interest_rules_var_data, GDP_gap, FF, lags = 4L,
                    horizons = 12L)
  w <- vapply(stacked_pieces(spec, 0:12), function(p) {
    sum(qr.resid(qr(p$W), p$x)^2)
  }, numeric(1))
  wls <- stats::lm(tidy(ols)$estimate ~ stats::poly(0:12, 2, raw = TRUE),
                   weights = w)
  expect_equal(est[[2]], unname(stats::fitted(wls)), tolerance = 1e-10)
})

test_that("smooth_bands = \"ols\" keeps the bands of the ordinary projection", {
  for (bands in c("pointwise", "supt")) {
    ols <- lp(
      interest_rules_var_data,
      outcome = c(GDP_gap, Infl, FF),
      lags = 4,
      horizons = 12,
      identify = recursive(),
      bands = bands
    )
    smooth <- lp(
      interest_rules_var_data,
      outcome = c(GDP_gap, Infl, FF),
      lags = 4,
      horizons = 12,
      identify = recursive(),
      bands = bands,
      estimator = "smooth"
    )
    a <- tidy(ols, conf.level = c(0.68, 0.9))
    b <- tidy(smooth, conf.level = c(0.68, 0.9))
    expect_equal(b$std.error, a$std.error, tolerance = 1e-12)
    expect_equal(b$conf.high - b$conf.low, a$conf.high - a$conf.low,
                 tolerance = 1e-12)
    expect_equal(vcov(smooth), vcov(ols), tolerance = 1e-12)
    expect_equal(smooth@critical, ols@critical, tolerance = 1e-12)
    # The point estimates differ and the band is not centered on them
    expect_false(isTRUE(all.equal(b$estimate, a$estimate)))
    expect_equal(smooth@estimator_info$ols$estimate, ols@irf$estimate,
                 tolerance = 1e-12)
  }
})

test_that("the response of an outcome does not depend on the other outcomes", {
  all <- lp(
    interest_rules_var_data,
    outcome = c(GDP_gap, Infl, FF),
    shock = FF,
    lags = 4,
    horizons = 12,
    identify = recursive(),
    estimator = "smooth",
    options = lp_options(smooth_bands = "smooth")
  )
  one <- lp(
    interest_rules_var_data,
    outcome = Infl,
    shock = FF,
    lags = 4,
    horizons = 12,
    identify = recursive(order = c(GDP_gap, Infl, FF)),
    estimator = "smooth",
    options = lp_options(smooth_bands = "smooth")
  )
  a <- tidy(all)
  expect_equal(tidy(one), a[a$outcome == "Infl", ], tolerance = 1e-12,
               ignore_attr = TRUE)
  fam <- all@estimator_info$families
  expect_equal(one@estimator_info$families$lambda,
               fam$lambda[fam$outcome == "Infl"])

  # Observed shock: each outcome has its own equation
  both <- lp(
    interest_rules_var_data,
    outcome = c(GDP_gap, Infl),
    shock = FF,
    lags = 4,
    horizons = 12,
    estimator = "smooth"
  )
  gdp <- lp(
    interest_rules_var_data,
    outcome = GDP_gap,
    shock = FF,
    lags = 4,
    horizons = 12,
    estimator = "smooth"
  )
  b <- tidy(both)
  expect_equal(tidy(gdp), b[b$outcome == "GDP_gap", ], tolerance = 1e-12,
               ignore_attr = TRUE)
})

test_that("states smooth each regime with one lambda, as a stacked regression", {
  rz <- ag_data[-(1:6), ]
  st <- state(
    GDP_MA - 0.8,
    transition = "logistic",
    gamma = 3,
    difference = TRUE
  )
  opts <- lp_options(smooth_lambda = 0.5, smooth_bands = "smooth")
  fit <- lp(
    rz,
    outcome = GDP,
    shock = Gov_shock_mean,
    lags = 4,
    controls = GDP_MA,
    horizons = 12,
    state = st,
    estimator = "smooth",
    options = opts
  )
  spec <- make_spec(rz, GDP, Gov_shock_mean, lags = 4L, controls = GDP_MA,
                    horizons = 12L, state = st, estimator = "smooth",
                    options = opts)
  ref <- stacked_smooth(stacked_pieces(spec, 0:12), 0.5, 3, 12,
                        K = regime_contrasts(spec))
  irf <- tidy(fit)
  irf <- irf[base::order(match(irf$state, c("low", "high", "difference")),
                         irf$h), ]
  expect_equal(irf$estimate, ref$estimate, tolerance = 1e-8)
  expect_equal(irf$std.error, ref$std.error, tolerance = 1e-8)
  # The difference is that of the regimes
  expect_equal(irf$estimate[irf$state == "difference"],
               irf$estimate[irf$state == "high"] -
                 irf$estimate[irf$state == "low"], tolerance = 1e-12)
  expect_length(unique(fit@estimator_info$families$lambda), 1)
})

test_that("iv() smooths the two-stage estimate with structural residuals", {
  opts <- lp_options(smooth_lambda = 0.2, smooth_bands = "smooth")
  fit <- lp(
    ag_data,
    outcome = GDP,
    shock = Gov,
    lags = 4,
    horizons = 12,
    identify = iv(Gov_shock_mean),
    estimator = "smooth",
    options = opts
  )
  spec <- make_spec(ag_data, GDP, Gov, lags = 4L, horizons = 12L,
                    identify = iv(Gov_shock_mean), estimator = "smooth",
                    options = opts)
  ref <- stacked_smooth(stacked_pieces(spec, 0:12), 0.2, 3, 12)
  irf <- tidy(fit)
  expect_equal(irf$estimate, ref$estimate, tolerance = 1e-8)
  expect_equal(irf$std.error, ref$std.error, tolerance = 1e-8)
})

test_that("cross-validation of states and iv() matches stacked block predictions", {
  # Mean over K blocks of shock dates of the mean squared prediction error,
  # each block predicted from a stacked fit on the others with the penalty
  # times (K - 1) / K (lproj.cv() of Barnichon and Brownlees 2019)
  stacked_cv <- function(pieces, lambda, r, folds) {
    b <- ncol(pieces[[1]]$x)
    dates <- unlist(lapply(pieces, `[[`, "time"))
    t0 <- min(dates) - 1
    n_dates <- max(dates) - t0
    pen <- sum(vapply(pieces, function(p) {
      sum(qr.resid(qr(p$W), p$xhat)^2)
    }, numeric(1))) / b * (folds - 1) / folds
    h <- vapply(pieces, `[[`, numeric(1), "h")
    B <- splines::splineDesign(seq(min(h) - 3, max(h) + 3), h, 4,
                               outer.ok = TRUE)
    nb <- ncol(B)
    D <- kronecker(diag(b), diff(diag(nb), differences = r))
    vapply(seq_len(folds), function(i) {
      fits <- lapply(seq_along(pieces), function(k) {
        p <- pieces[[k]]
        blk <- ceiling(((p$time - t0) / n_dates) * folds)
        list(k = k, inside = blk != i, p = p)
      })
      design <- function(f, rows) {
        x <- f$p$xhat[rows, , drop = FALSE]
        do.call(cbind, lapply(seq_len(b), function(j) outer(x[, j], B[f$k, ])))
      }
      # Stacked in-sample fit with free controls per horizon
      mw <- vapply(fits, function(f) ncol(f$p$W), numeric(1))
      X <- do.call(rbind, lapply(seq_along(fits), function(k) {
        f <- fits[[k]]
        rows <- f$inside
        cbind(design(f, rows), matrix(0, sum(rows), sum(mw[seq_len(k - 1)])),
              f$p$W[rows, , drop = FALSE],
              matrix(0, sum(rows), sum(mw) - sum(mw[seq_len(k)])))
      }))
      Y <- unlist(lapply(fits, function(f) f$p$y[f$inside]))
      Dpen <- sqrt(lambda * pen) * cbind(D, matrix(0, nrow(D), ncol(X) - ncol(D)))
      theta <- penalized_ls(X, Y, Dpen)$coef
      Xo <- do.call(rbind, lapply(seq_along(fits), function(k) {
        f <- fits[[k]]
        rows <- !f$inside
        cbind(design(f, rows), matrix(0, sum(rows), sum(mw[seq_len(k - 1)])),
              f$p$W[rows, , drop = FALSE],
              matrix(0, sum(rows), sum(mw) - sum(mw[seq_len(k)])))
      }))
      Yo <- unlist(lapply(fits, function(f) f$p$y[!f$inside]))
      mean((Yo - Xo %*% theta)^2)
    }, numeric(1))
  }

  # A short grid, so that the warning at its ends is expected
  grid <- c(0.05, 1, 20)
  rz <- ag_data[-(1:6), ]
  st <- state(GDP_MA - 0.8, transition = "logistic", gamma = 3)
  opts <- lp_options(smooth_lambda = grid, smooth_folds = 4)
  fit <- suppressWarnings(lp(
    rz,
    outcome = GDP,
    shock = Gov_shock_mean,
    lags = 2,
    horizons = 8,
    state = st,
    estimator = "smooth",
    options = opts
  ))
  spec <- make_spec(rz, GDP, Gov_shock_mean, lags = 2L, horizons = 8L,
                    state = st, estimator = "smooth", options = opts)
  pieces <- stacked_pieces(spec, 0:8)
  ref <- vapply(grid, function(l) mean(stacked_cv(pieces, l, 3, 4)),
                numeric(1))
  expect_equal(fit@estimator_info$cv[[1]], ref, tolerance = 1e-8)

  fit <- suppressWarnings(lp(
    ag_data,
    outcome = GDP,
    shock = Gov,
    lags = 2,
    horizons = 8,
    identify = iv(Gov_shock_mean),
    estimator = "smooth",
    options = opts
  ))
  spec <- make_spec(ag_data, GDP, Gov, lags = 2L, horizons = 8L,
                    identify = iv(Gov_shock_mean), estimator = "smooth",
                    options = opts)
  pieces <- stacked_pieces(spec, 0:8)
  ref <- vapply(grid, function(l) mean(stacked_cv(pieces, l, 3, 4)),
                numeric(1))
  expect_equal(fit@estimator_info$cv[[1]], ref, tolerance = 1e-8)
})

test_that("the impact responses set by recursive() are not smoothed", {
  fit <- lp(
    interest_rules_var_data,
    outcome = c(GDP_gap, Infl, FF),
    lags = 4,
    horizons = 12,
    identify = recursive(),
    estimator = "smooth",
    options = lp_options(smooth_bands = "smooth")
  )
  irf <- tidy(fit)
  h0 <- irf[irf$h == 0, ]
  own <- h0$outcome == h0$shock
  before <- match(h0$outcome, c("GDP_gap", "Infl", "FF")) <
    match(h0$shock, c("GDP_gap", "Infl", "FF"))
  expect_equal(h0$estimate[own], rep(1, 3))
  expect_equal(h0$estimate[before], rep(0, 3))
  expect_equal(h0$std.error[own | before], rep(0, 6))
  fam <- fit@estimator_info$families
  expect_equal(fam$h_first, ifelse(
    match(fam$outcome, c("GDP_gap", "Infl", "FF")) <=
      match(fam$shock, c("GDP_gap", "Infl", "FF")), 1L, 0L))
  # vcov() and sup-t bands use the smooth influence functions
  expect_equal(sqrt(diag(vcov(fit))), fit@irf$std.error, tolerance = 1e-12,
               ignore_attr = TRUE)
})


# Combinations ----------------------------------------------------------------------

test_that("estimator = \"smooth\" runs with every allowed setting", {
  ir <- interest_rules_var_data
  ir_na <- ir
  ir_na$GDP_gap[50] <- NA
  fits <- list(
    controls = lp(ir, outcome = GDP_gap, shock = FF, lags = 2,
                  controls = Infl, horizons = 8, estimator = "smooth"),
    contemporaneous = lp(ir, outcome = FF, shock = Infl, lags = 2,
                         contemporaneous = GDP_gap, horizons = 8,
                         estimator = "smooth"),
    long_diff = lp(ir, outcome = GDP_gap, shock = FF, lags = 2,
                   horizons = 8, transform = "long_diff",
                   estimator = "smooth"),
    cumulative = lp(ir, outcome = GDP_gap, shock = FF, lags = 2,
                    horizons = 8, transform = "cumulative",
                    estimator = "smooth"),
    lags0 = lp(ir, outcome = GDP_gap, shock = FF, lags = 0, horizons = 8,
               estimator = "smooth"),
    no_shock_lags = lp(ir, outcome = GDP_gap, shock = FF,
                       lags = lag_lengths(2, shock = 0), horizons = 8,
                       estimator = "smooth"),
    lag_lengths = lp(ir, outcome = GDP_gap, shock = FF, controls = Infl,
                     lags = lag_lengths(3, controls = 1), horizons = 8,
                     estimator = "smooth"),
    select_lags = lp(ir, outcome = GDP_gap, shock = FF,
                     lags = select_lags("BIC", max = 4), horizons = 8,
                     estimator = "smooth"),
    trend2 = lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 8,
                estimator = "smooth",
                options = lp_options(deterministic = "trend2")),
    none = lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 8,
              estimator = "smooth",
              options = lp_options(deterministic = "none")),
    fixed = lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 8,
               estimator = "smooth", options = lp_options(sample = "fixed")),
    sd = lp(ir, outcome = c(GDP_gap, FF), lags = 2, horizons = 8,
            identify = recursive(), shock_size = "sd", estimator = "smooth"),
    missing = lp(ir_na, outcome = GDP_gap, shock = FF, lags = 2,
                 horizons = 8, estimator = "smooth",
                 options = lp_options(smooth_bands = "smooth")),
    hc0 = lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 8,
             vcov = "HC0", estimator = "smooth"),
    iid = lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 8,
             vcov = "iid", estimator = "smooth"),
    nw_lag = lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 8,
                vcov = "NW", estimator = "smooth",
                options = lp_options(smooth_bands = "smooth", nw_lag = 4)),
    supt = lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 8,
              bands = "supt", estimator = "smooth",
              options = lp_options(smooth_bands = "smooth"))
  )
  for (nm in names(fits)) {
    irf <- tidy(fits[[nm]])
    expect_true(all(is.finite(irf$estimate)), label = nm)
    expect_true(all(is.finite(irf$std.error)), label = nm)
    expect_true(all(is.na(fits[[nm]]@irf$sig.se) |
                      fits[[nm]]@irf$std.error == 0), label = nm)
  }
  expect_equal(nrow(fits$supt@critical), 2)
  # Bandwidth from nw_lag
  expect_match(utils::capture.output(print(fits$nw_lag)), "bandwidth 4",
               all = FALSE)

  # The shock size scales the smooth response of each shock
  sd <- lp(ir, outcome = c(GDP_gap, FF), lags = 2, horizons = 8,
           identify = recursive(), shock_size = "sd", estimator = "smooth",
           options = lp_options(smooth_lambda = 0.3))
  unit <- lp(ir, outcome = c(GDP_gap, FF), lags = 2, horizons = 8,
             identify = recursive(), estimator = "smooth",
             options = lp_options(smooth_lambda = 0.3))
  a <- tidy(sd)
  b <- tidy(unit)
  for (s in c("GDP_gap", "FF")) {
    rows <- a$shock == s & b$estimate != 0
    ratio <- a$estimate[rows] / b$estimate[rows]
    expect_equal(ratio, rep(ratio[1], length(ratio)), tolerance = 1e-12)
  }
})

test_that("estimator = \"smooth\" explains the settings it does not cover", {
  ir <- interest_rules_var_data
  expect_snapshot(error = TRUE, {
    lp(ir, outcome = c(GDP_gap, Infl, FF), lags = 4,
       identify = recursive(method = "jorda"), estimator = "smooth")
    lp(sim_panel, outcome = y, shock = x, lags = 2,
       panel = panel(id, year), estimator = "smooth")
    lp(ir, outcome = GDP_gap, shock = FF, lags = 4,
       options = lp_options(smooth_order = 2, smooth_bands = "smooth"))
    lp(ir, outcome = GDP_gap, shock = FF, lags = 4, estimator = "smooth",
       options = lp_options(smooth_lambda = 1, smooth_folds = 4))
    lp(ir, outcome = GDP_gap, shock = FF, lags = 4, vcov = "HC1",
       estimator = "smooth", options = lp_options(smooth_bands = "smooth"))
    lp(ir, outcome = GDP_gap, shock = FF, lags = 4, horizons = 2,
       estimator = "smooth")
    lp(ir, outcome = FF, lags = 4, horizons = 3, identify = recursive(),
       estimator = "smooth")
    lp(ir[1:30, ], outcome = GDP_gap, shock = FF, lags = 4, horizons = 10,
       estimator = "smooth", options = lp_options(smooth_folds = 2))
    lp(ir, outcome = GDP_gap, shock = FF, lags = 4, estimator = "lasso")
  })
  fit <- lp(ir, outcome = GDP_gap, shock = FF, lags = 4, horizons = 8,
            estimator = "smooth")
  expect_snapshot(tidy(fit, significance = TRUE), error = TRUE)
  expect_true(all(is.na(fit@irf$sig.se)))
})

test_that("lp_options() checks the smooth settings", {
  expect_snapshot(error = TRUE, {
    lp_options(smooth_order = 0)
    lp_options(smooth_lambda = -1)
    lp_options(smooth_lambda = c(1, NA))
    lp_options(smooth_folds = 1)
    lp_options(smooth_bands = "both")
  })
  expect_identical(lp_options(smooth_lambda = c(2, 0, 2, 1))@smooth_lambda,
                   c(0, 1, 2))
  expect_snapshot(lp_options(smooth_order = 2, smooth_lambda = c(0.1, 1)))
})

test_that("lp() warns when cross-validation picks the end of the grid", {
  ir <- interest_rules_var_data
  expect_snapshot(
    fit <- lp(ir, outcome = GDP_gap, shock = FF, lags = 4, horizons = 12,
              estimator = "smooth",
              options = lp_options(smooth_lambda = c(10, 100)))
  )
  # No warning at the limits 0 and Inf
  expect_no_warning(
    lp(ir, outcome = GDP_gap, shock = FF, lags = 4, horizons = 12,
       estimator = "smooth", options = lp_options(smooth_lambda = c(0, Inf)))
  )
})


# Output ----------------------------------------------------------------------------

test_that("print(), summary() and glance() show the smoothing", {
  fit <- lp(
    us_macro,
    outcome = yg,
    shock = ir,
    lags = 4,
    horizons = 8,
    identify = recursive(order = c(yg, pi, ir)),
    estimator = "smooth",
    options = lp_options(smooth_order = 2)
  )
  expect_snapshot({
    fit
    summary(fit)
  })
  g <- glance(fit)
  expect_true("lambda" %in% names(g))
  expect_equal(unique(g$lambda), fit@estimator_info$families$lambda)

  fixed <- lp(
    us_macro,
    outcome = c(yg, pi),
    shock = ir,
    lags = 4,
    horizons = 8,
    identify = recursive(order = c(yg, pi, ir)),
    estimator = "smooth",
    options = lp_options(smooth_lambda = 0.1, smooth_bands = "smooth")
  )
  expect_snapshot(fixed)
})

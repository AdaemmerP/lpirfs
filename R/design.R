# Designs per horizon.
#
# Each equation is described by a lag specification: one row per regressor
# with the variable, its lag (0 = value in t) and its role. Outcomes whose
# equations have the same specification share one design, so their
# regressions run together; an outcome's own lags enter only its own
# equation, which keeps its response independent of the other outcomes.

# Lag lengths per group as a named integer vector: default, outcome, shock,
# controls, contemporaneous. `p` is a number (the same length for every
# group), a lag_lengths() object or such a vector already.
lag_groups <- c("default", "outcome", "shock", "controls", "contemporaneous")

lag_vector <- function(p) {
  if (S7::S7_inherits(p, lp_lag_lengths)) {
    p <- c(p@default, p@outcome, p@shock, p@controls, p@contemporaneous)
  } else if (length(p) == 1) {
    p <- rep(p, length(lag_groups))
  }
  stats::setNames(as.integer(p), lag_groups)
}

# Lag specification of the equation for outcome k with lag lengths p per
# group (see lag_vector()).
#   role "lag"              lags 1..p_g of a variable of group g
#   role "contemporaneous"  value in t of a contemporaneous control
#   role "shock"            observed or instrumented shock in t
#   role "system"           system variable in t, recursive identification
# Instruments take the default length, so that leaving out the lags of the
# shock keeps those of the instruments. With recursive(), the variables of
# the ordering take the default length, which resolve_spec() requires for
# the shock and the outcome as well. A variable in several groups keeps the
# length of its first group. Lags are ordered by lag, then by variable.
lag_spec <- function(spec, k, p) {
  type <- identification_type(spec@identify)
  p <- lag_vector(p)
  # With asymmetry(), max(shock, 0) enters with the shock, in t and lagged
  # (Goncalves, Herrera, Kilian and Pesavento 2021, Proposition 5.1).
  shocks <- c(spec@shock, spec@shock_positive)
  groups <- switch(type,
    observed           = list(k, shocks, spec@controls,
                              spec@contemporaneous),
    iv                 = list(k, spec@shock, spec@controls,
                              spec@contemporaneous, spec@instruments),
    recursive_controls = list(spec@order, k, spec@controls,
                              spec@contemporaneous),
    recursive_jorda    = list(spec@order, spec@controls, spec@contemporaneous)
  )
  glen <- switch(type,
    observed           = p[c("outcome", "shock", "controls",
                             "contemporaneous")],
    iv                 = p[c("outcome", "shock", "controls",
                             "contemporaneous", "default")],
    recursive_controls = p[c("default", "outcome", "controls",
                             "contemporaneous")],
    recursive_jorda    = p[c("default", "controls", "contemporaneous")]
  )
  lagged <- unlist(groups)
  len <- rep(unname(glen), lengths(groups))
  first <- !duplicated(lagged)
  lagged <- lagged[first]
  len <- len[first]
  now <- c(spec@contemporaneous,
           if (type == "observed") shocks,
           if (type == "iv") spec@shock,
           if (type == "recursive_controls") spec@order)
  now_role <- c(rep("contemporaneous", length(spec@contemporaneous)),
                rep(if (type == "recursive_controls") "system" else "shock",
                    length(now) - length(spec@contemporaneous)))

  lag <- unlist(lapply(seq_len(max(len, 0L)), function(l) {
    rep(l, sum(len >= l))
  }))
  var <- unlist(lapply(seq_len(max(len, 0L)), function(l) lagged[len >= l]))
  list2DF(list(
    var  = c(as.character(var), now),
    lag  = c(as.integer(lag), integer(length(now))),
    role = c(rep("lag", length(var)), now_role)
  ))
}

# Deterministic terms of the designs. In a panel with fixed effects these
# absorb the constant.
design_deterministic <- function(spec) {
  if (!is.null(spec@panel) && spec@panel@fe != "none") return("none")
  spec@options@deterministic
}

# Unit of each row as an integer code, NULL for a time series.
unit_codes <- function(spec) {
  if (is.null(spec@panel)) return(NULL)
  unit <- spec@data[[spec@id]]
  match(unit, unique(unit))
}

deterministic_count <- function(deterministic) {
  switch(deterministic, none = 0L, constant = 1L, trend = 2L, trend2 = 3L)
}

# Constant and trends in t / T, scaled to keep X'X well conditioned; their
# coefficients are not reported.
deterministic_terms <- function(deterministic, n) {
  tt <- seq_len(n) / n
  switch(deterministic,
    none     = matrix(numeric(0), n, 0),
    constant = cbind(const = rep(1, n)),
    trend    = cbind(const = rep(1, n), trend = tt),
    trend2   = cbind(const = rep(1, n), trend = tt, trend2 = tt^2)
  )
}

regressor_names <- function(ls) {
  ifelse(ls$lag == 0, ls$var, paste0(ls$var, "_l", ls$lag))
}

# Regressor matrix on the full time grid, one row per period t (per unit and
# period in a panel).
regressor_matrix <- function(data, ls, deterministic, unit = NULL) {
  cols <- lapply(seq_len(nrow(ls)), function(i) {
    shift(data[[ls$var[i]]], ls$lag[i], unit)
  })
  X <- do.call(cbind, cols)
  colnames(X) <- regressor_names(ls)
  cbind(deterministic_terms(deterministic, nrow(data)), X)
}

# Group the outcomes by their lag specification. Returns a list of groups,
# each with the outcomes and the shared specification.
#
# With an observed or instrumented shock, outcomes that are also controls
# have the same regressors in a different order. Their equations are put in
# one order, so that they share a design and one QR, as long as they also
# share the sample: groups are merged only when the outcomes of each group
# are missing in the same rows taken together, which every transformation
# of the outcome preserves. The bootstrap keeps the groups apart (`merge =
# FALSE`), since it draws the data of each group from its own VAR.
design_groups <- function(spec, p, merge = TRUE) {
  spec_key <- function(s) paste(s$var, s$lag, s$role, collapse = "|")
  specs  <- lapply(spec@outcome, function(k) lag_spec(spec, k, p))
  keys   <- vapply(specs, spec_key, character(1))
  groups <- lapply(unique(keys), function(key) {
    idx <- which(keys == key)
    list(outcomes = spec@outcome[idx], ls = specs[[idx[1]]])
  })
  if (!merge || length(groups) < 2 ||
      !identification_type(spec@identify) %in% c("observed", "iv")) {
    return(groups)
  }

  vars <- unique(c(spec@outcome, spec@shock, spec@shock_positive,
                   spec@controls,
                   spec@contemporaneous, spec@instruments))
  canonical <- lapply(groups, function(g) {
    s <- g$ls
    lagged <- s$role == "lag"
    o <- base::order(s$lag[lagged], match(s$var[lagged], vars))
    s <- rbind(s[lagged, , drop = FALSE][o, , drop = FALSE],
               s[!lagged, , drop = FALSE])
    rownames(s) <- NULL
    s
  })
  merge_keys <- vapply(seq_along(groups), function(i) {
    missing <- which(!stats::complete.cases(spec@data[groups[[i]]$outcomes]))
    paste(spec_key(canonical[[i]]), paste(missing, collapse = ","), sep = "#")
  }, character(1))
  merged <- lapply(unique(merge_keys), function(key) {
    idx <- which(merge_keys == key)
    if (length(idx) == 1) return(groups[[idx]])
    list(outcomes = unlist(lapply(groups[idx], `[[`, "outcomes")),
         ls = canonical[[idx[1]]])
  })
  attr(merged, "merged") <- length(merged) < length(groups)
  merged
}

# Regressors on the full time grid for each group of outcomes that share a
# lag specification, with the instruments for iv() and the interactions for
# state(). They do not depend on the horizon, so lp() builds them once.
design_frames <- function(spec, p, merge = TRUE) {
  type  <- identification_type(spec@identify)
  det   <- design_deterministic(spec)
  n_det <- deterministic_count(det)
  unit  <- unit_codes(spec)
  w      <- spec@state_weight
  labels <- if (is.null(spec@state)) NULL else spec@state@labels
  K <- regime_contrasts(spec)
  targets <- list2DF(list(shock = rep(spec@shock, each = ncol(K)),
                          state = rep(colnames(K), length(spec@shock))))
  groups <- design_groups(spec, p, merge)
  frames <- lapply(groups, function(g) {
    g$unit <- unit
    g$targets <- targets
    X <- regressor_matrix(spec@data, g$ls, det, unit)
    if (type == "iv") {
      Z <- X
      Z <- Z[, colnames(Z) != spec@shock, drop = FALSE]
      Z <- cbind(Z, as.matrix(spec@data[spec@instruments]))
      g$Z <- interact_regimes(Z, w, n_det, labels)
    }
    g$X <- interact_regimes(X, w, n_det, labels)
    g$complete <- stats::complete.cases(g$X)
    if (!is.null(g$Z)) g$complete <- g$complete & stats::complete.cases(g$Z)
    g
  })
  attr(frames, "merged") <- isTRUE(attr(groups, "merged"))
  frames
}

# State-dependent regressors: every column except the deterministic terms
# enters once with weight 1 - F_t and once with weight F_t, next to each
# other, so that the regimes share the constant (as in Auerbach and
# Gorodnichenko 2013 and Ramey and Zubairy 2018).
interact_regimes <- function(M, w, n_det, labels) {
  if (is.null(w)) return(M)
  det  <- M[, seq_len(n_det), drop = FALSE]
  rest <- M[, n_det + seq_len(ncol(M) - n_det), drop = FALSE]
  out  <- matrix(NA_real_, nrow(M), 2 * ncol(rest))
  out[, c(TRUE, FALSE)] <- rest * (1 - w)
  out[, c(FALSE, TRUE)] <- rest * w
  colnames(out) <- regime_cols(rep(colnames(rest), each = 2), labels)
  cbind(det, out)
}

# Column names of a regressor in each regime.
regime_cols <- function(name, labels) {
  if (is.null(labels)) name else paste0(name, "[", labels, "]")
}

# Targets per shock: the response in each regime and, with
# state(difference = TRUE), the response in the high regime minus that in
# the low regime. Rows are regimes, columns targets named by state.
regime_contrasts <- function(spec) {
  if (!is.null(spec@asymmetry)) {
    labels <- asymmetry_labels(spec@asymmetry)
    return(matrix(1, 1, length(labels), dimnames = list(NULL, labels)))
  }
  if (is.null(spec@state)) {
    return(matrix(1, 1, 1, dimnames = list(NULL, NA_character_)))
  }
  K <- diag(2)
  colnames(K) <- spec@state@labels
  if (spec@state@difference) K <- cbind(K, difference = c(-1, 1))
  K
}

# Targets of asymmetry(): the responses to positive and negative shocks and,
# with difference = TRUE, the check of symmetry. The columns of a state
# take their place in the results.
asymmetry_labels <- function(asym) {
  extra <- if (asym@response == "unconditional") "sum" else "difference"
  c("positive", "negative", if (asym@difference) extra)
}

# Loadings of the targets of asymmetry() on the shock x and its positive
# part f(x) = max(x, 0), a 2 x targets matrix.
#   conditional    coefficient of max(x, 0) is pi_x + pi_f, of min(x, 0)
#                  is pi_x, their difference pi_f (Tenreyro and Thwaites
#                  2016)
#   unconditional  pi_x delta + pi_f A(delta) for delta = +-size, with
#                  A(delta) the mean of f(x + delta) - f(x) in `A`
#                  (Goncalves, Herrera, Kilian and Pesavento 2021, Section 5)
# Without `A` (only the sample is needed), the loadings are those of the
# conditional coefficients.
asymmetry_loadings <- function(spec, A = NULL) {
  asym <- spec@asymmetry
  labels <- asymmetry_labels(asym)
  if (asym@response == "conditional" || is.null(A)) {
    L <- cbind(positive = c(1, 1), negative = c(1, 0), difference = c(0, 1),
               sum = c(0, 1))
  } else {
    L <- cbind(positive = c(A$delta[1], A$mean[1]),
               negative = c(A$delta[2], A$mean[2]),
               sum      = c(0, sum(A$mean)))
  }
  L <- L[, labels, drop = FALSE]
  rownames(L) <- c(spec@shock, spec@shock_positive)
  L
}

# Designs for horizon h on rows `rows` (NULL: all complete rows).
#   p      number of lags (after lag selection)
#   d      shock matrix for the method of Jorda (2005), one column per shock
#   frames regressors from design_frames()
# Each design carries `targets`, the shock and state of each target, and
# `time`, the rows of the data it uses. Panel designs also carry the unit
# and period of each row and, for clustered standard errors, the cluster;
# rows alone in a fixed-effect group are left out (see non_singletons()).
#   A      for the unconditional response of asymmetry(), the shock sizes
#          and the means A(delta), see asymmetry_mean()
build_designs <- function(spec, h, p, d = NULL, rows = NULL,
                          frames = design_frames(spec, p), A = NULL) {
  type <- identification_type(spec@identify)
  if (type == "recursive_jorda" && h == 0) {
    # The impact responses are the shock matrix itself.
    return(list())
  }

  offset <- if (type == "recursive_jorda") -1 else 0
  data <- spec@data
  n <- nrow(data)
  transform <- spec@transform
  levels <- spec@outcome_level
  panel <- spec@panel
  lapply(frames, function(g) {
    X <- g$X
    Y <- matrix(NA_real_, n, length(g$outcomes),
                dimnames = list(NULL, g$outcomes))
    for (k in g$outcomes) {
      level <- if (length(levels) > 0) data[[levels[[k]]]]
      Y[, k] <- transform_outcome(data[[k]], h, transform, offset, g$unit,
                                  level)
    }

    keep <- g$complete & stats::complete.cases(Y)
    if (!is.null(rows)) keep <- keep & seq_len(n) %in% rows
    if (!is.null(panel)) {
      fe <- fe_vectors(panel@fe, g$unit[keep], spec@time_index[keep])
      singletons <- 0L
      if (length(fe) > 0) {
        alone <- !non_singletons(fe)
        singletons <- sum(alone)
        keep[keep] <- !alone
      }
    }
    des <- list(X = X[keep, , drop = FALSE], Y = Y[keep, , drop = FALSE],
                h = h, time = which(keep), outcomes = g$outcomes)
    if (!is.null(g$Z)) des$Z <- g$Z[keep, , drop = FALSE]
    if (!is.null(panel)) {
      des$singletons <- singletons
      des$unit   <- g$unit[keep]
      des$period <- spec@time_index[keep]
      if (S7::S7_inherits(spec@vcov, lp_vcov_cluster)) {
        des$cluster <- data[[spec@vcov@cluster]][keep]
      }
    }
    des$targets <- g$targets

    part <- g$loadings %||% design_loadings(g, spec, d, A)
    des[names(part)] <- part
    des
  })
}

# How the targets load on the regressors of a frame: `nested` for recursive
# identification with controls, otherwise the matrix `C` with one column per
# target. They do not depend on the horizon, so estimate_lp() adds them to
# the frames before the loop.
design_loadings <- function(g, spec, d = NULL, A = NULL) {
  type <- identification_type(spec@identify)
  labels <- if (is.null(spec@state)) NULL else spec@state@labels
  K <- regime_contrasts(spec)
  cols <- colnames(g$X)
  tg <- g$targets

  if (type == "recursive_controls") {
    # Last column of the block of each shock and outcome in t
    last <- function(v) match(regime_cols(v, labels)[nrow(K)], cols)
    return(list(nested = list(
      shock_cols   = vapply(spec@shock, last, integer(1)),
      outcome_cols = vapply(g$outcomes, last, integer(1)),
      contrasts    = K
    )))
  }

  # Loading of shock s in regime a on the coefficients: the shock in t,
  # or d_s on the first lags for the method of Jorda (2005).
  C <- matrix(0, length(cols), nrow(tg), dimnames = list(cols, NULL))
  if (!is.null(spec@asymmetry)) {
    L <- asymmetry_loadings(spec, A)
    C[rownames(L), ] <- L
    colnames(C) <- paste(tg$shock, tg$state, sep = ":")
    return(list(C = C))
  }
  j <- 0
  for (s in spec@shock) {
    for (r in seq_len(ncol(K))) {
      j <- j + 1
      for (a in seq_len(nrow(K))) {
        if (K[a, r] == 0) next
        lab <- labels[a]
        if (type == "recursive_jorda") {
          idx <- match(regime_cols(paste0(spec@order, "_l1"), lab), cols)
          C[idx, j] <- C[idx, j] + K[a, r] * d[, s]
        } else {
          idx <- match(regime_cols(s, lab), cols)
          C[idx, j] <- C[idx, j] + K[a, r]
        }
      }
    }
  }
  colnames(C) <- if (anyNA(tg$state)) tg$shock else {
    paste(tg$shock, tg$state, sep = ":")
  }
  list(C = C)
}

# Unit vectors on the named regressors.
target_matrix <- function(cols, targets) {
  C <- matrix(0, length(cols), length(targets),
              dimnames = list(cols, targets))
  C[cbind(match(targets, cols), seq_along(targets))] <- 1
  C
}

# Rows usable at every horizon 0..H, for lp_options(sample = "fixed").
fixed_rows <- function(spec, p, d = NULL, frames = design_frames(spec, p)) {
  rows <- seq_len(nrow(spec@data))
  for (h in 0:spec@horizons) {
    for (des in build_designs(spec, h, p, d, frames = frames)) {
      rows <- intersect(rows, des$time)
    }
  }
  rows
}

# Lag length for select_lags(): the information criterion of the VAR in all
# variables that enter with lags, with the deterministic terms, on the
# sample that all candidate lengths share. The log-likelihood uses the
# maximum-likelihood residual covariance; AICc adds the small-sample term
# 2k(k + 1) / (n - k - 1) for the k parameters of the whole system.
choose_lags <- function(spec) {
  sel  <- spec@lags
  vars <- unique(unlist(lapply(spec@outcome, function(k) {
    ls <- lag_spec(spec, k, 1)
    ls$var[ls$role == "lag"]
  })))
  Y   <- as.matrix(spec@data[vars])
  det <- deterministic_terms(spec@options@deterministic, nrow(Y))
  lagged <- lapply(seq_len(sel@max), function(l) {
    apply(Y, 2, shift, k = l)
  })
  keep <- stats::complete.cases(Y, do.call(cbind, lagged))
  n <- sum(keep)
  K <- length(vars)

  crit <- vapply(seq_len(sel@max), function(p) {
    X  <- cbind(det, do.call(cbind, lagged[seq_len(p)]))[keep, , drop = FALSE]
    tp <- K * ncol(X)
    if (n <= ncol(X) || (sel@criterion == "AICc" && n - tp - 1 <= 0)) {
      return(Inf)
    }
    U  <- qr.resid(qr(X), Y[keep, , drop = FALSE])
    logdet <- as.numeric(determinant(crossprod(U) / n)$modulus)
    ll <- -n / 2 * (K * log(2 * pi) + logdet + K)
    switch(sel@criterion,
      AIC  = -2 * ll + 2 * tp,
      AICc = -2 * ll + 2 * tp + 2 * tp * (tp + 1) / (n - tp - 1),
      BIC  = -2 * ll + log(n) * tp
    )
  }, numeric(1))
  as.integer(which.min(crit))
}

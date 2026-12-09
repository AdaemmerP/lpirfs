# Designs per horizon for time series.
#
# Each equation is described by a lag specification: one row per regressor
# with the variable, its lag (0 = value in t) and its role. Outcomes whose
# equations have the same specification share one design, so their
# regressions run together; an outcome's own lags enter only its own
# equation, which keeps its response independent of the other outcomes.

# Lag specification of the equation for outcome k with p lags.
#   role "lag"              lags 1..p of a variable
#   role "contemporaneous"  value in t of a contemporaneous control
#   role "shock"            observed or instrumented shock in t
#   role "system"           system variable in t, recursive identification
lag_spec <- function(spec, k, p) {
  type <- identification_type(spec@identify)
  lagged <- switch(type,
    observed           = c(k, spec@shock, spec@controls, spec@contemporaneous),
    iv                 = c(k, spec@shock, spec@controls, spec@contemporaneous,
                           spec@instruments),
    recursive_controls = c(spec@order, k, spec@controls, spec@contemporaneous),
    recursive_jorda    = c(spec@order, spec@controls, spec@contemporaneous)
  )
  lagged <- unique(lagged)

  rows <- list(
    data.frame(var = rep(lagged, times = p), lag = rep(seq_len(p), each = length(lagged)),
               role = rep("lag", length(lagged) * p)),
    data.frame(var = spec@contemporaneous, lag = rep(0L, length(spec@contemporaneous)),
               role = rep("contemporaneous", length(spec@contemporaneous)))
  )
  if (type %in% c("observed", "iv")) {
    rows <- c(rows, list(data.frame(var = spec@shock, lag = 0L, role = "shock")))
  }
  if (type == "recursive_controls") {
    rows <- c(rows, list(data.frame(var = spec@order, lag = 0L,
                                    role = rep("system", length(spec@order)))))
  }
  out <- do.call(rbind, rows)
  out$lag <- as.integer(out$lag)
  rownames(out) <- NULL
  out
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

# Regressor matrix on the full time grid, one row per period t.
regressor_matrix <- function(data, ls, deterministic) {
  cols <- lapply(seq_len(nrow(ls)), function(i) shift(data[[ls$var[i]]], ls$lag[i]))
  X <- do.call(cbind, cols)
  colnames(X) <- regressor_names(ls)
  cbind(deterministic_terms(deterministic, nrow(data)), X)
}

# Group the outcomes by their lag specification. Returns a list of groups,
# each with the outcomes and the shared specification.
design_groups <- function(spec, p) {
  specs <- lapply(spec@outcome, function(k) lag_spec(spec, k, p))
  keys  <- vapply(specs, function(s) paste(s$var, s$lag, s$role, collapse = "|"),
                  character(1))
  lapply(unique(keys), function(key) {
    idx <- which(keys == key)
    list(outcomes = spec@outcome[idx], ls = specs[[idx[1]]])
  })
}

# Designs for horizon h on rows `rows` (NULL: all complete rows).
#   p      number of lags (after lag selection)
#   d      shock matrix for the method of Jorda (2005), one column per shock
build_designs <- function(spec, h, p, d = NULL, rows = NULL) {
  type <- identification_type(spec@identify)
  if (type == "iv" || !is.null(spec@state) || !is.null(spec@panel)) {
    cli_abort("Designs for instruments, states and panels are not built here.",
              .internal = TRUE)
  }
  if (type == "recursive_jorda" && h == 0) {
    # The impact responses are the shock matrix itself.
    return(list())
  }

  offset <- if (type == "recursive_jorda") -1 else 0
  data <- spec@data
  lapply(design_groups(spec, p), function(g) {
    X <- regressor_matrix(data, g$ls, spec@options@deterministic)
    Y <- vapply(g$outcomes, function(k) {
      transform_outcome(data[[k]], h, spec@transform, offset)
    }, numeric(nrow(data)))
    Y <- matrix(Y, nrow(data), dimnames = list(NULL, g$outcomes))

    keep <- stats::complete.cases(X, Y)
    if (!is.null(rows)) keep <- keep & seq_len(nrow(data)) %in% rows
    des <- list(X = X[keep, , drop = FALSE], Y = Y[keep, , drop = FALSE],
                h = h, time = which(keep), outcomes = g$outcomes)

    if (type %in% c("observed", "iv")) {
      des$C <- target_matrix(colnames(X), spec@shock)
    } else if (type == "recursive_controls") {
      des$nested <- list(
        shock_cols   = match(spec@shock, colnames(X)),
        outcome_cols = match(g$outcomes, colnames(X))
      )
    } else {
      # Response to shock s: d_s on the coefficients of the first lags.
      lag1 <- paste0(spec@order, "_l1")
      C <- matrix(0, ncol(X), ncol(d),
                  dimnames = list(colnames(X), colnames(d)))
      C[match(lag1, colnames(X)), ] <- d
      des$C <- C
    }
    des
  })
}

# Unit vectors on the named regressors.
target_matrix <- function(cols, targets) {
  C <- matrix(0, length(cols), length(targets),
              dimnames = list(cols, targets))
  C[cbind(match(targets, cols), seq_along(targets))] <- 1
  C
}

# Rows usable at every horizon 0..H, for lp_options(sample = "fixed").
fixed_rows <- function(spec, p, d = NULL) {
  rows <- seq_len(nrow(spec@data))
  for (h in 0:spec@horizons) {
    for (des in build_designs(spec, h, p, d)) {
      rows <- intersect(rows, des$time)
    }
  }
  rows
}

# Fixed effects in panel designs.
#
# The fixed effects are partialled out of the outcomes, regressors and
# instruments with fixest::demean(), the alternating projections of Gaure
# (2013) with the acceleration of Berge (2018). By the Frisch-Waugh-Lovell
# theorem, OLS and 2SLS on the demeaned data give the coefficients and
# residuals of the regression with dummies, so the same estimation and
# inference core serves time series and panels.

# Convergence tolerance and iteration limit of the alternating projections.
# fixest's default of 1e-6 leaves errors of about 1e-7 in slowly converging
# unbalanced panels; 1e-10 brings them to about 1e-11 at little cost.
demean_tol  <- 1e-10
demean_iter <- 10000L

# Columns whose norm falls below this share of their norm before demeaning
# are taken as absorbed by the fixed effects.
absorbed_tol <- 1e-7

# The fixed-effect variables of the rows of a design: unit and/or period.
fe_vectors <- function(fe, unit, period) {
  switch(fe,
    individual = list(unit = unit),
    time       = list(period = period),
    twoways    = list(unit = unit, period = period),
    none       = list()
  )
}

# Rows outside fixed-effect groups of size one. A singleton's own dummy fits
# it exactly, so it leaves the coefficients unchanged but would count in n
# and K of the small-sample factors. reghdfe and fixest drop singletons by
# default, repeating the pass because dropping a row in one dimension can
# leave a singleton in another.
non_singletons <- function(fe) {
  keep <- rep(TRUE, if (length(fe)) length(fe[[1]]) else 0L)
  repeat {
    single <- rep(FALSE, sum(keep))
    for (g in fe) single <- single | is_alone(g[keep])
    if (!any(single)) return(keep)
    keep[keep] <- !single
  }
}

# TRUE for the elements whose value occurs once. Units and periods are
# positive integer codes in designs, which tabulate() counts directly.
is_alone <- function(k) {
  if (is.integer(k) && length(k) > 0 && min(k) >= 1L) {
    return(tabulate(k)[k] == 1L)
  }
  !(duplicated(k) | duplicated(k, fromLast = TRUE))
}

# Number of parameters the fixed effects absorb: the levels of each
# dimension, less one per connected component of units and periods beyond
# the first dimension, because a constant can move between unit and period
# effects within a component (Abowd, Creecy and Kramarz 2002).
fe_count <- function(fe) {
  if (length(fe) == 0) return(0L)
  levels <- sum(vapply(fe, n_levels, integer(1)))
  if (length(fe) == 1) return(levels)
  as.integer(levels - fe_components(fe[[1]], fe[[2]]))
}

# Connected components of the bipartite graph of units and periods, by
# propagating the smallest unit label through shared periods and back. A
# period with every unit, or a unit in every period, connects them all.
fe_components <- function(unit, period) {
  u <- match(unit, unique(unit))
  p <- match(period, unique(period))
  if (max(tabulate(p)) == max(u) || max(tabulate(u)) == max(p)) return(1L)
  label <- seq_len(max(u))
  repeat {
    by_period <- group_min(label[u], p, max(p))
    new <- pmin(label, group_min(by_period[p], u, max(u)))
    if (identical(new, label)) break
    label <- new
  }
  length(unique(label))
}

# Smallest value of x in each of the groups 1..n_groups.
group_min <- function(x, group, n_groups) {
  o <- base::order(group, x)
  first <- o[!duplicated(group[o])]
  out <- rep(NA_integer_, n_groups)
  out[group[first]] <- x[first]
  out
}

# Absorbed parameters that count in the small-sample factor (n - 1) / (n - K)
# of clustered standard errors. Fixed effects nested in a cluster variable
# do not count (Cameron and Miller 2015); the constant they leave behind
# counts once unless other fixed effects absorb it, as in fixest.
fe_count_clustered <- function(fe, clusters, total = fe_count(fe)) {
  if (length(fe) == 0) return(0L)
  nested <- vapply(fe, function(v) {
    any(vapply(clusters, function(g) is_nested(v, g), logical(1)))
  }, logical(1))
  if (!any(nested)) return(total)
  max(1L, fe_count(fe[!nested]))
}

# Number of distinct values; units and periods are integer codes in designs.
n_levels <- function(v) {
  if (length(v) == 0) return(0L)
  if (is.integer(v) && min(v) >= 1L) sum(tabulate(v) > 0L) else
    length(unique(v))
}

# TRUE if every level of v lies within one level of g: each row has the g
# of the first row with its level of v. Missing values count as a level.
is_nested <- function(v, g) {
  g <- unname(g)
  identical(g, g[match(v, v)])
}

# Parameters absorbed by the fixed effects of a design: in total, and as
# they count for clustered standard errors.
count_fixed_effects <- function(des, spec) {
  if (nrow(des$X) == 0) {
    des$k_fe <- des$k_fe_cluster <- 0L
    return(des)
  }
  fe <- fe_vectors(spec@panel@fe, des$unit, des$period)
  des$k_fe <- fe_count(fe)
  des$k_fe_cluster <- if (S7::S7_inherits(spec@vcov, lp_vcov_cluster)) {
    clusters <- if (spec@vcov@type == "one") list(des$cluster) else
      list(des$unit, des$period)
    fe_count_clustered(fe, clusters, des$k_fe)
  } else {
    des$k_fe
  }
  des
}

# Partial the fixed effects out of the design: outcomes, regressors and
# instruments. `cache` holds the demeaned regressors and instruments of each
# group when the sample is the same at every horizon.
absorb_fixed_effects <- function(des, spec, cache = NULL, key = NULL) {
  fe <- fe_vectors(spec@panel@fe, des$unit, des$period)
  if (length(fe) == 0) return(des)

  f <- as.data.frame(fe)
  cached <- if (!is.null(cache) && !is.null(key)) cache[[key]]
  if (is.null(cached)) {
    # One pass of the alternating projections for all columns
    parts <- split_columns(demean_columns(cbind(des$X, des$Z, des$Y), f),
                           c(X = ncol(des$X),
                             Z = if (is.null(des$Z)) 0L else ncol(des$Z),
                             Y = ncol(des$Y)))
    cached <- list(X = parts$X, Z = if (!is.null(des$Z)) parts$Z)
    if (!is.null(cache) && !is.null(key)) cache[[key]] <- cached
    des$Y <- parts$Y
  } else {
    des$Y <- demean_columns(des$Y, f)
  }
  des$X <- cached$X
  des$Z <- cached$Z

  absorbed <- unique(c(attr(des$X, "absorbed"), attr(des$Z, "absorbed")))
  if (length(absorbed) > 0) {
    cli::cli_warn(c(
      "Dropped {length(absorbed)} regressor{?s} absorbed by the fixed effects:
       {.var {absorbed}}.",
      "i" = "{cli::qty(absorbed)}{?It does/They do} not vary within the
             fixed-effect groups."
    ), call = NULL)
    des$absorbed <- absorbed
  }
  des
}

# The blocks of columns of M with the given widths, each with the absorbed
# columns among its own.
split_columns <- function(M, widths) {
  end <- cumsum(widths)
  gone <- attr(M, "gone")
  lapply(stats::setNames(seq_along(widths), names(widths)), function(i) {
    cols <- seq_len(widths[i]) + end[i] - widths[i]
    out <- M[, cols, drop = FALSE]
    attr(out, "absorbed") <- colnames(out)[gone[cols]]
    out
  })
}

# Demean the columns of M by the fixed effects in f. Columns that the fixed
# effects absorb are set to zero, so that the rank check of the estimator
# drops them.
demean_columns <- function(M, f) {
  if (length(f) == 1) {
    # One dimension: subtracting the group means is exact, no iteration.
    g <- match(f[[1]], unique(f[[1]]))
    means <- rowsum(M, g, reorder = FALSE) / tabulate(g)
    out <- M - means[g, , drop = FALSE]
    dimnames(out) <- dimnames(M)
  } else {
    out <- fixest::demean(M, f, tol = demean_tol, iter = demean_iter,
                          notes = FALSE, as.matrix = TRUE)
    out <- matrix(out, nrow(M), ncol(M), dimnames = dimnames(M))
    check_demeaned(out, f)
  }

  before <- sqrt(colSums(M^2))
  after  <- sqrt(colSums(out^2))
  gone <- after <= absorbed_tol * before
  out[, gone] <- 0
  attr(out, "absorbed") <- colnames(M)[gone]
  attr(out, "gone") <- gone
  out
}

# After convergence, the demeaned columns have zero mean in every level of
# every fixed effect. fixest::demean() stops at its iteration limit without a
# message, so this is checked here.
check_demeaned <- function(M, f) {
  scale <- max(abs(M), 1)
  worst <- max(vapply(f, function(g) {
    if (is.integer(g) && min(g) >= 1L) {
      # Sums in the order of the codes; tabulate() counts the rows
      n <- tabulate(g)
      return(max(abs(rowsum(M, g, reorder = TRUE) / n[n > 0])))
    }
    n <- rowsum(rep(1, length(g)), g, reorder = FALSE)
    max(abs(rowsum(M, g, reorder = FALSE) / as.vector(n)))
  }, numeric(1)))
  if (worst > 1e-6 * scale) {
    cli::cli_warn(c(
      "The fixed effects did not converge within {demean_iter} iterations.",
      "i" = "The estimates may be inaccurate. Check for units or periods with
             very few observations."
    ), call = NULL)
  }
}

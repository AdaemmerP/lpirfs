# Methods for the result of lp(). Bands are computed on request
# (band_limits()): from the standard errors, or from the stored bootstrap t
# statistics with inference = "bootstrap".
#
# Methods for generics of other packages call `method<-` directly. The
# replacement form S7::method(plot, cls) <- f also assigns a copy of the
# generic in the namespace: R then registers the S3 methods that NAMESPACE
# declares for that generic in the package instead of with the generic, and
# a copy of `$` makes R CMD check read x$name as a variable.

#' Tidy, glance and inspect the result of lp()
#'
#' Methods for the result of [lp()].
#'
#' * `tidy()` returns one row per outcome, shock, state and horizon with the
#'   estimate, its standard error and the band for each confidence level.
#'   With [asymmetry()], the column `asymmetry` gives the response:
#'   `"positive"`, `"negative"` and `"sum"` or `"difference"`.
#'   With `significance = TRUE` it adds the significance band around zero,
#'   `sig.low` and `sig.high` (see the section in [lp()]).
#' * `glance()` returns one row per regression with its diagnostics and the
#'   number of lags of each group (`lags.outcome`, `lags.shock`,
#'   `lags.controls`, `lags.contemporaneous`; see [lag_lengths()]). With
#'   `estimator = "smooth"`, the column `lambda` gives the smoothing
#'   parameter of the response; `r.squared` and the other diagnostics are
#'   those of the ordinary regression at that horizon. With
#'   `estimator = "bias_corrected"`, the column `ols.estimate` gives the
#'   response before the correction. With `inference = "bootstrap"`, the
#'   column `boot.truth` gives the response of the bootstrap VAR, the true
#'   value in the bootstrap (`NA` with `recursive(method = "jorda")`, whose
#'   regressions serve all shocks).
#' * `coef()` returns the estimated responses as a named vector, `confint()`
#'   their bands for any level, `vcov()` their joint covariance across
#'   horizons, outcomes and shocks, and `nobs()` the number of observations
#'   per horizon.
#' * `summary()` prints the responses to each shock with standard errors.
#'   Like `print()`, it shows the equation of one response; see
#'   [formula()][lp_equation] for the others.
#' * `x$irf`, `x$diagnostics`, `x$coefficients`, `x$nobs` and
#'   `x$shock_matrix` give the same results as `tidy(x)`, `glance(x)`,
#'   `coef(x)` and `nobs(x)`, and the shock matrix of
#'   `recursive(method = "jorda")`.
#'
#' The bands of `tidy()` and `confint()` follow `bands` of [lp()]: pointwise
#' or simultaneous (sup-t). For a level that `lp()` did not compute, the
#' sup-t critical values are computed again from the stored influence
#' functions. With `inference = "bootstrap"`, the bands of every level come
#' from the stored bootstrap t statistics.
#'
#' @param x,object The result of [lp()].
#' @param conf.level Confidence levels of the bands. `NULL` uses the largest
#'   level of `lp()`'s `level` in `tidy()` and `confint()`.
#' @param parm Names or positions of the responses, as in `coef()`; all if
#'   missing.
#' @param level Confidence level for `confint()`; `NULL` uses the largest
#'   level of `lp()`'s `level`.
#' @param significance If `TRUE`, add the significance bands around zero for
#'   each level.
#' @param row.names,optional Not used.
#' @param ... Not used.
#'
#' @return `tidy()`, `glance()` and `as.data.frame()` return data frames,
#'   `coef()` a named vector, `confint()` a matrix with the lower and upper
#'   bounds, `vcov()` a matrix with the names of `coef()` and `nobs()` an
#'   integer vector named by horizon.
#' @name lp_methods
#' @examples
#' fit <- lp(
#'   interest_rules_var_data,
#'   outcome = c(GDP_gap, Infl, FF),
#'   shock = FF,
#'   lags = 4,
#'   horizons = 8,
#'   identify = recursive()
#' )
#' fit
#' tidy(fit)
#' tidy(fit, conf.level = c(0.68, 0.90))
#' glance(fit)
#' head(coef(fit))
#' head(confint(fit, level = 0.95))
#' vcov(fit)[1:3, 1:3]
#' tidy(fit, significance = TRUE)
#' nobs(fit)
#' summary(fit)
NULL

S7::`method<-`(tidy, lp_result, value = function(x, conf.level = NULL,
                                                 significance = FALSE, ...) {
  levels <- conf_levels(x, conf.level)
  check_flag(significance)
  if (significance) check_significance(x)
  irf <- x@irf
  out <- lapply(levels, function(l) {
    band <- band_limits(x, l)
    d <- data.frame(
      irf[c("outcome", "shock", "state", "h", "estimate", "std.error")],
      conf.low   = band$low,
      conf.high  = band$high,
      conf.level = l
    )
    if (significance) {
      sig <- significance_critical(irf, l) * irf$sig.se
      d$sig.low  <- -sig
      d$sig.high <- sig
    }
    d
  })
  out <- do.call(rbind, out)
  if (!is.null(x@spec@asymmetry)) out <- asymmetry_column(out)
  pooled <- x@estimator_info$pooled
  if (!is.null(pooled)) {
    out <- tidy_pooled(x, out, pooled, levels, significance)
  }
  rownames(out) <- NULL
  out
})

# The responses of asymmetry() are stored like regimes; for the user they
# get their own column after state.
asymmetry_column <- function(d) {
  at <- match("state", names(d))
  d <- data.frame(d[seq_len(at)], asymmetry = d$state,
                  d[-seq_len(at)])
  d$state <- NA_character_
  d
}

# Pooled estimates of diff_in_diff() as rows with h = NA, marked by the
# column window; their bands are pointwise, from the normal distribution or
# the wild cluster bootstrap.
tidy_pooled <- function(x, out, pooled, levels, significance) {
  out$window <- NA_character_
  wild <- identical(x@bootstrap$scheme, "wild_cluster")
  rows <- lapply(levels, function(l) {
    band <- if (wild) {
      wild_pooled_limits(x, pooled, l)
    } else {
      half <- z_value(l) * pooled$std.error
      list(low = pooled$estimate - half, high = pooled$estimate + half)
    }
    d <- data.frame(
      outcome = pooled$outcome, shock = pooled$shock, state = NA_character_,
      h = NA_integer_, estimate = pooled$estimate,
      std.error = pooled$std.error, conf.low = band$low,
      conf.high = band$high, conf.level = l
    )
    if (significance) d$sig.low <- d$sig.high <- NA_real_
    d$window <- pooled$window
    d
  })
  rbind(out, do.call(rbind, rows))
}

S7::`method<-`(glance, lp_result, value = function(x, ...) {
  d <- x@diagnostics
  for (g in lag_groups[-1]) d[[paste0("lags.", g)]] <- x@lags[[g]]
  d
})

S7::`method<-`(as.data.frame, lp_result, value = function(x,
                                                          row.names = NULL,
                                                          optional = FALSE,
                                                          ...) {
  tidy(x, ...)
})

S7::`method<-`(coef, lp_result, value = function(object, ...) {
  stats::setNames(object@irf$estimate, irf_names(object@irf))
})

S7::`method<-`(confint, lp_result, value = function(object, parm,
                                                    level = NULL, ...) {
  level <- conf_levels(object, level)
  if (length(level) != 1) {
    cli_abort("{.arg level} must be a single confidence level.")
  }
  irf <- object@irf
  band <- band_limits(object, level)
  out <- cbind(band$low, band$high)
  a <- (1 - level) / 2
  dimnames(out) <- list(irf_names(irf),
                        paste(format(100 * c(a, 1 - a), trim = TRUE,
                                     scientific = FALSE, digits = 3), "%"))
  if (!missing(parm)) out <- out[parm, , drop = FALSE]
  out
})

S7::`method<-`(vcov, lp_result, value = function(object, ...) {
  joint_vcov(object)
})

S7::`method<-`(nobs, lp_result, value = function(object, ...) {
  irf <- object@irf
  # Responses that are set rather than estimated have no observations.
  irf <- irf[!is.na(irf$nobs), , drop = FALSE]
  n <- tapply(irf$nobs, irf$h, max)
  stats::setNames(as.integer(n), paste0("h", names(n)))
})

S7::`method<-`(`$`, lp_result, value = function(x, name) {
  switch(name,
    irf          = tidy(x),
    diagnostics  = glance(x),
    coefficients = coef(x),
    nobs         = nobs(x),
    shock_matrix = x@shock_matrix,
    cli_abort(c(
      "The result of {.fn lp} has no element {.val {name}}.",
      "i" = "Available: {.val {dollar_names}}.",
      "i" = "Use {.fn tidy} for the responses as a data frame."
    ), call = NULL)
  )
})

S7::`method<-`(.DollarNames, lp_result, value = function(x,
                                                        pattern = "") {
  grep(pattern, dollar_names, value = TRUE)
})

dollar_names <- c("irf", "diagnostics", "coefficients", "nobs", "shock_matrix")

# Significance bands need a response that is a single coefficient of a
# linear model; see significance_available().
check_significance <- function(x, call = rlang::caller_env()) {
  if (significance_available(x@spec)) return(invisible())
  sp <- x@spec
  if (S7::S7_inherits(sp@estimator, lp_smooth)) {
    cli_abort(c(
      "Significance bands are not available for
       {.code estimator = \"smooth\"}.",
      "i" = "They show the spread of the ordinary estimate if the shock had
             no effect; the smooth estimate spreads less, since it borrows
             from the other horizons.",
      "i" = "Use {.code significance = FALSE}, or estimate with
             {.code estimator = \"ols\"}."
    ), call = call)
  }
  why <- if (!is.null(sp@panel)) {
    "panels"
  } else if (!is.null(sp@state)) {
    "{.fn state}"
  } else if (!is.null(sp@asymmetry)) {
    "{.fn asymmetry}"
  } else {
    "{.code recursive(method = \"jorda\")}"
  }
  cli_abort(c(
    paste0("Significance bands are not available for ", why, "."),
    "i" = "They are available for time series with an observed shock,
           {.code recursive(method = \"controls\")} or {.fn iv}, without
           {.fn state} or {.fn asymmetry}.",
    "i" = "Use {.code significance = FALSE}."
  ), call = call)
}

conf_levels <- function(x, conf.level, call = rlang::caller_env()) {
  if (is.null(conf.level)) return(max(x@spec@level))
  check_level(conf.level, call)
}

z_value <- function(level) stats::qnorm((1 + level) / 2)

irf_names <- function(irf) {
  state <- ifelse(is.na(irf$state), "", paste0(":", irf$state))
  paste0(irf$outcome, ":", irf$shock, state, ":h", irf$h)
}


# Printing ----------------------------------------------------------------------

S7::`method<-`(print, lp_result, value = function(x, ...) {
  eq <- equation_lines(x)
  # An equation is set off by empty lines, a single line joins the header.
  cat(header_lines(x), eq, if (length(eq) > 1) "", sep = "\n")
  cat("Use summary(), tidy() or autoplot() to inspect the results.\n")
  invisible(x)
})

header_lines <- function(x) {
  if (identification_type(x@spec@identify) == "did") {
    return(did_header_lines(x))
  }
  sp  <- x@spec
  irf <- x@irf
  n_out <- length(sp@outcome)
  n_shk <- length(sp@shock)
  H <- sp@horizons

  lines <- sprintf("Local projections: %d outcome%s x %d shock%s, %s",
                   n_out, if (n_out == 1) "" else "s",
                   n_shk, if (n_shk == 1) "" else "s",
                   if (H == 0) "horizon 0" else paste0("horizons 0-", H))
  lines <- c(lines, paste("Identification:", identification_label(sp)))
  if (!is.null(sp@panel)) lines <- c(lines, panel_label(sp))

  lags <- lag_label(x@lags)
  if (S7::S7_inherits(sp@lags, lp_lag_select)) {
    lags <- sprintf("%s (%s, max %d)", lags, sp@lags@criterion, sp@lags@max)
  }
  bands <- paste0(format(100 * sp@level, trim = TRUE), "%", collapse = ", ")
  if (identical(x@bootstrap$scheme, "wild_cluster")) {
    bands <- paste(bands, "(wild cluster bootstrap, test inversion)")
  } else if (sp@inference == "bootstrap") {
    bands <- paste(bands, if (sp@bands == "supt") "(bootstrap sup-t)" else
      "(bootstrap percentile-t)")
  } else if (sp@bands == "supt") {
    bands <- paste(bands, "(sup-t)")
  }
  lines <- c(lines, sprintf("Lags: %s | Standard errors: %s | Bands: %s",
                            lags, vcov_label(sp@vcov), bands))
  if (S7::S7_inherits(sp@estimator, lp_smooth)) {
    lines <- c(lines, smooth_label(sp@estimator, x@estimator_info))
  }
  if (S7::S7_inherits(sp@estimator, lp_bias_corrected)) {
    lines <- c(lines, paste(
      "Estimator: bias-corrected local projections (Herbst and Johannsen",
      "2024)"
    ), "Bands and standard errors: ordinary local projections")
  }

  if (!is.null(x@bootstrap)) lines <- c(lines, boot_label(x))
  if (!is.null(sp@state)) lines <- c(lines, state_label(sp@state))
  if (!is.null(sp@asymmetry)) lines <- c(lines, asymmetry_label(sp))

  extra <- c(
    if (sp@transform == "long_diff")
      "Outcome: y(t+h) - y(t-1), lags in first differences",
    if (sp@transform == "cumulative") "Outcome: y(t) + ... + y(t+h)",
    if (sp@shock_size == "sd") "Shock size: one standard deviation",
    if (sp@options@sample == "fixed") "Sample: fixed across horizons",
    if (sp@options@deterministic != "constant")
      paste("Deterministic terms:", sp@options@deterministic)
  )
  if (length(extra) > 0) lines <- c(lines, paste(extra, collapse = " | "))

  n <- nobs(x)
  obs <- if (length(n) == 1 || n[1] == n[length(n)]) {
    format(n[1])
  } else {
    sprintf("%d (h = 0) to %d (h = %d)", n[1], n[length(n)], H)
  }
  lines <- c(lines, paste("Observations:", obs))
  if (isTRUE(attr(x@influence, "dropped"))) {
    lines <- c(lines, "Influence functions not stored (more than 50 MB)")
  }
  lines
}

panel_label <- function(sp) {
  n_units <- length(unique(sp@data[[sp@id]]))
  periods <- vapply(as.list(range(sp@data[[sp@time]])), format, character(1))
  fe <- switch(sp@panel@fe, individual = "unit", time = "time",
               twoways = "unit and time", none = "none")
  sprintf("Panel: %d units, %s to %s | Fixed effects: %s", n_units,
          periods[1], periods[2], fe)
}

identification_label <- function(sp) {
  type <- identification_type(sp@identify)
  if (type == "observed") return(paste("observed shock", sp@shock))
  if (type == "iv") {
    return(sprintf("instrumental variables, %s instrumented by %s", sp@shock,
                   paste(sp@instruments, collapse = ", ")))
  }
  method <- if (type == "recursive_jorda") "Jord\u00e0 2005" else
    "contemporaneous controls"
  out <- sprintf("recursive (%s), %s", method,
                 paste(sp@order, collapse = " -> "))
  if (!setequal(sp@shock, sp@order)) {
    out <- paste0(out, "; shock", if (length(sp@shock) > 1) "s", ": ",
                  paste(sp@shock, collapse = ", "))
  }
  out
}

state_label <- function(st) {
  weight <- if (st@transition == "logistic") {
    sprintf("1 / (1 + exp(-%s x))", format(st@gamma))
  } else {
    "x"
  }
  lag <- if (st@lag == 0) "" else
    sprintf(", lagged %d period%s", st@lag, if (st@lag == 1) "" else "s")
  sprintf("States: %s / %s; weight of %s = %s, x = %s%s", st@labels[1],
          st@labels[2], st@labels[2], weight, quo_label(st@x), lag)
}

asymmetry_label <- function(sp) {
  asym <- sp@asymmetry
  unit <- if (sp@shock_size == "sd") " sd" else ""
  out <- if (asym@response == "unconditional") {
    sprintf("Asymmetry: unconditional responses to shocks of +1%s and -1%s",
            unit, unit)
  } else {
    "Asymmetry: conditional, coefficients of the positive and the negative part"
  }
  if (asym@difference) {
    out <- paste0(out, if (asym@response == "unconditional") {
      " | sum of both"
    } else {
      " | positive minus negative"
    })
  }
  out
}

vcov_label <- function(vcov) {
  if (S7::S7_inherits(vcov, lp_vcov_hc)) return(vcov@type)
  if (S7::S7_inherits(vcov, lp_vcov_iid)) return("iid")
  if (S7::S7_inherits(vcov, lp_vcov_cluster)) {
    return(if (vcov@type == "one") paste0("cluster (", vcov@cluster, ")") else
      "two-way cluster")
  }
  name <- if (S7::S7_inherits(vcov, lp_vcov_nw)) "Newey-West" else
    "Driscoll-Kraay"
  bw <- if (is.null(vcov@lag)) "h" else vcov@lag
  sprintf("%s (bandwidth %s)", name, bw)
}


# The bootstrap: replications, scheme, auxiliary VAR and failed
# replications.
boot_label <- function(x) {
  bt <- x@bootstrap
  if (identical(bt$scheme, "wild_cluster")) return(wild_label(bt))
  out <- sprintf(paste("Bootstrap: %d replications, VAR(%d) with Pope",
                       "correction, residuals drawn i.i.d."), bt$reps,
                 x@lags[["default"]])
  if (bt$failed > 0) out <- paste0(out, sprintf(", %d failed", bt$failed))
  out
}

# The smoothing of estimator = "smooth": order, lambda and how it was
# chosen, and the origin of the bands, which with smooth_bands = "ols" are
# not centered on the smooth estimates.
smooth_label <- function(est, info) {
  lambda <- range(info$families$lambda)
  lambda <- if (lambda[1] == lambda[2]) format(lambda[1], digits = 3) else
    paste(format(lambda, digits = 3), collapse = " to ")
  how <- if (length(est@lambda) > 1) {
    sprintf("%d-fold cross-validation over %d values", est@folds,
            length(est@lambda))
  } else {
    "fixed"
  }
  bands <- if (est@bands == "ols") {
    "Bands and standard errors: ordinary local projections"
  } else {
    "Bands and standard errors: smooth local projections"
  }
  c(sprintf("Estimator: smooth local projections, order %d | lambda %s (%s)",
            est@order, lambda, how),
    bands)
}


# Summary -----------------------------------------------------------------------

lp_summary <- S7::new_class("lp_summary",
  package    = "lpirfs",
  properties = list(
    header      = S7::class_character,
    responses   = S7::class_list,        # one table per shock (and state)
    diagnostics = S7::class_data.frame,
    smoothing   = NULL | S7::class_data.frame,
    pooled      = NULL | S7::class_data.frame
  )
)

S7::`method<-`(summary, lp_result, value = function(object, ...) {
  irf <- object@irf
  key <- if (all(is.na(irf$state))) irf$shock else
    paste0(irf$shock, " (", irf$state, ")")
  responses <- lapply(split(irf, factor(key, levels = unique(key))),
                      response_table)
  title <- if (identification_type(object@spec@identify) == "did") {
    "Effects of the treatment"
  } else {
    "Responses to a shock in"
  }
  names(responses) <- paste(title, names(responses))

  dg <- object@diagnostics
  groups <- paste(dg$outcome, dg$shock, dg$state, sep = "\r")
  groups <- factor(groups, levels = unique(groups))
  diag <- do.call(rbind, lapply(split(dg, groups), function(g) {
    data.frame(outcome = g$outcome[1], shock = g$shock[1],
               nobs = range_label(g$nobs, 0),
               r.squared = range_label(g$r.squared, 2))
  }))
  diag <- diag[base::order(match(diag$outcome, object@spec@outcome)), ]
  rownames(diag) <- NULL
  if (all(is.na(diag$shock))) diag$shock <- NULL

  smoothing <- NULL
  if (S7::S7_inherits(object@spec@estimator, lp_smooth)) {
    fam <- object@estimator_info$families
    smoothing <- data.frame(
      outcome  = fam$outcome,
      shock    = fam$shock,
      horizons = paste0(fam$h_first, "-", fam$h_last),
      lambda   = signif(fam$lambda, 3),
      cv_error = signif(fam$cv_error, 4)
    )
    if (all(is.na(smoothing$cv_error))) smoothing$cv_error <- NULL
  }

  pooled <- object@estimator_info$pooled
  if (!is.null(pooled)) {
    pooled <- data.frame(outcome = pooled$outcome, window = pooled$window,
                         estimate = signif(pooled$estimate, 4),
                         std.error = signif(pooled$std.error, 4),
                         nobs = pooled$nobs)
  }

  lp_summary(header = c(header_lines(object), equation_lines(object)),
             responses = responses,
             diagnostics = diag, smoothing = smoothing, pooled = pooled)
})

# Responses to one shock: horizons in rows, outcomes in columns, each entry
# the estimate with its standard error in parentheses.
response_table <- function(irf) {
  cell <- sprintf("%s (%s)", formatC(irf$estimate, digits = 3, format = "f"),
                  formatC(irf$std.error, digits = 3, format = "f"))
  outs <- unique(irf$outcome)
  hs   <- sort(unique(irf$h))
  tab  <- matrix("", length(hs), length(outs),
                 dimnames = list(paste0("h = ", hs), outs))
  tab[cbind(match(irf$h, hs), match(irf$outcome, outs))] <- cell
  tab
}

range_label <- function(x, digits) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA_character_)
  r <- formatC(range(x), digits = digits, format = "f")
  if (r[1] == r[2]) r[1] else paste(r, collapse = " - ")
}

S7::`method<-`(print, lp_summary, value = function(x, ...) {
  cat(x@header, sep = "\n")
  for (nm in names(x@responses)) {
    cat("\n", nm, " (standard errors):\n", sep = "")
    print(noquote(x@responses[[nm]]), right = TRUE)
  }
  if (!is.null(x@smoothing)) {
    cat("\nSmoothing per response:\n")
    print(x@smoothing, row.names = FALSE, right = TRUE)
  }
  if (!is.null(x@pooled)) {
    cat("\nPooled estimates:\n")
    print(x@pooled, row.names = FALSE, right = TRUE)
  }
  cat("\nDiagnostics across horizons:\n")
  print(x@diagnostics, row.names = FALSE, right = TRUE)
  invisible(x)
})

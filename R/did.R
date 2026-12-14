#' Difference-in-differences with local projections
#'
#' Estimates the dynamic effect of a binary treatment in a panel with the
#' local projections difference-in-differences estimator (LP-DiD) of Dube,
#' Girardi, Jorda and Taylor (2025). Use it in the `identify` argument of
#' [lp()], with `shock` the treatment indicator and [panel()] with
#' `fe = "time"`.
#'
#' @section How it works:
#' For each horizon `h`, `lp()` regresses the change of the outcome from the
#' period before the treatment, `y[t + h] - y[t - 1]`, on an indicator of
#' units that enter treatment in `t`, with time fixed effects. What makes
#' this a difference-in-differences estimator is the sample of each
#' regression: it keeps only the newly treated units and the units that are
#' *clean controls*, whose outcome from `t - 1` to `t + h` is not moved by
#' any treatment. Units treated earlier never serve as controls, which
#' avoids the bias of two-way fixed effects regressions under staggered
#' treatment with effects that vary over time or between units. The
#' horizons before the treatment, `-pre, ..., -2`, compare `y[t + h]` with
#' `y[t - 1]` in the same way and show whether the outcomes of treated and
#' controls moved in parallel before the treatment.
#'
#' @section Which rows are clean:
#' With treatment that is *absorbing* (once treated, always treated;
#' `stable_after = NULL`), the controls at horizon `h` are the units not
#' yet treated in `t + h` (Dube et al. 2025, eq. 8), or never treated with
#' `control = "never"`. Before the treatment, the controls are the units
#' not treated in `t`.
#'
#' With treatment that switches on and off, set `stable_after = L`: the
#' effect of a switch is assumed to stop changing after `L` periods
#' (Assumption 9). A unit then counts as clean if its treatment status
#' did not change in the `L` periods `t - L, ..., t - 1` and, by default,
#' does not change between `t + 1` and `t + h` (eq. 13). This applies to the
#' treated units, which must stay treated, and to the controls, which by
#' default may be treated or untreated as long as their status does not
#' change. `L` counts periods without a change, as in the Stata command
#' `lpdid`: the condition "untreated in `t - 1`" of a newly treated unit
#' alone is `stable_after = 0`, which the paper calls a window of one year
#' (eq. 16). Before the treatment, at horizon `-h`, treated and controls
#' must have no change in `t - h - L + 1, ..., t - 1`.
#'
#' `future` relaxes the condition after `t`: Acemoglu, Naidu, Restrepo and
#' Robinson (2019) argue that conditioning on future treatment can bias the
#' estimate when units select into treatment, and Dube et al. (2025,
#' Figure 4) show both versions. `control = "untreated"` keeps only controls
#' that are untreated throughout, so that units treated for a long time do
#' not serve as controls (eq. 16).
#'
#' A treatment status that is missing, or that lies before the first period
#' of a unit, is unknown. By default (`unknown_history = "exclude"`) a
#' window with an unknown status is not clean. `"clean"` treats it as
#' unchanged, as the replication code of Dube et al. (2025) does; this
#' matters only with `stable_after`.
#'
#' @section Weights:
#' With `weights = "variance"`, the estimate is the coefficient of the
#' regression: a weighted average of the effects of the groups of units
#' treated in the same period, with positive weights that are larger for
#' groups with more clean controls and a treated share closer to one half
#' (Dube et al. 2025, eq. 10). With `weights = "equal"`, every treated unit
#' counts the same: the estimate is the average over the treated of their
#' outcome minus the mean of the clean controls in the same period
#' (regression adjustment, Section 3.3), the same as the reweighted
#' regression of Section 3.3. With `controls`, the controls' outcome is
#' predicted from a regression on the time effects and the controls,
#' estimated on the clean controls only (Section 4.1.1). Treated units in a
#' period without any clean control are left out, with a message. The
#' equally weighted estimate is the average effect on the treated; the
#' variance-weighted one has the smaller variance.
#'
#' @section Baseline:
#' `baseline = 1` compares with `y[t - 1]`; `h = -1` is then zero by
#' definition. `baseline = k` compares with the mean of `y[t - k]`, ...,
#' `y[t - 1]`, and `baseline = "all"` with the mean of all periods before
#' `t` (pre-mean differencing, Section 3.4), which can be more efficient
#' when the outcome is not very persistent. Then `h = -1` is estimated as
#' well. Choose the baseline before looking at the results. With
#' `stable_after`, the periods of the mean must also be free of changes in
#' the treatment in the `L` periods before them, and `"all"` is not
#' available.
#'
#' @section Controls:
#' `lags` adds lags of the outcome, `controls` and `contemporaneous` as in
#' other models of [lp()]; without `lags`, there are none. The treatment
#' itself never enters with lags. Control variables must not respond to the
#' treatment; this rules out contemporaneous controls that the treatment
#' may move. `other_treatment` controls for a second binary treatment: its
#' changes from `t - other_lags` to `t + h`, and before the treatment (at
#' horizon `-j`) from `t - other_lags` to `t` and from `t + 1` to `t + j`,
#' as in Dube et al. (2025, Figure 3).
#'
#' @section Standard errors:
#' By default the standard errors are clustered by unit. With
#' `weights = "variance"` they follow `reghdfe` and `fixest`, including
#' their rule to drop a row that is alone in its period (or, with
#' `fe = "twoways"`, in its unit): its fixed effect fits it exactly, so it
#' does not change the estimate but would count in the small-sample
#' factor. With `weights = "equal"` they come from the influence function of the
#' regression adjustment, which includes the estimation of the controls'
#' outcome and the variation of the treated groups, as in `teffects ra` of
#' Stata and the `did` package (Callaway and Sant'Anna 2021). They have no
#' small-sample factor with `vcov = "HC0"`, the factor `G / (G - 1)` with
#' `"cluster"` and `n / (n - 1)` with `"HC1"`. `bands = "supt"` gives bands
#' that hold for all horizons before and after the treatment together.
#'
#' @section Few treated clusters:
#' Clustered standard errors treat each cluster as one independent
#' observation of the treatment effect. When only a few clusters contain
#' treated rows, or only a few contain controls, the estimate rests on
#' these few, and the standard errors can be far too small, even with
#' many clusters in total (MacKinnon and Webb 2017; 2018). `glance()` shows
#' the number of clusters at each horizon in `clusters`, and those with
#' treated and with control rows in `clusters.treated` and
#' `clusters.control`; `lp()` notes horizons where either is below 4.
#'
#' With `weights = "variance"`, `inference = "bootstrap"` gives bands from
#' the wild cluster bootstrap with the null hypothesis imposed, described
#' in the section on the bootstrap in [lp()]. It holds its level better
#' than clustered standard errors with few treated clusters, but errs on
#' the other side: its bands tend to be too wide below about 7 treated
#' clusters (MacKinnon and Webb 2017, p. 248), and can be unbounded. With
#' one treated cluster no method gives reliable bands. The bootstrap is not
#' available with `weights = "equal"` or `bands = "supt"`.
#'
#' @section Pooled estimates:
#' With `pooled = TRUE`, [tidy()][generics::tidy] adds two rows with
#' `h = NA`: the effect averaged over the horizons `0, ..., horizons`
#' (`window = "post"`), estimated on the clean sample of the largest
#' horizon, and the average of the horizons `-pre, ..., -2`
#' (`window = "pre"`). Both use pointwise bands; with
#' `inference = "bootstrap"`, from the wild cluster bootstrap of the pooled
#' regressions, with the same random signs as the horizons.
#'
#' @section Relation to other estimators:
#' Without controls, the equally weighted estimate equals the estimator of
#' Callaway and Sant'Anna (2021) with not-yet-treated controls, aggregated
#' by event time, and the variance-weighted one equals a stacked regression
#' in the spirit of Cengiz, Dube, Lindner and Zipperer (2019) (Dube et al.
#' 2025, Section 3.7 and Appendix B).
#'
#' @param pre The number of horizons before the treatment: `-pre, ..., -1`.
#'   There is no default; `pre = 5` is common, `0` estimates none.
#' @param weights `"variance"` for the variance-weighted effect (the
#'   regression coefficient) or `"equal"` for the average effect on the
#'   treated, each treated unit weighted equally.
#' @param baseline The period subtracted from the outcome: `1` for
#'   `y[t - 1]`, a whole number `k >= 2` for the mean of `y[t - k], ...,
#'   y[t - 1]`, or `"all"` for the mean of all periods before `t`.
#' @param control The controls: `"clean"` (default) for all units that
#'   meet the conditions above, `"untreated"` for those among them that are
#'   untreated throughout, `"never"` for units that are never treated in the
#'   data.
#' @param stable_after `NULL` (default) for absorbing treatment, or the
#'   number of periods `L` after which the effect of a change in the
#'   treatment is assumed to be stable, for treatment that switches on and
#'   off.
#' @param future Which units must have no change in the treatment between
#'   `t + 1` and `t + h`: `"both"` (default), only the `"controls"`, or
#'   `"none"`. With absorbing treatment, `"both"` and `"controls"` are the
#'   same.
#' @param unknown_history How a treatment status that is missing or lies
#'   before the first period of a unit counts in the windows of
#'   `stable_after`: `"exclude"` (default, not clean) or `"clean"`.
#' @param pooled If `TRUE`, also estimate the effect pooled over the
#'   horizons after and before the treatment.
#' @param other_treatment <[`tidy-select`][tidyselect::language]> A second
#'   binary treatment whose changes enter as controls.
#' @param other_lags The number of lags of the changes of
#'   `other_treatment`, required with it. Dube et al. (2025) use 4 with
#'   annual data.
#'
#' @return An object describing the identification, for `lp()`.
#'
#' @references
#' Acemoglu, D., Naidu, S., Restrepo, P. and Robinson, J. A. (2019).
#' Democracy Does Cause Growth. *Journal of Political Economy* 127(1),
#' 47-100. \doi{10.1086/700936}
#'
#' Callaway, B. and Sant'Anna, P. H. C. (2021). Difference-in-Differences
#' with Multiple Time Periods. *Journal of Econometrics* 225(2), 200-230.
#' \doi{10.1016/j.jeconom.2020.12.001}
#'
#' Cengiz, D., Dube, A., Lindner, A. and Zipperer, B. (2019). The Effect of
#' Minimum Wages on Low-Wage Jobs. *Quarterly Journal of Economics* 134(3),
#' 1405-1454. \doi{10.1093/qje/qjz014}
#'
#' Dube, A., Girardi, D., Jorda, O. and Taylor, A. M. (2025). A Local
#' Projections Approach to Difference-in-Differences. *Journal of Applied
#' Econometrics* 40(7), 741-758. \doi{10.1002/jae.70000}
#'
#' MacKinnon, J. G. and Webb, M. D. (2017). Wild Bootstrap Inference for
#' Wildly Different Cluster Sizes. *Journal of Applied Econometrics* 32(2),
#' 233-254. \doi{10.1002/jae.2508}
#'
#' MacKinnon, J. G. and Webb, M. D. (2018). The Wild Bootstrap for Few
#' (Treated) Clusters. *Econometrics Journal* 21(2), 114-135.
#' \doi{10.1111/ectj.12107}
#' @export
#' @examples
#' diff_in_diff(pre = 5)
#'
#' # Variance-weighted effect of a staggered, absorbing treatment
#' fit <- lp(
#'   sim_did,
#'   outcome = y,
#'   shock = treat,
#'   horizons = 5,
#'   panel = panel(unit, time, fe = "time"),
#'   identify = diff_in_diff(pre = 5)
#' )
#' fit
#' autoplot(fit)
#'
#' # Equally weighted effect, with the pooled estimates
#' fit <- lp(
#'   sim_did,
#'   outcome = y,
#'   shock = treat,
#'   horizons = 5,
#'   panel = panel(unit, time, fe = "time"),
#'   identify = diff_in_diff(
#'     pre = 5,
#'     weights = "equal",
#'     pooled = TRUE
#'   )
#' )
#' tidy(fit)
#'
#' # Treatment that switches on and off, effects stable after two periods
#' lp(
#'   sim_did,
#'   outcome = z,
#'   shock = policy,
#'   horizons = 5,
#'   panel = panel(unit, time, fe = "time"),
#'   identify = diff_in_diff(
#'     pre = 3,
#'     stable_after = 2
#'   )
#' )
#'
#' # Wild cluster bootstrap bands
#' set.seed(1)
#' fit <- lp(
#'   sim_did,
#'   outcome = y,
#'   shock = treat,
#'   horizons = 5,
#'   panel = panel(unit, time, fe = "time"),
#'   identify = diff_in_diff(pre = 5),
#'   inference = "bootstrap",
#'   options = lp_options(boot_reps = 999)
#' )
#' glance(fit)[, c("h", "clusters.treated", "clusters.control")]
#' tidy(fit)
diff_in_diff <- function(pre, weights = c("variance", "equal"), baseline = 1,
                         control = c("clean", "untreated", "never"),
                         stable_after = NULL,
                         future = c("both", "controls", "none"),
                         unknown_history = c("exclude", "clean"),
                         pooled = FALSE, other_treatment = NULL,
                         other_lags = NULL) {
  if (missing(pre)) {
    abort_missing("pre", c(
      "i" = "Give the number of horizons before the treatment, for example
             {.code pre = 5}, or {.code pre = 0} for none."
    ))
  }
  pre <- check_whole(pre)
  weights <- rlang::arg_match(weights)
  control <- rlang::arg_match(control)
  future <- rlang::arg_match(future)
  unknown_history <- rlang::arg_match(unknown_history)
  pooled <- check_flag(pooled)
  if (identical(baseline, "all")) {
    baseline <- NA_integer_
  } else {
    if (!(is.numeric(baseline) && length(baseline) == 1 &&
          is.finite(baseline) && baseline == round(baseline) &&
          baseline >= 1)) {
      cli_abort(c(
        "{.arg baseline} must be a whole number of at least 1 or
         {.val all}.",
        "i" = "{.code 1} compares with the period before the treatment,
               {.code k} with the mean of the {.code k} periods before it."
      ))
    }
    baseline <- as.integer(baseline)
  }
  if (!is.null(stable_after)) stable_after <- check_whole(stable_after)
  if (is.na(baseline) && !is.null(stable_after)) {
    cli_abort(c(
      "{.code baseline = \"all\"} is not available with
       {.arg stable_after}.",
      "i" = "With treatment that switches on and off, the mean must cover
             periods without earlier changes; use a number such as
             {.code baseline = {stable_after}}."
    ))
  }
  other <- rlang::enquo(other_treatment)
  if (!is.null(other_lags)) other_lags <- check_whole(other_lags)
  if (rlang::quo_is_null(other) && !is.null(other_lags)) {
    cli_abort(c(
      "{.arg other_lags} is only used with {.arg other_treatment}.",
      "i" = "Name the second treatment or leave out {.arg other_lags}."
    ))
  }
  if (!rlang::quo_is_null(other) && is.null(other_lags)) {
    abort_missing("other_lags", c(
      "i" = "Give the number of lags of the changes of
             {.arg other_treatment}; Dube et al. (2025) use 4 with annual
             data."
    ))
  }
  lp_diff_in_diff(pre = pre, weights = weights, baseline = baseline,
                  control = control, stable_after = stable_after,
                  future = future, unknown_history = unknown_history,
                  pooled = pooled, other_treatment = other,
                  other_lags = other_lags)
}

S7::`method<-`(print, lp_diff_in_diff, value = function(x, ...) {
  print_fields("difference-in-differences (LP-DiD)", list(
    pre             = as.character(x@pre),
    weights         = did_estimand(x),
    baseline        = did_baseline_label(x),
    treatment       = did_treatment_label(x),
    control         = x@control,
    future          = x@future,
    unknown_history = if (!is.null(x@stable_after)) x@unknown_history,
    pooled          = if (x@pooled) "estimated",
    other_treatment = if (is.character(x@other_treatment)) {
      x@other_treatment
    } else {
      quo_label(x@other_treatment)
    },
    other_lags      = if (!is.null(x@other_lags)) as.character(x@other_lags)
  ))
  invisible(x)
})

did_estimand <- function(x) {
  if (x@weights == "variance") "variance-weighted ATT (OLS)" else
    "equally weighted ATT (regression adjustment)"
}

did_baseline_label <- function(x) {
  b <- x@baseline
  if (is.na(b)) return("mean of all periods before t")
  if (b == 1) "y(t-1)" else sprintf("mean of y(t-%d) to y(t-1)", b)
}

did_treatment_label <- function(x) {
  if (is.null(x@stable_after)) return("absorbing")
  sprintf("switches on and off, effects stable after %d period%s",
          x@stable_after, if (x@stable_after == 1) "" else "s")
}


# Checks with the data -----------------------------------------------------------

# Combinations of lp() arguments with diff_in_diff(), before the columns
# are resolved.
check_did_args <- function(dd, panel, state, transform, shock_size,
                           estimator, inference, p, vcov, call) {
  name <- "{.fn diff_in_diff}"
  if (is.null(panel)) {
    cli_abort(c(
      paste(name, "needs panel data."),
      "i" = "Set {.code panel = panel(id, time, fe = \"time\")}."
    ), call = call)
  }
  if (panel@fe %in% c("individual", "none")) {
    cli_abort(c(
      paste(name, "needs time fixed effects."),
      "x" = "{.arg fe} of {.fn panel} is {.val {panel@fe}}.",
      "i" = "Use {.code fe = \"time\"}. The outcome is a difference to the
             period before the treatment, which removes the unit effects
             already; {.code \"twoways\"} adds unit-specific trends."
    ), call = call)
  }
  if (panel@fe == "twoways" && dd@weights == "equal") {
    cli_abort(c(
      "{.code weights = \"equal\"} needs {.code fe = \"time\"}.",
      "i" = "The regression adjustment predicts the outcome of the treated
             from the controls, which do not identify the unit effects of
             the treated units."
    ), call = call)
  }
  if (!is.null(state)) {
    cli_abort(c(
      paste(name, "is not available with {.fn state}."),
      "i" = "Estimate the effect for subsets of the units instead."
    ), call = call)
  }
  if (transform != "level") {
    cli_abort(c(
      "{.arg transform} must keep its default with {.fn diff_in_diff}.",
      "x" = "{.arg transform} is {.val {transform}}.",
      "i" = "The outcome is always a difference to the period before the
             treatment; choose that period with {.arg baseline} of
             {.fn diff_in_diff}."
    ), call = call)
  }
  if (shock_size == "sd") {
    cli_abort(c(
      "{.code shock_size = \"sd\"} is not available with {.fn diff_in_diff}.",
      "i" = "The effect is that of a change of the treatment from 0 to 1."
    ), call = call)
  }
  if (estimator != "ols") {
    cli_abort(c(
      "{.code estimator = \"{estimator}\"} is not available with
       {.fn diff_in_diff}.",
      "i" = "Use {.code estimator = \"ols\"}."
    ), call = call)
  }
  if (!is.null(p) && p[["shock"]] > 0 && p[["shock"]] != p[["default"]]) {
    cli_abort(c(
      "The treatment has no lags with {.fn diff_in_diff}.",
      "x" = "{.arg shock} of {.fn lag_lengths} is {p[['shock']]}.",
      "i" = "Leave out {.arg shock} in {.fn lag_lengths}."
    ), call = call)
  }
  if (identical(vcov, "iid") && dd@weights == "equal") {
    cli_abort(c(
      "{.code vcov = \"iid\"} is not available with
       {.code weights = \"equal\"}.",
      "i" = "The standard errors come from the influence function of the
             regression adjustment; use {.code \"cluster\"} or
             {.code \"HC0\"}."
    ), call = call)
  }
}

# Checks that need the data, after the rows are sorted by unit and period.
# Returns diff_in_diff() with the column of other_treatment resolved.
resolve_did <- function(dd, data, shock, outcome, controls, contemporaneous,
                        unit, call) {
  check_binary(data[[shock]], shock, "shock", call)
  if (!is.null(dd@stable_after)) {
    did <- dd
  } else {
    D <- as.numeric(data[[shock]])
    exits <- which(D - shift(D, 1, unit) == -1)
    if (length(exits) > 0) {
      cli_abort(c(
        "The treatment {.var {shock}} switches off in some units.",
        "x" = "{length(exits)} change{?s} from 1 to 0.",
        "i" = "For treatment that switches on and off, set
               {.arg stable_after} of {.fn diff_in_diff} to the number of
               periods after which its effects are stable."
      ), call = call)
    }
    did <- dd
  }
  other <- select_columns(data, dd@other_treatment, "other_treatment", call)
  if (length(other) > 1) {
    cli_abort("{.arg other_treatment} must select one column, not
               {length(other)}.", call = call)
  }
  if (length(other) == 1) {
    if (other %in% c(shock, outcome, controls, contemporaneous)) {
      cli_abort(c(
        "{.arg other_treatment} must differ from the treatment, the
         outcomes and the controls.",
        "x" = "{.var {other}} is also used elsewhere."
      ), call = call)
    }
    check_binary(data[[other]], other, "other_treatment", call)
    did@other_treatment <- other
  } else {
    did@other_treatment <- NULL
  }
  did
}

check_binary <- function(x, name, arg, call) {
  if (!is.numeric(x) && !is.logical(x)) {
    cli_abort(c(
      "{.arg {arg}} must be a numeric 0/1 indicator.",
      "x" = "{.var {name}} is {.obj_type_friendly {x}}."
    ), call = call)
  }
  bad <- !is.na(x) & !(x %in% c(0, 1))
  if (any(bad)) {
    cli_abort(c(
      "{.arg {arg}} must be a binary treatment with values 0 and 1.",
      "x" = "{.var {name}} has {sum(bad)} other value{?s}, such as
             {x[which(bad)[1]]}.",
      "i" = "Missing values are allowed."
    ), call = call)
  }
}


# Clean samples --------------------------------------------------------------

# The sample rules of Dube, Girardi, Jorda and Taylor (2025): eq. 8 for
# absorbing treatment and eq. 13 with the effect stabilisation of
# Assumption 9 otherwise, with the variants of eq. 16 (`control`, `future`).
# Windows without a change of the treatment are checked on the first
# differences; a missing or out-of-unit difference counts as clean only with
# unknown_history = "clean". Returns a function of the horizon h that gives
# the treated and control rows, and the extra condition of the baseline.
did_rule <- function(spec) {
  dd <- spec@identify
  unit <- unit_codes(spec)
  D  <- as.numeric(spec@data[[spec@shock]])
  dD <- D - shift(D, 1, unit)
  n  <- length(D)
  never <- as.logical(stats::ave(D, unit, FUN = function(v) {
    any(!is.na(v)) && all(v == 0 | is.na(v))
  }))
  absorbing <- is.null(dd@stable_after)
  L <- dd@stable_after %||% 0L
  na_clean <- dd@unknown_history == "clean"
  clean <- as.numeric(dD == 0)
  # TRUE if there is no change at offset k (k > 0: t - k, k < 0: t + |k|)
  unchanged <- function(k) {
    v <- shift(clean, k, unit)
    v[is.na(v)] <- if (na_clean) 1 else 0
    v == 1
  }
  # Windows growing with the horizon, built once.
  H <- spec@horizons
  future <- vector("list", H + 1)
  future[[1]] <- rep(TRUE, n)
  for (h in seq_len(H)) future[[h + 1]] <- future[[h]] & unchanged(-h)
  history <- rep(TRUE, n)
  for (k in seq_len(L)) history <- history & unchanged(k)
  pre_n <- max(dd@pre, 1L)
  before <- vector("list", pre_n)
  before[[1]] <- history
  for (h in seq_len(pre_n)[-1]) {
    before[[h]] <- if (L == 0) history else before[[h - 1]] & unchanged(L + h - 1)
  }
  # Pre-mean differencing with treatment that switches on and off: the
  # periods of the mean must not move with earlier changes either.
  base_ok <- rep(TRUE, n)
  k_base <- dd@baseline
  if (!absorbing && !is.na(k_base) && k_base > 1) {
    for (k in seq_len(k_base + L - 1)) base_ok <- base_ok & unchanged(k)
  }

  known <- !is.na(dD)
  event <- known & dD == 1
  if (absorbing) {
    untreated_now <- known & D == 0
    function(h) {
      if (h < 0) {
        control <- untreated_now
      } else if (dd@future == "none") {
        control <- untreated_now
      } else {
        later <- shift(D, -h, unit)
        control <- untreated_now & !is.na(later) & later == 0
      }
      if (dd@control == "never") control <- untreated_now & never
      list(treated = event & base_ok, control = control & base_ok)
    }
  } else {
    stay <- known & dD == 0
    if (dd@control == "untreated") stay <- stay & D == 0
    if (dd@control == "never") stay <- stay & never
    function(h) {
      if (h < 0) {
        win <- before[[min(-h, pre_n)]]
        return(list(treated = event & win & base_ok,
                    control = stay & win & base_ok))
      }
      fut <- future[[h + 1]]
      treated <- event & history & base_ok
      if (dd@future == "both") treated <- treated & fut
      control <- stay & history & base_ok
      if (dd@future != "none") control <- control & fut
      list(treated = treated, control = control)
    }
  }
}

# Baseline b_t: y[t - 1], the mean of y[t - k], ..., y[t - 1], or the mean of
# all observed values of the unit before t (NA for "all").
did_baseline <- function(y, k, unit) {
  if (is.na(k)) {
    seen <- !is.na(y)
    s <- stats::ave(ifelse(seen, y, 0), unit, FUN = cumsum)
    m <- stats::ave(as.numeric(seen), unit, FUN = cumsum)
    s <- shift(s, 1, unit)
    m <- shift(m, 1, unit)
    return(ifelse(!is.na(m) & m > 0, s / m, NA_real_))
  }
  Reduce(`+`, lapply(seq_len(k), function(j) shift(y, j, unit))) / k
}

# Regressors besides the treatment indicator for outcome `k` at horizon h:
# lags of the outcome, the controls and the contemporaneous controls, the
# contemporaneous controls in t, and the changes of the other treatment
# from t - other_lags to t and from t + 1 to t + |h|.
did_regressors <- function(spec, k, p, h, unit) {
  dd <- spec@identify
  data <- spec@data
  cols <- list()
  add_lags <- function(vars, n_lags) {
    for (l in seq_len(n_lags)) {
      for (v in vars) cols[[paste0(v, "_l", l)]] <<- shift(data[[v]], l, unit)
    }
  }
  add_lags(k, p[["outcome"]])
  add_lags(setdiff(spec@controls, k), p[["controls"]])
  add_lags(setdiff(spec@contemporaneous, k), p[["contemporaneous"]])
  for (v in spec@contemporaneous) cols[[v]] <- data[[v]]
  if (is.character(dd@other_treatment)) {
    o  <- dd@other_treatment
    O  <- as.numeric(data[[o]])
    dO <- O - shift(O, 1, unit)
    for (l in 0:dd@other_lags) {
      cols[[paste0("d_", o, if (l > 0) paste0("_l", l))]] <- shift(dO, l, unit)
    }
    for (l in seq_len(abs(h))) {
      cols[[paste0("d_", o, "_f", l)]] <- shift(dO, -l, unit)
    }
  }
  if (length(cols) == 0) return(matrix(numeric(0), nrow(data), 0))
  do.call(cbind, cols)
}


# Estimation ---------------------------------------------------------------------

# Horizons of the event study: -pre, ..., -1 and 0, ..., H. Without
# pre-mean differencing, h = -1 is the reference and set to zero.
did_horizons <- function(spec) {
  dd <- spec@identify
  pre <- if (dd@pre > 0) -dd@pre:-1 else integer(0)
  c(pre, 0:spec@horizons)
}

estimate_did <- function(spec, call, error_call = rlang::caller_env()) {
  dd   <- spec@identify
  p    <- lag_vector(spec@lags)
  unit <- unit_codes(spec)
  rule <- did_rule(spec)
  hs   <- did_horizons(spec)
  set  <- if (dd@baseline %in% 1L) -1L else integer(0)
  est_h <- setdiff(hs, set)

  # Rows of each horizon and outcome: clean and complete.
  rows <- list()
  for (k in spec@outcome) {
    y <- spec@data[[k]]
    b <- did_baseline(y, dd@baseline, unit)
    for (h in est_h) {
      rows[[did_key(k, h)]] <- did_design(spec, k, p, h, unit, rule, y, b)
    }
  }
  if (spec@options@sample == "fixed") {
    common <- Reduce(intersect, lapply(rows, `[[`, "rows"))
    rows <- lapply(rows, function(r) did_subset(r, r$rows %in% common))
  }

  irf <- diag <- list()
  influence <- list()
  stored_bytes <- 0
  dropped_ra <- integer(0)
  zero_h <- integer(0)
  wild_regs <- list()
  for (k in spec@outcome) {
    for (h in hs) {
      if (h %in% set) {
        irf[[length(irf) + 1]] <- did_irf_row(spec, k, h, 0, 0, NA_integer_)
        next
      }
      des <- rows[[did_key(k, h)]]
      fit <- did_fit(spec, des, error_call)
      dropped_ra[as.character(h)] <- sum(dropped_ra[as.character(h)],
                                         fit$dropped, na.rm = TRUE)
      if (isTRUE(fit$by_construction)) zero_h <- union(zero_h, h)
      if (!is.null(fit$wild)) wild_regs[[length(wild_regs) + 1]] <- fit$wild
      irf[[length(irf) + 1]] <- did_irf_row(spec, k, h, fit$estimate, fit$se,
                                            fit$n)
      diag[[length(diag) + 1]] <- list(
        outcome = k, shock = spec@shock, state = NA_character_, h = h,
        r.squared = fit$r2, adj.r.squared = fit$adj_r2,
        first_stage_F = NA_real_, nobs = fit$n,
        n.treated = fit$n_treated, n.controls = fit$n_controls,
        clusters = fit$clusters, clusters.treated = fit$clusters_treated,
        clusters.control = fit$clusters_control
      )
      if (!is.null(fit$influence)) {
        infl <- c(fit$influence, h = h)
        if (identical(infl$level, "observation")) {
          stored_bytes <- stored_bytes + 8 * length(infl$psi)
        }
        influence[[length(influence) + 1]] <- list(infl)
      }
    }
  }
  if (stored_bytes > influence_max_bytes) influence <- drop_influence(influence)
  note_dropped_ra(dropped_ra)
  note_by_construction(zero_h)

  irf <- bind_columns(irf)
  irf$sig.se <- NA_real_
  irf <- sort_irf(irf[c("outcome", "shock", "state", "h", "estimate",
                        "std.error", "sig.se", "nobs")], spec)
  diag <- bind_columns(diag)
  diag$n.treated  <- as.integer(diag$n.treated)
  diag$n.controls <- as.integer(diag$n.controls)
  for (v in c("clusters", "clusters.treated", "clusters.control")) {
    diag[[v]] <- as.integer(diag[[v]])
  }
  note_few_clusters(diag, spec@inference)

  pooled <- if (dd@pooled) did_pooled(spec, p, unit, rule, error_call)
  info <- list(pooled = pooled)
  pooled_regs <- attr(pooled, "wild")
  attr(info$pooled, "wild") <- NULL

  critical <- data.frame(outcome = character(0), shock = character(0),
                         state = character(0), level = numeric(0),
                         critical = numeric(0))
  fit <- lp_result(irf = irf, influence = influence, diagnostics = diag,
                   shock_matrix = NULL, critical = critical, lags = p,
                   estimator_info = info, bootstrap = NULL, spec = spec,
                   call = call)
  if (spec@inference == "bootstrap") {
    fit <- wild_inference(fit, wild_regs, pooled_regs, call = error_call)
  } else if (spec@bands == "supt") {
    fit@critical <- supt_critical(fit, spec@level, error_call)
  }
  fit
}

# Clustered standard errors are too small, and the wild cluster bootstrap
# unreliable, when few clusters are treated or untreated: for
# difference-in-differences with equal-sized clusters, MacKinnon and Webb
# (2017, p. 248) find the wild cluster bootstrap seriously misleading below
# four. Horizons without an estimate are left out.
note_few_clusters <- function(diag, inference) {
  few <- !is.na(diag$clusters.treated) &
    pmin(diag$clusters.treated, diag$clusters.control) < 4 &
    pmin(diag$clusters.treated, diag$clusters.control) > 0
  if (!any(few)) return(invisible())
  h <- as.character(sort(unique(diag$h[few])))
  hint <- if (inference == "bootstrap") {
    "The wild cluster bootstrap then tends to give bands that are too wide,
     and with one treated cluster no method is reliable."
  } else {
    "Clustered standard errors can then be far too small; consider
     {.code inference = \"bootstrap\"}."
  }
  cli::cli_inform(c(
    "i" = "{cli::qty(length(h))}Fewer than 4 treated or 4 control clusters at
           horizon{?s} {h}.",
    " " = hint
  ))
}

did_key <- function(k, h) paste(k, h, sep = "\r")

did_irf_row <- function(spec, k, h, estimate, se, n) {
  list(outcome = k, shock = spec@shock, state = NA_character_, h = h,
       estimate = estimate, std.error = se, nobs = n)
}

# The design of horizon h for outcome k: the clean rows with an observed
# outcome and regressors, the treatment indicator first.
did_design <- function(spec, k, p, h, unit, rule, y, b, outcome = NULL) {
  groups <- rule(h)
  yh <- outcome %||% (shift(y, -h, unit) - b)
  R <- did_regressors(spec, k, p, h, unit)
  keep <- (groups$treated | groups$control) & !is.na(yh) &
    stats::complete.cases(R)
  X <- cbind(treat = as.numeric(groups$treated[keep]),
             R[keep, , drop = FALSE])
  # Changes of the other treatment that never occur in the sample carry no
  # information.
  zero <- colSums(abs(X)) == 0 & colnames(X) != "treat"
  X <- X[, !zero, drop = FALSE]
  des <- list(X = X, Y = matrix(yh[keep], ncol = 1, dimnames = list(NULL, k)),
              h = h, rows = which(keep), outcomes = k,
              unit = unit[keep], period = spec@time_index[keep])
  if (S7::S7_inherits(spec@vcov, lp_vcov_cluster)) {
    des$cluster <- spec@data[[spec@vcov@cluster]][keep]
  }
  des
}

did_subset <- function(des, keep) {
  des$X <- des$X[keep, , drop = FALSE]
  des$Y <- des$Y[keep, , drop = FALSE]
  des$rows <- des$rows[keep]
  des$unit <- des$unit[keep]
  des$period <- des$period[keep]
  if (!is.null(des$cluster)) des$cluster <- des$cluster[keep]
  des
}

# One horizon: OLS on the clean sample (variance weights) or regression
# adjustment (equal weights). With variance weights, singleton fixed-effect
# groups are dropped as in reghdfe, which lpdid calls. Horizons without treated units or without a
# period that has both treated and controls give NA.
did_fit <- function(spec, des, call) {
  if (spec@identify@weights == "variance") {
    keep <- non_singletons(fe_vectors(spec@panel@fe, des$unit, des$period))
    if (!all(keep)) des <- did_subset(des, keep)
  }
  treated <- des$X[, "treat"] == 1
  cl <- des$cluster %||% des$unit
  out <- list(n = nrow(des$X), n_treated = sum(treated),
              n_controls = sum(!treated), estimate = NA_real_, se = NA_real_,
              r2 = NA_real_, adj_r2 = NA_real_, dropped = 0L,
              clusters = length(unique(cl)),
              clusters_treated = length(unique(cl[treated])),
              clusters_control = length(unique(cl[!treated])))
  both <- intersect(des$period[treated], des$period[!treated])
  if (length(both) == 0) {
    what <- if (!any(treated)) "no treated units" else if (all(treated))
      "no clean controls" else "no period with both treated units and clean
      controls"
    cli::cli_warn(c(
      "At horizon {des$h} the clean sample of {.var {des$outcomes}} has
       {what}; its estimate is {.code NA}.",
      "i" = "Reduce {.arg horizons} or {.arg pre}, or relax the conditions
             of {.fn diff_in_diff}."
    ), call = NULL)
    return(out)
  }
  if (spec@identify@weights == "equal") {
    return(did_fit_ra(spec, des, out, call))
  }
  des$C <- target_matrix(colnames(des$X), "treat")
  colnames(des$C) <- spec@shock
  des$targets <- list2DF(list(shock = spec@shock, state = NA_character_))
  des <- count_fixed_effects(des, spec)
  check_design_size(des, call)
  des <- absorb_fixed_effects(des, spec)
  fit <- lp_estimate(spec@estimator, des)
  V <- lp_variance(spec@vcov, fit, des, des$h)
  out$estimate <- fit$estimate[1, 1]
  out$se <- sqrt(V[1, 1, 1])
  out$r2 <- unname(fit$stats[1, "r2"])
  out$adj_r2 <- unname(fit$stats[1, "adj_r2"])
  psi <- fit$psi
  others <- des$X[, colnames(des$X) != "treat", drop = FALSE]
  without_treatment <- if (ncol(others) > 0) {
    base::qr.resid(base::qr(others), des$Y)
  } else {
    des$Y
  }
  if (set_by_construction(without_treatment, des$Y)) {
    out$estimate <- 0
    out$se <- 0
    out$by_construction <- ncol(others) > 0
    psi[] <- 0
  } else if (spec@inference == "bootstrap") {
    out$wild <- wild_regression(des, fit, V, spec,
                                wild_key(des$outcomes, des$h))
  }
  out$influence <- panel_influence(psi, des, spec@vcov)
  out
}

note_by_construction <- function(h) {
  if (length(h) == 0) return(invisible())
  n <- length(h)
  h <- as.character(sort(h))
  cli::cli_inform(c(
    "{cli::qty(n)}Set the estimate{?s} at horizon{?s} {h} to zero: the
     lagged outcomes in the regression reproduce {.code y[t + h] - y[t - 1]}
     there.",
    "i" = "{cli::qty(n)}{?It carries/They carry} no information about
           pre-trends."
  ))
}

# An outcome that the regressors besides the treatment reproduce exactly,
# such as y[t - 2] - y[t - 1] with two lags of the outcome, has the effect
# zero by construction. `resid` is the outcome net of those regressors,
# without the treatment: an outcome that the treatment explains is not
# reproduced by the others.
set_by_construction <- function(resid, Y) {
  scale <- sqrt(sum(Y^2))
  sqrt(sum(resid^2)) <= 1e-7 * scale || scale == 0
}

# Regression adjustment (Dube et al. 2025, Sections 3.3 and 4.1.1): the
# outcome of the controls on time effects and the regressors W, estimated on
# the clean controls; the effect is the mean over the treated of the outcome
# minus its prediction. Within periods, the prediction is the controls' mean
# plus (w - w_bar_C,t)' beta, so the estimate is linear in the outcome:
#   ATT = mean_T(y) - sum_C lambda_i y_i,
#   lambda_i = pi_t / n_C,t + d' (W~'W~)^{-1} w~_i,
# with pi_t the share of the treated in period t, W~ the regressors centred
# within periods among the controls and d = w_bar_T - sum_t pi_t w_bar_C,t.
# The influence function is (y_i - yhat_i - ATT) / n_T for the treated and
# -lambda_i e_i for the controls, with the residuals e of the outcome model;
# it includes the estimation of that model and the spread of the treated
# groups (as teffects ra and the did package).
did_fit_ra <- function(spec, des, out, call) {
  treated <- des$X[, "treat"] == 1
  # Treated units in a period without clean controls cannot be compared.
  ok <- !treated | des$period %in% des$period[!treated]
  out$dropped <- sum(!ok)
  if (!all(ok)) {
    des <- did_subset(des, ok)
    treated <- treated[ok]
  }
  y <- des$Y[, 1]
  W <- des$X[, colnames(des$X) != "treat", drop = FALSE]
  period <- des$period
  n_t <- sum(treated)
  cp <- period[!treated]
  yc <- y[!treated]
  mean_c <- function(v) {
    m <- rowsum(v, cp, reorder = FALSE) / as.vector(rowsum(rep(1, length(cp)),
                                                           cp, reorder = FALSE))
    m
  }
  ybar_c <- mean_c(yc)
  idx_c <- match(cp, rownames(ybar_c))
  idx_t <- match(period[treated], rownames(ybar_c))
  n_ct <- as.vector(rowsum(rep(1, length(cp)), cp, reorder = FALSE))
  pi_t <- tabulate(idx_t, nrow(ybar_c)) / n_t

  lambda <- pi_t[idx_c] / n_ct[idx_c]
  e <- yc - ybar_c[idx_c, 1]
  yhat_t <- ybar_c[idx_t, 1]
  k_w <- 0L
  if (ncol(W) > 0) {
    Wc <- W[!treated, , drop = FALSE]
    wbar_c <- mean_c(Wc)
    Wt <- Wc - wbar_c[idx_c, , drop = FALSE]
    q <- qr(Wt)
    keep <- sort(q$pivot[seq_len(q$rank)])
    if (q$rank < ncol(Wt)) {
      warn_collinear(colnames(Wt)[-keep])
      Wt <- Wt[, keep, drop = FALSE]
      W <- W[, keep, drop = FALSE]
      wbar_c <- wbar_c[, keep, drop = FALSE]
      q <- qr(Wt)
    }
    k_w <- ncol(Wt)
    if (k_w > 0) {
      beta <- qr.coef(q, e)
      e <- e - drop(Wt %*% beta)
      dev_t <- W[treated, , drop = FALSE] - wbar_c[idx_t, , drop = FALSE]
      d <- colMeans(dev_t)
      # (W~'W~)^{-1} d from the QR of the pivoted columns
      R <- qr.R(q)
      a <- numeric(k_w)
      a[q$pivot] <- backsolve(R, backsolve(R, d[q$pivot], transpose = TRUE))
      lambda <- lambda + drop(Wt %*% a)
      yhat_t <- yhat_t + drop(dev_t %*% beta)
    }
  }
  gap <- y[treated] - yhat_t
  att <- mean(gap)
  psi <- numeric(length(y))
  psi[treated] <- (gap - att) / n_t
  psi[!treated] <- -lambda * e

  n <- length(y)
  out$n <- n
  out$n_treated <- n_t
  out$n_controls <- n - n_t
  out$estimate <- att
  # Treated rows are compared with their prediction, which is the outcome
  # without the treatment; the scale is the outcome net of period means.
  ybar <- rowsum(y, period, reorder = FALSE) /
    as.vector(rowsum(rep(1, n), period, reorder = FALSE))
  if (set_by_construction(c(gap, e), y - ybar[match(period, rownames(ybar)), 1])) {
    out$estimate <- 0
    out$by_construction <- ncol(W) > 0
    psi[] <- 0
  }
  P <- array(psi, c(n, 1, 1), dimnames = list(NULL, spec@shock, des$outcomes))
  fit <- list(psi = P, n = n, m = 1L)
  des$k_fe <- 0L
  des$k_fe_cluster <- 0L
  V <- lp_variance(spec@vcov, fit, des, des$h)
  out$se <- sqrt(V[1, 1, 1])
  out$influence <- panel_influence(P, des, spec@vcov)
  out
}

note_dropped_ra <- function(dropped) {
  dropped <- dropped[!is.na(dropped) & dropped > 0]
  if (length(dropped) == 0) return(invisible())
  cli::cli_inform(c(
    "i" = "Left out {sum(dropped)} treated observation{?s} in periods
           without clean controls, at
           {cli::qty(length(dropped))}horizon{?s} {names(dropped)}.",
    " " = "The equally weighted effect compares each treated unit with the
           clean controls of its period."
  ))
}

# Pooled estimates (Dube et al. 2025, Section 3.5): the mean of the outcome
# over t, ..., t + H minus the baseline, on the clean sample of horizon H,
# and the mean over t - pre, ..., t - 2 on the sample of horizon -pre.
did_pooled <- function(spec, p, unit, rule, call) {
  dd <- spec@identify
  out <- wild <- list()
  for (k in spec@outcome) {
    y <- spec@data[[k]]
    b <- did_baseline(y, dd@baseline, unit)
    windows <- list(post = list(h = spec@horizons, from = 0, to = spec@horizons))
    if (dd@pre >= 2) {
      windows$pre <- list(h = -dd@pre, from = -dd@pre, to = -2)
    }
    for (w in names(windows)) {
      win <- windows[[w]]
      ybar <- Reduce(`+`, lapply(win$from:win$to, function(j) {
        shift(y, -j, unit)
      })) / (win$to - win$from + 1)
      des <- did_design(spec, k, p, win$h, unit, rule, y, b,
                        outcome = ybar - b)
      des$h <- paste("pooled", w)
      fit <- suppressWarnings(did_fit(spec, des, call))
      if (!is.null(fit$wild)) wild[[length(wild) + 1]] <- fit$wild
      out[[length(out) + 1]] <- list(outcome = k, shock = spec@shock,
                                     window = w, estimate = fit$estimate,
                                     std.error = fit$se, nobs = fit$n)
    }
  }
  out <- bind_columns(out)
  attr(out, "wild") <- wild
  out
}


# Printing -----------------------------------------------------------------------

did_header_lines <- function(x) {
  sp <- x@spec
  dd <- sp@identify
  hs <- range(x@irf$h)
  n_out <- length(sp@outcome)
  lines <- c(
    sprintf("Local projections difference-in-differences: %d outcome%s, horizons %d to %d",
            n_out, if (n_out == 1) "" else "s", hs[1], hs[2]),
    sprintf("Treatment: %s (%s)", sp@shock, did_treatment_label(dd)),
    sprintf("Estimand: %s | Baseline: %s", did_estimand(dd),
            did_baseline_label(dd)),
    sprintf("Controls: %s | %s", did_control_label(dd),
            did_future_label(dd))
  )
  if (!is.null(dd@stable_after) && dd@unknown_history == "clean") {
    lines <- c(lines, "Unknown treatment history counts as clean")
  }
  if (is.character(dd@other_treatment)) {
    lines <- c(lines, sprintf(
      "Other treatment: changes of %s from t-%d to t+h", dd@other_treatment,
      dd@other_lags))
  }
  lines <- c(lines, panel_label(sp))
  bands <- paste0(format(100 * sp@level, trim = TRUE), "%", collapse = ", ")
  if (sp@bands == "supt") bands <- paste(bands, "(sup-t)")
  if (!is.null(x@bootstrap)) {
    bands <- paste(bands, "(wild cluster bootstrap, test inversion)")
  }
  lines <- c(lines, sprintf("Lags: %s | Standard errors: %s | Bands: %s",
                            did_lag_label(x@lags), vcov_label(sp@vcov),
                            bands))
  if (sp@options@sample == "fixed") {
    lines <- c(lines, "Sample: fixed across horizons")
  }
  dg <- x@diagnostics
  lines <- c(lines, sprintf("Treated: %s | Clean controls: %s per horizon",
                            count_range(dg$n.treated),
                            count_range(dg$n.controls)))
  lines <- c(lines, sprintf("Clusters with treated: %s | with controls: %s per horizon",
                            count_range(dg$clusters.treated),
                            count_range(dg$clusters.control)))
  if (!is.null(x@bootstrap)) lines <- c(lines, wild_label(x@bootstrap))
  set <- x@irf$h[!is.na(x@irf$std.error) & x@irf$std.error == 0]
  set <- setdiff(unique(set), -1L)
  if (length(set) > 0) {
    lines <- c(lines, sprintf(
      "Zero by construction (outcome spanned by the controls): h = %s",
      paste(sort(set), collapse = ", ")))
  }
  if (isTRUE(attr(x@influence, "dropped"))) {
    lines <- c(lines, "Influence functions not stored (more than 50 MB)")
  }
  lines
}

did_control_label <- function(dd) {
  switch(dd@control,
    clean = if (is.null(dd@stable_after)) "not yet treated" else
      "no change in treatment",
    untreated = if (is.null(dd@stable_after)) "not yet treated" else
      "untreated, no change in treatment",
    never = "never treated"
  )
}

did_future_label <- function(dd) {
  switch(dd@future,
    both = if (is.null(dd@stable_after)) "clean through t+h" else
      "treated and controls clean through t+h",
    controls = "controls clean through t+h",
    none = "clean up to t"
  )
}

# Lags of the outcome, controls and contemporaneous controls; the treatment
# has none.
did_lag_label <- function(p) {
  p <- p[c("outcome", "controls", "contemporaneous")]
  if (all(p == p[1])) return(as.character(p[[1]]))
  paste(names(p), p, collapse = ", ")
}

count_range <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return("none")
  r <- range(x)
  if (r[1] == r[2]) format(r[1]) else paste(r, collapse = " to ")
}

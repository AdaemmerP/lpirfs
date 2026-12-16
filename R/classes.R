# Internal S7 classes. Users create the settings objects through recursive(),
# iv(), state(), panel(), select_lags(), lag_lengths() and lp_options(),
# which check their arguments with messages that name the argument. The
# validators below guard the internal consistency of objects that the
# package builds itself.

# Identification ----------------------------------------------------------------

lp_identification <- S7::new_class("lp_identification", package = "lpirfs",
                                   abstract = TRUE)

lp_recursive <- S7::new_class("lp_recursive",
  package    = "lpirfs",
  parent     = lp_identification,
  properties = list(
    order  = S7::class_any,        # quosure, resolved in resolve_spec()
    method = S7::class_character
  ),
  validator = function(self) {
    if (length(self@method) != 1 || !self@method %in% c("controls", "jorda")) {
      "@method must be \"controls\" or \"jorda\""
    }
  }
)

lp_iv <- S7::new_class("lp_iv",
  package    = "lpirfs",
  parent     = lp_identification,
  properties = list(instruments = S7::class_any)
)

# Local projections difference-in-differences (Dube, Girardi, Jorda and
# Taylor 2025). `baseline` is a whole number k >= 1 or NA for "all";
# `other_treatment` is a quosure until resolve_spec() replaces it by the
# column name.
lp_diff_in_diff <- S7::new_class("lp_diff_in_diff",
  package    = "lpirfs",
  parent     = lp_identification,
  properties = list(
    pre             = S7::class_integer,
    weights         = S7::class_character,
    baseline        = S7::class_integer,
    control         = S7::class_character,
    stable_after    = NULL | S7::class_integer,
    future          = S7::class_character,
    unknown_history = S7::class_character,
    pooled          = S7::class_logical,
    other_treatment = S7::class_any,
    other_lags      = NULL | S7::class_integer
  ),
  validator = function(self) {
    if (!self@weights %in% c("variance", "equal")) {
      return("@weights must be \"variance\" or \"equal\"")
    }
    if (!self@control %in% c("clean", "untreated", "never")) {
      return("@control must be \"clean\", \"untreated\" or \"never\"")
    }
    if (!self@future %in% c("both", "controls", "none")) {
      return("@future must be \"both\", \"controls\" or \"none\"")
    }
    if (!self@unknown_history %in% c("exclude", "clean")) {
      "@unknown_history must be \"exclude\" or \"clean\""
    }
  }
)


# States, panels, lag selection, options ----------------------------------------

lp_state <- S7::new_class("lp_state",
  package    = "lpirfs",
  properties = list(
    x          = S7::class_any,    # quosure, evaluated in the data
    transition = S7::class_character,
    gamma      = NULL | S7::class_double,
    lag        = S7::class_integer,
    labels     = S7::class_character,
    difference = S7::class_logical
  ),
  validator = function(self) {
    if (!self@transition %in% c("none", "logistic")) {
      return("@transition must be \"none\" or \"logistic\"")
    }
    if (self@transition == "logistic" && is.null(self@gamma)) {
      return("@gamma is required for the logistic transition")
    }
    if (length(self@labels) != 2) "@labels must have length 2"
  }
)

# Asymmetric responses to an observed shock: x and max(x, 0) with their lags
# (Goncalves, Herrera, Kilian and Pesavento 2021, Section 5).
lp_asymmetry <- S7::new_class("lp_asymmetry",
  package    = "lpirfs",
  properties = list(
    response   = S7::class_character,
    difference = S7::class_logical
  ),
  validator = function(self) {
    if (length(self@response) != 1 ||
        !self@response %in% c("unconditional", "conditional")) {
      "@response must be \"unconditional\" or \"conditional\""
    }
  }
)

lp_panel <- S7::new_class("lp_panel",
  package    = "lpirfs",
  properties = list(
    id   = S7::class_any,          # quosures
    time = S7::class_any,
    fe   = S7::class_character
  ),
  validator = function(self) {
    if (!self@fe %in% c("individual", "time", "twoways", "none")) {
      "@fe must be \"individual\", \"time\", \"twoways\" or \"none\""
    }
  }
)

lp_lag_select <- S7::new_class("lp_lag_select",
  package    = "lpirfs",
  properties = list(
    criterion = S7::class_character,
    max       = S7::class_integer
  ),
  validator = function(self) {
    if (length(self@max) != 1 || self@max < 1) "@max must be a positive integer"
  }
)

# Lag lengths per group of variables. resolve_spec() turns lags = p into
# lp_lag_lengths with p in every group.
lp_lag_lengths <- S7::new_class("lp_lag_lengths",
  package    = "lpirfs",
  properties = list(
    default         = S7::class_integer,
    outcome         = S7::class_integer,
    shock           = S7::class_integer,
    controls        = S7::class_integer,
    contemporaneous = S7::class_integer
  ),
  validator = function(self) {
    v <- c(self@default, self@outcome, self@shock, self@controls,
           self@contemporaneous)
    if (length(v) != 5 || anyNA(v) || any(v < 0)) {
      "each lag length must be a single non-negative integer"
    }
  }
)

lp_options_class <- S7::new_class("lp_options_class",
  package    = "lpirfs",
  properties = list(
    deterministic = S7::class_character,
    sample        = S7::class_character,
    nw_lag        = NULL | S7::class_integer,
    cluster       = S7::class_any, # quosure, possibly of NULL
    smooth_order  = S7::class_integer,
    smooth_lambda = NULL | S7::class_double,
    smooth_folds  = S7::class_integer,
    smooth_bands  = S7::class_character,
    boot_reps     = NULL | S7::class_integer, # NULL: by bootstrap scheme
    boot_weights  = S7::class_character,
    threads       = S7::class_integer,
    given         = S7::class_character  # arguments set in the call
  )
)


# Variance estimators -----------------------------------------------------------

lp_vcov <- S7::new_class("lp_vcov", package = "lpirfs", abstract = TRUE)

lp_vcov_hc <- S7::new_class("lp_vcov_hc",
  package    = "lpirfs",
  parent     = lp_vcov,
  properties = list(type = S7::class_character),
  validator  = function(self) {
    if (!self@type %in% c("HC0", "HC1")) "@type must be \"HC0\" or \"HC1\""
  }
)

lp_vcov_iid <- S7::new_class("lp_vcov_iid", package = "lpirfs", parent = lp_vcov)

# Bandwidth NULL means L = h at horizon h.
lp_vcov_nw <- S7::new_class("lp_vcov_nw",
  package    = "lpirfs",
  parent     = lp_vcov,
  properties = list(lag = NULL | S7::class_integer)
)

lp_vcov_dk <- S7::new_class("lp_vcov_dk",
  package    = "lpirfs",
  parent     = lp_vcov,
  properties = list(lag = NULL | S7::class_integer)
)

lp_vcov_cluster <- S7::new_class("lp_vcov_cluster",
  package    = "lpirfs",
  parent     = lp_vcov,
  properties = list(
    type    = S7::class_character,   # "one" or "twoway"
    cluster = S7::class_character    # column of the clusters (unit for twoway)
  ),
  validator = function(self) {
    if (!self@type %in% c("one", "twoway")) "@type must be \"one\" or \"twoway\""
  }
)


# Estimators --------------------------------------------------------------------

lp_estimator <- S7::new_class("lp_estimator", package = "lpirfs",
                              abstract = TRUE)

# OLS, or 2SLS when the design carries instruments.
lp_ols <- S7::new_class("lp_ols", package = "lpirfs", parent = lp_estimator)

# Bias-corrected local projections (Herbst and Johannsen 2024): the fits of
# OLS, corrected across horizons afterwards.
lp_bias_corrected <- S7::new_class("lp_bias_corrected", package = "lpirfs",
                                   parent = lp_estimator)

# Smooth local projections (Barnichon and Brownlees 2019): the fits of OLS,
# smoothed across horizons afterwards. `lambda` holds the unit-free values;
# with more than one, cross-validation over `folds` blocks chooses among them.
lp_smooth <- S7::new_class("lp_smooth",
  package    = "lpirfs",
  parent     = lp_estimator,
  properties = list(
    order  = S7::class_integer,
    lambda = S7::class_double,
    folds  = S7::class_integer,
    bands  = S7::class_character   # "ols" or "smooth"
  ),
  validator = function(self) {
    if (!self@bands %in% c("ols", "smooth")) {
      return("@bands must be \"ols\" or \"smooth\"")
    }
    if (length(self@lambda) == 0 || any(self@lambda < 0)) {
      "@lambda must hold non-negative values"
    }
  }
)


# Resolved specification --------------------------------------------------------

# Everything lp() needs after the column selections are resolved and the
# arguments are checked against the data. Column names are character vectors.
lp_spec <- S7::new_class("lp_spec",
  package    = "lpirfs",
  properties = list(
    data            = S7::class_data.frame,
    outcome         = S7::class_character,
    shock           = S7::class_character,
    lags            = lp_lag_lengths | lp_lag_select,
    controls        = S7::class_character,
    contemporaneous = S7::class_character,
    horizons        = S7::class_integer,
    identify        = NULL | lp_identification,
    order           = S7::class_character,
    instruments     = S7::class_character,
    state           = NULL | lp_state,
    state_weight    = NULL | S7::class_double,
    asymmetry       = NULL | lp_asymmetry,
    shock_positive  = S7::class_character, # column max(shock, 0), or empty
    outcome_level   = S7::class_character, # levels of differenced outcomes
    panel           = NULL | lp_panel,
    id              = S7::class_character,
    time            = S7::class_character,
    time_index      = NULL | S7::class_integer,
    transform       = S7::class_character,
    shock_size      = S7::class_character,
    vcov            = lp_vcov,
    estimator       = lp_estimator,
    level           = S7::class_double,
    bands           = S7::class_character,
    inference       = S7::class_character,
    options         = lp_options_class
  )
)

# "observed", "iv", "did", "recursive_controls" or "recursive_jorda"
identification_type <- function(identify) {
  id <- identify
  if (is.null(id)) return("observed")
  if (S7::S7_inherits(id, lp_iv)) return("iv")
  if (S7::S7_inherits(id, lp_diff_in_diff)) return("did")
  paste0("recursive_", id@method)
}


# Result ------------------------------------------------------------------------

# Bands are not stored: they follow from estimate and std.error for any
# level, with the critical value of each family for sup-t bands or the t
# statistics of the bootstrap replications. The
# influence functions are kept per horizon and design, at the level at which
# the variance estimator sums them, for inference across horizons. sig.se is
# the standard error under the null of no effect, for significance bands.
lp_result <- S7::new_class("lp_result",
  package    = "lpirfs",
  properties = list(
    irf          = S7::class_data.frame, # outcome, shock, state, h, estimate,
                                         # std.error, sig.se, nobs; with
                                         # asymmetry() the component sits in
                                         # state, which tidy() names
                                         # asymmetry
    influence    = S7::class_list,
    diagnostics  = S7::class_data.frame, # outcome, shock, state, h, r.squared,
                                         # adj.r.squared, first_stage_F, nobs
    shock_matrix = NULL | S7::class_double,
    critical     = S7::class_data.frame, # outcome, shock, state, level,
                                         # critical; empty for pointwise bands
    lags         = S7::class_integer,    # lag length per group, after
                                         # select_lags(); see lag_vector()
    estimator_info = S7::class_list,     # results of the estimator beyond
                                         # the responses; empty for OLS
    bootstrap    = NULL | S7::class_list, # t statistics (replications x
                                         # responses), true values of the
                                         # bootstrap VAR, scheme, reps,
                                         # failed; NULL without bootstrap
    spec         = lp_spec,
    call         = S7::class_call
  ),
  validator = function(self) {
    needed <- c("outcome", "shock", "state", "h", "estimate", "std.error",
                "sig.se", "nobs")
    miss <- setdiff(needed, names(self@irf))
    if (length(miss) > 0) paste0("@irf is missing: ", paste(miss, collapse = ", "))
  }
)

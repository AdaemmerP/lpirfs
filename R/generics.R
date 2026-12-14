# Internal generics. A new estimator or variance estimator is a new class with
# a method; lp() itself does not change.

# Fit one design: the targets and their influence functions.
lp_estimate <- S7::new_generic("lp_estimate", "estimator",
  function(estimator, design, ...) S7::S7_dispatch()
)

S7::method(lp_estimate, lp_ols) <- function(estimator, design, ...) {
  fit_design(design)
}

# Smooth local projections fit each horizon by OLS and combine the
# horizons afterwards.
S7::method(lp_estimate, lp_smooth) <- function(estimator, design, ...) {
  fit_design(design)
}

# The bias correction of Herbst and Johannsen (2024) works on the OLS fits.
S7::method(lp_estimate, lp_bias_corrected) <- function(estimator, design,
                                                       ...) {
  fit_design(design)
}

# Combine the fits of all horizons into the final result. `kept` holds, per
# horizon and design, the design, its fit and the scale of the shock, for
# the horizons for which keeps_fits() is TRUE; OLS returns the result
# unchanged.
lp_combine <- S7::new_generic("lp_combine", "estimator",
  function(estimator, result, kept, call, ...) S7::S7_dispatch()
)

S7::method(lp_combine, lp_ols) <- function(estimator, result, kept, call,
                                           ...) {
  result
}

S7::method(lp_combine, lp_smooth) <- function(estimator, result, kept, call,
                                              ...) {
  smooth_responses(estimator, result, kept, call)
}

S7::method(lp_combine, lp_bias_corrected) <- function(estimator, result,
                                                      kept, call, ...) {
  bias_correct_responses(result, kept, call)
}

# Smoothing needs the fits of all horizons; the bias correction only the
# controls of the regression at h = 0, which saves memory in large systems.
keeps_fits <- function(estimator, h = 0) {
  S7::S7_inherits(estimator, lp_smooth) ||
    (S7::S7_inherits(estimator, lp_bias_corrected) && h == 0)
}

# Covariance matrices of the targets of a fit. Called once per design and
# horizon on all influence functions, so that dispatch stays negligible.
lp_variance <- S7::new_generic("lp_variance", "vcov",
  function(vcov, fit, design, h, ...) S7::S7_dispatch()
)

# In a panel the periods of the rows are design$period and the parameters
# absorbed by the fixed effects count in the small-sample factors; in a time
# series the rows are periods themselves.
S7::method(lp_variance, lp_vcov_hc) <- function(vcov, fit, design, h, ...) {
  vcov_targets(fit, vcov@type, k_fe = design$k_fe %||% 0)
}

S7::method(lp_variance, lp_vcov_iid) <- function(vcov, fit, design, h, ...) {
  vcov_targets(fit, "iid")
}

S7::method(lp_variance, lp_vcov_nw) <- function(vcov, fit, design, h, ...) {
  vcov_targets(fit, "NW", time = design$period %||% design$time,
               L = bandwidth(vcov@lag, h), unit = design$unit)
}

S7::method(lp_variance, lp_vcov_dk) <- function(vcov, fit, design, h, ...) {
  vcov_targets(fit, "DK", time = design$period %||% design$time,
               L = bandwidth(vcov@lag, h))
}

S7::method(lp_variance, lp_vcov_cluster) <- function(vcov, fit, design, h, ...) {
  k_fe <- design$k_fe_cluster %||% 0
  if (vcov@type == "one") {
    vcov_targets(fit, "cluster", cluster = design$cluster, k_fe = k_fe)
  } else {
    vcov_targets(fit, "twoway", cluster = design$unit, time = design$period,
                 k_fe = k_fe)
  }
}

# Bandwidth: the user's choice, otherwise the horizon h, because the
# residuals of an h-step projection follow an MA(h) process.
bandwidth <- function(lag, h) if (is.null(lag)) h else lag

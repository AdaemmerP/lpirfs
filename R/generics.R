# Internal generics. A new estimator or variance estimator is a new class with
# a method; lp() itself does not change.

# Fit one design: the targets and their influence functions.
lp_estimate <- S7::new_generic("lp_estimate", "estimator",
  function(estimator, design, ...) S7::S7_dispatch()
)

S7::method(lp_estimate, lp_ols) <- function(estimator, design, ...) {
  fit_design(design)
}

# Covariance matrices of the targets of a fit. Called once per design and
# horizon on all influence functions, so that dispatch stays negligible.
lp_variance <- S7::new_generic("lp_variance", "vcov",
  function(vcov, fit, design, h, ...) S7::S7_dispatch()
)

S7::method(lp_variance, lp_vcov_hc) <- function(vcov, fit, design, h, ...) {
  vcov_targets(fit, vcov@type)
}

S7::method(lp_variance, lp_vcov_iid) <- function(vcov, fit, design, h, ...) {
  vcov_targets(fit, "iid")
}

S7::method(lp_variance, lp_vcov_nw) <- function(vcov, fit, design, h, ...) {
  vcov_targets(fit, "NW", time = design$time, L = bandwidth(vcov@lag, h))
}

S7::method(lp_variance, lp_vcov_dk) <- function(vcov, fit, design, h, ...) {
  vcov_targets(fit, "DK", time = design$time, L = bandwidth(vcov@lag, h))
}

S7::method(lp_variance, lp_vcov_cluster) <- function(vcov, fit, design, h, ...) {
  if (vcov@type == "one") {
    vcov_targets(fit, "cluster", cluster = design$cluster)
  } else {
    vcov_targets(fit, "twoway", cluster = design$cluster, time = design$time)
  }
}

# Bandwidth: the user's choice, otherwise the horizon h, because the
# residuals of an h-step projection follow an MA(h) process.
bandwidth <- function(lag, h) if (is.null(lag)) h else lag

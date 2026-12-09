# Reference values from lpirfs 0.2.5 for the tests of lp().
#
# Run from the package root, after data-raw/make_sim_panel.R, with lpirfs
# 0.2.5 installed in a separate library:
#
#   R_LIBS=~/R/lpirfs-0.2.5 Rscript data-raw/make_golden.R
#
# The lp_*() functions of 0.2.5 start worker processes, which find that
# library only through R_LIBS.
#
# Writes
#   tests/testthat/fixtures/golden_0.2.5.rds
#     One entry per case: the function, its arguments (including generated
#     inputs, so that tests do not depend on the state of the random number
#     generator) and the impulse responses, bands and diagnostics.
#   tests/testthat/fixtures/golden_bands_corrected.rds
#     Bands for the Cholesky-identified cases of lp_lin() and lp_nl(), based
#     on the variance of the linear combination d' V d of the coefficients
#     on the first lag (Jorda 2005), with the same Newey-West covariance V.

stopifnot(packageVersion("lpirfs") == "0.2.5")
suppressPackageStartupMessages(library(lpirfs))

load("data/sim_panel.rda")


# Cases -----------------------------------------------------------------------

cases <- list()

add_case <- function(id, fun, args) {
  if (!is.null(cases[[id]])) stop("Duplicate case id: ", id)
  cases[[id]] <<- list(fun = fun, args = args)
}

# Replace arguments of a base case; NULL drops an argument, so that the
# default of the function applies. Data frames are replaced as a whole.
with_args <- function(base, ...) {
  new <- list(...)
  for (nm in names(new)) {
    if (is.null(new[[nm]])) base[[nm]] <- NULL else base[nm] <- list(new[[nm]])
  }
  base
}

# Generated inputs are drawn once with a fixed generator and stored with the
# case.
set.seed(20261209, kind = "Mersenne-Twister", normal.kind = "Inversion",
         sample.kind = "Rejection")


## lp_lin() --------------------------------------------------------------------

ir <- interest_rules_var_data
n_ir <- nrow(ir)
ir_exog    <- data.frame(xx = ir$GDP_gap * ir$Infl * ir$FF + stats::rnorm(n_ir))
ir_contemp <- data.frame(cc = ir$GDP_gap * ir$Infl * ir$FF + stats::rnorm(n_ir))

lin <- list(endog_data = ir, lags_endog_lin = 4, trend = 0, shock_type = 1,
            confint = 1.96, hor = 12)

add_case("lin_example", "lp_lin", lin)
add_case("lin_exog_contemp", "lp_lin",
         with_args(lin, exog_data = ir_exog, lags_exog = 4,
                   contemp_data = ir_contemp))
add_case("lin_exog", "lp_lin", with_args(lin, exog_data = ir_exog, lags_exog = 2))
add_case("lin_contemp", "lp_lin", with_args(lin, contemp_data = ir_contemp))
add_case("lin_sd_shock", "lp_lin", with_args(lin, shock_type = 0))
add_case("lin_trend_1", "lp_lin", with_args(lin, trend = 1))
add_case("lin_trend_2", "lp_lin", with_args(lin, trend = 2))
for (crit in c("AIC", "AICc", "BIC")) {
  add_case(paste0("lin_", crit), "lp_lin",
           with_args(lin, lags_endog_lin = NaN, lags_criterion = crit,
                     max_lags = 8))
}
add_case("lin_nw_lag", "lp_lin", with_args(lin, nw_lag = 2))
add_case("lin_prewhite", "lp_lin", with_args(lin, nw_prewhite = TRUE))
add_case("lin_adjust_se", "lp_lin", with_args(lin, adjust_se = TRUE))
add_case("lin_ols_se", "lp_lin", with_args(lin, use_nw = FALSE))
add_case("lin_ols_se_adjust", "lp_lin",
         with_args(lin, use_nw = FALSE, adjust_se = TRUE))
add_case("lin_sd_shock_ols_se", "lp_lin",
         with_args(lin, shock_type = 0, use_nw = FALSE))
add_case("lin_sd_shock_prewhite", "lp_lin",
         with_args(lin, shock_type = 0, nw_prewhite = TRUE))
add_case("lin_monetary_12", "lp_lin",
         with_args(lin, endog_data = monetary_var_data, lags_endog_lin = 12))


## lp_nl() ---------------------------------------------------------------------

infl_lag3 <- c(rep(NA, 3), utils::head(ir$Infl, -3))
dummy_infl <- ifelse(infl_lag3 > 4.75, 1, 0)
dummy_gap  <- as.numeric(ir$GDP_gap > 0)

nl <- list(endog_data = ir, lags_endog_lin = 4, lags_endog_nl = 3, trend = 0,
           shock_type = 1, confint = 1.96, hor = 24, switching = ir$Infl,
           use_hp = TRUE, lambda = 1600, gamma = 3)

add_case("nl_example", "lp_nl", nl)
add_case("nl_example_exog", "lp_nl",
         with_args(nl, switching = ir$FF, exog_data = ir_exog, lags_exog = 3))
add_case("nl_contemp", "lp_nl", with_args(nl, contemp_data = ir_contemp))
add_case("nl_dummy_vignette", "lp_nl",
         list(endog_data = ir, lags_endog_lin = 4, lags_endog_nl = 4,
              trend = 0, shock_type = 1, confint = 1.96, hor = 12,
              switching = dummy_infl, lag_switching = FALSE,
              use_logistic = FALSE))
add_case("nl_dummy_lagged", "lp_nl",
         list(endog_data = ir, lags_endog_lin = 4, lags_endog_nl = 4,
              trend = 0, shock_type = 1, confint = 1.96, hor = 12,
              switching = dummy_gap, lag_switching = TRUE,
              use_logistic = FALSE))
add_case("nl_equal_lags", "lp_nl",
         with_args(nl, lags_endog_nl = 4, hor = 12))
for (g in c(1, 5, 10)) {
  add_case(paste0("nl_gap_gamma_", g), "lp_nl",
           with_args(nl, lags_endog_nl = 4, shock_type = 0, hor = 12,
                     switching = ir$GDP_gap, gamma = g))
}
add_case("nl_no_hp", "lp_nl",
         with_args(nl, use_hp = FALSE, lambda = NULL, switching = ir$GDP_gap))
add_case("nl_no_hp_unlagged", "lp_nl",
         with_args(nl, use_hp = FALSE, lambda = NULL, switching = ir$GDP_gap,
                   lag_switching = FALSE))
add_case("nl_hp_annual_lambda", "lp_nl", with_args(nl, lambda = 6.25))
add_case("nl_sd_shock", "lp_nl", with_args(nl, shock_type = 0))
add_case("nl_trend_1", "lp_nl", with_args(nl, trend = 1))
add_case("nl_trend_2", "lp_nl", with_args(nl, trend = 2))
for (crit in c("AIC", "AICc", "BIC")) {
  add_case(paste0("nl_", crit), "lp_nl",
           with_args(nl, lags_endog_lin = NaN, lags_endog_nl = NaN,
                     lags_criterion = crit, max_lags = 6, hor = 12))
}
add_case("nl_nw_lag", "lp_nl", with_args(nl, nw_lag = 2))
add_case("nl_prewhite", "lp_nl", with_args(nl, nw_prewhite = TRUE))
add_case("nl_adjust_se", "lp_nl", with_args(nl, adjust_se = TRUE))
add_case("nl_ols_se", "lp_nl", with_args(nl, use_nw = FALSE))


## lp_lin_iv() -----------------------------------------------------------------

ag   <- as.data.frame(ag_data)
rows <- 7:nrow(ag)
ag_endog <- ag[rows, 3:5]
ag_gov   <- ag[rows, 3, drop = FALSE]
ag_instr <- data.frame(instr = 0.9 * ag_gov$Gov +
                         stats::rnorm(length(rows), 0, 0.02))
ag_contemp <- ag[rows, 6, drop = FALSE]

liniv <- list(endog_data = ag_endog, lags_endog_lin = 4, shock = ag_gov,
              trend = 0, confint = 1.96, hor = 20)

add_case("liniv_example", "lp_lin_iv", liniv)
add_case("liniv_example_exog", "lp_lin_iv",
         with_args(liniv, endog_data = ag[rows, 4:5], exog_data = ag_gov,
                   lags_exog = 2))
add_case("liniv_twosls", "lp_lin_iv",
         with_args(liniv, instrum = ag_instr, use_twosls = TRUE))
add_case("liniv_twosls_cumul", "lp_lin_iv",
         with_args(liniv, instrum = ag_instr, use_twosls = TRUE,
                   cumul_mult = TRUE))
add_case("liniv_cumul", "lp_lin_iv", with_args(liniv, cumul_mult = TRUE))
add_case("liniv_contemp", "lp_lin_iv",
         with_args(liniv, contemp_data = ag_contemp))
add_case("liniv_trend_1", "lp_lin_iv", with_args(liniv, trend = 1))
add_case("liniv_trend_2", "lp_lin_iv", with_args(liniv, trend = 2))
for (crit in c("AIC", "AICc", "BIC")) {
  add_case(paste0("liniv_", crit), "lp_lin_iv",
           with_args(liniv, lags_endog_lin = NaN, lags_criterion = crit,
                     max_lags = 6))
}
add_case("liniv_nw_lag", "lp_lin_iv", with_args(liniv, nw_lag = 2))
add_case("liniv_prewhite", "lp_lin_iv", with_args(liniv, nw_prewhite = TRUE))
add_case("liniv_adjust_se", "lp_lin_iv", with_args(liniv, adjust_se = TRUE))
add_case("liniv_ols_se", "lp_lin_iv", with_args(liniv, use_nw = FALSE))
add_case("liniv_twosls_ols_se", "lp_lin_iv",
         with_args(liniv, instrum = ag_instr, use_twosls = TRUE,
                   use_nw = FALSE))


## lp_nl_iv() ------------------------------------------------------------------

ag_state <- ag$GDP_MA[rows] - 0.8

nliv <- list(endog_data = ag_endog, lags_endog_nl = 3,
             shock = ag[rows, 7, drop = FALSE],
             exog_data = ag[rows, 6, drop = FALSE], lags_exog = 4,
             trend = 0, confint = 1.96, hor = 20, switching = ag_state,
             use_hp = FALSE, gamma = 3)

add_case("nliv_example", "lp_nl_iv", nliv)
add_case("nliv_gov", "lp_nl_iv",
         with_args(nliv, shock = ag_gov, exog_data = NULL, lags_exog = NULL))
add_case("nliv_cumul", "lp_nl_iv", with_args(nliv, cumul_mult = TRUE))
add_case("nliv_dummy", "lp_nl_iv",
         with_args(nliv, switching = as.numeric(ag_state > 0),
                   use_logistic = FALSE))
add_case("nliv_unlagged", "lp_nl_iv", with_args(nliv, lag_switching = FALSE))
add_case("nliv_hp", "lp_nl_iv",
         with_args(nliv, switching = ag$GDP[rows], use_hp = TRUE,
                   lambda = 1600))
add_case("nliv_contemp", "lp_nl_iv",
         with_args(nliv, exog_data = NULL, lags_exog = NULL,
                   contemp_data = ag_contemp))
add_case("nliv_trend_1", "lp_nl_iv", with_args(nliv, trend = 1))
for (crit in c("AIC", "AICc", "BIC")) {
  add_case(paste0("nliv_", crit), "lp_nl_iv",
           with_args(nliv, lags_endog_nl = NaN, lags_criterion = crit,
                     max_lags = 6))
}
add_case("nliv_nw_lag", "lp_nl_iv", with_args(nliv, nw_lag = 2))
add_case("nliv_prewhite", "lp_nl_iv", with_args(nliv, nw_prewhite = TRUE))
add_case("nliv_adjust_se", "lp_nl_iv", with_args(nliv, adjust_se = TRUE))
add_case("nliv_ols_se", "lp_nl_iv", with_args(nliv, use_nw = FALSE))


## lp_lin_panel() --------------------------------------------------------------

# Levels and the shock as given, unlike the old defaults (cumul_mult = TRUE,
# diff_shock = TRUE), which get their own case.
pan <- list(data_set = sim_panel, endog_data = "y", shock = "x",
            cumul_mult = FALSE, diff_shock = FALSE, panel_model = "within",
            panel_effect = "individual", confint = 1.96, hor = 8)

add_case("pan_plain", "lp_lin_panel", pan)
add_case("pan_scc", "lp_lin_panel", with_args(pan, robust_cov = "vcovSCC"))
add_case("pan_nw", "lp_lin_panel", with_args(pan, robust_cov = "vcovNW"))
add_case("pan_dc", "lp_lin_panel", with_args(pan, robust_cov = "vcovDC"))
add_case("pan_bk", "lp_lin_panel", with_args(pan, robust_cov = "vcovBK"))
add_case("pan_hc", "lp_lin_panel", with_args(pan, robust_cov = "vcovHC"))
add_case("pan_hc_group", "lp_lin_panel",
         with_args(pan, robust_cov = "vcovHC", robust_cluster = "group"))
add_case("pan_hc_time", "lp_lin_panel",
         with_args(pan, robust_cov = "vcovHC", robust_cluster = "time"))
add_case("pan_vcxt", "lp_lin_panel", with_args(pan, robust_cov = "Vcxt"))
add_case("pan_twoways", "lp_lin_panel",
         with_args(pan, panel_effect = "twoways"))
add_case("pan_twoways_scc", "lp_lin_panel",
         with_args(pan, panel_effect = "twoways", robust_cov = "vcovSCC"))
add_case("pan_twoways_vcxt", "lp_lin_panel",
         with_args(pan, panel_effect = "twoways", robust_cov = "Vcxt"))
add_case("pan_old_defaults", "lp_lin_panel",
         with_args(pan, cumul_mult = TRUE, diff_shock = TRUE,
                   robust_cov = "vcovSCC"))
add_case("pan_cumul", "lp_lin_panel",
         with_args(pan, cumul_mult = TRUE, robust_cov = "vcovSCC"))
add_case("pan_iv", "lp_lin_panel",
         with_args(pan, iv_reg = TRUE, instrum = "z"))
add_case("pan_iv_scc", "lp_lin_panel",
         with_args(pan, iv_reg = TRUE, instrum = "z", robust_cov = "vcovSCC"))
add_case("pan_controls", "lp_lin_panel",
         with_args(pan, l_exog_data = c("y", "x"), lags_exog_data = 2,
                   robust_cov = "vcovSCC"))
add_case("pan_controls_contemp", "lp_lin_panel",
         with_args(pan, c_exog_data = "w", l_exog_data = c("y", "x", "w"),
                   lags_exog_data = 2, robust_cov = "vcovSCC"))
add_case("pan_fd_controls", "lp_lin_panel",
         with_args(pan, c_fd_exog_data = "w", l_fd_exog_data = "w",
                   lags_fd_exog_data = 2, robust_cov = "vcovSCC"))
add_case("pan_aggregate_shock", "lp_lin_panel",
         with_args(pan, shock = "a", robust_cov = "vcovSCC"))


## lp_nl_panel() ---------------------------------------------------------------

sim_panel_dummy   <- sim_panel
sim_panel_dummy$d <- as.numeric(sim_panel$w > 0)

nlpan <- with_args(pan, switching = "w", use_logistic = TRUE, use_hp = FALSE,
                   lag_switching = TRUE, gamma = 3)

add_case("nlpan_plain", "lp_nl_panel", nlpan)
add_case("nlpan_scc", "lp_nl_panel", with_args(nlpan, robust_cov = "vcovSCC"))
add_case("nlpan_nw", "lp_nl_panel", with_args(nlpan, robust_cov = "vcovNW"))
add_case("nlpan_dc", "lp_nl_panel", with_args(nlpan, robust_cov = "vcovDC"))
add_case("nlpan_bk", "lp_nl_panel", with_args(nlpan, robust_cov = "vcovBK"))
add_case("nlpan_hc_group", "lp_nl_panel",
         with_args(nlpan, robust_cov = "vcovHC", robust_cluster = "group"))
add_case("nlpan_hc_time", "lp_nl_panel",
         with_args(nlpan, robust_cov = "vcovHC", robust_cluster = "time"))
add_case("nlpan_vcxt", "lp_nl_panel", with_args(nlpan, robust_cov = "Vcxt"))
add_case("nlpan_twoways", "lp_nl_panel",
         with_args(nlpan, panel_effect = "twoways", robust_cov = "vcovSCC"))
add_case("nlpan_unlagged", "lp_nl_panel",
         with_args(nlpan, lag_switching = FALSE))
add_case("nlpan_hp", "lp_nl_panel",
         with_args(nlpan, use_hp = TRUE, lambda = 6.25))
add_case("nlpan_dummy", "lp_nl_panel",
         with_args(nlpan, data_set = sim_panel_dummy, switching = "d",
                   use_logistic = FALSE, gamma = NULL))
add_case("nlpan_old_defaults", "lp_nl_panel",
         with_args(nlpan, cumul_mult = TRUE, diff_shock = TRUE,
                   robust_cov = "vcovSCC"))
add_case("nlpan_controls", "lp_nl_panel",
         with_args(nlpan, l_exog_data = c("y", "x"), lags_exog_data = 2,
                   robust_cov = "vcovSCC"))


# Estimation ------------------------------------------------------------------

panel_funs <- c("lp_lin_panel", "lp_nl_panel")

# Keep what lp() has to reproduce, not the full objects with data and models.
keep_result <- function(res) {
  out <- res[grepl("^irf_", names(res))]
  for (nm in c("fz", "diagnostic_list")) {
    if (!is.null(res[[nm]])) out[[nm]] <- res[[nm]]
  }
  if (!is.null(res$specs$chosen_lags)) out$chosen_lags <- res$specs$chosen_lags
  if (!is.null(res$reg_outputs)) {
    out$nobs <- vapply(res$reg_outputs, function(m) length(m$residuals), 1)
  }
  out
}

run_case <- function(id, case) {
  args <- case$args
  if (!case$fun %in% panel_funs) args$num_cores <- 1
  res <- tryCatch(
    suppressMessages(do.call(getExportedValue("lpirfs", case$fun), args)),
    error = function(e) stop("Case '", id, "': ", conditionMessage(e),
                             call. = FALSE)
  )
  list(res = res, out = c(case, list(result = keep_result(res))))
}

fitted <- list()
golden <- list()
for (id in names(cases)) {
  message("Estimating ", id)
  run <- run_case(id, cases[[id]])
  fitted[[id]] <- run$res
  golden[[id]] <- run$out
}


# Bands from the variance of the linear combination ---------------------------

# For lp_lin() and lp_nl() with Cholesky identification, the response of
# variable k to shock s at horizon h is b' d_s, where b holds the
# coefficients on the first lag (per state for lp_nl()) and d_s is column s
# of the shock matrix. Its variance is d_s' V d_s (Jorda 2005).
lc_bands <- function(res, case) {
  sp   <- res$specs
  args <- case$args
  K    <- sp$endog
  H    <- sp$hor
  cz   <- sp$confint
  d    <- lpirfs:::get_mat_chol(sp$y_lin, sp$x_lin, args$endog_data, sp)

  if (case$fun == "lp_lin") {
    y <- sp$y_lin
    x <- sp$x_lin
    blocks <- list(lin = 2:(K + 1))
  } else {
    y <- sp$y_nl
    x <- sp$x_nl
    s2 <- 2 + K * sp$lags_endog_nl
    blocks <- list(s1 = 2:(K + 1), s2 = s2:(s2 + K - 1))
  }

  hw_sum <- hw_lc <- lapply(blocks, function(b) array(NA_real_, c(K, H, K)))
  for (h in seq_len(H)) {
    yy <- y[h:nrow(y), , drop = FALSE]
    xx <- x[seq_len(nrow(x) - h + 1), , drop = FALSE]
    lag_nw <- if (is.null(args$nw_lag)) h else args$nw_lag
    for (k in seq_len(K)) {
      V <- lpirfs:::newey_west(yy[, k], xx, lag_nw)[[2]]
      for (b in names(blocks)) {
        Vb <- V[blocks[[b]], blocks[[b]]]
        se <- sqrt(diag(Vb))
        for (s in seq_len(K)) {
          hw_sum[[b]][k, h, s] <- cz * sum(se * d[, s])
          hw_lc[[b]][k, h, s]  <- cz * sqrt(drop(t(d[, s]) %*% Vb %*% d[, s]))
        }
      }
    }
  }

  out <- list()
  for (b in names(blocks)) {
    nm   <- if (b == "lin") "irf_lin" else paste0("irf_", b)
    mean <- res[[paste0(nm, "_mean")]]
    up   <- res[[paste0(nm, "_up")]]

    # The half-widths sum(se * d) must reproduce the bands of 0.2.5; this
    # confirms that d, V and the coefficient positions are read correctly.
    dev <- max(abs(up[, -1, , drop = FALSE] - mean[, -1, , drop = FALSE] -
                     hw_sum[[b]]))
    if (dev > 1e-10) {
      stop("Bands of 0.2.5 not reproduced for block ", b, " (max. dev. ",
           signif(dev, 3), ")", call. = FALSE)
    }

    low_lc <- up_lc <- mean
    low_lc[, -1, ] <- mean[, -1, , drop = FALSE] - hw_lc[[b]]
    up_lc[, -1, ]  <- mean[, -1, , drop = FALSE] + hw_lc[[b]]
    out[[paste0(nm, "_mean")]] <- mean
    out[[paste0(nm, "_low")]]  <- low_lc
    out[[paste0(nm, "_up")]]   <- up_lc
  }
  out$shock_matrix <- d
  out
}

# Fixed lag lengths and plain Newey-West covariance, as in lp().
lc_ids <- names(cases)[vapply(names(cases), function(id) {
  case <- cases[[id]]
  a    <- case$args
  case$fun %in% c("lp_lin", "lp_nl") &&
    !isTRUE(is.nan(a$lags_endog_lin)) &&
    !isFALSE(a$use_nw) && !isTRUE(a$nw_prewhite) && !isTRUE(a$adjust_se)
}, logical(1))]

bands_corrected <- list()
for (id in lc_ids) {
  message("Bands from d' V d for ", id)
  bands_corrected[[id]] <- c(list(fun = cases[[id]]$fun),
                             lc_bands(fitted[[id]], cases[[id]]))
}


# Save ------------------------------------------------------------------------

meta <- list(lpirfs = as.character(packageVersion("lpirfs")),
             R = R.version$version.string,
             script = "data-raw/make_golden.R")

dir.create("tests/testthat/fixtures", showWarnings = FALSE, recursive = TRUE)
saveRDS(list(meta = meta, cases = golden),
        "tests/testthat/fixtures/golden_0.2.5.rds", compress = "xz")
saveRDS(list(meta = meta, cases = bands_corrected),
        "tests/testthat/fixtures/golden_bands_corrected.rds", compress = "xz")

message(length(golden), " cases and ", length(bands_corrected),
        " sets of corrected bands written.")

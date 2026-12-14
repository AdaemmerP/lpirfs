# Reference values for the trilemma local projections of Jorda, Schularick
# and Taylor (2020): Table 4, responses of real GDP per capita and the CPI to
# a 1 percentage point rise in the short rate for countries with a pegged
# exchange rate, LP-OLS and LP-IV, full sample and after WW2.
#
# Data: release R6 of the JST Macrohistory Database (macrohistory.net,
# CC BY-NC-SA 4.0) and the authors' trilemma instrument (JSTtrilemmaIV.csv,
# sites.google.com/view/amtaylor). Neither is stored with lpirfs; the script
# downloads them and saves results only. The authors publish no code; the
# specification follows the text of the paper (Sections 2-4 and the notes of
# Tables 2 and 4), see tests/testthat/jst_trilemma_data.R.
#
# The computation that lpirfs did not write is fixest::feols() on the same
# rows: two-stage least squares with country fixed effects and standard
# errors clustered by country, one regression per horizon.
#
# Run from the package root:
#
#   Rscript data-raw/make_jst_reference.R
#
# Writes tests/testthat/fixtures/jst_trilemma_reference.rds, a list with
#   paper   Table 4 of the paper: estimates and standard errors
#   fixest  feols() on R6: estimates, standard errors, observations
#   lpirfs  lp() on R6: tidy() at the levels 0.68 and 0.90, observations
# each with the columns sample ("full", "postwar"), outcome ("gdp", "cpi"),
# method ("ols", "iv") and h.

library(fixest)
pkgload::load_all(".", quiet = TRUE)
source("tests/testthat/helper-jst.R")

dir <- tempfile("jst")
dir.create(dir)
paths <- jst_download(dir)
if (length(paths) == 1) stop(paths)
r6_file <- paths[["r6"]]
iv_file <- paths[["iv"]]
source("tests/testthat/jst_trilemma_data.R")

samples <- list(
  full = jst,
  postwar = dplyr::mutate(jst, d_stir_peg = dplyr::if_else(year >= 1948, d_stir_peg, NA))
)
outcomes <- c(gdp = "d_lgdp", cpi = "d_lcpi")
levels_of <- c(gdp = "lgdp", cpi = "lcpi")

fit_lp <- function(data, outcome, method) {
  lp(
    data,
    outcome = dplyr::all_of(outcome),
    shock = d_stir_peg,
    lags = 0,
    contemporaneous = dplyr::all_of(jst_controls(outcome)),
    horizons = 4,
    identify = if (method == "iv") iv(z),
    panel = lpirfs::panel(iso, year, fe = "individual"),
    transform = "cumulative",
    vcov = "cluster",
    level = c(0.68, 0.90),
    options = lp_options(sample = "fixed")
  )
}

# feols() on the rows of lp(): the long difference y[t + h] - y[t - 1] of
# the level, on dates with the shock and all horizons available
fit_fixest <- function(data, outcome, level, method) {
  controls <- jst_controls(outcome)
  d <- data |>
    dplyr::arrange(iso, year) |>
    dplyr::group_by(iso) |>
    dplyr::mutate(dplyr::across(
      dplyr::all_of(level),
      list(h0 = ~ .x - dplyr::lag(.x),
           h1 = ~ dplyr::lead(.x, 1) - dplyr::lag(.x),
           h2 = ~ dplyr::lead(.x, 2) - dplyr::lag(.x),
           h3 = ~ dplyr::lead(.x, 3) - dplyr::lag(.x),
           h4 = ~ dplyr::lead(.x, 4) - dplyr::lag(.x)),
      .names = "y{.fn}"
    )) |>
    dplyr::ungroup()
  need <- c(paste0("yh", 0:4), "d_stir_peg", "z", controls)
  d <- d[stats::complete.cases(d[need]), ]
  rhs <- paste(controls, collapse = " + ")
  do.call(rbind, lapply(0:4, function(h) {
    f <- if (method == "iv") {
      stats::as.formula(paste0("yh", h, " ~ ", rhs, " | iso | d_stir_peg ~ z"))
    } else {
      stats::as.formula(paste0("yh", h, " ~ d_stir_peg + ", rhs, " | iso"))
    }
    m <- feols(f, d, cluster = ~iso, notes = FALSE, warn = FALSE)
    name <- if (method == "iv") "fit_d_stir_peg" else "d_stir_peg"
    data.frame(h = h, estimate = unname(coef(m)[name]),
               std.error = unname(se(m)[name]), n = nobs(m))
  }))
}

grid <- expand.grid(sample = names(samples), outcome = names(outcomes),
                    method = c("ols", "iv"), stringsAsFactors = FALSE)
lpirfs <- fixest_ref <- vector("list", nrow(grid))
for (i in seq_len(nrow(grid))) {
  g <- grid[i, ]
  data <- samples[[g$sample]]
  fit <- fit_lp(data, outcomes[[g$outcome]], g$method)
  td <- rbind(tidy(fit, conf.level = 0.68), tidy(fit, conf.level = 0.90))
  td <- td[, c("h", "estimate", "std.error", "conf.low", "conf.high",
               "conf.level")]
  lpirfs[[i]] <- cbind(g, td, n = unname(nobs(fit))[td$h + 1], row.names = NULL)
  fixest_ref[[i]] <- cbind(g, fit_fixest(data, outcomes[[g$outcome]],
                                         levels_of[[g$outcome]], g$method),
                           row.names = NULL)
}

# Table 4 of the paper, p. 31
paper <- expand.grid(h = 0:4, method = c("ols", "iv"), outcome = c("gdp", "cpi"),
                     sample = c("full", "postwar"), stringsAsFactors = FALSE)
paper <- paper[, c("sample", "outcome", "method", "h")]
paper$estimate <- c(
  # full sample: output OLS, IV; prices OLS, IV
  0.09, -0.19, -0.28, -0.29, -0.20,   -0.08, -0.63, -1.70, -1.85, -2.57,
  0.09, 0.18, 0.09, -0.12, -0.26,     -0.03, -0.47, -1.23, -2.27, -3.18,
  # after WW2
  0.05, -0.15, -0.21, -0.20, -0.10,   -0.06, -0.75, -1.44, -1.38, -1.73,
  0.08, 0.13, 0.00, -0.24, -0.45,     0.17, 0.07, -0.42, -1.03, -1.50
)
paper$std.error <- c(
  0.03, 0.10, 0.17, 0.20, 0.25,       0.09, 0.17, 0.33, 0.41, 0.62,
  0.07, 0.14, 0.25, 0.37, 0.51,       0.20, 0.38, 0.53, 0.79, 1.02,
  0.02, 0.10, 0.15, 0.17, 0.21,       0.07, 0.23, 0.32, 0.35, 0.46,
  0.06, 0.12, 0.21, 0.30, 0.42,       0.13, 0.21, 0.25, 0.32, 0.41
)
paper$n <- ifelse(paper$sample == "full", 639L, 497L)

saveRDS(
  list(paper = paper,
       fixest = do.call(rbind, fixest_ref),
       lpirfs = do.call(rbind, lpirfs)),
  "tests/testthat/fixtures/jst_trilemma_reference.rds"
)

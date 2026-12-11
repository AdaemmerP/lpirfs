# resolve_spec() with the defaults of lp(); errors name lp() as the caller.
make_spec <- function(data, outcome, shock = NULL, lags = 2L, controls = NULL,
                      contemporaneous = NULL, horizons = 4L, identify = NULL,
                      state = NULL, panel = NULL, transform = "level",
                      shock_size = "unit", vcov = NULL, level = 0.9,
                      options = lp_options(), bands = "pointwise",
                      estimator = "ols") {
  resolve_spec(data, rlang::enquo(outcome), rlang::enquo(shock), lags,
               rlang::enquo(controls), rlang::enquo(contemporaneous),
               horizons, identify, state, panel, transform, shock_size, vcov,
               level, options, bands = bands, estimator = estimator,
               call = quote(lp()))
}

ts_data <- function(n = 60, seed = 1) {
  set.seed(seed)
  data.frame(y1 = cumsum(rnorm(n)) / 5, y2 = rnorm(n), y3 = rnorm(n),
             s = rnorm(n), z = rnorm(n), w = rnorm(n),
             f = runif(n), txt = letters[(seq_len(n) - 1) %% 26 + 1])
}

# Balanced panel of n_units units and n_time periods, rows shuffled.
panel_data <- function(n_units = 4, n_time = 15, seed = 1) {
  set.seed(seed)
  d <- expand.grid(time = 2001:(2000 + n_time), id = letters[seq_len(n_units)],
                   stringsAsFactors = FALSE)
  d$y <- rnorm(nrow(d))
  d$s <- rnorm(nrow(d))
  d$agg <- rnorm(n_time)[d$time - 2000]
  d$f <- runif(nrow(d))
  d[sample(nrow(d)), c("id", "time", "y", "s", "agg", "f")]
}

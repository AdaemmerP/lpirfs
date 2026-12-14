# DGP (A) of Barnichon and Brownlees (2019, Section III, pp. 526-527): a
# trivariate MA(20) in GDP growth, inflation and the federal funds rate with
# unit-variance Gaussian shocks, ordered recursively. Its responses are the
# local projections on `us_macro` (recursive, 4 lags, one-standard-deviation
# shocks); the response of GDP growth to the rate shock is replaced by its
# fit on the sine/cosine basis of their footnote 13, so that it is smooth.
# The response at horizon h multiplies the shock of t - h. `true` is the
# response of GDP growth to a unit change in the rate, beta_13(h) /
# beta_33(0).
smooth_dgp <- function(H = 20) {
  fit <- lp(
    us_macro,
    outcome = c(yg, pi, ir),
    lags = 4,
    horizons = H,
    identify = recursive(),
    shock_size = "sd"
  )
  td <- tidy(fit, conf.level = 0.9)
  vars <- c("yg", "pi", "ir")
  beta <- array(0, c(3, 3, H + 1))   # variable x shock x horizon
  beta[cbind(match(td$outcome, vars), match(td$shock, vars), td$h + 1)] <-
    td$estimate

  h <- seq_len(H)
  basis <- cbind(sin(2 * pi * h / H), cos(2 * pi * h / H),
                 sin(2 * pi * 2 * h / H), cos(2 * pi * 2 * h / H))
  beta[1, 3, h + 1] <- stats::fitted(stats::lm(beta[1, 3, h + 1] ~ basis - 1))

  sim <- function(n) {
    e <- matrix(stats::rnorm((n + H) * 3), n + H, 3)
    y <- matrix(0, n, 3)
    for (j in 0:H) {
      y <- y + e[(H + 1 - j):(n + H - j), , drop = FALSE] %*% t(beta[, , j + 1])
    }
    stats::setNames(as.data.frame(y), vars)
  }
  list(true = beta[1, 3, ] / beta[3, 3, 1], sim = sim)
}

# Simulated panel data set `sim_panel` with a known impulse response.
#
# Run from the package root:
#   Rscript data-raw/make_sim_panel.R
#
# Model for unit i = 1, ..., 20 and year t = 1961, ..., 2020:
#
#   y_it = alpha_i + delta_t + rho * y_i,t-1 + beta * x_it + gamma * w_it
#          + theta * a_t + e_it
#   x_it = u_it                    shock, i.i.d. N(0, 1)
#   z_it = pi * x_it + eta_it      instrument for x
#   w_it = phi * w_i,t-1 + v_it    control variable
#   a_t                            aggregate shock, i.i.d. N(0, 1)
#
# with rho = 0.5, beta = 1, gamma = 0.5, theta = 0.5, pi = 0.8, phi = 0.5.
# Because x is i.i.d. and independent of all other terms, the response of
# y_i,t+h to a unit change in x_it is beta * rho^h, with or without fixed
# effects and controls. The response to a_t is theta * rho^h; with time fixed
# effects, a_t is absorbed by delta_t.

n_units <- 20
years   <- 1961:2020
burn_in <- 50

rho   <- 0.5
beta  <- 1
gamma <- 0.5
theta <- 0.5
pi_z  <- 0.8
phi   <- 0.5

# Fix the generators so that the data do not depend on the defaults of the
# R version that runs the script.
set.seed(20261209, kind = "Mersenne-Twister", normal.kind = "Inversion",
         sample.kind = "Rejection")

n_t   <- length(years) + burn_in
alpha <- stats::rnorm(n_units)
delta <- stats::rnorm(n_t, sd = 0.5)
a     <- stats::rnorm(n_t)

sim_unit <- function(i) {
  x   <- stats::rnorm(n_t)
  z   <- pi_z * x + stats::rnorm(n_t)
  v   <- stats::rnorm(n_t)
  e   <- stats::rnorm(n_t)
  w   <- y <- numeric(n_t)
  for (t in seq_len(n_t)) {
    w_lag <- if (t == 1) 0 else w[t - 1]
    y_lag <- if (t == 1) 0 else y[t - 1]
    w[t]  <- phi * w_lag + v[t]
    y[t]  <- alpha[i] + delta[t] + rho * y_lag + beta * x[t] + gamma * w[t] +
             theta * a[t] + e[t]
  }
  keep <- (burn_in + 1):n_t
  data.frame(id = i, year = years, y = y[keep], x = x[keep], z = z[keep],
             w = w[keep], a = a[keep])
}

sim_panel <- do.call(rbind, lapply(seq_len(n_units), sim_unit))
sim_panel$id   <- as.integer(sim_panel$id)
sim_panel$year <- as.integer(sim_panel$year)
rownames(sim_panel) <- NULL

save(sim_panel, file = "data/sim_panel.rda", compress = "xz")

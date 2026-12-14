# Simulated panel data set `sim_did` for difference-in-differences with
# local projections, with known effects.
#
# Run from the package root:
#   Rscript data-raw/make_sim_did.R
#
# Units i = 1, ..., 40 and periods t = 1, ..., 30. Untreated outcomes have
# unit and time effects and AR(1) errors:
#
#   y_it(0) = alpha_i + delta_t + e_it,  e_it = rho e_i,t-1 + eps_it
#
# with rho = 0.6 and eps_it ~ N(0, 1).
#
# Absorbing, staggered treatment `treat`, after the design of Dube, Girardi,
# Jorda and Taylor (2025, Section 5.1): units adopt in period 8, 12, 16 or
# 20, or never (eight units each). The effect grows over four periods and then
# stays constant, and it is larger for earlier adopters:
#
#   effect_it = -s_g * min(t - g + 1, 4) / 4  for t >= g,  0 before,
#   s_g = 1 + (20 - g) / 12
#
# so s_g is 2, 5/3, 4/3 and 1 for g = 8, 12, 16, 20. The outcome is
# y = y(0) + effect.
#
# Treatment `policy` switches on and off: a two-state Markov chain that
# starts off and switches with probability 0.1 per period. Its effect on
# `z` builds up over three periods and is then stable:
#
#   z_it = alpha_i + delta_t + u_it + (policy_it + policy_i,t-1 +
#          policy_i,t-2) / 3
#
# with AR(1) errors u like e, and policy_i,t-j = 0 before period 1. A switch
# on (off) raises (lowers) z by 1/3 in its period and by 1 after two
# periods, so the effects are stable after two periods
# (diff_in_diff(stable_after = 2)), and the effect of entering treatment at
# horizon h is min(h + 1, 3) / 3 for units that stay treated.

n_units <- 40
n_time  <- 30
burn_in <- 30
rho     <- 0.6
cohorts <- c(8, 12, 16, 20, Inf)

# Fix the generators so that the data do not depend on the defaults of the
# R version that runs the script.
set.seed(20261214, kind = "Mersenne-Twister", normal.kind = "Inversion",
         sample.kind = "Rejection")

alpha <- stats::rnorm(n_units)
delta <- cumsum(stats::rnorm(n_time, sd = 0.3))
first <- rep(cohorts, each = n_units / length(cohorts))
first <- first[sample(n_units)]

ar1 <- function() {
  e <- numeric(n_time + burn_in)
  eps <- stats::rnorm(n_time + burn_in)
  for (t in seq_along(e)) e[t] <- (if (t == 1) 0 else rho * e[t - 1]) + eps[t]
  e[burn_in + seq_len(n_time)]
}

sim_unit <- function(i) {
  t <- seq_len(n_time)
  g <- first[i]
  treat <- as.integer(t >= g)
  size <- if (is.finite(g)) 1 + (20 - g) / 12 else 0
  effect <- ifelse(t >= g, -size * pmin(t - g + 1, 4) / 4, 0)
  y <- alpha[i] + delta + ar1() + effect

  policy <- integer(n_time)
  state <- 0L
  for (s in t) {
    if (stats::runif(1) < 0.1) state <- 1L - state
    policy[s] <- state
  }
  lagged <- function(k) c(rep(0L, k), policy[seq_len(n_time - k)])
  z <- alpha[i] + delta + ar1() + (policy + lagged(1) + lagged(2)) / 3

  data.frame(unit = i, time = t, treat = treat, y = y, effect = effect,
             policy = policy, z = z)
}

sim_did <- do.call(rbind, lapply(seq_len(n_units), sim_unit))
sim_did$unit <- as.integer(sim_did$unit)
sim_did$time <- as.integer(sim_did$time)
rownames(sim_did) <- NULL

save(sim_did, file = "data/sim_did.rda", compress = "xz")

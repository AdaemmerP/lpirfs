# Coverage of LP-DiD bands with few treated clusters: clustered standard
# errors with normal critical values against the wild cluster bootstrap
# (inference = "bootstrap").
#
# Design, in the spirit of the difference-in-differences experiments of
# MacKinnon and Webb (2017, Journal of Applied Econometrics 32(2), 233-254,
# Sections 6 and 7): 50 units, 30 periods, absorbing treatment of G1 units
# with adoption dates drawn from periods 10 to 20, G1 in {2, 4, 8, 16};
#   y_it = a_i + g_t + 1(treated by t) + e_it,
#   e_it = 0.5 e_i,t-1 + s_i v_it,  s_i ~ U(0.5, 1.5),  a_i, g_t, v_it ~ N(0, 1).
# The effect is 1 at every horizon after the treatment and 0 before. lp()
# with diff_in_diff(pre = 2), horizons 0 to 4, fe = "time", clustered by
# unit; bands at 90%; B = 399 Rademacher replications, as Cameron, Gelbach
# and Miller (2008) use in their Monte Carlo. 1000 replications per design.
#
# MacKinnon and Webb (2017) find that clustered t-tests over-reject
# severely with very few treated clusters and that the wild cluster
# bootstrap with the null imposed under-rejects then; both work with many
# treated clusters.
#
# Run from the package root (about 20 minutes):
#
#   Rscript data-raw/sim_wild_did.R
#
# Writes tests/testthat/fixtures/wild_did_sim.rds.

devtools::load_all(quiet = TRUE)

did_dgp <- function(G1, N = 50, T = 30) {
  unit <- rep(seq_len(N), each = T)
  time <- rep(seq_len(T), N)
  start <- rep(Inf, N)
  start[sample.int(N, G1)] <- sample(10:20, G1, replace = TRUE)
  s <- stats::runif(N, 0.5, 1.5)
  e <- numeric(N * T)
  for (i in seq_len(N)) {
    v <- stats::rnorm(T) * s[i]
    e[(i - 1) * T + 1] <- v[1] / sqrt(1 - 0.25)
    for (t in 2:T) e[(i - 1) * T + t] <- 0.5 * e[(i - 1) * T + t - 1] + v[t]
  }
  treat <- as.integer(time >= start[unit])
  y <- stats::rnorm(N)[unit] + stats::rnorm(T)[time] + treat + e
  data.frame(unit = unit, time = time, treat = treat, y = y)
}

did_rep <- function(G1, B = 399) {
  d <- did_dgp(G1)
  args <- list(
    d,
    outcome = quote(y),
    shock = quote(treat),
    horizons = 4,
    identify = diff_in_diff(pre = 2),
    panel = panel(unit, time, fe = "time"),
    level = 0.9
  )
  an <- suppressMessages(do.call(lp, args))
  boot <- suppressMessages(do.call(lp, c(args, list(
    inference = "bootstrap",
    options = lp_options(boot_reps = B)
  ))))
  ta <- tidy(an)
  tb <- tidy(boot)
  keep <- ta$h != -1
  truth <- ifelse(ta$h[keep] >= 0, 1, 0)
  cbind(
    h = ta$h[keep],
    analytic = ta$conf.low[keep] <= truth & truth <= ta$conf.high[keep],
    bootstrap = tb$conf.low[keep] <= truth & truth <= tb$conf.high[keep],
    unbounded = is.infinite(tb$conf.low[keep]) | is.infinite(tb$conf.high[keep]),
    treated = glance(boot)$clusters.treated
  )
}

R <- 1000
designs <- c(2, 4, 8, 16)
set.seed(20171)
runs <- lapply(designs, function(G1) {
  r <- lapply(seq_len(R), function(i) did_rep(G1))
  r <- do.call(rbind, lapply(seq_along(r), function(i) cbind(rep = i, r[[i]])))
  message("G1 = ", G1, ": analytic ", round(mean(r[r[, "h"] >= 0, "analytic"]), 3),
          ", bootstrap ", round(mean(r[r[, "h"] >= 0, "bootstrap"]), 3))
  r
})
names(runs) <- designs

coverage <- do.call(rbind, lapply(designs, function(G1) {
  r <- runs[[as.character(G1)]]
  do.call(rbind, lapply(sort(unique(r[, "h"])), function(h) {
    x <- r[r[, "h"] == h, , drop = FALSE]
    data.frame(G1 = G1, h = h, analytic = mean(x[, "analytic"]),
               bootstrap = mean(x[, "bootstrap"]),
               unbounded = mean(x[, "unbounded"]))
  }))
}))
saveRDS(list(coverage = coverage, R = R, B = 399, level = 0.9, seed = 20171),
        "tests/testthat/fixtures/wild_did_sim.rds")

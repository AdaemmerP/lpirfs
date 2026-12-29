# The wild cluster bootstrap of lp(inference = "bootstrap") in panels
# against a transcription of the algorithm of Cameron, Gelbach and Miller
# (2008) with lm() and sandwich::vcovCL() (data-raw/make_wild_reference.R)
# and against fwildclusterboot (data-raw/make_wild_fwcb.R).

wild_fixture <- function(file) readRDS(test_path("fixtures", file))

# lp() for a case of the fixtures; `units` restricts sim_did.
wild_case_fit <- function(name, B, weights = "rademacher", H = 2,
                          units = NULL, threads = 1) {
  opts <- lp_options(boot_reps = B, boot_weights = weights, threads = threads)
  did_data <- if (is.null(units)) sim_did else sim_did[sim_did$unit %in% units, ]
  suppressMessages(switch(name,
    did_time = ,
    did_enumerated = lp(
      did_data,
      outcome = y,
      shock = treat,
      horizons = H,
      identify = diff_in_diff(pre = 2),
      panel = panel(unit, time, fe = "time"),
      inference = "bootstrap",
      options = opts
    ),
    did_twoways_webb = lp(
      did_data,
      outcome = y,
      shock = treat,
      horizons = H,
      identify = diff_in_diff(pre = 2),
      panel = panel(unit, time, fe = "twoways"),
      inference = "bootstrap",
      options = opts
    ),
    panel_individual = lp(
      sim_panel,
      outcome = y,
      shock = x,
      lags = 1,
      horizons = H,
      panel = panel(id, year, fe = "individual"),
      inference = "bootstrap",
      options = opts
    ),
    panel_twoways_grouped = lp(
      transform(sim_panel, group = (id - 1) %/% 2),
      outcome = y,
      shock = x,
      lags = 1,
      horizons = H,
      panel = panel(id, year, fe = "twoways"),
      inference = "bootstrap",
      options = lp_options(boot_reps = B, boot_weights = weights,
                           threads = threads, cluster = group)
    ),
    panel_individual_crossed = lp(
      transform(sim_panel, years = year %% 5),
      outcome = y,
      shock = x,
      lags = 1,
      horizons = H,
      panel = panel(id, year, fe = "individual"),
      inference = "bootstrap",
      options = lp_options(boot_reps = B, boot_weights = weights,
                           threads = threads, cluster = years)
    ),
    panel_time = lp(
      sim_panel,
      outcome = y,
      shock = x,
      lags = 1,
      horizons = H,
      panel = panel(id, year, fe = "time"),
      inference = "bootstrap",
      options = opts
    )
  ))
}

wild_pieces <- function(fit, h) {
  fit@bootstrap$pieces[[wild_key(fit@spec@outcome, h)]]
}

test_that("the replications match the transcription of the algorithm", {
  ref <- wild_fixture("wild_transcription.rds")
  for (case in ref) {
    H <- max(vapply(case$horizons, `[[`, integer(1), "h"))
    set.seed(case$seed)
    fit <- wild_case_fit(case$name, if (case$name == "did_enumerated") 999 else case$B,
                         case$type, H, case$units)
    expect_equal(fit@bootstrap$reps, case$B)
    expect_equal(fit@bootstrap$clusters, case$G)
    expect_equal(fit@bootstrap$enumerated, case$name == "did_enumerated")
    for (r in case$horizons) {
      pc <- wild_pieces(fit, r$h)
      P <- pc$P
      num <- vapply(r$beta0, function(b) P[, 1] - b * P[, 2], numeric(nrow(P)))
      ratio <- vapply(r$beta0, function(b) {
        sqrt(P[, 3] - 2 * b * P[, 4] + b^2 * P[, 5])
      }, numeric(nrow(P))) / pc$se
      info <- paste(case$name, "h =", r$h)
      expect_equal(pc$est, r$est, tolerance = 1e-8, info = info)
      expect_equal(num / r$se, r$num / r$se, tolerance = 1e-8, info = info)
      expect_equal(ratio, r$se_ratio, tolerance = 1e-8, info = info)
      expect_identical(wild_pvalue_cpp(P, pc$est, pc$se, r$beta0), r$p,
                       info = info)
      ci <- t(vapply(r$levels, function(l) {
        wild_confint_cpp(P, pc$est, pc$se, 1 - l)[1:2]
      }, numeric(2)))
      expect_equal(ci / r$se, r$ci / r$se, tolerance = 1e-8, info = info)
    }
  }
})

test_that("p-values and bands match fwildclusterboot", {
  ref <- wild_fixture("wild_fwcb.rds")
  # All 256 sign vectors in both: exact
  case <- ref$did_enumerated
  fit <- wild_case_fit("did_enumerated", 999, units = case$units)
  for (r in case$horizons) {
    pc <- wild_pieces(fit, r$h)
    expect_identical(wild_pvalue_cpp(pc$P, pc$est, pc$se, 0), unname(r$p0))
    ci <- t(vapply(r$levels, function(l) {
      wild_confint_cpp(pc$P, pc$est, pc$se, 1 - l)[1:2]
    }, numeric(2)))
    # fwildclusterboot finds no interval at 90% for h = 2; the
    # transcription confirms that band
    found <- !is.na(r$ci)
    expect_equal(ci[found] / pc$se, r$ci[found] / pc$se, tolerance = 1e-8)
  }
  # 9999 random draws in each: equal up to simulation error, about 0.002 in
  # the p-values and 0.03 standard errors in the ends of the bands
  for (name in c("did_time", "panel_individual")) {
    case <- ref[[name]]
    H <- max(vapply(case$horizons, `[[`, integer(1), "h"))
    set.seed(1)
    fit <- wild_case_fit(name, case$B, case$type, H)
    for (r in case$horizons) {
      pc <- wild_pieces(fit, r$h)
      expect_lt(abs(wild_pvalue_cpp(pc$P, pc$est, pc$se, 0) - r$p0), 0.01)
      ci <- t(vapply(r$levels, function(l) {
        wild_confint_cpp(pc$P, pc$est, pc$se, 1 - l)[1:2]
      }, numeric(2)))
      expect_lt(max(abs(ci - r$ci)) / pc$se, 0.1)
    }
  }
})

test_that("results do not depend on the number of threads", {
  set.seed(7)
  one <- wild_case_fit("did_time", 199)
  set.seed(7)
  two <- wild_case_fit("did_time", 199, threads = 2)
  expect_identical(one@bootstrap$pieces, two@bootstrap$pieces)
  expect_identical(tidy(one), tidy(two))
})

test_that("set.seed() reproduces the bootstrap", {
  set.seed(8)
  a <- wild_case_fit("panel_time", 99)
  set.seed(8)
  b <- wild_case_fit("panel_time", 99)
  set.seed(9)
  c <- wild_case_fit("panel_time", 99)
  expect_identical(tidy(a), tidy(b))
  expect_false(identical(tidy(a)$conf.low, tidy(c)$conf.low))
})

test_that("weights are drawn as documented", {
  set.seed(1)
  d <- wild_draws(5, 40, "webb")
  set.seed(1)
  expect_identical(d$W, matrix(as.raw(sample.int(6, 200, TRUE) - 1L), 5, 40))
  expect_false(d$enumerated)
  e <- wild_draws(3, 9, "rademacher")
  expect_true(e$enumerated)
  expect_equal(e$reps, 8)
  expect_equal(ncol(unique(t(e$W))), 3)
  expect_equal(nrow(unique(t(e$W))), 8)
})

test_that("the bootstrap leaves estimates, standard errors and vcov() unchanged", {
  set.seed(2)
  boot <- wild_case_fit("did_time", 99)
  an <- lp(
    sim_did,
    outcome = y,
    shock = treat,
    horizons = 2,
    identify = diff_in_diff(pre = 2),
    panel = panel(unit, time, fe = "time")
  )
  expect_identical(boot$irf$estimate, an$irf$estimate)
  expect_identical(boot$irf$std.error, an$irf$std.error)
  expect_identical(vcov(boot), vcov(an))
  expect_false(isTRUE(all.equal(tidy(boot)$conf.low, tidy(an)$conf.low)))
  # The response set to zero keeps its band at zero
  zero <- tidy(boot)[tidy(boot)$h == -1, ]
  expect_true(all(zero$conf.low == 0 & zero$conf.high == 0))
})

test_that("bands of shock_size = \"sd\" scale with the shock", {
  fits <- lapply(c("unit", "sd"), function(s) {
    set.seed(3)
    lp(
      sim_panel,
      outcome = y,
      shock = x,
      lags = 1,
      horizons = 1,
      panel = panel(id, year, fe = "individual"),
      shock_size = s,
      inference = "bootstrap",
      options = lp_options(boot_reps = 99)
    )
  })
  ratio <- fits[[2]]$irf$estimate / fits[[1]]$irf$estimate
  b1 <- tidy(fits[[1]], conf.level = 0.9)
  b2 <- tidy(fits[[2]], conf.level = 0.9)
  expect_equal(b2$conf.low, b1$conf.low * ratio, tolerance = 1e-10)
  expect_equal(b2$conf.high, b1$conf.high * ratio, tolerance = 1e-10)
})

test_that("pooled windows of diff_in_diff() get bootstrap bands", {
  set.seed(4)
  fit <- suppressMessages(lp(
    sim_did,
    outcome = y,
    shock = treat,
    horizons = 3,
    identify = diff_in_diff(pre = 3, pooled = TRUE),
    panel = panel(unit, time, fe = "time"),
    inference = "bootstrap",
    options = lp_options(boot_reps = 199)
  ))
  pooled <- tidy(fit, conf.level = 0.9)
  pooled <- pooled[!is.na(pooled$window), ]
  expect_equal(nrow(pooled), 2)
  for (i in seq_len(nrow(pooled))) {
    pc <- fit@bootstrap$pieces[[wild_key("y", paste("pooled", pooled$window[i]))]]
    ci <- wild_confint_cpp(pc$P, pc$est, pc$se, 0.1)
    expect_equal(c(pooled$conf.low[i], pooled$conf.high[i]), ci[1:2])
  }
  half <- qnorm(0.95) * pooled$std.error
  expect_false(isTRUE(all.equal(pooled$conf.low, pooled$estimate - half)))
})

test_that("the default number of replications depends on the bootstrap", {
  skip_on_cran()
  set.seed(5)
  fit <- suppressMessages(lp(
    sim_did,
    outcome = y,
    shock = treat,
    horizons = 0,
    identify = diff_in_diff(pre = 2),
    panel = panel(unit, time, fe = "time"),
    inference = "bootstrap"
  ))
  expect_equal(fit@bootstrap$reps, 9999)
})

test_that("glance() and print() show clusters and the bootstrap", {
  set.seed(6)
  fit <- wild_case_fit("did_enumerated", 999,
                       units = c(1, 2, 3, 6, 10, 12, 14, 20))
  g <- glance(fit)
  expect_true(all(c("clusters", "clusters.treated", "clusters.control") %in%
                    names(g)))
  expect_equal(unique(g$clusters), 8L)
  expect_equal(unique(g$clusters.treated), 5L)
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    expect_match(autoplot(fit)$labels$caption, "^Wild cluster bootstrap bands")
  }
  expect_snapshot(print(fit))
  set.seed(6)
  panel_fit <- wild_case_fit("panel_time", 99, weights = "webb", H = 1)
  expect_snapshot(print(panel_fit))
})

test_that("few treated or control clusters give a note", {
  one <- sim_did[sim_did$unit %in% c(2, 10, 14, 20, 21, 26, 32, 35, 36), ]
  expect_snapshot({
    fit <- lp(
      one,
      outcome = y,
      shock = treat,
      horizons = 1,
      identify = diff_in_diff(pre = 2),
      panel = panel(unit, time, fe = "time")
    )
    set.seed(1)
    fit <- lp(
      one,
      outcome = y,
      shock = treat,
      horizons = 1,
      identify = diff_in_diff(pre = 2),
      panel = panel(unit, time, fe = "time"),
      inference = "bootstrap",
      options = lp_options(boot_reps = 99)
    )
  })
})

test_that("an unbounded set gives infinite ends", {
  # t* = n0 - beta0 n1 with n1 spread around 1/se: half the replications
  # follow t = -beta0 at every distance, so no value is rejected far out.
  B <- 999
  P <- cbind(stats::qnorm(ppoints(B)), seq(0.5, 1.5, length.out = B), 1, 0, 0)
  ci <- wild_confint_cpp(P, 0, 1, 0.1)
  expect_equal(ci[1:2], c(-Inf, Inf))
  # With n1 = 0, t* = n0 does not depend on beta0, and the band is
  # estimate - se * quantiles of t*
  P[, 2] <- 0
  ci <- wild_confint_cpp(P, 0, 1, 0.1)
  q <- sort(P[, 1])
  expect_lt(ci[1], -q[round(0.95 * B)])
  expect_gt(ci[1], -q[round(0.95 * B) + 2])
  expect_equal(ci[2], -ci[1], tolerance = 1e-6)
})

test_that("unbounded bands and bands with gaps give a note", {
  set.seed(1)
  fit <- wild_case_fit("did_time", B = 99, H = 0)
  key <- wild_key(fit@spec@outcome, 0)
  piece <- function(P) list(P = P, est = 0, se = 1, scale = 1)
  B <- 999
  P <- cbind(stats::qnorm(ppoints(B)), seq(0.5, 1.5, length.out = B), 1, 0, 0)
  unbounded <- fit
  unbounded@bootstrap$pieces[[key]] <- piece(P)
  # Draws whose acceptance region at 90% is not an interval, found by search
  set.seed(3)
  repeat {
    n1 <- stats::rnorm(39)
    c2 <- n1^2 + stats::rexp(39)
    c1 <- stats::rnorm(39)
    c0 <- stats::rexp(39) * 3 + c1^2 / c2
    P <- cbind(stats::rnorm(39), n1, c0, c1, c2)
    if (wild_confint_cpp(P, 0, 1, 0.1)[3] > 0) break
  }
  gaps <- fit
  gaps@bootstrap$pieces[[key]] <- piece(P)
  expect_snapshot({
    note_wild_sets(unbounded)
    note_wild_sets(gaps)
  })
})

test_that("combinations outside the wild cluster bootstrap are errors", {
  opts <- lp_options(boot_reps = 99)
  expect_snapshot(error = TRUE, {
    lp(sim_did, outcome = y, shock = treat, horizons = 2,
       identify = diff_in_diff(pre = 2, weights = "equal"),
       panel = panel(unit, time, fe = "time"), inference = "bootstrap",
       options = opts)
  })
  expect_snapshot(error = TRUE, {
    lp(sim_did, outcome = y, shock = treat, horizons = 2,
       identify = diff_in_diff(pre = 2),
       panel = panel(unit, time, fe = "time"), inference = "bootstrap",
       bands = "supt", options = opts)
  })
  expect_snapshot(error = TRUE, {
    lp(sim_panel, outcome = y, shock = x, lags = 1, horizons = 2,
       identify = iv(z), panel = panel(id, year), inference = "bootstrap",
       options = opts)
  })
  expect_snapshot(error = TRUE, {
    lp(sim_panel, outcome = y, shock = x, lags = 1, horizons = 2,
       state = state(w), panel = panel(id, year), inference = "bootstrap",
       options = opts)
  })
  expect_snapshot(error = TRUE, {
    lp(sim_panel, outcome = y, shock = x, lags = 1, horizons = 2,
       panel = panel(id, year), vcov = "DK", inference = "bootstrap",
       options = opts)
  })
  region <- sim_panel
  region$region <- (region$year %% 4)
  expect_snapshot(error = TRUE, {
    lp(region, outcome = y, shock = x, lags = 1, horizons = 2,
       panel = panel(id, year, fe = "twoways"), inference = "bootstrap",
       options = lp_options(boot_reps = 99, cluster = region))
  })
  expect_snapshot(error = TRUE, {
    lp(interest_rules_var_data, outcome = GDP_gap, shock = FF, lags = 2,
       horizons = 2, inference = "bootstrap",
       options = lp_options(boot_weights = "webb"))
  })
  expect_snapshot(error = TRUE, {
    lp(sim_panel, outcome = y, shock = x, lags = 1, horizons = 2,
       panel = panel(id, year), options = lp_options(boot_weights = "webb"))
  })
})

test_that("clusters that group units work with two-way fixed effects", {
  grouped <- sim_panel
  grouped$group <- (grouped$id - 1) %/% 2
  set.seed(10)
  fit <- lp(
    grouped,
    outcome = y,
    shock = x,
    lags = 1,
    horizons = 1,
    panel = panel(id, year, fe = "twoways"),
    inference = "bootstrap",
    options = lp_options(boot_reps = 99, cluster = group)
  )
  expect_equal(fit@bootstrap$clusters, 10)
  expect_true(all(is.finite(unlist(tidy(fit)[c("conf.low", "conf.high")]))))
})

test_that("rejection rates replicate Cameron, Gelbach and Miller (2008, Table 2)", {
  # data-raw/sim_wild_cgm.R: rows 3 (cluster-robust) and 13 (wild cluster
  # bootstrap-t), R = 1000 Monte Carlo replications on both sides, so the
  # rates may differ by about three standard errors of their difference.
  cgm <- wild_fixture("wild_cgm.rds")
  for (row in c("row3", "row13")) {
    p <- cgm$published[[row]]
    q <- cgm$lpirfs[[row]]
    se <- sqrt(p * (1 - p) / cgm$R + q * (1 - q) / cgm$R)
    expect_true(all(abs(q - p) < 3 * se), label = row)
  }
  # The stored rejections come from lp(): rerun the first replications
  skip_on_cran()
  set.seed(cgm$seed)
  for (i in 1:3) {
    g <- rep(1:5, each = 30)
    zg <- stats::rnorm(5)
    eg <- stats::rnorm(5)
    x <- zg[g] + stats::rnorm(150)
    d <- data.frame(g = g, i = rep(1:30, 5), x = x,
                    y = x + eg[g] + stats::rnorm(150))
    fit <- lp(
      d,
      outcome = y,
      shock = x,
      lags = 0,
      horizons = 0,
      panel = panel(g, i, fe = "none"),
      level = 0.95,
      inference = "bootstrap",
      options = lp_options(boot_reps = cgm$B)
    )
    band <- tidy(fit)
    reject <- c(
      row3 = abs(fit$irf$estimate - 1) / fit$irf$std.error > stats::qnorm(0.975),
      row13 = 1 < band$conf.low | 1 > band$conf.high
    )
    expect_identical(reject, cgm$reject[["5"]][i, ])
  }
})

test_that("bands cover as MacKinnon and Webb (2017) describe for LP-DiD", {
  # data-raw/sim_wild_did.R: 50 units with 2, 4, 8 or 16 treated, 90%
  # bands, 1000 Monte Carlo replications (Monte Carlo error about 0.01).
  # Clustered standard errors cover far too rarely with few treated
  # clusters; the wild cluster bootstrap holds its level, conservatively
  # with two treated clusters.
  sim <- wild_fixture("wild_did_sim.rds")$coverage
  expect_true(all(sim$bootstrap >= 0.87))
  expect_true(all(abs(sim$bootstrap[sim$G1 == 16] - 0.9) < 0.03))
  expect_true(all(sim$analytic[sim$G1 == 2] < 0.7))
  expect_true(all(sim$bootstrap[sim$G1 == 2] > 0.95))
  expect_true(all(sim$unbounded == 0))
})

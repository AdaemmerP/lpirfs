test_that("hp_cycle() is the cycle of hp_filter()", {
  x <- ag_data$GDP
  expect_equal(hp_cycle(x, 1600), hp_filter(x, 1600)$cycle[, 1])
})

test_that("filters keep missing values at the start and the end", {
  x <- c(NA, NA, ag_data$GDP[1:50], NA)
  cyc <- hp_cycle(x, 1600)
  expect_equal(which(is.na(cyc)), c(1, 2, 53))
  expect_equal(cyc[3:52], hp_cycle(ag_data$GDP[1:50], 1600))

  ham <- hamilton_cycle(x, h = 2, p = 2)
  expect_equal(ham[3:52], hamilton_cycle(ag_data$GDP[1:50], h = 2, p = 2))
  expect_true(is.na(ham[53]))
})

test_that("hp_cycle_onesided() uses only values up to each period", {
  x <- ag_data$GDP[1:60]
  cyc <- hp_cycle_onesided(x, 1600)
  expect_true(all(is.na(cyc[1:2])))
  for (t in c(3, 10, 60)) {
    expect_equal(cyc[t], hp_cycle(x[1:t], 1600)[t])
  }
  # Later values do not change earlier ones.
  expect_equal(hp_cycle_onesided(x[1:40], 1600), cyc[1:40])
})

test_that("hamilton_cycle() is the residual of x[t + h] on x[t], ..., x[t - p + 1]", {
  x <- ag_data$GDP
  h <- 8; p <- 4; n <- length(x)
  t <- p:(n - h)
  d <- data.frame(y = x[t + h], x0 = x[t], x1 = x[t - 1], x2 = x[t - 2],
                  x3 = x[t - 3])
  ref <- residuals(lm(y ~ ., data = d))

  cyc <- hamilton_cycle(x, h = h, p = p)
  expect_equal(cyc[t + h], unname(ref))
  expect_true(all(is.na(cyc[seq_len(h + p - 1)])))
})

test_that("filters explain invalid arguments", {
  expect_snapshot(error = TRUE, {
    hp_cycle(ag_data$GDP)
    hp_cycle(ag_data$GDP, lambda = 0)
    hp_cycle_onesided(ag_data$GDP)
    hp_cycle(c(1, NA, 3, 4), 1600)
    hp_cycle(letters, 1600)
    hp_cycle(c(1, 2), 1600)
    hamilton_cycle(ag_data$GDP)
    hamilton_cycle(ag_data$GDP, h = 8)
    hamilton_cycle(ag_data$GDP, h = 0, p = 4)
    hamilton_cycle(1:10, h = 8, p = 4)
  })
})

# Dense reference in R, following hpfilter() from the archived mFilter package
hp_filter_r <- function(x, lambda) {
  x       <- as.matrix(x)
  n       <- length(x)
  imat    <- diag(n)
  Ln      <- rbind(matrix(0, 1, n), diag(1, n - 1, n))
  Ln      <- (imat - Ln) %*% (imat - Ln)
  Q       <- t(Ln[3:n, , drop = FALSE])
  SIGMA.R <- t(Q) %*% Q
  SIGMA.n <- diag(n - 2)
  g       <- t(Q) %*% x
  b       <- solve(SIGMA.n + lambda * SIGMA.R, g)
  x.cycle <- lambda * Q %*% b
  list(cycle = x.cycle, trend = x - x.cycle)
}

test_that("hp_filter() matches the dense reference", {
  set.seed(1)
  for (n in c(3, 4, 5, 10, 193)) {
    for (lambda in c(6.25, 1600, 129600)) {
      x   <- cumsum(rnorm(n))
      ref <- hp_filter_r(x, lambda)
      res <- hp_filter(x, lambda)
      expect_equal(res$cycle, ref$cycle, tolerance = 1e-8)
      expect_equal(res$trend, ref$trend, tolerance = 1e-8)
    }
  }
})

test_that("hp_filter() returns cycle and trend as one-column matrices", {
  x   <- interest_rules_var_data$FF
  res <- hp_filter(as.matrix(x), 1600)

  expect_named(res, c("cycle", "trend"))
  expect_equal(dim(res$cycle), c(length(x), 1L))
  expect_equal(dim(res$trend), c(length(x), 1L))
  expect_equal(res[[1]] + res[[2]], matrix(x, ncol = 1))
  expect_equal(hp_filter(x, 1600), res)
})

test_that("hp_filter() validates its arguments", {
  expect_snapshot(error = TRUE, {
    hp_filter(cbind(1:5, 1:5), 1600)
    hp_filter(letters, 1600)
    hp_filter(c(1, NA, 3, 4), 1600)
    hp_filter(c(1, 2), 1600)
    hp_filter(1:10)
    hp_filter(1:10, -1)
    hp_filter(1:10, c(1600, 14400))
  })
})

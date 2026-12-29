# Bartlett sum written out as a loop
nw_meat_r <- function(Psi, L) {
  n <- nrow(Psi)
  S <- crossprod(Psi)
  for (l in seq_len(min(L, n - 1))) {
    G <- crossprod(Psi[(l + 1):n, , drop = FALSE], Psi[1:(n - l), , drop = FALSE])
    S <- S + (1 - l / (L + 1)) * (G + t(G))
  }
  S
}

test_that("nw_meat() matches the Bartlett sum in R", {
  set.seed(1)
  Psi <- matrix(rnorm(200 * 3), 200, 3)
  for (L in c(0, 1, 4, 12)) {
    expect_equal(nw_meat(Psi, L), nw_meat_r(Psi, L), tolerance = 1e-12)
  }
  # Bandwidths beyond the sample use all available autocovariances.
  for (L in c(4, 5, 6, 10, 1e4)) {
    expect_equal(nw_meat(Psi[1:5, ], L), nw_meat_r(Psi[1:5, ], L),
                 tolerance = 1e-12)
  }
  expect_no_error(nw_meat(Psi, .Machine$integer.max))
  expect_equal(nw_meat(Psi, 0), crossprod(Psi))
})

test_that("nw_meat() is accurate next to a large outlier", {
  set.seed(4)
  Psi <- matrix(rnorm(100 * 2), 100, 2)
  Psi[20, 1] <- 1e6
  S <- nw_meat(Psi, 4)
  ref <- nw_meat_r(Psi, 4)
  expect_equal(S / sqrt(outer(diag(ref), diag(ref))),
               stats::cov2cor(ref), tolerance = 1e-12)
  expect_equal(as.vector(nw_diag(Psi, 4)), diag(ref), tolerance = 1e-12)
})

test_that("nw_meat() on OLS influence functions equals sandwich::NeweyWest()", {
  skip_if_not_installed("sandwich")
  d   <- interest_rules_var_data
  n   <- nrow(d)
  dat <- data.frame(y = d$GDP_gap[5:n], x1 = d$Infl[4:(n - 1)],
                    x2 = d$FF[4:(n - 1)], x3 = d$GDP_gap[4:(n - 1)])
  fit <- lm(y ~ x1 + x2 + x3, data = dat)
  X   <- model.matrix(fit)
  Psi <- (X %*% solve(crossprod(X))) * residuals(fit)

  for (L in c(0, 3, 8)) {
    ref <- sandwich::NeweyWest(fit, lag = L, prewhite = FALSE, adjust = FALSE)
    expect_equal(nw_meat(Psi, L), unname(ref), tolerance = 1e-10)
  }
})

test_that("nw_meat() rejects negative bandwidths", {
  expect_error(nw_meat(matrix(1, 3, 1), -1), "non-negative")
})

test_that("nw_diag() is the diagonal of nw_meat()", {
  set.seed(3)
  P <- matrix(rnorm(40 * 5), 40, 5)
  for (L in c(0, 1, 7, 39, 40, 41, 60)) {
    expect_equal(as.vector(nw_diag(P, L)), diag(nw_meat(P, L)),
                 tolerance = 1e-12)
  }
  expect_error(nw_diag(P, -1), "non-negative")
})

test_that("golden fixtures cover all six functions of 0.2.6", {
  golden <- read_golden("golden_0.2.6.rds")

  expect_equal(golden$meta$lpirfs, "0.2.6")
  funs <- vapply(golden$cases, `[[`, "", "fun")
  expect_setequal(
    unique(funs),
    c("lp_lin", "lp_nl", "lp_lin_iv", "lp_nl_iv", "lp_lin_panel", "lp_nl_panel")
  )

  for (id in names(golden$cases)) {
    case <- golden$cases[[id]]
    expect_true(is.list(case$args), info = id)
    expect_true(any(grepl("^irf_.*_mean$", names(case$result))), info = id)
  }
})

test_that("Cholesky cases keep the shock matrix and ordered bands", {
  golden <- read_golden("golden_0.2.6.rds")$cases
  ids <- names(golden)[vapply(golden, function(x) !is.null(x$result$shock_matrix), TRUE)]
  expect_gt(length(ids), 0)

  for (id in ids) {
    res <- golden[[id]]$result
    K   <- ncol(res$shock_matrix)
    # The shock matrix is lower triangular, as from a Cholesky factor.
    expect_true(all(res$shock_matrix[upper.tri(res$shock_matrix)] == 0),
                info = id)
    for (prefix in sub("_mean$", "", grep("^irf_.*_mean$", names(res), value = TRUE))) {
      expect_equal(dim(res[[paste0(prefix, "_low")]])[3], K, info = id)
      expect_true(all(res[[paste0(prefix, "_low")]] <= res[[paste0(prefix, "_up")]]),
                  info = id)
    }
  }
})

test_that("expect_irf_equal() uses a tolerance relative to the reference", {
  ref <- array(c(1, 0.5, 1e-12, -2), c(2, 2))

  expect_success(expect_irf_equal(ref, ref))
  expect_success(expect_irf_equal(ref * (1 + 1e-10), ref))
  expect_success(expect_irf_equal(ref + c(0, 0, 1e-9, 0), ref))
  expect_failure(expect_irf_equal(ref * (1 + 1e-6), ref))
  expect_failure(expect_irf_equal(ref[, 1], ref))
  expect_failure(expect_irf_equal(replace(ref, 1, NA), ref))
})

test_that("sim_panel is a balanced panel with the documented columns", {
  expect_named(sim_panel, c("id", "year", "y", "x", "z", "w", "a"))
  expect_equal(nrow(sim_panel), 20 * 60)
  expect_true(all(table(sim_panel$id) == 60))
  expect_equal(range(sim_panel$year), c(1961L, 2020L))
  expect_false(anyNA(sim_panel))
  # The aggregate shock is the same for all units in a year.
  expect_true(all(tapply(sim_panel$a, sim_panel$year, function(v) all(v == v[1]))))
})

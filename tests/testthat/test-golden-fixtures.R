test_that("golden fixtures cover all six functions of 0.2.5", {
  golden <- read_golden("golden_0.2.5.rds")

  expect_equal(golden$meta$lpirfs, "0.2.5")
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

test_that("corrected bands keep the point estimates and the last shock", {
  bands <- read_golden("golden_bands_corrected.rds")

  for (id in names(bands$cases)) {
    b   <- bands$cases[[id]]
    old <- golden_case(id)$result
    nms <- grep("^irf_", names(b), value = TRUE)
    K   <- ncol(b$shock_matrix)

    for (nm in grep("_mean$", nms, value = TRUE)) {
      expect_irf_equal(b[[nm]], old[[nm]])
    }
    # The last-ordered shock is a unit vector in d, so d' V d is the
    # variance of a single coefficient.
    for (prefix in sub("_mean$", "", grep("_mean$", nms, value = TRUE))) {
      low <- paste0(prefix, "_low")
      up  <- paste0(prefix, "_up")
      expect_irf_equal(b[[low]][, , K], old[[low]][, , K])
      expect_irf_equal(b[[up]][, , K], old[[up]][, , K])
      expect_true(all(b[[low]] <= b[[up]]), info = id)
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

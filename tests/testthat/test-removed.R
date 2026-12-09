removed <- c("lp_lin", "lp_lin_iv", "lp_nl", "lp_nl_iv", "lp_lin_panel",
             "lp_nl_panel", "plot_lin", "plot_nl")

test_that("the removed functions stop with an example of lp()", {
  expect_setequal(names(removed_functions), removed)
  for (fun in removed) {
    f <- getExportedValue("lpirfs", fun)
    expect_error(f(), class = "defunctError")
    # Old arguments do not matter
    expect_error(f(interest_rules_var_data, lags_endog_lin = 4, hor = 12),
                 class = "defunctError")
  }
  expect_snapshot(error = TRUE, {
    lp_lin()
    lp_lin_iv()
    lp_nl()
    lp_nl_iv()
    lp_lin_panel()
    lp_nl_panel()
    plot_lin()
    plot_nl()
  })
})

test_that("the examples in the messages run without warnings", {
  for (fun in removed) {
    env <- new.env(parent = asNamespace("lpirfs"))
    code <- removed_functions[[fun]]$code
    expect_no_warning(
      res <- lapply(code, function(x) eval(parse(text = x), env))
    )
    out <- res[[length(res)]]
    if (startsWith(fun, "plot")) {
      expect_s3_class(out, "ggplot")
      expect_no_warning(ggplot2::ggplot_build(out))
    } else {
      expect_true(S7::S7_inherits(out, lp_result), info = fun)
    }
  }
})

test_that("each statement of an example is one line of the message", {
  for (fun in removed) {
    msg <- tryCatch(stop_removed(fun), error = conditionMessage)
    msg <- gsub("\\s+", " ", cli::ansi_strip(msg))
    for (x in removed_functions[[fun]]$code) {
      expect_true(grepl(gsub("\\s+", " ", x), msg, fixed = TRUE), info = fun)
    }
  }
})

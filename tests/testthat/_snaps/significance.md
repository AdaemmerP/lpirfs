# significance bands explain where they are not available

    Code
      tidy(jorda, significance = TRUE)
    Condition
      Error in `tidy()`:
      ! Significance bands are not available for `recursive(method = "jorda")`.
      i They are available for time series with an observed shock, `recursive(method = "controls")` or `iv()`, without `state()` or `asymmetry()`.
      i Use `significance = FALSE`.

---

    Code
      tidy(states, significance = TRUE)
    Condition
      Error in `tidy()`:
      ! Significance bands are not available for `state()`.
      i They are available for time series with an observed shock, `recursive(method = "controls")` or `iv()`, without `state()` or `asymmetry()`.
      i Use `significance = FALSE`.

---

    Code
      autoplot(panels, significance = TRUE)
    Condition
      Error in `autoplot()`:
      ! Significance bands are not available for panels.
      i They are available for time series with an observed shock, `recursive(method = "controls")` or `iv()`, without `state()` or `asymmetry()`.
      i Use `significance = FALSE`.

---

    Code
      tidy(panels, significance = "yes")
    Condition
      Error in `tidy()`:
      ! `significance` must be `TRUE` or `FALSE`.


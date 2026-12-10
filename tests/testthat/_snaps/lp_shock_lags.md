# print() says that the lags of the shock are left out

    Code
      print(fit)
    Output
      Local projections: 1 outcome x 1 shock, horizons 0-2
      Identification: observed shock FF
      Lags: 2 (none of the shock) | Standard errors: Newey-West (bandwidth h) | Bands: 68%, 90%
      Observations: 191 (h = 0) to 189 (h = 2)
      Use summary(), tidy() or autoplot() to inspect the results.

---

    Code
      print(no_shock_lags)
    Output
      <lp options>
        deterministic: constant
        sample:        varying
        nw_lag:        horizon h
        cluster:       unit
        shock_lags:    FALSE

# lp() explains where the lags of the shock must stay

    Code
      lp(ir, outcome = c(GDP_gap, Infl, FF), lags = 2, horizons = 2, identify = recursive(),
      options = no_shock_lags)
    Condition
      Error in `lp()`:
      ! `shock_lags = FALSE` is only available for an observed shock and `iv()`.
      i With `recursive()`, the lags of the variables of the ordering are part of the identification.

---

    Code
      lp(ir, outcome = GDP_gap, shock = FF, lags = 0, horizons = 2, options = no_shock_lags)
    Condition
      Error in `lp()`:
      ! `shock_lags = FALSE` has no effect with `lags = 0`.
      i Set `lags` to at least 1, or leave `shock_lags` at `TRUE`.

---

    Code
      lp_options(shock_lags = NA)
    Condition
      Error in `lp_options()`:
      ! `shock_lags` must be `TRUE` or `FALSE`.

# heteroskedasticity-robust errors without lags of the shock warn

    Code
      fit <- lp(ir, outcome = GDP_gap, shock = FF, lags = 2, horizons = 2, vcov = "HC1",
        options = no_shock_lags)
    Condition
      Warning in `lp()`:
      `vcov = "HC1"` assumes serially uncorrelated scores, which lag augmentation provides only with the lags of the shock.
      i With `shock_lags = FALSE`, consider `vcov = "NW"`.


# glance() and print() show clusters and the bootstrap

    Code
      print(fit)
    Output
      Local projections difference-in-differences: 1 outcome, horizons -2 to 2
      Treatment: treat (absorbing)
      Estimand: variance-weighted ATT (OLS) | Baseline: y(t-1)
      Controls: not yet treated | clean through t+h
      Panel: 8 units, 1 to 30 | Fixed effects: time
      Lags: 0 | Standard errors: cluster (unit) | Bands: 68%, 90% (wild cluster bootstrap, test inversion)
      Treated: 5 | Clean controls: 125 to 141 per horizon
      Clusters with treated: 5 | with controls: 8 per horizon
      Bootstrap: wild cluster bootstrap-t with the null imposed, Rademacher weights, all 256 sign vectors, 8 clusters
      Equation: not shown, since the clean controls change with the horizon
      Use summary(), tidy() or autoplot() to inspect the results.

---

    Code
      print(panel_fit)
    Output
      Local projections: 1 outcome x 1 shock, horizons 0-1
      Identification: observed shock x
      Panel: 20 units, 1961 to 2020 | Fixed effects: time
      Lags: 1 | Standard errors: cluster (id) | Bands: 68%, 90% (wild cluster bootstrap, test inversion)
      Bootstrap: wild cluster bootstrap-t with the null imposed, Webb weights, 99 replications, 20 clusters
      Observations: 1180 (h = 0) to 1160 (h = 1)
      
      Equation for y and x (fixest syntax, see formula()):
        f(y, 0:1) ~ x + l(y, 1) + l(x, 1) | year
      
      Use summary(), tidy() or autoplot() to inspect the results.

# few treated or control clusters give a note

    Code
      fit <- lp(one, outcome = y, shock = treat, horizons = 1, identify = diff_in_diff(
        pre = 2), panel = panel(unit, time, fe = "time"))
    Message
      i Fewer than 4 treated or 4 control clusters at horizons -2, 0, and 1.
        Clustered standard errors can then be far too small; consider `inference = "bootstrap"`.
    Code
      set.seed(1)
      fit <- lp(one, outcome = y, shock = treat, horizons = 1, identify = diff_in_diff(
        pre = 2), panel = panel(unit, time, fe = "time"), inference = "bootstrap",
      options = lp_options(boot_reps = 99))
    Message
      i Fewer than 4 treated or 4 control clusters at horizons -2, 0, and 1.
        The wild cluster bootstrap then tends to give bands that are too wide, and with one treated cluster no method is reliable.

# unbounded bands and bands with gaps give a note

    Code
      note_wild_sets(unbounded)
    Message
      i The bootstrap band of y at h = 0 is unbounded.
        The wild cluster bootstrap rejects no value there, which happens with very few treated or control clusters.
    Code
      note_wild_sets(gaps)
    Message
      i The bootstrap band of y at h = 0 contains values that the bootstrap test rejects.
        The band shown is the smallest interval around the values the test does not reject.

# combinations outside the wild cluster bootstrap are errors

    Code
      lp(sim_did, outcome = y, shock = treat, horizons = 2, identify = diff_in_diff(
        pre = 2, weights = "equal"), panel = panel(unit, time, fe = "time"),
      inference = "bootstrap", options = opts)
    Condition
      Error in `lp()`:
      ! `inference = "bootstrap"` needs `weights = "variance"` in `diff_in_diff()`.
      x `weights` is "equal".
      i The equally weighted effect compares each treated unit with its own prediction, so the treated units have no residuals for the wild cluster bootstrap to resample.
      i Use `weights = "variance"`, or `inference = "analytic"`.

---

    Code
      lp(sim_did, outcome = y, shock = treat, horizons = 2, identify = diff_in_diff(
        pre = 2), panel = panel(unit, time, fe = "time"), inference = "bootstrap",
      bands = "supt", options = opts)
    Condition
      Error in `lp()`:
      ! `bands = "supt"` is not available with the wild cluster bootstrap.
      i Its bands invert a bootstrap test for each response separately. Use `bands = "pointwise"`, or `inference = "analytic"` for sup-t bands.

---

    Code
      lp(sim_panel, outcome = y, shock = x, lags = 1, horizons = 2, identify = iv(z),
      panel = panel(id, year), inference = "bootstrap", options = opts)
    Condition
      Error in `lp()`:
      ! `inference = "bootstrap"` is not available with `iv()` in panels.
      i The wild cluster bootstrap covers OLS; instruments need a bootstrap that also resamples the first stage. Use `inference = "analytic"`.

---

    Code
      lp(sim_panel, outcome = y, shock = x, lags = 1, horizons = 2, state = state(w),
      panel = panel(id, year), inference = "bootstrap", options = opts)
    Condition
      Error in `lp()`:
      ! `inference = "bootstrap"` is not available with `state()` in panels.
      i Use `inference = "analytic"`.

---

    Code
      lp(sim_panel, outcome = y, shock = x, lags = 1, horizons = 2, panel = panel(id,
        year), vcov = "DK", inference = "bootstrap", options = opts)
    Condition
      Error in `lp()`:
      ! `inference = "bootstrap"` needs clustered standard errors in panels.
      x `vcov` is "DK".
      i The wild cluster bootstrap draws one weight per cluster. Leave `vcov` at `NULL` or use `"cluster"`.

---

    Code
      lp(region, outcome = y, shock = x, lags = 1, horizons = 2, panel = panel(id,
        year, fe = "twoways"), inference = "bootstrap", options = lp_options(
        boot_reps = 99, cluster = region))
    Condition
      Error in `lp()`:
      ! `inference = "bootstrap"` with `fe = "twoways"` needs clusters that contain whole units.
      x Some units of `id` lie in several clusters of `region`.
      i Cluster by unit or by a variable that groups units, or use `fe = "time"`.

---

    Code
      lp(interest_rules_var_data, outcome = GDP_gap, shock = FF, lags = 2, horizons = 2,
        inference = "bootstrap", options = lp_options(boot_weights = "webb"))
    Condition
      Error in `lp()`:
      ! `boot_weights` in `lp_options()` applies only to the wild cluster bootstrap for panels.
      i The bootstrap for time series draws whole residual vectors; leave out `boot_weights`.

---

    Code
      lp(sim_panel, outcome = y, shock = x, lags = 1, horizons = 2, panel = panel(id,
        year), options = lp_options(boot_weights = "webb"))
    Condition
      Error in `lp()`:
      ! `boot_weights` in `lp_options()` applies only with `inference = "bootstrap"`.
      i Set `inference = "bootstrap"` or leave it out.


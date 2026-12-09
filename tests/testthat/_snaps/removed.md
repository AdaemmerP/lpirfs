# the removed functions stop with an example of lp()

    Code
      lp_lin()
    Condition
      Error:
      ! `lp_lin()` was deprecated in lpirfs 1.0.0 and is now defunct.
      i Please use `lp()` instead, for example:
        lp(interest_rules_var_data, outcome = c(GDP_gap, Infl, FF), lags = 4, horizons = 12, identify = recursive(method = "jorda"))
      i Migration guide: <https://adaemmerp.github.io/lpirfs/articles/migration.html>
      i To reproduce results from earlier versions, install lpirfs 0.2.5:
        pak::pak("lpirfs@0.2.5")
    Code
      lp_lin_iv()
    Condition
      Error:
      ! `lp_lin_iv()` was deprecated in lpirfs 1.0.0 and is now defunct.
      i Please use `lp()` instead, for example:
        lp(ag_data, outcome = c(Gov, Tax, GDP), shock = Gov_shock_mean, lags = 4, horizons = 20)
      i For two-stage least squares, give the endogenous variable as `shock` and the instruments in `identify = iv()`.
      i Migration guide: <https://adaemmerp.github.io/lpirfs/articles/migration.html>
      i To reproduce results from earlier versions, install lpirfs 0.2.5:
        pak::pak("lpirfs@0.2.5")
    Code
      lp_nl()
    Condition
      Error:
      ! `lp_nl()` was deprecated in lpirfs 1.0.0 and is now defunct.
      i Please use `lp()` instead, for example:
        lp(interest_rules_var_data, outcome = c(GDP_gap, Infl, FF), lags = 4, horizons = 12, identify = recursive(method = "jorda"), state = state(as.numeric(scale(hp_cycle(Infl, lambda = 1600))), transition = "logistic", gamma = 3))
      i Migration guide: <https://adaemmerp.github.io/lpirfs/articles/migration.html>
      i To reproduce results from earlier versions, install lpirfs 0.2.5:
        pak::pak("lpirfs@0.2.5")
    Code
      lp_nl_iv()
    Condition
      Error:
      ! `lp_nl_iv()` was deprecated in lpirfs 1.0.0 and is now defunct.
      i Please use `lp()` instead, for example:
        lp(ag_data[-(1:6), ], outcome = c(Gov, Tax, GDP), shock = Gov_shock_mean, lags = 4, controls = GDP_MA, horizons = 20, state = state(GDP_MA - 0.8, transition = "logistic", gamma = 3))
      i Migration guide: <https://adaemmerp.github.io/lpirfs/articles/migration.html>
      i To reproduce results from earlier versions, install lpirfs 0.2.5:
        pak::pak("lpirfs@0.2.5")
    Code
      lp_lin_panel()
    Condition
      Error:
      ! `lp_lin_panel()` was deprecated in lpirfs 1.0.0 and is now defunct.
      i Please use `lp()` instead, for example:
        lp(sim_panel, outcome = y, shock = x, lags = 2, panel = panel(id, year), transform = "long_diff", vcov = "DK")
      i Migration guide: <https://adaemmerp.github.io/lpirfs/articles/migration.html>
      i To reproduce results from earlier versions, install lpirfs 0.2.5:
        pak::pak("lpirfs@0.2.5")
    Code
      lp_nl_panel()
    Condition
      Error:
      ! `lp_nl_panel()` was deprecated in lpirfs 1.0.0 and is now defunct.
      i Please use `lp()` instead, for example:
        lp(sim_panel, outcome = y, shock = x, lags = 2, panel = panel(id, year), state = state(w, transition = "logistic", gamma = 3), transform = "long_diff", vcov = "DK")
      i Migration guide: <https://adaemmerp.github.io/lpirfs/articles/migration.html>
      i To reproduce results from earlier versions, install lpirfs 0.2.5:
        pak::pak("lpirfs@0.2.5")
    Code
      plot_lin()
    Condition
      Error:
      ! `plot_lin()` was deprecated in lpirfs 1.0.0 and is now defunct.
      i Please use `autoplot()` instead, for example:
        fit <- lp(interest_rules_var_data, outcome = c(GDP_gap, Infl, FF), lags = 4, horizons = 12, identify = recursive(method = "jorda"))
        autoplot(fit, outcome = GDP_gap, shock = FF)
      i `autoplot()` draws all responses in one figure; `outcome` and `shock` select the panels.
      i Migration guide: <https://adaemmerp.github.io/lpirfs/articles/migration.html>
      i To reproduce results from earlier versions, install lpirfs 0.2.5:
        pak::pak("lpirfs@0.2.5")
    Code
      plot_nl()
    Condition
      Error:
      ! `plot_nl()` was deprecated in lpirfs 1.0.0 and is now defunct.
      i Please use `autoplot()` instead, for example:
        fit <- lp(ag_data[-(1:6), ], outcome = c(Gov, Tax, GDP), shock = Gov_shock_mean, lags = 4, controls = GDP_MA, horizons = 20, state = state(GDP_MA - 0.8, transition = "logistic", gamma = 3))
        autoplot(fit, outcome = GDP)
      i `autoplot()` draws both regimes in one figure; `outcome`, `shock` and `state` select what is shown.
      i Migration guide: <https://adaemmerp.github.io/lpirfs/articles/migration.html>
      i To reproduce results from earlier versions, install lpirfs 0.2.5:
        pak::pak("lpirfs@0.2.5")

# attaching the package points to lp() and the migration guide

    Code
      startup_message()
    Message
      lpirfs 1.0.0 replaces lp_lin() and related functions with lp(). See vignette("migration", package = "lpirfs").


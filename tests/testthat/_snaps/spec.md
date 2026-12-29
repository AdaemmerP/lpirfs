# a variable in controls and contemporaneous enters contemporaneously

    Code
      sp <- make_spec(d, y1, s, controls = c(z, w), contemporaneous = w)
    Message
      i `w` is in both `controls` and `contemporaneous`; it enters with the value in `t` and lags.

# aggregate shocks are allowed with unit fixed effects only

    Code
      make_spec(p, y, agg, panel = panel(id, time, fe = "twoways"))
    Condition
      Error in `lp()`:
      ! The shock `agg` is the same for all units in each period.
      x With `fe = "twoways"` it is collinear with the time fixed effects.
      i Estimate aggregate shocks with `fe = "individual"`.

# resolve_spec() explains invalid arguments

    Code
      make_spec(list(y1 = 1), y1, s)
    Condition
      Error in `lp()`:
      ! `data` must be a data frame, not a list.
    Code
      make_spec(d[0, ], y1, s)
    Condition
      Error in `lp()`:
      ! `data` has no rows.
    Code
      make_spec(d, y1, s, identify = "recursive")
    Condition
      Error in `lp()`:
      ! `identify` must be created with `recursive()`, `iv()` or `diff_in_diff()`.
    Code
      make_spec(d, y1, s, state = 1)
    Condition
      Error in `lp()`:
      ! `state` must be created with `state()`.
    Code
      make_spec(d, y1, s, panel = "panel")
    Condition
      Error in `lp()`:
      ! `panel` must be created with `panel()`.
    Code
      make_spec(d, y1, s, options = list())
    Condition
      Error in `lp()`:
      ! `options` must be created with `lp_options()`.
    Code
      make_spec(d, y1, s, transform = "growth")
    Condition
      Error in `lp()`:
      ! `transform` must be one of "level", "long_diff", or "cumulative", not "growth".
    Code
      make_spec(d, y1, s, shock_size = "std")
    Condition
      Error in `lp()`:
      ! `shock_size` must be one of "unit" or "sd", not "std".
      i Did you mean "sd"?
    Code
      make_spec(d, y1, s, horizons = 2.5)
    Condition
      Error in `lp()`:
      ! `horizons` must be a non-negative whole number, not 2.5.
    Code
      make_spec(d, y1, s, horizons = c(4, 8))
    Condition
      Error in `lp()`:
      ! `horizons` must be a non-negative whole number, not a double vector.
    Code
      make_spec(d, y1, s, lags = -1)
    Condition
      Error in `lp()`:
      ! `lags` must be a non-negative whole number, not -1.
    Code
      make_spec(d, y1, s, level = 90)
    Condition
      Error in `lp()`:
      ! `level` must contain confidence levels between 0 and 1.
      i For example `level = c(0.68, 0.90)`.
    Code
      make_spec(d, y1, s, level = numeric(0))
    Condition
      Error in `lp()`:
      ! `level` must contain confidence levels between 0 and 1.
      i For example `level = c(0.68, 0.90)`.

# lags must be given

    Code
      resolve_spec(d, rlang::quo(y1), rlang::quo(s), , rlang::quo(NULL), rlang::quo(
        NULL), 4L, NULL, NULL, NULL, "level", "unit", NULL, 0.9, lp_options(), call = quote(
        lp()))
    Condition
      Error in `lp()`:
      ! `lags` is missing, with no default.
      i Typical values are 2 for annual, 4 for quarterly and 12 for monthly data.
      i Or let `select_lags()` choose the number.

# resolve_spec() explains invalid columns

    Code
      make_spec(d)
    Condition
      Error in `lp()`:
      ! `outcome` is missing, with no default.
      i Name one or more response variables.
    Code
      make_spec(d, y1)
    Condition
      Error in `lp()`:
      ! `shock` is missing, with no default.
      i Name the shock variable.
    Code
      make_spec(d, gdp, s)
    Condition
      Error in `lp()`:
      ! Can't select the columns for `outcome`.
      Caused by error:
      ! Can't select columns that don't exist.
      x Column `gdp` doesn't exist.
    Code
      make_spec(d, y1, s, controls = c(z, inflation))
    Condition
      Error in `lp()`:
      ! Can't select the columns for `controls`.
      Caused by error:
      ! Can't select columns that don't exist.
      x Column `inflation` doesn't exist.
    Code
      make_spec(d, y1, txt)
    Condition
      Error in `lp()`:
      ! The selected variables must be numeric.
      x `txt` is not numeric.
    Code
      make_spec(d, txt, s)
    Condition
      Error in `lp()`:
      ! The selected variables must be numeric.
      x `txt` is not numeric.
    Code
      make_spec(d, y1, s, controls = s)
    Condition
      Error in `lp()`:
      ! The shock cannot also be a control.
      x `s` is in `controls` or `contemporaneous`.
      i Its lags enter every regression already.
    Code
      make_spec(d, y1, s, contemporaneous = s)
    Condition
      Error in `lp()`:
      ! The shock cannot also be a control.
      x `s` is in `controls` or `contemporaneous`.
      i Its lags enter every regression already.

# resolve_spec() explains invalid combinations

    Code
      make_spec(d, y1, c(s, z))
    Condition
      Error in `lp()`:
      ! Estimate one observed shock per call.
      x `shock` selects 2 variables: `s` and `z`.
      i Call `lp()` once per shock, or identify several shocks with `recursive()`.
    Code
      make_spec(d, y1, c(s, w), identify = iv(z))
    Condition
      Error in `lp()`:
      ! `iv()` instruments one endogenous variable.
      x `shock` selects 2 variables: `s` and `w`.
    Code
      make_spec(d, y1, s, identify = iv(c(z, y1)))
    Condition
      Error in `lp()`:
      ! The instruments must differ from the shock and the outcomes.
      x `y1` is also selected as shock or outcome.
    Code
      make_spec(d, y1, s, identify = iv(z), shock_size = "sd")
    Condition
      Error in `lp()`:
      ! `shock_size = "sd"` is not available with `iv()`.
      i The response is to a unit change in the shock variable.
    Code
      make_spec(d, y1, s, identify = iv(NULL))
    Condition
      Error in `lp()`:
      ! `instruments` must select at least one column.
    Code
      make_spec(d, c(y1, y2), shock = z, identify = recursive(c(y1, y2)))
    Condition
      Error in `lp()`:
      ! Each shock must be part of the ordering of `recursive()`.
      x `z` is not in the ordering `y1` and `y2`.
    Code
      make_spec(d, c(y1, z), identify = recursive(y1, method = "jorda"))
    Condition
      Error in `lp()`:
      ! With `method = "jorda"`, every outcome must be part of the ordering.
      x `z` is not in the ordering.
      i Add it to `order` or use `method = "controls"`.
    Code
      make_spec(d, c(y1, y2), contemporaneous = y2, identify = recursive())
    Condition
      Error in `lp()`:
      ! Variables in `contemporaneous` are ordered before the system variables and cannot be part of the ordering.
      x `y2` is in both.
    Code
      make_spec(d, c(y1, y2), controls = y1, identify = recursive())
    Condition
      Error in `lp()`:
      ! The system variables of `recursive()` cannot also be controls.
      x `y1` is in `controls` or `contemporaneous`.
      i Their lags enter every regression already.
    Code
      make_spec(d, c(y1, y2), lags = 0L, identify = recursive(method = "jorda"))
    Condition
      Error in `lp()`:
      ! `method = "jorda"` needs at least one lag.
      i The shock matrix comes from a VAR, which needs lags.
    Code
      make_spec(p, y, identify = recursive(), panel = panel(id, time))
    Condition
      Error in `lp()`:
      ! `recursive()` is not available for panels.
      i Estimate panels with an observed shock or with `iv()`.
    Code
      make_spec(p, y, s, lags = select_lags("AIC", max = 2), panel = panel(id, time))
    Condition
      Error in `lp()`:
      ! `select_lags()` is only available for time series.
      i Set `lags` to a number.
    Code
      make_spec(p, y, s, panel = panel(id, time), options = lp_options(deterministic = "trend"))
    Condition
      Error in `lp()`:
      ! `deterministic = "trend"` is only available for time series.
      i Fixed effects take the place of deterministic terms in a panel.

# infinite values are reported with the name of the column

    Code
      make_spec(d, y1, s, controls = inf)
    Condition
      Error in `lp()`:
      ! The selected variables must be finite.
      x `inf` has infinite values.
      i Infinite values come from `log(0)` or a division by zero, for example. Set them to `NA` to leave these rows out.

# every regressor has a name of its own

    Code
      make_spec(d, y1, const)
    Condition
      Error in `lp()`:
      ! Each regressor needs a name of its own.
      x `const` would stand for more than one regressor.
      i In `lp()`, the constant is called `const`, the trends are called `trend` and `trend2`, and lags of a variable `x` are called `x_l1`, `x_l2` and so on.
      i Rename the column `const` in `data`.
    Code
      make_spec(d, y1, s, contemporaneous = trend, options = lp_options(
        deterministic = "trend"))
    Condition
      Error in `lp()`:
      ! Each regressor needs a name of its own.
      x `trend` would stand for more than one regressor.
      i In `lp()`, the constant is called `const`, the trends are called `trend` and `trend2`, and lags of a variable `x` are called `x_l1`, `x_l2` and so on.
      i Rename the column `trend` in `data`.
    Code
      make_spec(d, y1, s, contemporaneous = s_l1)
    Condition
      Error in `lp()`:
      ! Each regressor needs a name of its own.
      x `s_l1` would stand for more than one regressor.
      i In `lp()`, the constant is called `const`, the trends are called `trend` and `trend2`, and lags of a variable `x` are called `x_l1`, `x_l2` and so on.
      i Rename one of the columns `s` or `s_l1` in `data`.
    Code
      make_spec(d, y1, s, identify = iv(s_l1))
    Condition
      Error in `lp()`:
      ! Each regressor needs a name of its own.
      x `s_l1` would stand for more than one regressor.
      i In `lp()`, the constant is called `const`, the trends are called `trend` and `trend2`, and lags of a variable `x` are called `x_l1`, `x_l2` and so on.
      i Rename one of the columns `s` or `s_l1` in `data`.
    Code
      make_spec(d, c(y1, const), identify = recursive())
    Condition
      Error in `lp()`:
      ! Each regressor needs a name of its own.
      x `const` would stand for more than one regressor.
      i In `lp()`, the constant is called `const`, the trends are called `trend` and `trend2`, and lags of a variable `x` are called `x_l1`, `x_l2` and so on.
      i Rename the column `const` in `data`.
    Code
      make_spec(d, y1, s, contemporaneous = s_l3, lags = select_lags("AIC", max = 3))
    Condition
      Error in `lp()`:
      ! Each regressor needs a name of its own.
      x `s_l3` would stand for more than one regressor.
      i In `lp()`, the constant is called `const`, the trends are called `trend` and `trend2`, and lags of a variable `x` are called `x_l1`, `x_l2` and so on.
      i Rename one of the columns `s` or `s_l3` in `data`.

---

    Code
      make_spec(p, y, const, panel = panel(id, time, fe = "none"))
    Condition
      Error in `lp()`:
      ! Each regressor needs a name of its own.
      x `const` would stand for more than one regressor.
      i In `lp()`, the constant is called `const`, the trends are called `trend` and `trend2`, and lags of a variable `x` are called `x_l1`, `x_l2` and so on.
      i Rename the column `const` in `data`.

# resolve_spec() checks the panel structure

    Code
      make_spec(p, y, s, panel = panel(c(id, time), time))
    Condition
      Error in `lp()`:
      ! `id` must select exactly one column, not 2.
    Code
      make_spec(p, y, s, panel = panel(id, NULL))
    Condition
      Error in `lp()`:
      ! `time` must select exactly one column, not 0.
    Code
      make_spec(dup, y, s, panel = panel(id, time))
    Condition
      Error in `lp()`:
      ! Each unit must appear at most once per period.
      x Unit "c" has more than one row in a period.
    Code
      make_spec(gap, y, s, panel = panel(id, time))
    Condition
      Error in `lp()`:
      ! The periods of each unit must be consecutive.
      x Units "b" and "d" have gaps.
      i Add rows with missing values for the missing periods, or count the periods in a column of whole numbers.
    Code
      make_spec(na_time, y, s, panel = panel(id, time))
    Condition
      Error in `lp()`:
      ! The time variable has missing values.
    Code
      make_spec(na_id, y, s, panel = panel(id, time))
    Condition
      Error in `lp()`:
      ! The unit variable has missing values.
    Code
      make_spec(chr_time, y, s, panel = panel(id, time))
    Condition
      Error in `lp()`:
      ! The time variable must be numeric or a date.
      x It is a character vector.

# resolve_spec() checks the state variable

    Code
      make_spec(d, y1, s, state = state(z))
    Condition
      Error in `lp()`:
      ! Without a transition, `x` of `state()` is the weight of the high regime and must lie between 0 and 1.
      x It ranges from -2.4 to 2.65.
      i Use `transition = "logistic"` for other variables.
    Code
      make_spec(d, y1, s, state = state(1:3))
    Condition
      Error in `lp()`:
      ! `x` of `state()` must have one value per row.
      x It has 3 values for 60 rows.
    Code
      make_spec(d, y1, s, state = state(txt, transition = "logistic", gamma = 1))
    Condition
      Error in `lp()`:
      ! `x` of `state()` must be numeric.
      x It is a character vector.
    Code
      make_spec(d, y1, s, state = state(unknown))
    Condition
      Error in `lp()`:
      ! Can't evaluate `x` of `state()` in the data.
      Caused by error:
      ! object 'unknown' not found

# resolve_spec() checks the standard errors

    Code
      make_spec(d, y1, s, vcov = "cluster")
    Condition
      Error in `lp()`:
      ! `vcov = "cluster"` is only available for panels.
      i For time series, use "HC0", "HC1", "NW", or "iid".
    Code
      make_spec(d, y1, s, vcov = "HAC")
    Condition
      Error in `lp()`:
      ! `vcov` must be one of "HC0", "HC1", "NW", or "iid", not "HAC".
    Code
      make_spec(d, y1, s, vcov = c("HC0", "HC1"))
    Condition
      Error in `lp()`:
      ! `vcov` must be a single string or `NULL`.
    Code
      make_spec(d, y1, s, options = lp_options(cluster = z))
    Condition
      Error in `lp()`:
      ! `cluster` in `lp_options()` is only used for panels.
    Code
      make_spec(p, y, s, panel = panel(id, time), vcov = "HC1", options = lp_options(
        cluster = id))
    Condition
      Error in `lp()`:
      ! `cluster` in `lp_options()` is only used with `vcov = "cluster"`.
      i The standard errors are "HC1".

# resolve_spec() checks the sample size

    Code
      make_spec(d[1:12, ], c(y1, y2), s, lags = 2L, horizons = 4L, controls = c(z, w))
    Condition
      Error in `lp()`:
      ! Too few observations for `horizons = 4`.
      x The regression at the largest horizon has at most 6 observations for 10 regressors.
      i Reduce `horizons` or `lags`.


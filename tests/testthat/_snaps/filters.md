# filters explain invalid arguments

    Code
      hp_cycle(ag_data$GDP)
    Condition
      Error in `hp_cycle()`:
      ! `lambda` is missing, with no default.
      i Typical values are 1600 for quarterly data and, following Ravn and Uhlig (2002), 6.25 for annual and 129600 for monthly data.
    Code
      hp_cycle(ag_data$GDP, lambda = 0)
    Condition
      Error in `hp_cycle()`:
      ! `lambda` must be a single positive number.
      i Typical values are 1600 for quarterly data and, following Ravn and Uhlig (2002), 6.25 for annual and 129600 for monthly data.
    Code
      hp_cycle_onesided(ag_data$GDP)
    Condition
      Error in `hp_cycle_onesided()`:
      ! `lambda` is missing, with no default.
      i Typical values are 1600 for quarterly data and, following Ravn and Uhlig (2002), 6.25 for annual and 129600 for monthly data.
    Code
      hp_cycle(c(1, NA, 3, 4), 1600)
    Condition
      Error in `hp_cycle()`:
      ! `x` has missing values between its first and last value.
      i Fill or remove them before filtering.
    Code
      hp_cycle(letters, 1600)
    Condition
      Error in `hp_cycle()`:
      ! `x` must be a numeric vector, not a character vector.
    Code
      hp_cycle(c(1, 2), 1600)
    Condition
      Error in `hp_cycle()`:
      ! `x` must have at least 3 non-missing values.
    Code
      hamilton_cycle(ag_data$GDP)
    Condition
      Error in `hamilton_cycle()`:
      ! `h` is missing, with no default.
      i Hamilton (2018) uses `h = 2, p = 1` for annual, `h = 8, p = 4` for quarterly and `h = 24, p = 12` for monthly data.
    Code
      hamilton_cycle(ag_data$GDP, h = 8)
    Condition
      Error in `hamilton_cycle()`:
      ! `p` is missing, with no default.
      i Hamilton (2018) uses `h = 2, p = 1` for annual, `h = 8, p = 4` for quarterly and `h = 24, p = 12` for monthly data.
    Code
      hamilton_cycle(ag_data$GDP, h = 0, p = 4)
    Condition
      Error in `hamilton_cycle()`:
      ! `h` must be a positive whole number, not 0.
    Code
      hamilton_cycle(1:10, h = 8, p = 4)
    Condition
      Error in `hamilton_cycle()`:
      ! `x` is too short for `h = 8` and `p = 4`.
      i It needs more than 16 observations; it has 10.


# hp_filter() validates its arguments

    Code
      hp_filter(cbind(1:5, 1:5), 1600)
    Condition
      Error in `hp_filter()`:
      ! `x` must be a numeric vector or a one-column matrix.
      x It is a matrix with 2 columns.
      i Filter each column separately.
    Code
      hp_filter(letters, 1600)
    Condition
      Error in `hp_filter()`:
      ! `x` must be a numeric vector or a one-column matrix.
      x It is a character vector.
    Code
      hp_filter(c(1, NA, 3, 4), 1600)
    Condition
      Error in `hp_filter()`:
      ! `x` must not contain missing or infinite values.
      i Remove them before filtering, e.g. with `stats::na.omit()`.
    Code
      hp_filter(c(1, 2), 1600)
    Condition
      Error in `hp_filter()`:
      ! `x` must have at least 3 observations.
      x It has 2.
    Code
      hp_filter(1:10)
    Condition
      Error in `hp_filter()`:
      ! `lambda` is missing, with no default.
      i Typical values are 1600 for quarterly data and, following Ravn and Uhlig (2002), 6.25 for annual and 129600 for monthly data.
    Code
      hp_filter(1:10, -1)
    Condition
      Error in `hp_filter()`:
      ! `lambda` must be a single positive number.
      i Typical values are 1600 for quarterly data and, following Ravn and Uhlig (2002), 6.25 for annual and 129600 for monthly data.
    Code
      hp_filter(1:10, c(1600, 14400))
    Condition
      Error in `hp_filter()`:
      ! `lambda` must be a single positive number.
      i Typical values are 1600 for quarterly data and, following Ravn and Uhlig (2002), 6.25 for annual and 129600 for monthly data.


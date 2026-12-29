# 2SLS stops when the instruments do not identify the model

    Code
      fit_design(list(X = X, Y = matrix(rnorm(n)), C = C, Z = Z))
    Condition
      Error:
      ! The instruments do not identify all coefficients.
      i Use at least as many instruments as endogenous variables, each correlated with the variable it instruments.

# collinear regressors are dropped with a warning

    Code
      fit <- fit_design(des)
    Condition
      Warning:
      Dropped 1 collinear regressor: `copy`.
      i It is a linear combination of other columns in the regression.

---

    Code
      warn_collinear(c("copy", "twin"))
    Condition
      Warning:
      Dropped 2 collinear regressors: `copy` and `twin`.
      i They are linear combinations of other columns in the regression.

# a shock collinear with earlier variables stops the nested fit

    Code
      fit_design(des)
    Condition
      Error:
      ! Shock `FF` is collinear with the variables ordered before it.
      i Remove it from the ordering or check the data.


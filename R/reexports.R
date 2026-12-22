# Generics with methods for the result of lp(). Re-exported so that they
# work after library(lpirfs) alone, without attaching generics or ggplot2.

#' @importFrom generics tidy glance
#' @export
generics::tidy

#' @export
generics::glance

#' @importFrom ggplot2 autoplot
#' @export
ggplot2::autoplot

# Generics from stats and utils that the methods extend.
#' @importFrom stats coef confint formula model.frame nobs vcov
#' @importFrom utils .DollarNames
#' @importFrom rlang .data
NULL

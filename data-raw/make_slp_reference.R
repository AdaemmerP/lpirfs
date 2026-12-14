# Reference values for smooth local projections (Barnichon and Brownlees
# 2019, Review of Economics and Statistics 101(3), 522-530).
#
# Source: the authors' replication files, Harvard Dataverse
# doi:10.7910/DVN/8KQJBJ (version 1.2, CC0 1.0), folder smooth_lproj with
# the R code (R/lproj.R, R/demo.R, data R/us_macro.tab) and the Matlab code
# (Matlab/locproj.m, Matlab/locproj_conf.m). Both run unchanged: lproj.R is
# sourced, locproj.m and locproj_conf.m run in GNU Octave (with the Octave
# package statistics for norminv()).
#
# 1. demo.R: the response of GDP growth (yg) to the interest rate (ir),
#    identified by the controls yg and pi in t and 4 lags of yg, pi and ir,
#    horizons 1 to 20, penalty order r = 2, 13 values of lambda, 5-fold
#    cross-validation with lproj.cv(). Stored: the response for every
#    lambda (one standard deviation of the shock), the cross-validation
#    errors, the chosen index and the standard deviation of the shock.
#
# 2. Standard errors of the smooth response at the chosen lambda:
#    a) locproj.m and locproj_conf.m in Octave with the same lambda in both
#       calls, so that residuals and bread belong to the same estimate.
#       Their penalty is lambda * P without the factor TS of lproj.R, so
#       they get lambda * TS. locproj_conf.m sums the scores of the shock
#       dates t <= T - HR - 1 only; the stored value is that number.
#    b) The sandwich of Barnichon and Brownlees (2019, p. 525) on the
#       stacked design matrix of lproj(): bread (X'X + lambda TS P)^{-1},
#       meat Newey-West with Bartlett weights and H = 20 lags on the scores
#       summed per shock date, over all dates.
#    Both in units of the shock variable (lproj's mul, before multiplying
#    by the standard deviation).
#
# Run from the package root:
#
#   Rscript data-raw/make_slp_reference.R <path>/smooth_lproj
#
# Writes tests/testthat/fixtures/slp_reference.rds.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1 || !file.exists(file.path(args[1], "R", "lproj.R"))) {
  stop("Usage: Rscript data-raw/make_slp_reference.R <path to smooth_lproj>")
}
octave <- Sys.which("octave-cli")
if (!nzchar(octave)) stop("octave-cli not found.")
src <- normalizePath(args[1])

# 1. demo.R --------------------------------------------------------------------

# The steps of demo.R up to the cross-validation, without its plots.
source(file.path(src, "R", "lproj.R"))
env <- new.env()
load(file.path(src, "R", "us_macro.tab"), envir = env)
us_macro <- env$us_macro

P  <- 4
h1 <- 1
H  <- 20
y <- us_macro$yg
x <- us_macro$ir
w <- cbind(us_macro$yg, us_macro$pi,
           lagmatrix(cbind(us_macro$yg, us_macro$pi, us_macro$ir), P))
lambda <- c(0.0001, 0.01, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 1.0, 9,
            10) / 1000
LPdata <- na.omit(cbind(y, x, w))
w <- LPdata[, 3:ncol(LPdata)]
y <- LPdata[, 1]
x <- LPdata[, 2]

ir.smooth <- lproj(y = y, x = x, w = w, const = TRUE, type = "smooth", H = H,
                   h1 = h1, r = 2, lambda = lambda, trace = 0)
ir.smooth <- lproj.cv(ir.smooth, 5, trace = 0)

demo <- list(
  lambda  = lambda,
  ir      = ir.smooth$ir,        # (H + 1) x 13, one standard deviation
  rss     = ir.smooth$rss,
  idx_opt = ir.smooth$idx.opt,
  delta   = ir.smooth$delta,
  TS      = ir.smooth$TS,
  T       = ir.smooth$T
)

# 2b. Stacked sandwich -------------------------------------------------------------

l_opt <- lambda[demo$idx_opt]
s <- lproj(y = y, x = x, w = w, const = TRUE, type = "smooth", H = H,
           h1 = h1, r = 2, lambda = l_opt, trace = 0)
X <- as.matrix(s$X)
bread <- solve(crossprod(X) + l_opt * s$TS * as.matrix(s$P))
u <- drop(s$Y - X %*% s$theta[, 1])
scores <- rowsum(X * u, s$IDX[, 1])
dates <- as.integer(rownames(scores))
G <- matrix(0, max(dates), ncol(X))
G[dates, ] <- scores
meat <- crossprod(G)
for (l in seq_len(H)) {
  Gl <- crossprod(G[(l + 1):nrow(G), ], G[seq_len(nrow(G) - l), ])
  meat <- meat + (1 - l / (H + 1)) * (Gl + t(Gl))
}
V <- bread %*% meat %*% bread
basis <- as.matrix(s$basis)
stacked <- list(
  lambda = l_opt,
  mul    = s$mul[, 1],
  se     = sqrt(diag(basis %*% V[seq_len(s$XS), seq_len(s$XS)] %*% t(basis)))
)

# 2a. locproj_conf.m in Octave ----------------------------------------------------

work <- tempfile("slp_octave")
dir.create(work)
utils::write.table(cbind(y, x, w), file.path(work, "data.csv"), sep = ",",
                   row.names = FALSE, col.names = FALSE)
writeLines(c(
  "pkg load statistics",
  sprintf("addpath('%s');", file.path(src, "Matlab")),
  "d = dlmread('data.csv', ',');",
  "y = d(:, 1); x = d(:, 2); w = d(:, 3:end);",
  sprintf("lambda = %.17g;", l_opt * s$TS),
  sprintf("obj = locproj(y, x, w, %d, %d, 'smooth', 2, lambda);", h1, H),
  sprintf("obj = locproj_conf(obj, %d, lambda);", H),
  "dlmwrite('ster.csv', obj.ster, 'precision', '%.17g');",
  "dlmwrite('mul.csv', obj.B * obj.theta(1:obj.K), 'precision', '%.17g');",
  "dlmwrite('dims.csv', [obj.T obj.HR], 'precision', '%.17g');"
), file.path(work, "run.m"))
old <- setwd(work)
status <- system2(octave, c("--no-gui", "--quiet", "run.m"), stdout = TRUE,
                  stderr = TRUE)
setwd(old)
if (!file.exists(file.path(work, "ster.csv"))) {
  stop("Octave failed:\n", paste(status, collapse = "\n"))
}
dims <- drop(as.matrix(utils::read.csv(file.path(work, "dims.csv"),
                                       header = FALSE)))
octave_conf <- list(
  lambda      = l_opt,
  lambda_m    = l_opt * s$TS,
  ster        = drop(as.matrix(utils::read.csv(file.path(work, "ster.csv"),
                                               header = FALSE))),
  mul         = drop(as.matrix(utils::read.csv(file.path(work, "mul.csv"),
                                               header = FALSE))),
  # locproj_conf.m sums the scores of the dates t <= T - HR - 1
  last_date   = unname(dims[1] - dims[2] - 1),
  octave      = system2(octave, "--version", stdout = TRUE)[1]
)

saveRDS(list(demo = demo, stacked = stacked, octave = octave_conf),
        "tests/testthat/fixtures/slp_reference.rds", version = 2)

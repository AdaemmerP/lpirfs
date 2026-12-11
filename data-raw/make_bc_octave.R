# Reference values for the bias correction of Herbst and Johannsen (2024,
# Journal of Econometrics 240(1), 105655) from the code of Montiel Olea,
# Plagborg-Moller, Qian and Wolf (2026, NBER Macroeconomics Annual 40,
# 111-152), github.com/ckwolf92/lp_var_nberma (MIT license).
#
# The folder _estim runs unchanged in GNU Octave: ir_estim.m with
# estimator 'lp' builds the controls w (the variables ordered before the
# innovation in t and p lags of all variables), estimates each horizon with
# lp_ir_estim.m and linreg.m, and corrects with lp_biascorr.m. The code
# calls lagmatrix() from Matlab's Econometrics Toolbox, which Octave lacks;
# the script adds it with Matlab's documented behaviour (the lags of all
# columns, grouped by lag, padded with NaN). The Octave package statistics
# provides norminv().
#
# Cases: Jorda's data (interest_rules_var_data: GDP_gap, Infl, FF) and
# us_macro (yg, pi, ir), p = 4 lags, horizons 0 to 20, every response
# (resp_ind) to every innovation (innov_ind), with bias_corr true and
# false. innov_ind = 1 is an observed shock with the lags of all variables
# as controls; innov_ind > 1 is recursive identification with controls.
#
# Run from the package root:
#
#   Rscript data-raw/make_bc_octave.R <path>/lp_var_nberma
#
# Writes tests/testthat/fixtures/bc_octave.rds: per data set the variables
# and two 9 x 21 matrices (rows "response:innovation", columns horizons
# 0 to 20), corrected and uncorrected.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1 ||
    !file.exists(file.path(args[1], "_estim", "lp_biascorr.m"))) {
  stop("Usage: Rscript data-raw/make_bc_octave.R <path to lp_var_nberma>")
}
octave <- Sys.which("octave-cli")
if (!nzchar(octave)) stop("octave-cli not found.")

env <- new.env()
load("data/interest_rules_var_data.RData", envir = env)
load("data/us_macro.rda", envir = env)
cases <- list(
  jorda    = list(data = env$interest_rules_var_data,
                  vars = c("GDP_gap", "Infl", "FF")),
  us_macro = list(data = env$us_macro, vars = c("yg", "pi", "ir"))
)
p <- 4
H <- 20

work <- tempfile("bc_octave")
dir.create(file.path(work, "shim"), recursive = TRUE)
estim <- file.path(work, "_estim")
dir.create(estim)
invisible(file.copy(list.files(file.path(args[1], "_estim"), full.names = TRUE), estim,
          recursive = TRUE))
writeLines(c(
  "function YLag = lagmatrix(Y, lags)",
  "  [T, n] = size(Y);",
  "  YLag = NaN(T, n * numel(lags));",
  "  for j = 1:numel(lags)",
  "    L = lags(j);",
  "    cols = (j - 1) * n + (1:n);",
  "    if L >= 0",
  "      YLag((L + 1):T, cols) = Y(1:(T - L), :);",
  "    else",
  "      YLag(1:(T + L), cols) = Y((1 - L):T, :);",
  "    end",
  "  end",
  "end"
), file.path(work, "shim", "lagmatrix.m"))

# Full precision in the data files
write_data <- function(x, file) {
  lines <- apply(x, 1, function(r) paste(sprintf("%.17g", r), collapse = ","))
  writeLines(lines, file)
}

run_case <- function(name) {
  case <- cases[[name]]
  write_data(as.matrix(case$data[case$vars]), file.path(work, "data.csv"))
  writeLines(c(
    "pkg load statistics",
    "addpath('shim'); addpath('_estim');",
    "Y = dlmread('data.csv', ',');",
    "for bc = [true false]",
    sprintf("  out = zeros(9, %d); r = 0;", H + 1),
    "  for resp = 1:3",
    "    for innov = 1:3",
    "      r = r + 1;",
    sprintf(paste0("      out(r, :) = ir_estim(Y, %d, 0:%d, 'resp_ind', resp, ",
                   "'innov_ind', innov, 'estimator', 'lp', 'bias_corr', bc);"),
            p, H),
    "    end",
    "  end",
    "  dlmwrite(sprintf('irf_%d.csv', bc), out, 'precision', '%.17g');",
    "end"
  ), file.path(work, "run.m"))
  old <- setwd(work)
  on.exit(setwd(old))
  unlink(c("irf_0.csv", "irf_1.csv"))
  status <- system2(octave, c("--no-gui", "--quiet", "run.m"), stdout = TRUE,
                    stderr = TRUE)
  if (!file.exists("irf_1.csv")) {
    stop("Octave failed:\n", paste(status, collapse = "\n"))
  }
  read <- function(f) {
    m <- unname(as.matrix(utils::read.csv(f, header = FALSE)))
    dimnames(m) <- list(
      paste(rep(case$vars, each = 3), rep(case$vars, 3), sep = ":"),
      paste0("h", 0:H)
    )
    m
  }
  list(vars = case$vars, corrected = read("irf_1.csv"),
       ols = read("irf_0.csv"))
}

out <- lapply(stats::setNames(names(cases), names(cases)), run_case)
out$settings <- list(
  lags = p, horizons = H,
  source = "github.com/ckwolf92/lp_var_nberma, _estim/ir_estim.m",
  octave = system2(octave, "--version", stdout = TRUE)[1]
)
saveRDS(out, "tests/testthat/fixtures/bc_octave.rds", version = 2)

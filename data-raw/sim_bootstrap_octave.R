# The AR(1) design of Table I of Montiel Olea and Plagborg-Moller (2021,
# Econometrica 89(4), 1789-1823, p. 1797) with the i.i.d. recursive VAR
# bootstrap, run with the authors' unchanged code in GNU Octave
# (github.com/jm4474/Lag-augmented_LocalProjections, MIT license, commit
# 02e8e65): simulations/run_sim_ar1.m with dgp.type = 'homosk' draws
# i.i.d. standard normal innovations and uses homoskedastic standard errors
# and the i.i.d. bootstrap (var_boot.m with homosk = true). Their paper
# reports only the wild bootstrap; this run gives the i.i.d. counterpart of
# the column LP-LA_b to compare with lp() (data-raw/sim_bootstrap.R).
#
# As in run_sim_ar1.m: y_t = rho y_{t-1} + u_t with y_0 = 0 (sim_garch.m
# without GARCH and filter()), T = 240, p = 1, horizons 1, 6, 12, 36 and 60,
# 90% percentile-t intervals from ir_estim.m with lag_aug = true,
# bootstrap = 'var', boot_lag_aug = false, se_homosk = true. The authors use
# 5000 repetitions with 2000 bootstrap draws; to keep the run time near an
# hour, this script uses 500 repetitions with 1000 draws per rho, with
# Octave's own random numbers (rng(seed, 'twister')).
#
# lagmatrix.m (Econometrics Toolbox of Matlab) and dlyap.m (Control System
# Toolbox) are added as in data-raw/make_boot_octave.R.
#
# Run from the package root (about 45 minutes with four processes):
#
#   Rscript data-raw/sim_bootstrap_octave.R <path>/Lag-augmented_LocalProjections
#
# Writes tests/testthat/fixtures/boot_sim_octave.rds.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1 ||
    !file.exists(file.path(args[1], "functions", "ir_estim.m"))) {
  stop("Usage: Rscript data-raw/sim_bootstrap_octave.R ",
       "<path to Lag-augmented_LocalProjections>")
}
octave <- Sys.which("octave-cli")
if (!nzchar(octave)) stop("octave-cli not found.")

rhos <- c(0, 0.5, 0.95, 1)
horzs <- c(1, 6, 12, 36, 60)
reps <- 500
boot_num <- 1000
seed <- 202007251

work <- tempfile("boot_sim_octave")
dir.create(work)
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
), file.path(work, "lagmatrix.m"))
writeLines(c(
  "function X = dlyap(A, Q)",
  "  np = size(A, 1);",
  "  X = reshape((eye(np^2) - kron(A, A)) \\ Q(:), np, np);",
  "end"
), file.path(work, "dlyap.m"))

run_rho <- function(i) {
  script <- file.path(work, sprintf("run_%d.m", i))
  out <- file.path(work, sprintf("cis_%d.csv", i))
  writeLines(c(
    "pkg load statistics",
    sprintf("addpath('%s'); addpath('%s');",
            normalizePath(file.path(args[1], "functions")), work),
    sprintf("rng(%d, 'twister');", seed + i),
    sprintf("rho = %.17g; T = 240; horzs = [%s]; reps = %d;", rhos[i],
            paste(horzs, collapse = " "), reps),
    "lower = zeros(reps, numel(horzs)); upper = lower;",
    "for r = 1:reps",
    "  U = sim_garch(1, 0, 0, T);",
    "  Y = filter(1, [1 -rho], U);",
    "  [~, ~, ~, cb] = ir_estim(Y, 1, horzs, 'estimator', 'lp', 'lag_aug', true, ...",
    "    'bias_corr', true, 'se_homosk', true, 'no_const', false, 'alpha', 0.1, ...",
    sprintf("    'bootstrap', 'var', 'boot_lag_aug', false, 'boot_num', %d);",
            boot_num),
    "  lower(r, :) = cb(1, :, 3); upper(r, :) = cb(2, :, 3);",
    "end",
    sprintf("dlmwrite('%s', [lower, upper], 'precision', '%%.17g');", out)
  ), script)
  system2(octave, c("--no-gui", "--quiet", script), stdout = FALSE,
          stderr = FALSE)
  if (!file.exists(out)) stop("Octave failed for rho = ", rhos[i])
  m <- as.matrix(utils::read.csv(out, header = FALSE))
  k <- length(horzs)
  lower <- m[, seq_len(k)]
  upper <- m[, k + seq_len(k)]
  truth <- rhos[i]^horzs
  data.frame(
    rho = rhos[i],
    h = horzs,
    coverage = colMeans(lower <= rep(truth, each = reps) &
                          rep(truth, each = reps) <= upper),
    median_length = apply(upper - lower, 2, stats::median)
  )
}

results <- parallel::mclapply(seq_along(rhos), run_rho,
                              mc.cores = length(rhos))
results <- do.call(rbind, results)
print(results)
saveRDS(list(results = results, reps = reps, boot_num = boot_num,
             seed = seed,
             source = "github.com/jm4474/Lag-augmented_LocalProjections@02e8e65",
             octave = system2(octave, "--version", stdout = TRUE)[1]),
        "tests/testthat/fixtures/boot_sim_octave.rds", version = 2)

# Reference values for the bootstrap of lp(inference = "bootstrap") from
# the unchanged code of two papers, run in GNU Octave with the random
# numbers drawn in R:
#
# 1. Montiel Olea, Plagborg-Moller, Qian and Wolf (2026, NBER
#    Macroeconomics Annual 40, 111-152), github.com/ckwolf92/lp_var_nberma
#    (MIT license), folder _estim: var_ir_estim.m (VAR with the Pope
#    correction of var_biascorr.m, Cholesky shock), var_boot.m with block
#    length 1 (whole residual vectors drawn i.i.d. and recentred),
#    ir_estim.m on each bootstrap sample (local projections with
#    heteroskedasticity-robust standard errors, with or without the bias
#    correction of Herbst and Johannsen 2024) and boot_ci.m (percentile-t).
#    ir_estim.m applies the Pope correction to the bootstrap VAR only when
#    it also corrects the local projections; lp() always corrects the VAR.
#    The driver below therefore calls these functions itself, with the VAR
#    corrected in both cases. With the correction, ir_estim.m's own
#    bootstrap is run as well and must give the same bands.
#
# 2. Montiel Olea and Plagborg-Moller (2021, Econometrica 89(4),
#    1789-1823), github.com/jm4474/Lag-augmented_LocalProjections (MIT
#    license, commit 02e8e65), folder functions: ir_estim.m with
#    lag_aug = true, bias_corr = true, se_homosk = true, bootstrap = 'var'
#    and boot_lag_aug = false. The local projection regresses on all
#    variables in t and p lags, the response is to the reduced-form
#    innovation of the last variable, the bootstrap VAR has p lags and the
#    Pope correction, and var_boot.m with homosk = true draws whole
#    residual vectors i.i.d. This is lp() with recursive(), the shock
#    ordered last, lags = p and vcov = "iid".
#
# Random numbers: R draws them as lp() does (per VAR, first the B initial
# blocks, then the residual indices of all replications, with
# sample.int()). The function files randi.m and randn.m, first on Octave's
# path, hand them to the unchanged code in the order of the replications;
# randn.m stops, because no scheme here uses it. Further function files:
# lagmatrix.m (Econometrics Toolbox of Matlab; as in make_bc_octave.R) and
# dlyap.m (Control System Toolbox), with the formula that var_biascorr.m
# gives as a comment. Octave's quantile() uses Matlab's method, R's
# type = 5.
#
# Cases, horizons 0 to 12, B = 200, bands at 90 and 68 percent:
#   primer_recursive  Jorda's data (GDP_gap, Infl, FF), p = 4, every
#                     response to every Cholesky shock, one VAR; with and
#                     without the bias correction of the local projections
#   primer_observed   the same data, GDP_gap as observed shock with the
#                     other variables as controls: one VAR per outcome
#   mopm_jorda        Jorda's data, p = 4, every response to FF
#   mopm_ar1          an AR(1) with coefficient 0.95 and T = 240 as in
#                     Table I of Montiel Olea and Plagborg-Moller (2021),
#                     p = 1
#
# var_ir.m of Montiel Olea and Plagborg-Moller (2021) starts at horizon 1
# and leaves the pseudo-truth at h = 0 at zero; their paper reports h >= 1.
#
# Run from the package root:
#
#   Rscript data-raw/make_boot_octave.R <path>/lp_var_nberma \
#     <path>/Lag-augmented_LocalProjections
#
# Writes tests/testthat/fixtures/boot_octave.rds.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2 ||
    !file.exists(file.path(args[1], "_estim", "var_boot.m")) ||
    !file.exists(file.path(args[2], "functions", "var_boot.m"))) {
  stop("Usage: Rscript data-raw/make_boot_octave.R <path to lp_var_nberma> ",
       "<path to Lag-augmented_LocalProjections>")
}
octave <- Sys.which("octave-cli")
if (!nzchar(octave)) stop("octave-cli not found.")

env <- new.env()
load("data/interest_rules_var_data.RData", envir = env)
jorda <- env$interest_rules_var_data
vars <- c("GDP_gap", "Infl", "FF")
H <- 12
B <- 200
alphas <- c(0.10, 0.32)
keep <- 10 # replications whose estimates are stored
keep_data <- 3 # replications whose bootstrap data are stored

# AR(1) data as in run_sim_ar1.m: y_t = 0.95 y_{t-1} + u_t, y_0 = 0
set.seed(240)
ar1 <- data.frame(y = as.numeric(stats::filter(stats::rnorm(240), 0.95,
                                               method = "recursive")))

# Draws of lp(): per VAR (in the order of the outcomes for an observed
# shock), B first rows of the initial blocks and B columns of residual
# indices, both 0-based.
draws <- function(seed, n_res, groups) {
  set.seed(seed)
  lapply(seq_len(groups), function(g) {
    init <- sample.int(n_res + 1L, B, replace = TRUE) - 1L
    idx <- sample.int(n_res, n_res * B, replace = TRUE) - 1L
    list(init = init, idx = matrix(idx, n_res, B))
  })
}
fingerprint <- function(d) {
  lapply(d, function(g) list(init = g$init, idx = colSums(g$idx)))
}

work <- tempfile("boot_octave")
dir.create(file.path(work, "shim"), recursive = TRUE)
for (code in c("primer", "mopm")) {
  from <- if (code == "primer") file.path(args[1], "_estim") else
    file.path(args[2], "functions")
  dir.create(file.path(work, code))
  invisible(file.copy(list.files(from, pattern = "\\.m$", full.names = TRUE),
                      file.path(work, code)))
}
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
writeLines(c(
  "function X = dlyap(A, Q)",
  "  % Formula in the comment of var_biascorr.m",
  "  np = size(A, 1);",
  "  X = reshape((eye(np^2) - kron(A, A)) \\ Q(:), np, np);",
  "end"
), file.path(work, "shim", "dlyap.m"))
# randi(imax): first row of the initial block of the next replication;
# randi([0, imax], m, 1) (Primer, 0-based) or randi(imax, m, 1) (Montiel
# Olea and Plagborg-Moller, 1-based): the residual indices of the current
# one.
writeLines(c(
  "function r = randi(imax, varargin)",
  "  global BOOT_INIT BOOT_IDX BOOT_B",
  "  if isempty(varargin)",
  "    BOOT_B = BOOT_B + 1;",
  "    if imax ~= size(BOOT_IDX, 1) + 1, error('randi: initial block'); end",
  "    r = BOOT_INIT(BOOT_B) + 1;",
  "  else",
  "    m = varargin{1};",
  "    if m ~= size(BOOT_IDX, 1), error('randi: residuals'); end",
  "    if numel(imax) == 2",
  "      if any(imax ~= [0, m - 1]), error('randi: range'); end",
  "      r = BOOT_IDX(:, BOOT_B);",
  "    else",
  "      if imax ~= m, error('randi: range'); end",
  "      r = BOOT_IDX(:, BOOT_B) + 1;",
  "    end",
  "  end",
  "end"
), file.path(work, "shim", "randi.m"))
writeLines(c(
  "function r = randn(varargin)",
  "  error('randn: not part of the i.i.d. bootstrap');",
  "end"
), file.path(work, "shim", "randn.m"))

# One bootstrap with the given draws: pseudo-truth, estimates in the data,
# the first `keep` bootstrap estimates and standard errors, the bootstrap
# data of the first `keep_data` replications and the percentile-t bands.
# `boot_var` builds the bootstrap VAR, `boot_data` one bootstrap sample.
writeLines(c(
  "function out = boot_case(Y, p, horzs, opts, boot_var, boot_data, alphas, keep, keep_data)",
  "  global BOOT_INIT BOOT_IDX BOOT_B",
  "  BOOT_B = 0;",
  "  B = numel(BOOT_INIT);",
  "  [pseudo, A, res] = boot_var(Y);",
  "  [irs, ses] = ir_estim(Y, p, horzs, opts{:});",
  "  est = zeros(B, numel(horzs)); se = est;",
  "  data = zeros(size(Y, 1), size(Y, 2), keep_data);",
  "  for b = 1:B",
  "    Yb = boot_data(A, res, Y);",
  "    if b <= keep_data, data(:, :, b) = Yb; end",
  "    [est(b, :), se(b, :)] = ir_estim(Yb, p, horzs, opts{:});",
  "  end",
  "  if BOOT_B ~= B, error('draws not used up'); end",
  "  ci = zeros(2, numel(horzs), numel(alphas));",
  "  for a = 1:numel(alphas)",
  "    cis = boot_ci(pseudo, irs, ses, est, se, alphas(a));",
  "    ci(:, :, a) = cis(:, :, 3);",
  "  end",
  "  out = struct('pseudo', pseudo, 'irs', irs, 'ses', ses, ...",
  "               'est', est(1:keep, :), 'se', se(1:keep, :), 'data', data, 'ci', ci);",
  "end"
), file.path(work, "shim", "boot_case.m"))

write_matrix <- function(x, file) {
  x <- as.matrix(x)
  lines <- apply(x, 1, function(r) paste(sprintf("%.17g", r), collapse = ","))
  writeLines(lines, file.path(work, file))
}
read_matrix <- function(file) {
  unname(as.matrix(utils::read.csv(file.path(work, file), header = FALSE)))
}

# Runs one Octave session; `runs` is a list of (resp, innov, bc, group).
# Octave lines that define, per run, the bootstrap VAR and the options.
run_octave <- function(code, Y, d, p, runs, setup) {
  write_matrix(Y, "data.csv")
  for (g in seq_along(d)) {
    write_matrix(t(d[[g]]$init), sprintf("init_%d.csv", g))
    write_matrix(d[[g]]$idx, sprintf("idx_%d.csv", g))
  }
  lines <- c(
    "pkg load statistics",
    sprintf("addpath('%s'); addpath('shim');", code),
    "global BOOT_INIT BOOT_IDX BOOT_B",
    "Y = dlmread('data.csv', ',');",
    sprintf("p = %d; horzs = 0:%d; alphas = [%s];", p, H,
            paste(alphas, collapse = " ")),
    sprintf("keep = %d; keep_data = %d;", keep, keep_data)
  )
  for (r in seq_along(runs)) {
    run <- runs[[r]]
    lines <- c(lines,
      sprintf("BOOT_INIT = dlmread('init_%d.csv', ','); BOOT_IDX = dlmread('idx_%d.csv', ',');",
              run$group, run$group),
      sprintf("resp = %d; innov = %d; bc = %s;", run$resp, run$innov,
              tolower(run$bc)),
      setup,
      "out = boot_case(Y, p, horzs, opts, boot_var, boot_data, alphas, keep, keep_data);",
      sprintf("dlmwrite('pseudo_%d.csv', [out.pseudo; out.irs; out.ses], 'precision', '%%.17g');", r),
      sprintf("dlmwrite('est_%d.csv', out.est, 'precision', '%%.17g');", r),
      sprintf("dlmwrite('se_%d.csv', out.se, 'precision', '%%.17g');", r),
      sprintf("dlmwrite('ci_%d.csv', reshape(out.ci, 2, []), 'precision', '%%.17g');", r),
      sprintf("dlmwrite('data_%d.csv', reshape(out.data, size(Y, 1), []), 'precision', '%%.17g');", r),
      # The authors' own bootstrap in ir_estim.m, where it is the same
      "if own_check",
      "  BOOT_B = 0;",
      "  [~, ~, ~, cb] = ir_estim(Y, p, horzs, opts{:}, own_opts{:}, 'bootstrap', 'var', ...",
      "                           'boot_num', numel(BOOT_INIT), 'alpha', alphas(1));",
      sprintf("  dlmwrite('own_%d.csv', cb(:, :, 3), 'precision', '%%.17g');", r),
      "end"
    )
  }
  writeLines(lines, file.path(work, "run.m"))
  unlink(list.files(work, pattern = "^(pseudo|est|se|ci|data|own)_",
                    full.names = TRUE))
  old <- setwd(work)
  on.exit(setwd(old))
  status <- system2(octave, c("--no-gui", "--quiet", "run.m"), stdout = TRUE,
                    stderr = TRUE)
  if (!file.exists(sprintf("ci_%d.csv", length(runs)))) {
    stop("Octave failed:\n", paste(status, collapse = "\n"))
  }
  setwd(old)
  n <- ncol(Y)
  # The bootstrap data depend only on the VAR: stored with its first run
  first <- !duplicated(vapply(runs, `[[`, numeric(1), "group"))
  lapply(seq_along(runs), function(r) {
    pse <- read_matrix(sprintf("pseudo_%d.csv", r))
    ci <- read_matrix(sprintf("ci_%d.csv", r))
    ci <- array(ci, c(2, H + 1, length(alphas)))
    out <- list(
      resp = runs[[r]]$resp, innov = runs[[r]]$innov, bc = runs[[r]]$bc,
      pseudo = pse[1, ], estimate = pse[2, ], std.error = pse[3, ],
      est = read_matrix(sprintf("est_%d.csv", r)),
      se = read_matrix(sprintf("se_%d.csv", r)),
      group = runs[[r]]$group,
      data = if (first[r]) array(read_matrix(sprintf("data_%d.csv", r)),
                                 c(nrow(Y), n, keep_data)),
      lower = ci[1, , ], upper = ci[2, , ]
    )
    colnames(out$lower) <- colnames(out$upper) <- paste0("alpha", alphas)
    own <- file.path(work, sprintf("own_%d.csv", r))
    if (file.exists(own)) {
      own <- read_matrix(sprintf("own_%d.csv", r))
      out$own_bootstrap <- max(abs(own - ci[, , 1]))
    }
    out
  })
}

# Primer: the bootstrap VAR with the Pope correction in both cases
primer_setup <- c(
  "opts = {'resp_ind', resp, 'innov_ind', innov, 'estimator', 'lp', 'bias_corr', bc};",
  "own_opts = {}; own_check = bc;",
  "boot_var = @(Y) primer_var(Y, innov, p, horzs, resp);",
  "boot_data = @(A, res, Y) var_boot(A, res, Y, p, 1, false);"
)
writeLines(c(
  "function [pseudo, A, res] = primer_var(Y, innov, p, horzs, resp)",
  "  [irs_var, ~, A, ~, res] = var_ir_estim(Y, innov, p, horzs, true, false, false);",
  "  pseudo = irs_var(resp, :);",
  "end"
), file.path(work, "shim", "primer_var.m"))

# Montiel Olea and Plagborg-Moller (2021): the bootstrap VAR as in their
# ir_estim.m with boot_lag_aug = false
mopm_setup <- c(
  paste0("opts = {'resp_var', resp, 'innov', innov, 'estimator', 'lp', ",
         "'lag_aug', true, 'bias_corr', true, 'se_homosk', true};"),
  "own_opts = {'boot_lag_aug', false}; own_check = true;",
  "boot_var = @(Y) mopm_var(Y, innov, p, horzs, resp);",
  "boot_data = @(A, res, Y) var_boot(A, res, Y, p, true, false);"
)
writeLines(c(
  "function [pseudo, A, res] = mopm_var(Y, innov, p, horzs, resp)",
  "  [irs_var, ~, A, res] = var_ir_estim(Y, p, p, horzs, true, true, false);",
  "  pseudo = reshape(irs_var(resp, innov, :), 1, []);",
  "end"
), file.path(work, "shim", "mopm_var.m"))

Y <- as.matrix(jorda[vars])
p <- 4
n_res <- nrow(Y) - p
seeds <- c(primer_recursive = 101, primer_observed = 102, mopm_jorda = 103,
           mopm_ar1 = 104)

out <- list()

d <- draws(seeds[["primer_recursive"]], n_res, 1)
runs <- list()
for (bc in c(TRUE, FALSE)) for (resp in 1:3) for (innov in 1:3) {
  runs[[length(runs) + 1]] <- list(resp = resp, innov = innov, bc = bc,
                                   group = 1)
}
out$primer_recursive <- list(
  vars = vars, lags = p, seed = seeds[["primer_recursive"]],
  draws = fingerprint(d), runs = run_octave("primer", Y, d, p, runs,
                                            primer_setup)
)

# One VAR per outcome, in the order of the outcomes
d <- draws(seeds[["primer_observed"]], n_res, 3)
runs <- list()
for (bc in c(TRUE, FALSE)) for (resp in 1:3) {
  runs[[length(runs) + 1]] <- list(resp = resp, innov = 1, bc = bc,
                                   group = resp)
}
out$primer_observed <- list(
  vars = vars, lags = p, seed = seeds[["primer_observed"]],
  draws = fingerprint(d), runs = run_octave("primer", Y, d, p, runs,
                                            primer_setup)
)

d <- draws(seeds[["mopm_jorda"]], n_res, 1)
runs <- lapply(1:3, function(resp) {
  list(resp = resp, innov = 3, bc = FALSE, group = 1)
})
out$mopm_jorda <- list(
  vars = vars, lags = p, seed = seeds[["mopm_jorda"]],
  draws = fingerprint(d), runs = run_octave("mopm", Y, d, p, runs, mopm_setup)
)

Y1 <- as.matrix(ar1)
d <- draws(seeds[["mopm_ar1"]], nrow(Y1) - 1, 1)
out$mopm_ar1 <- list(
  vars = "y", lags = 1, seed = seeds[["mopm_ar1"]], data = ar1,
  draws = fingerprint(d),
  runs = run_octave("mopm", Y1, d, 1,
                    list(list(resp = 1, innov = 1, bc = FALSE, group = 1)),
                    mopm_setup)
)

own <- unlist(lapply(out, function(x) {
  unlist(lapply(x$runs, `[[`, "own_bootstrap"))
}))
cat(sprintf("Largest difference to the authors' own bootstrap: %.2e (%d runs)\n",
            max(own), length(own)))
if (max(own) > 1e-12) stop("The driver differs from ir_estim.m's bootstrap.")

out$settings <- list(
  horizons = H, reps = B, alphas = alphas, keep = keep,
  source = c(
    primer = "github.com/ckwolf92/lp_var_nberma, _estim",
    mopm = "github.com/jm4474/Lag-augmented_LocalProjections@02e8e65, functions"
  ),
  octave = system2(octave, "--version", stdout = TRUE)[1]
)
saveRDS(out, "tests/testthat/fixtures/boot_octave.rds", version = 2)

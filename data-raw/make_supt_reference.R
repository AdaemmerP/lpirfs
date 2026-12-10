# Reference values for the plug-in sup-t critical value of Montiel Olea and
# Plagborg-Moller (2019, Algorithm 1).
#
# Source: Matlab code of the authors, github.com/jm4474/Confidence_Bands
# (BSD-3), commit 6cf28bb. Their application estimates the response of
# industrial production to a monetary policy shock in the VAR of Gertler and
# Karadi (2015), 12 lags, horizons 0 to 36, 68% bands:
#   run_gk_iv.m    external instrument identification (their Figure 2)
#   run_gk_chol.m  recursive identification (their Figure 3); the impact
#                  response is zero by assumption and has variance zero
# Both scripts run unchanged in GNU Octave (with the Octave package
# statistics), including their bootstrap and Bayes draws. A wrapper calls each
# script and writes the point estimates, the delta-method covariance matrix
# of the selected impulse response and the bands of SimInference.bands_plugin()
# to CSV files.
#
# Octave's importdata() does not detect the delimiter of the authors' CSV
# files, whose rows end in empty fields; Matlab's does. The wrapper therefore
# puts an importdata.m first on the path that reads a CSV file with one
# header line by dlmread(), with empty fields as NaN. This gives the same
# data as Octave's importdata(file, ',', 1). The authors also call
# lagmatrix() from Matlab's Econometrics Toolbox, which Octave lacks; the
# wrapper adds it with Matlab's documented behaviour: the lags of all
# columns, grouped by lag, padded with NaN.
#
# Run from the package root:
#
#   Rscript data-raw/make_supt_reference.R <path>/Confidence_Bands
#
# Writes
#   tests/testthat/fixtures/supt_gertler_karadi.rds
#     Per identification: the estimate and covariance matrix of the response
#     (37 horizons), the number of model parameters p, and the critical
#     values of the authors (pointwise, plug-in sup-t, Sidak, Bonferroni)
#     with the number of normal draws behind the sup-t value.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1 || !dir.exists(file.path(args[1], "1SimInferenceClass"))) {
  stop("Usage: Rscript data-raw/make_supt_reference.R <path to Confidence_Bands>")
}
octave <- Sys.which("octave-cli")
if (!nzchar(octave)) stop("octave-cli not found.")

# Work on a copy: the scripts use paths relative to their folder.
work <- file.path(tempfile("confidence_bands"))
dir.create(work)
file.copy(list.files(args[1], full.names = TRUE), work, recursive = TRUE)
scripts <- file.path(work, "2Gertler_Karadi_application", "Scripts")

shim <- file.path(work, "octave_shim")
dir.create(shim)
writeLines(c(
  "function out = importdata(file)",
  "  fid = fopen(file, 'r');",
  "  header = fgetl(fid);",
  "  fclose(fid);",
  "  out.data = dlmread(file, ',', 1, 0, 'emptyvalue', NaN);",
  "  out.textdata = strsplit(header, ',');",
  "  out.colheaders = out.textdata;",
  "end"
), file.path(shim, "importdata.m"))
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
), file.path(shim, "lagmatrix.m"))

run_case <- function(script) {
  out <- file.path(work, script)
  dir.create(out)
  wrapper <- sprintf(paste(
    "pkg load statistics;",
    "addpath('%s');",
    "set(0, 'defaultfigurevisible', 'off');",
    "cd('%s');",
    "%s;",
    "out = '%s';",
    "dlmwrite(fullfile(out, 'theta.csv'), Theta(sel)', 'precision', 17);",
    "dlmwrite(fullfile(out, 'sigma.csv'), Sigmahat(sel, sel), 'precision', 17);",
    "dlmwrite(fullfile(out, 'p.csv'), p, 'precision', 17);",
    "dlmwrite(fullfile(out, 'draws.csv'), numdraws_supt, 'precision', 17);",
    "dlmwrite(fullfile(out, 'level.csv'), 1 - signif_level, 'precision', 17);",
    "for j = 1:numel(band_list),",
    "  dlmwrite(fullfile(out, [band_list{j} '.csv']), bands_plugin{j}, 'precision', 17);",
    "end"
  ), shim, scripts, script, out)
  status <- system2(octave, c("--no-gui", "--quiet", "--eval", shQuote(wrapper)))
  if (status != 0) stop("Octave failed on ", script)

  read <- function(f) as.matrix(utils::read.csv(file.path(out, f), header = FALSE))
  theta <- drop(read("theta.csv"))
  sigma <- unname(read("sigma.csv"))
  se <- sqrt(diag(sigma))
  # Critical value of each band from its upper bound, on the horizons with
  # positive variance; the authors drop the others (d > eps).
  keep <- se > .Machine$double.eps
  critical <- vapply(c("Pwise", "supt", "Sidak", "Bonferroni"), function(b) {
    upper <- read(paste0(b, ".csv"))[2, ]
    cv <- (upper[keep] - theta[keep]) / se[keep]
    stopifnot(diff(range(cv)) < 1e-8 * max(cv))
    mean(cv)
  }, numeric(1))

  list(
    estimate = theta,
    sigma    = sigma,
    p        = drop(read("p.csv")),
    level    = drop(read("level.csv")),
    draws    = drop(read("draws.csv")),
    critical = critical
  )
}

reference <- list(
  source = paste("Montiel Olea and Plagborg-Moller (2019), Figures 2 and 3;",
                 "github.com/jm4474/Confidence_Bands, commit 6cf28bb,",
                 "run in", system2(octave, "--version", stdout = TRUE)[1]),
  iv        = run_case("run_gk_iv"),
  recursive = run_case("run_gk_chol")
)

saveRDS(reference, "tests/testthat/fixtures/supt_gertler_karadi.rds",
        version = 2)

for (id in c("iv", "recursive")) {
  r <- reference[[id]]
  cat(id, ": k =", length(r$estimate), " zero variances:",
      sum(diag(r$sigma) <= .Machine$double.eps), "\n")
  print(round(r$critical, 4))
}

# Reference values for the responses to positive and negative monetary
# policy shocks of Tenreyro and Thwaites (2016, American Economic Journal:
# Macroeconomics 8(4), 43-74, Section III.B, Figure 6 and Table 2), from
# the authors' Matlab code run in GNU Octave.
#
# The replication package (code BSD-3-Clause, data CC BY 4.0, copyright
# 2016 American Economic Association) is not part of lpirfs. Its folder
# program-files runs in Octave as it is, except that Octave without the io
# package has no xlsread(): the script reads the sheets of data.xlsx with
# readxl and adds an xlsread() that returns the same cells (numbers, NaN
# for text and empty cells, dates of the sheet romer as Matlab date
# numbers). construct_data.m and generate_shocks.m then build the data and
# the Romer and Romer (2004) shocks, and stlpm2.m estimates
#
#   y(t+h) = tau t + alpha_h + beta+_h max(0, e_t) + beta-_h min(0, e_t)
#            + gamma' x_t + u(t+h),
#
# with x_t one lag of y and of the federal funds rate, for GDP (log level),
# inflation and the federal funds rate, h = 0, ..., 20, with the settings
# of the section "Positive v negative" of runme_aejm_final.m. The
# reference values are the coefficients beta+ and beta- before the scaling
# to a rise of the federal funds rate by one point on impact and before the
# smoothing of the figure.
#
# lp() estimates the same regressions with asymmetry(response =
# "conditional"): the shock without lags, one lag of the outcome and of the
# federal funds rate, a constant and a trend. The script stops unless the
# coefficients agree to a relative 1e-8. It also stores the unconditional
# responses of Goncalves, Herrera, Kilian and Pesavento (2021) to shocks of
# plus and minus one point, for the Replications article.
#
# Run from the package root:
#
#   Rscript data-raw/make_tt_reference.R <path>/program-files
#
# Writes tests/testthat/fixtures/tt_asymmetry.rds, a list with
#   octave         beta+ and beta- of stlpm2.m per variable and horizon
#   conditional    tidy() of lp() with response = "conditional"
#   unconditional  tidy() of lp() with response = "unconditional", shocks
#                  of plus and minus one point, with one lag of the shock
#                  and of its positive part as Proposition 5.1 of
#                  Goncalves et al. (2021) requires
#   ff_impact      the impact coefficients of the federal funds rate on the
#                  positive and the negative part, for the scaling of
#                  Figure 6
#   shock          standard deviation, range and first-order
#                  autocorrelation of the shock

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1 || !file.exists(file.path(args[1], "stlpm2.m"))) {
  stop("Usage: Rscript data-raw/make_tt_reference.R <path to program-files>")
}
octave <- Sys.which("octave-cli")
if (!nzchar(octave)) stop("octave-cli not found.")
suppressMessages(pkgload::load_all(".", quiet = TRUE))

work <- tempfile("tt_octave")
dir.create(work)
invisible(file.copy(list.files(args[1], pattern = "\\.m$", full.names = TRUE),
                    work))

# Cells of each sheet as xlsread() returns them in `raw`: numbers, NaN for
# text and empty cells; the header row as text.
xlsx <- file.path(args[1], "data.xlsx")
for (sheet in c("Policy", "Shocks", "alt_states", "LHS", "romer")) {
  cells <- readxl::read_excel(xlsx, sheet, col_names = FALSE,
                              col_types = "list", .name_repair = "minimal")
  num <- vapply(cells, function(col) vapply(col, function(v) {
    if (inherits(v, "POSIXct")) {
      # Matlab date number of the day
      return(as.numeric(as.Date(v)) + 719529)
    }
    if (is.numeric(v) && length(v) == 1) v else NaN
  }, numeric(1)), numeric(nrow(cells)))
  txt <- vapply(cells, function(col) vapply(col, function(v) {
    if (is.character(v)) v else ""
  }, character(1)), character(nrow(cells)))
  utils::write.table(num, file.path(work, paste0(sheet, "_num.csv")),
                     sep = ",", row.names = FALSE, col.names = FALSE,
                     na = "NaN")
  utils::write.table(txt, file.path(work, paste0(sheet, "_txt.csv")),
                     sep = "\t", row.names = FALSE, col.names = FALSE,
                     quote = FALSE)
}

writeLines(c(
  "function [num, txt, raw, dates] = xlsread(file, sheet, range, varargin)",
  "  N = csvread([sheet '_num.csv']);",
  "  fid = fopen([sheet '_txt.csv']);",
  "  T = {};",
  "  while true",
  "    l = fgetl(fid);",
  "    if ~ischar(l), break; end",
  "    T(end + 1, :) = strsplit(l, sprintf('\\t'), 'CollapseDelimiters', false);",
  "  end",
  "  fclose(fid);",
  "  parts = strsplit(range, ':');",
  "  [r1, c1] = cell_index(parts{1});",
  "  [r2, c2] = cell_index(parts{2});",
  "  raw = cell(r2 - r1 + 1, c2 - c1 + 1);",
  "  for i = r1:r2",
  "    for j = c1:c2",
  "      if i <= size(T, 1) && j <= size(T, 2) && ~isempty(T{i, j})",
  "        raw{i - r1 + 1, j - c1 + 1} = T{i, j};",
  "      elseif i <= size(N, 1) && j <= size(N, 2)",
  "        raw{i - r1 + 1, j - c1 + 1} = N(i, j);",
  "      else",
  "        raw{i - r1 + 1, j - c1 + 1} = NaN;",
  "      end",
  "    end",
  "  end",
  "  num = []; txt = {}; dates = raw;",
  "end",
  "function [r, c] = cell_index(s)",
  "  letters = s(isletter(s));",
  "  r = str2double(s(~isletter(s)));",
  "  c = 0;",
  "  for k = 1:numel(letters)",
  "    c = 26 * c + (upper(letters(k)) - 'A' + 1);",
  "  end",
  "end"
), file.path(work, "xlsread.m"))

# The settings of runme_aejm_final.m, sections "Create the baseline set of
# data and parameters" and "Positive v negative".
writeLines(c(
  "pkg load statistics",
  "construct_data",
  "generate_shocks",
  "clear all",
  "load data.mat R LHS names shocksandstates startS endS samplelength",
  "includetrend=1; useNLshocks=0; H=20; CI=.90; Xlags=1; Rlags=1;",
  "scaling=1;",
  "weight=zeros(H+1,H+1); weight(1,1)=1; weight(H+1,H+1)=1;",
  "for h=2:H, weight(h,h-1:h+1)=[1/3 1/3 1/3]; end",
  "cumweight=tril(ones(H+1,H+1));",
  "trend=linspace(1,samplelength,samplelength)';",
  "LHS=LHS(:,[1 2]);",
  "[results]=stlpm2(R,shocksandstates(1).E,shocksandstates(1).M_Z_t,LHS,trend,Xlags,Rlags,includetrend,useNLshocks,H,CI,startS,endS,scaling,weight,cumweight);",
  "out = [];",
  "for n = 1:3",
  "  b = results(n).NL.betafull;",
  "  out = [out b(:, end-1) b(:, end)];",
  "end",
  "csvwrite('betas.csv', out);",
  "csvwrite('inputs.csv', [R LHS]);",
  "csvwrite('shock.csv', shocksandstates(1).E(:, 1));",
  "csvwrite('sample.csv', [startS endS]);"
), file.path(work, "driver.m"))

status <- withr::with_dir(work, system2(octave, c("--quiet", "driver.m")))
if (status != 0) stop("Octave failed.")

betas  <- as.matrix(utils::read.csv(file.path(work, "betas.csv"),
                                    header = FALSE))
inputs <- as.matrix(utils::read.csv(file.path(work, "inputs.csv"),
                                    header = FALSE))
shock  <- utils::read.csv(file.path(work, "shock.csv"), header = FALSE)[[1]]
sample <- unlist(utils::read.csv(file.path(work, "sample.csv"),
                                 header = FALSE))
H <- 20
vars <- c("GDP", "Infl", "FF")
octave_ref <- data.frame(
  variable = rep(vars, each = 2 * (H + 1)),
  part     = rep(rep(c("positive", "negative"), each = H + 1), 3),
  h        = rep(0:H, 6),
  estimate = as.vector(betas)
)

# The data of lp(): the shock in the sample quarters startS, ..., endS.
d <- data.frame(FF = inputs[, 1], GDP = inputs[, 2], Infl = inputs[, 3],
                shock = NA_real_)
d$shock[sample[1]:sample[2]] <- shock

tt_lp <- function(response, lags) {
  fit <- lp(
    d,
    outcome = c(GDP, Infl, FF),
    shock = shock,
    lags = lags,
    controls = FF,
    horizons = H,
    asymmetry = asymmetry(response = response, difference = TRUE),
    options = lp_options(deterministic = "trend")
  )
  tidy(fit, conf.level = c(0.68, 0.90))
}
conditional   <- tt_lp("conditional", lag_lengths(1, shock = 0))
unconditional <- tt_lp("unconditional", 1)

ours <- conditional[conditional$conf.level == 0.9 &
                      conditional$asymmetry != "difference", ]
ours <- ours[match(paste(octave_ref$variable, octave_ref$part, octave_ref$h),
                   paste(ours$outcome, ours$asymmetry, ours$h)), ]
rel <- max(abs(ours$estimate - octave_ref$estimate) /
             pmax(abs(octave_ref$estimate), 1e-12))
cat("Largest relative difference to stlpm2.m:", format(rel), "\n")
if (rel > 1e-8) stop("lp() and stlpm2.m differ.")

x <- shock
z <- x - mean(x)
out <- list(
  octave        = octave_ref,
  conditional   = conditional,
  unconditional = unconditional,
  ff_impact     = c(positive = unname(betas[1, 5]),
                    negative = unname(betas[1, 6])),
  shock         = c(sd = stats::sd(x), min = min(x), max = max(x),
                    acf1 = sum(z[-1] * z[-length(z)]) / sum(z^2))
)
saveRDS(out, "tests/testthat/fixtures/tt_asymmetry.rds", version = 2)
cat("Wrote tests/testthat/fixtures/tt_asymmetry.rds\n")

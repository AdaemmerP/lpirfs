# Replications with lpirfs

This article estimates published applications of local projections with
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) and
compares the results with computations that lpirfs did not write: the
authors’ code, run unchanged, or the tables and figures of the paper.
The first three sections are classic applications, the others test the
methods added in lpirfs 1.0.

| Paper | In [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) | Compared with | Tolerance in the tests |
|----|----|----|----|
| Jordà ([2005](#ref-jorda2005)) | `recursive(method = "jorda")` | figures only |  |
| Ramey and Zubairy ([2018](#ref-ramey2018)) | [`state()`](https://adaemmerp.github.io/lpirfs/reference/state.md) | figures only |  |
| Jordà et al. ([2020](#ref-jorda2020)) | [`panel()`](https://adaemmerp.github.io/lpirfs/reference/panel.md) with [`iv()`](https://adaemmerp.github.io/lpirfs/reference/iv.md) | [`fixest::feols()`](https://lrberge.github.io/fixest/reference/feols.html); Table 4 of the paper, approximately | 10^{-8} |
| Montiel Olea and Plagborg-Møller ([2019](#ref-montielolea2019)) | `bands = "supt"` | authors’ Matlab code in GNU Octave | Monte Carlo error |
| Inoue et al. ([2026](#ref-inoue2026)) | `significance = TRUE` | authors’ Stata code, transcribed to R; [`sandwich::NeweyWest()`](https://zeileis.codeberg.page/sandwich/reference/NeweyWest.html) | 10^{-8} |
| Barnichon and Brownlees ([2019](#ref-barnichon2019)) | `estimator = "smooth"` | authors’ R code; their Matlab code in Octave | 10^{-8} |
| Herbst and Johannsen ([2024](#ref-herbst2024)) | `estimator = "bias_corrected"` | code of Montiel Olea et al. ([2026](#ref-montielolea2026)) in Octave; Monte Carlo of the paper | 10^{-10}; Monte Carlo error |
| Montiel Olea et al. ([2026](#ref-montielolea2026)) | `inference = "bootstrap"` | authors’ Matlab code in Octave | 10^{-10} |
| Montiel Olea and Plagborg-Møller ([2021](#ref-montielolea2021)) | `inference = "bootstrap"` | authors’ Matlab code in Octave; Table I of the paper | 10^{-10}; 0.03 |
| Dube et al. ([2025](#ref-dube2025)) | [`diff_in_diff()`](https://adaemmerp.github.io/lpirfs/reference/diff_in_diff.md) | authors’ R code; authors’ estimates in their simulations; their Stata code, transcribed to R; Tables 1 and D.1 and Figures 3 and 4 of the paper | 10^{-8}; 2.5 \times 10^{-7} relative to the stored floats |
| Cameron et al. ([2008](#ref-cameron2008)) | `inference = "bootstrap"` in panels | fwildclusterboot; Table 2 of the paper | 10^{-8}; Monte Carlo error |
| Tenreyro and Thwaites ([2016](#ref-tenreyro2016)) | `asymmetry(response = "conditional")` | authors’ Matlab code in Octave; Table 2 of the paper | 10^{-8}; four digits |

The results of the authors’ code were computed once by the scripts in
[data-raw/](https://github.com/adaemmerp/lpirfs/tree/master/data-raw)
and are stored with the tests of lpirfs, which compare them with
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) at the
tolerances above. In the tables, `original` is the stored result,
`lpirfs` is computed when this article is built, and `difference` is
`lpirfs - original`. Monte Carlo studies take too long to run here;
their results are stored as well. Click *Code* to see how a figure or
table is made.

Helper functions

``` r

library(lpirfs)

fixture <- function(file) {
  readRDS(file.path("..", "..", "tests", "testthat", "fixtures", file))
}

# The columns of every comparison
compare <- function(..., original, lpirfs) {
  data.frame(
    ...,
    original = original,
    lpirfs = lpirfs,
    difference = lpirfs - original
  )
}

# A comparison as a table: numbers to `digits` significant digits, the
# columns in `sci` in scientific notation, `exact` columns as they are
show_table <- function(
  x,
  group = NULL,
  digits = 4,
  decimals = NULL,
  sci = "difference",
  note = NULL,
  labels = NULL,
  exact = c("h", "G", "T", "rho", "level")
) {
  numeric <- names(x)[vapply(x, is.numeric, logical(1))]
  plain <- setdiff(numeric, c(exact, sci, group))
  tab <- gt::gt(x, groupname_col = group)
  tab <- if (is.null(decimals)) {
    gt::fmt_number(tab, columns = tidyselect::all_of(plain), n_sigfig = digits)
  } else {
    gt::fmt_number(
      tab,
      columns = tidyselect::all_of(plain),
      decimals = decimals
    )
  }
  sci <- intersect(sci, names(x))
  if (length(sci) > 0) {
    tab <- gt::fmt_scientific(
      tab,
      columns = tidyselect::all_of(sci),
      decimals = 1
    )
  }
  if (!is.null(labels)) {
    tab <- gt::cols_label(tab, .list = labels)
  }
  if (!is.null(note)) {
    tab <- gt::tab_source_note(tab, note)
  }
  tab |>
    gt::sub_missing(missing_text = "") |>
    gt::tab_options(
      table.font.size = gt::pct(85),
      data_row.padding = gt::px(2),
      row_group.font.weight = "bold"
    )
}

# Original and lpirfs in two rows per group, one column per value of `across`
side_by_side <- function(
  x,
  by,
  across,
  original,
  lpirfs,
  sources = c("original", "lpirfs")
) {
  long <- rbind(
    data.frame(
      x[by],
      source = sources[1],
      across = x[[across]],
      value = x[[original]]
    ),
    data.frame(
      x[by],
      source = sources[2],
      across = x[[across]],
      value = x[[lpirfs]]
    )
  )
  wide <- stats::reshape(
    long,
    idvar = c(by, "source"),
    timevar = "across",
    direction = "wide"
  )
  names(wide) <- sub("^value\\.", "", names(wide))
  rownames(wide) <- NULL
  wide
}

# One look for all figures: vertical lines only at the labeled horizons,
# and across the panels the zero line (or the nominal level) as the only
# reference
theme_replication <- function(...) {
  ggplot2::theme_bw() +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_line(
        colour = "grey92",
        linewidth = 0.3
      ),
      panel.spacing = ggplot2::unit(1, "lines")
    ) +
    ggplot2::theme(...)
}

# The figure of the paper that a plot replicates, below its description of
# the bands
with_source <- function(p, text, width = 105) {
  text <- paste(strwrap(text, width), collapse = "\n")
  p +
    ggplot2::labs(caption = paste(c(p$labels$caption, text), collapse = "\n")) +
    ggplot2::theme(
      plot.caption = ggplot2::element_text(hjust = 0),
      plot.caption.position = "plot"
    )
}
```

## Jordà (2005)

`interest_rules_var_data` holds the quarterly output gap, inflation and
federal funds rate from 1955:I to 2003:I. Jordà ([2005](#ref-jorda2005))
identifies the shocks by this recursive ordering, with four lags and
shocks of one standard deviation; `recursive(method = "jorda")` follows
his method.

``` r

fit <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  lags = 4,
  horizons = 11,
  identify = recursive(method = "jorda"),
  shock_size = "sd",
  level = 0.95
)
```

Code

``` r

p <- autoplot(fit) +
  ggplot2::facet_grid(
    shock ~ outcome,
    scales = "free_y",
    labeller = ggplot2::labeller(shock = function(s) paste("Shock:", s))
  ) +
  ggplot2::labs(x = "Quarter") +
  theme_replication()
with_source(
  p,
  "Replicates Figure 5 of Jordà (2005, p. 176): shocks in the
  rows, impact at quarter 0 (quarter 1 in the paper)."
)
```

![](replications_files/figure-html/unnamed-chunk-4-1.png)

### Responses that depend on the state

A dummy for inflation above 4.75% three quarters earlier splits the
sample into two regimes; all lagged variables and the shock are
interacted with them.

``` r

fit_state <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  shock = FF,
  lags = 4,
  horizons = 11,
  identify = recursive(method = "jorda"),
  shock_size = "sd",
  state = state(
    Infl > 4.75,
    lag = 3,
    labels = c("low inflation", "high inflation")
  ),
  level = 0.95
)
```

Code

``` r

variables <- c("GDP_gap", "Infl", "FF")
irf_state <- tidy(fit_state)
irf_state$outcome <- factor(irf_state$outcome, variables)

p <- ggplot2::ggplot(irf_state, ggplot2::aes(h, estimate, colour = state)) +
  ggplot2::geom_hline(yintercept = 0, colour = "grey60") +
  ggplot2::geom_line() +
  ggplot2::facet_grid(outcome ~ ., scales = "free_y") +
  ggplot2::scale_x_continuous(breaks = seq(0, 10, 2)) +
  ggplot2::scale_colour_manual(
    values = c(`low inflation` = "#0072B2", `high inflation` = "#E69F00"),
    breaks = c("low inflation", "high inflation")
  ) +
  ggplot2::labs(x = "Quarter", y = "Response", colour = NULL) +
  theme_replication(legend.position = "bottom")
with_source(
  p,
  "Point estimates only: the regime responses of the paper come
  from cubic projections without bands. Replicates the left column of
  Figure 6 of Jordà (2005, p. 179).",
  width = 70
)
```

![](replications_files/figure-html/unnamed-chunk-6-1.png)

## Ramey and Zubairy (2018)

`ag_data` holds the data of Auerbach and Gorodnichenko
([2012](#ref-auerbach2012)) with their government spending shock. In
their Supplemental Material (Section 5), Ramey and Zubairy
([2018](#ref-ramey2018)) estimate the responses of Auerbach and
Gorodnichenko ([2012](#ref-auerbach2012)) by local projections on these
data. As there, the sample starts in the seventh quarter, and the
response of GDP is multiplied by the mean ratio of GDP to government
purchases (about 5.6), which turns it into dollars per dollar of
government spending.

``` r

rz <- ag_data[-(1:6), ]
gy <- mean(exp(rz$GDP - rz$Gov))
```

In the linear model, government purchases do not respond to the other
variables within the quarter ([Blanchard and Perotti
2002](#ref-blanchard2002)); ordered first, their innovation is the
shock:

``` r

fit_bp <- lp(
  rz,
  outcome = c(Gov, Tax, GDP),
  shock = Gov,
  lags = 4,
  horizons = 19,
  identify = recursive(),
  level = 0.95
)
```

Code

``` r

# Government spending and GDP side by side, GDP in dollars per dollar as in
# Ramey and Zubairy (2018); impact at quarter 0, which the paper counts as 1
rz_figure <- function(fit) {
  irf <- tidy(fit)
  irf <- irf[irf$outcome %in% c("Gov", "GDP"), ]
  if (all(is.na(irf$state))) irf$state <- "linear"
  gdp <- irf$outcome == "GDP"
  cols <- c("estimate", "conf.low", "conf.high")
  irf[gdp, cols] <- irf[gdp, cols] * gy
  irf$outcome <- factor(
    irf$outcome,
    c("Gov", "GDP"),
    c("Government spending", "GDP")
  )
  irf$state <- factor(irf$state, c("linear", "recession", "expansion"))
  colours <- c(linear = "grey20", recession = "#0072B2", expansion = "#E69F00")
  ggplot2::ggplot(irf, ggplot2::aes(h, estimate)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.3) +
    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = conf.low, ymax = conf.high, fill = state),
      alpha = 0.2
    ) +
    ggplot2::geom_line(ggplot2::aes(colour = state)) +
    ggplot2::facet_wrap(~outcome, scales = "free_y") +
    ggplot2::scale_colour_manual(values = colours, aesthetics = c("colour", "fill")) +
    ggplot2::scale_x_continuous(breaks = seq(0, 20, 5)) +
    ggplot2::labs(x = "Quarter", y = NULL, colour = NULL, fill = NULL,
                  caption = "95% bands") +
    theme_replication(
      legend.position = if (nlevels(droplevels(irf$state)) > 1) "bottom" else "none"
    )
}
with_source(
  rz_figure(fit_bp),
  "Replicates the middle row of Figure 12 in the Supplemental Material of
  Ramey and Zubairy (2018, p. 35)."
)
```

![](replications_files/figure-html/unnamed-chunk-9-1.png)

The responses to the shock of Auerbach and Gorodnichenko
([2012](#ref-auerbach2012)) may differ between recessions and
expansions. As there, the weight of the expansion regime is a logistic
function of the seven-quarter moving average of GDP growth minus 0.8,
lagged by one quarter, and the moving average enters as a control:

``` r

fit_rz <- lp(
  rz,
  outcome = c(Gov, Tax, GDP),
  shock = Gov_shock_mean,
  lags = 4,
  controls = c(Gov, Tax, GDP, GDP_MA),
  horizons = 19,
  state = state(
    GDP_MA - 0.8,
    transition = "logistic",
    gamma = 3,
    labels = c("recession", "expansion")
  ),
  level = 0.95
)
```

Code

``` r

with_source(
  rz_figure(fit_rz),
  "Replicates the bottom row of Figure 12 in the Supplemental Material of
  Ramey and Zubairy (2018, p. 35)."
)
```

![](replications_files/figure-html/unnamed-chunk-11-1.png)

The appendix uses three lags of the variables and four of the moving
average; with four lags of all of them, as here, the responses are
closer to its figure.

## Jordà, Schularick and Taylor (2020)

Jordà et al. ([2020](#ref-jorda2020)) estimate the effect of monetary
policy in 17 advanced economies from 1870 to 2006. A country with a peg
and open capital account must follow the base country’s rate, so changes
in the base rate instrument its short rate (the trilemma). The responses
come from panel LP-IV with country fixed effects and clustered standard
errors.

The re-estimation of their Table 4 (p. 31) is approximate: the authors
publish no code, and the data are release R6 of the JST Macrohistory
Database ([Jordà et al. 2017](#ref-jorda2017)), which has been revised
since. The database (CC BY-NC-SA 4.0) is not part of lpirfs, so the
results below were computed in advance.

Download the data

``` r

library(dplyr)

r6_file <- tempfile(fileext = ".dta")
iv_file <- tempfile(fileext = ".csv")
download.file(
  "https://www.macrohistory.net/app/download/9834512469/JSTdatasetR6.dta",
  r6_file,
  mode = "wb"
)
download.file(
  "https://drive.google.com/uc?export=download&id=1SvJ7oZ-3ROnSHXWFhSmiPhcgYC0Cm0uw",
  iv_file,
  mode = "wb"
)
```

The data preparation follows Section 4 of the paper: the outcome is the
cumulative log change in percent (`transform = "cumulative"`), the shock
is the change in the short rate, and the controls are the first
differences of nine variables with two lags and world GDP growth, with
coefficients that may differ in 1973–1980. The shock is missing outside
the peg years, so these drop out of the regressions but still supply
leads and lags. The lags are built as columns, hence `lags = 0`.

Data preparation

``` r

# Data for the trilemma local projections of Jorda, Schularick and Taylor
# (2020, Section 4), built from release R6 of the JST Macrohistory Database
# and the authors' trilemma instrument. Expects the paths `r6_file`
# (JSTdatasetR6.dta) and `iv_file` (JSTtrilemmaIV.csv) and creates the data
# frame `jst` and the function `jst_controls()`, which names the controls.

library(dplyr)

# The 17 countries of the paper; release R6 adds Ireland
macro <- haven::read_dta(r6_file) |>
  haven::zap_labels() |>
  filter(iso != "IRL") |>
  select(iso, year, rgdpbarro, rconsbarro, iy, cpi, stir, ltrate, hpnom,
         eq_capgain, tloans, gdp)

# JSTtrilemmaIV_R: the change in the base country's short rate that its
# economic conditions do not predict, times capital openness (Section 2.2)
trilemma <- utils::read.csv(iv_file) |>
  select(iso, year, peg, z = JSTtrilemmaIV_R)

jst <- macro |>
  left_join(trilemma, by = c("iso", "year")) |>
  arrange(iso, year) |>
  group_by(iso) |>
  mutate(
    # Release R6 has no stock price index: cumulate the capital gains
    stock_index = cumprod(coalesce(1 + eq_capgain, 1)),
    stock_index = if_else(is.na(eq_capgain), NA, stock_index),
    # Levels in 100 * log, rates in percent
    lgdp = 100 * log(rgdpbarro),
    lcons = 100 * log(rconsbarro),
    linv = 100 * log(iy * rgdpbarro),
    lcpi = 100 * log(cpi),
    lhouse = 100 * log(hpnom / cpi),
    lstock = 100 * log(stock_index / cpi),
    credit = 100 * tloans / gdp,
    # First differences
    across(
      c(lgdp, lcons, linv, lcpi, stir, ltrate, lhouse, lstock, credit),
      ~ .x - lag(.x),
      .names = "d_{.col}"
    ),
    # A peg in t and in t - 1 (Section 2.1)
    peg_sample = peg == 1 & lag(peg) == 1
  ) |>
  # World GDP growth for the global cycle (Section 3)
  group_by(year) |>
  mutate(d_world = mean(d_lgdp, na.rm = TRUE)) |>
  group_by(iso) |>
  # Two lags of every difference, as columns: lp() then needs no lags, and
  # the years outside the sample still supply them
  mutate(across(
    starts_with("d_"),
    list(l1 = ~ lag(.x, 1), l2 = ~ lag(.x, 2))
  )) |>
  ungroup() |>
  mutate(
    # Separate coefficients of the controls in 1973-1980, the years of the
    # oil crises (Section 4)
    across(
      starts_with("d_"),
      ~ .x * (year %in% 1973:1980),
      .names = "{.col}_oil"
    ),
    # Shock dates: pegs with the instrument, 1870-2006 without the world
    # wars; OLS and IV use the same dates (Table 4)
    peg_sample = peg_sample %in% TRUE & !is.na(z) & year <= 2006 &
      !year %in% c(1914:1919, 1939:1947),
    # The shock only on these dates: lp() estimates there, while the
    # outcomes of all years remain available
    d_stir_peg = if_else(peg_sample, d_stir, NA)
  )

# Controls of the projection for `outcome` (Section 4): the differences of
# all variables in t except the outcome and the short rate, two lags of all
# differences, world GDP growth in t with two lags, and each of them for
# 1973-1980 separately
jst_controls <- function(outcome) {
  differences <- c("d_lgdp", "d_lcons", "d_linv", "d_lcpi", "d_stir",
                   "d_ltrate", "d_lhouse", "d_lstock", "d_credit")
  controls <- c(
    setdiff(differences, c(outcome, "d_stir")),
    paste0(differences, "_l1"),
    paste0(differences, "_l2"),
    "d_world", "d_world_l1", "d_world_l2"
  )
  c(controls, paste0(controls, "_oil"))
}
```

``` r

fit_gdp <- lp(
  jst,
  outcome = d_lgdp,
  shock = d_stir_peg,
  lags = 0,
  contemporaneous = all_of(jst_controls("d_lgdp")),
  horizons = 4,
  identify = iv(z),
  panel = panel(iso, year, fe = "individual"),
  transform = "cumulative",
  vcov = "cluster",
  level = c(0.68, 0.90),
  options = lp_options(sample = "fixed")
)
```

Without `identify`, the call gives LP-OLS; for the sample after the
Second World War, `d_stir_peg` is set to missing before 1948.

Code

``` r

jst_ref <- fixture("jst_trilemma_reference.rds")
lpirfs_jst <- jst_ref$lpirfs[jst_ref$lpirfs$conf.level == 0.90, ]

panels <- function(d) {
  d$sample <- factor(
    d$sample,
    c("full", "postwar"),
    c("Full sample", "Post-WW2")
  )
  d$outcome <- factor(
    d$outcome,
    c("gdp", "cpi"),
    c("Real GDP per capita", "Price level")
  )
  d$method <- factor(d$method, c("ols", "iv"), c("LP-OLS", "LP-IV"))
  d
}
lines <- panels(lpirfs_jst)
bands <- panels(jst_ref$lpirfs[jst_ref$lpirfs$method == "iv", ])
paper <- panels(jst_ref$paper)
colours <- c("LP-IV" = "#0072B2", "LP-OLS" = "#D55E00")

p <- ggplot2::ggplot(lines, ggplot2::aes(h, estimate)) +
  ggplot2::geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.3) +
  ggplot2::geom_ribbon(
    data = bands[bands$conf.level == 0.90, ],
    ggplot2::aes(ymin = conf.low, ymax = conf.high),
    fill = "#0072B2",
    alpha = 0.15
  ) +
  ggplot2::geom_ribbon(
    data = bands[bands$conf.level == 0.68, ],
    ggplot2::aes(ymin = conf.low, ymax = conf.high),
    fill = "#0072B2",
    alpha = 0.25
  ) +
  ggplot2::geom_line(
    ggplot2::aes(colour = method, linetype = method),
    linewidth = 0.7
  ) +
  ggplot2::geom_point(
    data = paper,
    ggplot2::aes(colour = method, shape = "Table 4 of the paper"),
    size = 1.8
  ) +
  ggplot2::facet_grid(outcome ~ sample, scales = "free_y") +
  ggplot2::scale_colour_manual(values = colours) +
  ggplot2::scale_linetype_manual(
    values = c("LP-IV" = "solid", "LP-OLS" = "dashed")
  ) +
  ggplot2::scale_shape_manual(values = 1) +
  ggplot2::labs(
    x = "Year",
    y = "Percent",
    colour = NULL,
    linetype = NULL,
    shape = NULL,
    caption = "LP-IV with 68% and 90% bands"
  ) +
  theme_replication(legend.position = "bottom")
with_source(
  p,
  "Replicates Figure 1 of Jordà, Schularick and Taylor (2020,
  p. 34) on release R6 of the JST database."
)
```

![](replications_files/figure-html/unnamed-chunk-15-1.png)

**Table 4 against lpirfs.** Estimates with standard errors in
parentheses:

Code

``` r

t4 <- merge(
  jst_ref$paper,
  lpirfs_jst,
  by = c("sample", "outcome", "method", "h"),
  suffixes = c(".paper", ".lpirfs")
)
cell <- function(e, s) sprintf("%.2f (%.2f)", e, s)
t4$paper <- cell(t4$estimate.paper, t4$std.error.paper)
t4$lpirfs <- cell(t4$estimate.lpirfs, t4$std.error.lpirfs)
t4 <- panels(t4)
t4$group <- paste0(t4$sample, ": ", t4$outcome)
t4 <- t4[order(t4$sample, t4$outcome, t4$method, t4$h), ]
wide <- side_by_side(
  t4,
  c("group", "method"),
  "h",
  "paper",
  "lpirfs",
  sources = c("paper", "lpirfs")
)
wide$row <- paste(wide$method, wide$source, sep = ", ")
wide$method <- wide$source <- NULL
gt::gt(wide, groupname_col = "group", rowname_col = "row") |>
  gt::tab_spanner("Year after the shock", columns = as.character(0:4)) |>
  gt::tab_options(
    table.font.size = gt::pct(85),
    data_row.padding = gt::px(2),
    row_group.font.weight = "bold"
  )
```

[TABLE]

On release R6, the results tell the story of the paper: LP-OLS finds
small responses; with LP-IV, output falls within four years by 3.4% in
the full sample and 1.5% after WW2, against 2.6% and 1.7% in the paper.
The regressions use 735 and 463 observations, against 639 and 497 in the
paper. Possible sources of the differences are the data revisions, the
stock prices, which release R6 lacks and the preparation builds from
capital gains, and details the paper does not spell out.

Code

``` r

both <- merge(
  jst_ref$fixest,
  lpirfs_jst,
  by = c("sample", "outcome", "method", "h"),
  suffixes = c(".fixest", ".lpirfs")
)
fixest_diff <- c(
  estimate = max(abs(both$estimate.lpirfs / both$estimate.fixest - 1)),
  std.error = max(abs(both$std.error.lpirfs / both$std.error.fixest - 1)),
  n = max(abs(both$n.lpirfs - both$n.fixest))
)
```

**`fixest` against lpirfs.** The test of
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) itself is
the comparison with `feols()` on the same rows. Over all eight
specifications and five horizons, the largest relative differences are
2.9^{-12} for the estimates and 2^{-13} for the standard errors, and the
numbers of observations differ by 0. The tests repeat this at 10^{-8}
when the data can be downloaded
([data-raw/make_jst_reference.R](https://github.com/adaemmerp/lpirfs/blob/master/data-raw/make_jst_reference.R)).

## Montiel Olea and Plagborg-Møller (2019)

With `bands = "supt"`, the bands cover the whole response with the given
probability, with one critical value per response from the correlation
of the estimates across horizons:

``` r

fit_supt <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  shock = FF,
  lags = 4,
  horizons = 12,
  identify = recursive(),
  bands = "supt"
)
with_source(
  autoplot(fit_supt) + theme_replication(),
  "Example of Jordà (2005); no counterpart in
  the paper."
)
```

![](replications_files/figure-html/unnamed-chunk-18-1.png)

The authors’ code (github.com/jm4474/Confidence_Bands, BSD-3) runs
unchanged in GNU Octave on the VAR of Gertler and Karadi
([2015](#ref-gertler2015)) and returns the response of industrial
production at horizons 0 to 36 with its covariance matrix. The figure
draws their four bands, in their colors, with the sup-t critical value
of lpirfs.

Code

``` r

gk <- fixture("supt_gertler_karadi.rds")
se <- sqrt(diag(gk$iv$sigma))
# The bands and colors of Figure 2 of the paper, in its legend order
crit <- c(
  Pointwise = gk$iv$critical[["Pwise"]],
  `Sup-t (lpirfs)` = gk$iv$lpirfs_supt,
  `Šidák` = gk$iv$critical[["Sidak"]],
  Bonferroni = gk$iv$critical[["Bonferroni"]]
)
bands_gk <- do.call(
  rbind,
  lapply(names(crit), function(b) {
    data.frame(
      h = 0:36,
      estimate = gk$iv$estimate,
      band = b,
      low = gk$iv$estimate - crit[[b]] * se,
      high = gk$iv$estimate + crit[[b]] * se
    )
  })
)
bands_gk$band <- factor(bands_gk$band, levels = names(crit))
p <- ggplot2::ggplot(bands_gk, ggplot2::aes(h)) +
  ggplot2::geom_hline(yintercept = 0, colour = "grey60") +
  ggplot2::geom_line(ggplot2::aes(y = low, colour = band), linewidth = 0.4) +
  ggplot2::geom_line(ggplot2::aes(y = high, colour = band), linewidth = 0.4) +
  ggplot2::geom_line(
    ggplot2::aes(y = estimate),
    colour = "#0072B2",
    linewidth = 1.2
  ) +
  ggplot2::scale_colour_manual(
    values = c("#0072B2", "#D55E00", "#E69F00", "#CC79A7")
  ) +
  ggplot2::scale_x_continuous(breaks = seq(0, 36, 12)) +
  ggplot2::scale_y_continuous(breaks = seq(-1.5, 0.5, 0.5)) +
  ggplot2::coord_cartesian(
    xlim = c(0, 36),
    ylim = c(-1.5, 0.5),
    expand = FALSE
  ) +
  ggplot2::labs(
    x = "Months after shock",
    y = "Industrial production (percent)",
    colour = NULL,
    caption = "68% bands, external instrument; thick line: point estimate"
  ) +
  theme_replication(
    legend.position = "inside",
    legend.position.inside = c(0.02, 0.03),
    legend.justification = c(0, 0),
    legend.background = ggplot2::element_rect(fill = "white", colour = "grey70")
  )
with_source(
  p,
  "Replicates Figure 2 of Montiel Olea and Plagborg-Møller
  (2019, p. 14), with its axis limits. Šidák and Bonferroni nearly
  coincide."
)
```

![](replications_files/figure-html/unnamed-chunk-19-1.png)

**Original against lpirfs.** The 68% sup-t critical values of the
authors’ code (100,000 draws) and of lpirfs (10,000 draws), on the
authors’ covariance matrix, differ by Monte Carlo error
([data-raw/make_supt_reference.R](https://github.com/adaemmerp/lpirfs/blob/master/data-raw/make_supt_reference.R)):

Code

``` r

compare(
  identification = c("external instrument", "recursive"),
  original = c(gk$iv$critical[["supt"]], gk$recursive$critical[["supt"]]),
  lpirfs = c(gk$iv$lpirfs_supt, gk$recursive$lpirfs_supt)
) |>
  show_table()
```

| identification      | original | lpirfs | difference  |
|---------------------|----------|--------|-------------|
| external instrument | 1.608    | 1.603  | −4.8 × 10⁻³ |
| recursive           | 1.820    | 1.823  | 2.4 × 10⁻³  |

Because neighboring horizons are strongly correlated, the sup-t value
lies well below Bonferroni’s (2.63) and not far above the pointwise one
(0.99).

## Inoue, Jordà and Kuersteiner (2026)

Significance bands show how far the estimates would spread around zero
if the shock had no effect at any horizon ([Inoue et al. 2026, sec.
6](#ref-inoue2026)). The example uses the data of the authors’
replication files (github.com/ojorda/Econometrics-Journal, CC0): the
response of shelter prices to the monetary policy shocks of Bauer and
Swanson ([2023](#ref-bauer2023)), monthly from 1988 to 2019. As in the
authors’ code, the controls are 12 lags of shelter inflation,
unemployment and the federal funds rate, the shock enters only in `t`,
and the Newey-West standard errors use 48 lags.

``` r

shelter <- fixture("sigband_shelter.rds")
fit_shelter <- lp(
  shelter,
  outcome = d_shelter,
  shock = shock,
  lags = lag_lengths(
    12,
    shock = 0
  ),
  controls = c(urate, stir),
  horizons = 48,
  transform = "cumulative",
  level = c(0.68, 0.95),
  options = lp_options(nw_lag = 48)
)
with_source(
  autoplot(fit_shelter, significance = TRUE) + theme_replication(),
  "No counterpart in
  the paper: its Figure 4 shows housing completions with bootstrap
  significance bands."
)
```

![](replications_files/figure-html/unnamed-chunk-21-1.png)

**Original against lpirfs.** The authors’ Stata code, transcribed line
by line to R, gives the estimates and the upper limit of the 5%
significance band. The table removes the factor `n / (n - 1)` of Stata’s
`newey`, which
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) does not
apply:

Code

``` r

sig_ref <- fixture("sigband_reference.rds")
ref <- sig_ref$variants$horizon
stata <- sqrt(ref$n_eta / (ref$n_eta - 1))
at <- ref$h %in% c(0, 12, 24, 36, 48)
ours <- tidy(fit_shelter, conf.level = 0.95, significance = TRUE)
rbind(
        compare(
                quantity = "estimate",
                h = ref$h[at],
                original = ref$estimate[at],
                lpirfs = ours$estimate[at]
        ),
        compare(
                quantity = "upper significance band",
                h = ref$h[at],
                original = (ref$sig.high.bonf / stata)[at],
                lpirfs = ours$sig.high[at]
        )
) |>
        show_table(group = "quantity")
```

| h                       | original | lpirfs   | difference   |
|-------------------------|----------|----------|--------------|
| estimate                |          |          |              |
| 0                       | −0.06647 | −0.06647 | −2.8 × 10⁻¹⁷ |
| 12                      | −0.2252  | −0.2252  | −1.4 × 10⁻¹⁵ |
| 24                      | −1.502   | −1.502   | −1.6 × 10⁻¹⁵ |
| 36                      | −2.679   | −2.679   | 1.7 × 10⁻¹⁴  |
| 48                      | −3.618   | −3.618   | 1.3 × 10⁻¹⁴  |
| upper significance band |          |          |              |
| 0                       | 0.1895   | 0.1895   | −4.7 × 10⁻¹⁶ |
| 12                      | 1.464    | 1.464    | −2.4 × 10⁻¹⁵ |
| 24                      | 3.396    | 3.396    | −1.8 × 10⁻¹⁵ |
| 36                      | 5.259    | 5.259    | −1.2 × 10⁻¹⁴ |
| 48                      | 6.106    | 6.106    | 1.3 × 10⁻¹⁴  |

The tests compare all horizons, also with the further controls of
`Figure4.do` and with lags of the shock, and check the standard error
under the null against
[`sandwich::NeweyWest()`](https://zeileis.codeberg.page/sandwich/reference/NeweyWest.html).
`Figure4.do` nets the shock of the controls once, on the sample of the
first horizon, while
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) does so at
each horizon; this changes the standard errors under the null by up to
7%
([data-raw/make_sigband_reference.R](https://github.com/adaemmerp/lpirfs/blob/master/data-raw/make_sigband_reference.R)).

## Barnichon and Brownlees (2019)

Smooth local projections (`estimator = "smooth"`) shrink the response
towards a polynomial in the horizon, with the amount of shrinkage chosen
by cross-validation. `us_macro` holds the data of the authors’
replication files (CC0): quarterly GDP growth, inflation and the federal
funds rate, 1959:I to 2007:II. Their `demo.R` estimates the response of
GDP growth to the federal funds rate, penalizes deviations from a line
and chooses among 13 values of the smoothing parameter by 5-fold
cross-validation. Their values are converted to the unit-free `lambda`
of
[`lp_options()`](https://adaemmerp.github.io/lpirfs/reference/lp_options.md).

Convert the smoothing parameters

``` r

z <- embed(as.matrix(us_macro[, c("yg", "pi", "ir")]), 5)
ssr <- sapply(1:20, function(h) {
  rows <- seq_len(nrow(z) - h)
  sum(resid(lm(z[rows, 3] ~ z[rows, -3]))^2)
})
shock_ms <- sum(ssr) / sum(nrow(z) - 1:20)
lambda_demo <- c(
  0.0001,
  0.01,
  0.1,
  0.2,
  0.3,
  0.4,
  0.5,
  0.6,
  0.7,
  0.8,
  1.0,
  9,
  10
) /
  1000
```

``` r

fit_bb <- lp(
  us_macro,
  outcome = yg,
  shock = ir,
  lags = 4,
  horizons = 20,
  identify = recursive(order = c(yg, pi, ir)),
  shock_size = "sd",
  level = 0.9,
  estimator = "smooth",
  options = lp_options(
    smooth_order = 2,
    smooth_lambda = lambda_demo / shock_ms,
    smooth_folds = 5,
    smooth_bands = "smooth"
  )
)
p <- autoplot(fit_bb) +
  ggplot2::scale_x_continuous(breaks = seq(0, 20, 4)) +
  ggplot2::coord_cartesian(xlim = c(0, 20), ylim = c(-1.5, 1), expand = FALSE) +
  theme_replication()
with_source(
  p,
  "Replicates the top right panel of Figure 3 of Barnichon and
  Brownlees (2019, p. 529), with its axis limits. The paper uses 1966:I to
  2007:IV and computes its bands with a tenth of the smoothing parameter
  (footnote 9)."
)
```

![](replications_files/figure-html/unnamed-chunk-24-1.png)

Bands from the smooth estimate have no guarantee of coverage; by default
(`smooth_bands = "ols"`),
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) reports
those of the ordinary local projection.

Code

``` r

bb <- fixture("slp_reference.rds")
chosen <- bb$demo$idx_opt
lambda_bb <- c(
  original = bb$demo$lambda[chosen],
  lpirfs = glance(fit_bb)$lambda[1] * shock_ms
)
irf_bb <- tidy(fit_bb)
bb_table <- compare(
  h = irf_bb$h,
  original = bb$demo$ir[, chosen],
  lpirfs = irf_bb$estimate
)
```

**Original against lpirfs.** `demo.R`, run unchanged with the authors’
`lproj.R`, chooses the smoothing parameter 0.009,
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) chooses
0.009. The responses:

Code

``` r

show_table(
  bb_table[bb_table$h %in% seq(0, 20, 4), ],
  digits = 6,
  note = sprintf(
    "Largest absolute difference over all 21 horizons: %.1e",
    max(abs(bb_table$difference))
  )
)
```

| h | original | lpirfs | difference |
|----|----|----|----|
| 0 | 0 | 0 | 0.0 |
| 4 | −0.545562 | −0.545562 | 4.0 × 10⁻¹⁴ |
| 8 | −0.191905 | −0.191905 | 2.0 × 10⁻¹⁴ |
| 12 | 0.487331 | 0.487331 | −4.1 × 10⁻¹⁴ |
| 16 | 0.330002 | 0.330002 | −2.5 × 10⁻¹⁴ |
| 20 | −0.114753 | −0.114753 | −1.2 × 10⁻¹⁵ |
| Largest absolute difference over all 21 horizons: 2.2e-13 |  |  |  |

The tests also compare the cross-validation errors and the standard
errors of `smooth_bands = "smooth"` with the authors’ Matlab code in
Octave
([data-raw/make_slp_reference.R](https://github.com/adaemmerp/lpirfs/blob/master/data-raw/make_slp_reference.R)).

## Herbst and Johannsen (2024)

Herbst and Johannsen ([2024, sec. 3](#ref-herbst2024)) correct the
small-sample bias of local projections horizon by horizon (eq. 11).
Montiel Olea et al. ([2026](#ref-montielolea2026)) carry the correction
over to recursive identification in their code
(github.com/ckwolf92/lp_var_nberma, MIT); `estimator = "bias_corrected"`
follows it.

``` r

fit_hj <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  shock = FF,
  lags = 4,
  horizons = 20,
  identify = recursive(),
  estimator = "bias_corrected"
)
with_source(
  autoplot(fit_hj) + theme_replication(),
  "Example of Jordà (2005); no counterpart in
  the paper."
)
```

![](replications_files/figure-html/unnamed-chunk-27-1.png)

**Original against lpirfs.** The code of Montiel Olea et al.
([2026](#ref-montielolea2026)), `ir_estim(..., 'bias_corr', true)`, runs
unchanged in Octave for every response to every shock of this example
and of `us_macro`
([data-raw/make_bc_octave.R](https://github.com/adaemmerp/lpirfs/blob/master/data-raw/make_bc_octave.R)).
The response of the output gap to the federal funds rate:

Code

``` r

hj <- fixture("bc_octave.rds")
irf_hj <- tidy(fit_hj)
irf_hj <- irf_hj[irf_hj$outcome == "GDP_gap", ]

# Largest difference relative to the size of the response, over all
# responses of both data sets
largest <- sapply(c("jorda", "us_macro"), function(name) {
  vars <- hj[[name]]$vars
  data <- if (name == "jorda") interest_rules_var_data else us_macro
  fit <- lp(
    data,
    outcome = tidyselect::all_of(vars),
    lags = 4,
    horizons = 20,
    identify = recursive(order = tidyselect::all_of(vars)),
    estimator = "bias_corrected"
  )
  irf <- tidy(fit)
  ref <- hj[[name]]$corrected
  max(sapply(rownames(ref), function(r) {
    os <- strsplit(r, ":")[[1]]
    ours <- irf$estimate[irf$outcome == os[1] & irf$shock == os[2]]
    max(abs(ours - ref[r, ])) / max(abs(ref[r, ]))
  }))
})

hj_table <- compare(
  h = irf_hj$h,
  original = unname(hj$jorda$corrected["GDP_gap:FF", ]),
  lpirfs = irf_hj$estimate
)
show_table(
  hj_table[hj_table$h %in% seq(0, 20, 4), ],
  digits = 6,
  note = sprintf(
    paste(
      "Largest difference relative to the size of the",
      "response, over all 18 responses: %.1e"
    ),
    max(largest)
  )
)
```

| h | original | lpirfs | difference |
|----|----|----|----|
| 0 | 0.000000000000000252246 | 0 | −2.5 × 10⁻¹⁶ |
| 4 | −0.441530 | −0.441530 | 3.3 × 10⁻¹⁶ |
| 8 | −0.745733 | −0.745733 | 2.0 × 10⁻¹⁵ |
| 12 | −0.511158 | −0.511158 | 6.7 × 10⁻¹⁶ |
| 16 | −0.0761296 | −0.0761296 | 8.3 × 10⁻¹⁷ |
| 20 | 0.191619 | 0.191619 | 1.3 × 10⁻¹⁵ |
| Largest difference relative to the size of the response, over all 18 responses: 9.0e-15 |  |  |  |

### The Monte Carlo of the paper

Herbst and Johannsen ([2024, sec. 3.2](#ref-herbst2024)) illustrate the
bias with an AR(1), y_t = \varepsilon_t + \rho y\_{t-1} + \nu_t, where
the researcher observes the shock \varepsilon_t and controls for
y\_{t-1} (`lags = lag_lengths(1, shock = 0)`). The figures repeat their
Monte Carlo with
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md), 5000
replications instead of their 1,000,000
([data-raw/sim_bias_correction.R](https://github.com/adaemmerp/lpirfs/blob/master/data-raw/sim_bias_correction.R)).

Code

``` r

ar1 <- fixture("bc_ar1.rds")
res <- ar1$results[ar1$results$spec == "paper", ]
res$panel <- sprintf("rho = %.2f", res$rho)
res$sample <- factor(res$T)
ols <- rbind(
  data.frame(
    res[c("panel", "sample", "h")],
    series = "B_h (eq. 6)",
    bias = res$approx
  ),
  data.frame(
    res[c("panel", "sample", "h")],
    series = "Monte Carlo",
    bias = res$bias_ols
  )
)
colours_T <- c(`100` = "#D55E00", `200` = "#009E73")

p <- ggplot2::ggplot(
  ols,
  ggplot2::aes(h, bias, colour = sample, linetype = series)
) +
  ggplot2::geom_hline(yintercept = 0, colour = "grey60") +
  ggplot2::geom_line() +
  ggplot2::facet_wrap(~panel, ncol = 1) +
  ggplot2::scale_colour_manual(values = colours_T) +
  ggplot2::scale_x_continuous(breaks = seq(0, 20, 4)) +
  ggplot2::scale_y_continuous(breaks = seq(-1, 0, 0.25)) +
  ggplot2::coord_cartesian(
    xlim = c(0, 20),
    ylim = c(-1.2, 0.05),
    expand = FALSE
  ) +
  ggplot2::labs(x = "h", y = "Mean bias", colour = "T", linetype = NULL) +
  theme_replication(
    legend.position = "bottom",
    panel.spacing = ggplot2::unit(1.5, "lines")
  )
with_source(
  p,
  "Bias of the ordinary local projection. Replicates Figure 2
  of Herbst and Johannsen (2024, p. 6), with its axis limits."
)
```

![](replications_files/figure-html/unnamed-chunk-29-1.png)

Code

``` r

p <- ggplot2::ggplot(
  res,
  ggplot2::aes(h, bias_bcc, colour = sample, linetype = sample)
) +
  ggplot2::geom_hline(yintercept = 0, colour = "grey60") +
  ggplot2::geom_line() +
  ggplot2::facet_wrap(~panel) +
  ggplot2::scale_colour_manual(values = colours_T) +
  ggplot2::scale_linetype_manual(
    values = c(`100` = "dotdash", `200` = "solid")
  ) +
  ggplot2::scale_x_continuous(breaks = seq(0, 20, 4)) +
  ggplot2::scale_y_continuous(breaks = round(seq(-0.3, 0.1, 0.1), 1)) +
  ggplot2::coord_cartesian(
    xlim = c(0, 20),
    ylim = c(-0.35, 0.12),
    expand = FALSE
  ) +
  ggplot2::labs(x = "h", y = "Mean bias", colour = "T", linetype = "T") +
  theme_replication(
    legend.position = "bottom",
    panel.spacing = ggplot2::unit(1.5, "lines")
  )
with_source(
  p,
  "Bias after the correction. Replicates panels (a) and (c) of
  Figure 3 of Herbst and Johannsen (2024, p. 8), with their axis limits."
)
```

![](replications_files/figure-html/unnamed-chunk-30-1.png)

**Original against lpirfs.** The approximate bias B_h of eq. (6) against
the mean bias of the ordinary local projection in the simulation:

Code

``` r

sel <- res[res$h %in% c(1, 5, 10, 20), ]
cbind(
  compare(
    case = sprintf("rho = %.2f, T = %d", sel$rho, sel$T),
    h = sel$h,
    original = sel$approx,
    lpirfs = sel$bias_ols
  ),
  mc.error = sel$se_ols,
  bias_corrected = sel$bias_bcc
) |>
  show_table(
    group = "case",
    digits = 3,
    sci = NULL,
    labels = list(
      original = "B_h (eq. 6)",
      lpirfs = "lpirfs",
      mc.error = "Monte Carlo error",
      bias_corrected = "lpirfs, corrected"
    )
  )
```

| h | B_h (eq. 6) | lpirfs | difference | Monte Carlo error | lpirfs, corrected |
|----|----|----|----|----|----|
| rho = 0.90, T = 100 |  |  |  |  |  |
| 1 | −0.0192 | −0.0277 | −0.00849 | 0.00248 | −0.00880 |
| 5 | −0.0742 | −0.0829 | −0.00874 | 0.00404 | −0.0132 |
| 10 | −0.111 | −0.115 | −0.00426 | 0.00445 | −0.0151 |
| 20 | −0.140 | −0.120 | 0.0198 | 0.00449 | 0.00183 |
| rho = 0.90, T = 200 |  |  |  |  |  |
| 1 | −0.00955 | −0.0106 | −0.00105 | 0.00170 | −0.00112 |
| 5 | −0.0361 | −0.0381 | −0.00193 | 0.00281 | −0.00287 |
| 10 | −0.0526 | −0.0501 | 0.00252 | 0.00317 | 0.000376 |
| 20 | −0.0623 | −0.0540 | 0.00834 | 0.00328 | 0.00490 |
| rho = 0.95, T = 100 |  |  |  |  |  |
| 1 | −0.0197 | −0.0263 | −0.00661 | 0.00256 | −0.00697 |
| 5 | −0.0884 | −0.113 | −0.0246 | 0.00447 | −0.0310 |
| 10 | −0.156 | −0.177 | −0.0213 | 0.00548 | −0.0413 |
| 20 | −0.250 | −0.229 | 0.0215 | 0.00599 | −0.0291 |
| rho = 0.95, T = 200 |  |  |  |  |  |
| 1 | −0.00980 | −0.0121 | −0.00230 | 0.00175 | −0.00237 |
| 5 | −0.0430 | −0.0521 | −0.00908 | 0.00309 | −0.0104 |
| 10 | −0.0738 | −0.0794 | −0.00569 | 0.00383 | −0.00977 |
| 20 | −0.111 | −0.111 | −0.000104 | 0.00435 | −0.0104 |

The tests require the mean bias to lie within 25% of B_h plus three
Monte Carlo errors, and the correction to reduce the absolute bias from
h = 2 on. As in the paper, the correction removes most of the bias but
adds variance.

## Montiel Olea, Plagborg-Møller, Qian and Wolf (2026)

The Primer recommends bias-corrected local projections with percentile-t
bands from a recursive VAR bootstrap (Section VI.A and Supplemental
Appendix B). `inference = "bootstrap"` follows the authors’ code
(github.com/ckwolf92/lp_var_nberma, MIT): a VAR with the Pope
([1990](#ref-pope1990)) correction generates the samples, the same local
projection is estimated on each, and the band comes from the quantiles
of the t statistics around the response of the VAR. Residual vectors are
drawn with replacement.

``` r

set.seed(2026)
fit_boot <- lp(
  interest_rules_var_data,
  outcome = c(GDP_gap, Infl, FF),
  shock = FF,
  lags = 4,
  horizons = 12,
  identify = recursive(),
  estimator = "bias_corrected",
  inference = "bootstrap"
)
with_source(
  autoplot(fit_boot) + theme_replication(),
  "Example of Jordà (2005); no counterpart in
  the paper."
)
```

![](replications_files/figure-html/unnamed-chunk-32-1.png)

**Original against lpirfs.** The authors’ functions run unchanged in
Octave with the random numbers of R
([data-raw/make_boot_octave.R](https://github.com/adaemmerp/lpirfs/blob/master/data-raw/make_boot_octave.R)).
With 200 bootstrap samples, the 90% band of the bias-corrected response
of the output gap to the federal funds rate:

Code

``` r

boot_ref <- fixture("boot_octave.rds")
reps <- boot_ref$settings$reps

# lp() for a case of the stored results, with the same random numbers
boot_fit <- function(name, bc) {
  case <- boot_ref[[name]]
  set.seed(case$seed)
  estimator <- if (bc) "bias_corrected" else "ols"
  options <- lp_options(boot_reps = reps)
  switch(
    name,
    primer_recursive = lp(
      interest_rules_var_data,
      outcome = c(GDP_gap, Infl, FF),
      lags = 4,
      horizons = 12,
      identify = recursive(),
      vcov = "HC1",
      estimator = estimator,
      inference = "bootstrap",
      options = options
    ),
    primer_observed = lp(
      interest_rules_var_data,
      outcome = c(GDP_gap, Infl, FF),
      shock = GDP_gap,
      controls = c(Infl, FF),
      lags = 4,
      horizons = 12,
      vcov = "HC1",
      estimator = estimator,
      inference = "bootstrap",
      options = options
    ),
    mopm_jorda = lp(
      interest_rules_var_data,
      outcome = c(GDP_gap, Infl, FF),
      shock = FF,
      lags = 4,
      horizons = 12,
      identify = recursive(),
      vcov = "iid",
      inference = "bootstrap",
      options = options
    ),
    mopm_ar1 = lp(
      case$data,
      outcome = y,
      lags = 1,
      horizons = 12,
      identify = recursive(),
      vcov = "iid",
      inference = "bootstrap",
      options = options
    )
  )
}

# Largest difference of the bands over all responses and both levels,
# relative to the width of the band. The responses are compared from h = 1:
# at h = 0 they are set to 0 or 1, and the original has rounding noise.
largest_band_difference <- function(name, bc) {
  case <- boot_ref[[name]]
  fit <- boot_fit(name, bc)
  alphas <- boot_ref$settings$alphas
  td <- tidy(fit, conf.level = 1 - alphas)
  runs <- Filter(function(r) r$bc == bc, case$runs)
  max(sapply(runs, function(run) {
    max(sapply(seq_along(alphas), function(a) {
      b <- td[
        td$outcome == case$vars[run$resp] &
          td$shock == case$vars[run$innov] &
          abs(td$conf.level - (1 - alphas[a])) < 1e-12,
      ]
      b <- b[base::order(b$h), ][-1, ]
      width <- (run$upper[, a] - run$lower[, a])[-1]
      max(
        abs(b$conf.low - run$lower[-1, a]) / width,
        abs(b$conf.high - run$upper[-1, a]) / width
      )
    }))
  }))
}

boot_largest <- c(
  recursive_shock = max(
    largest_band_difference("primer_recursive", TRUE),
    largest_band_difference("primer_recursive", FALSE)
  ),
  observed_shock = max(
    largest_band_difference("primer_observed", TRUE),
    largest_band_difference("primer_observed", FALSE)
  )
)

fit_ref <- boot_fit("primer_recursive", bc = TRUE)
run <- Filter(
  function(r) r$bc && r$resp == 1 && r$innov == 3,
  boot_ref$primer_recursive$runs
)[[1]]
band <- tidy(fit_ref, conf.level = 0.9)
band <- band[band$outcome == "GDP_gap" & band$shock == "FF", ]
at <- band$h %in% c(0, 3, 6, 9, 12)
rbind(
  compare(
    bound = "lower",
    h = band$h[at],
    original = run$lower[at, "alpha0.1"],
    lpirfs = band$conf.low[at]
  ),
  compare(
    bound = "upper",
    h = band$h[at],
    original = run$upper[at, "alpha0.1"],
    lpirfs = band$conf.high[at]
  )
) |>
  show_table(
    group = "bound",
    digits = 6,
    note = sprintf(
      paste(
        "Largest difference relative to the width of the",
        "band, over all responses, both levels, with and",
        "without the correction: %.1e (recursive), %.1e",
        "(observed shock)"
      ),
      boot_largest[["recursive_shock"]],
      boot_largest[["observed_shock"]]
    )
  )
```

| h | original | lpirfs | difference |
|----|----|----|----|
| lower |  |  |  |
| 0 | −0.00000000000000123606 | 0 | 1.2 × 10⁻¹⁵ |
| 3 | −0.576822 | −0.576822 | −5.7 × 10⁻¹⁴ |
| 6 | −1.00149 | −1.00149 | 6.3 × 10⁻¹⁴ |
| 9 | −1.24446 | −1.24446 | 9.1 × 10⁻¹⁵ |
| 12 | −0.890409 | −0.890409 | 3.9 × 10⁻¹⁴ |
| upper |  |  |  |
| 0 | 0.00000000000000183277 | 0 | −1.8 × 10⁻¹⁵ |
| 3 | −0.0746085 | −0.0746085 | −1.3 × 10⁻¹³ |
| 6 | −0.370736 | −0.370736 | −3.9 × 10⁻¹⁴ |
| 9 | −0.510419 | −0.510419 | −2.7 × 10⁻¹⁴ |
| 12 | −0.0906480 | −0.0906480 | 3.4 × 10⁻¹⁴ |
| Largest difference relative to the width of the band, over all responses, both levels, with and without the correction: 6.2e-13 (recursive), 9.3e-14 (observed shock) |  |  |  |

The tests also compare the response of the bootstrap VAR, the bootstrap
samples and the estimates on the first samples.

## Montiel Olea and Plagborg-Møller (2021)

Montiel Olea and Plagborg-Møller ([2021, sec. 5](#ref-montielolea2021))
introduce the recursive VAR bootstrap with percentile-t intervals for
lag-augmented local projections. Their `ir_estim.m`
(github.com/jm4474/Lag-augmented_LocalProjections, MIT) with
`se_homosk = true` corresponds to
[`recursive()`](https://adaemmerp.github.io/lpirfs/reference/recursive.md)
with the shock ordered last and `vcov = "iid"`.

Code

``` r

mopm_largest <- c(
  jorda = largest_band_difference("mopm_jorda", FALSE),
  ar1 = largest_band_difference("mopm_ar1", FALSE)
)
```

**Original against lpirfs.** Run in Octave with the random numbers of R,
their code gives the same bands for the responses of
`interest_rules_var_data` to the federal funds rate and for an AR(1):
the largest differences relative to the width of the band are 1.7^{-13}
and 6.3^{-15}.

**Table I of the paper** (p. 1797) reports the coverage of 90% intervals
in an AR(1) with T = 240. Its column LP-LA_b is the lag-augmented local
projection with the bootstrap,
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) with
`lags = 1`. The table uses the wild bootstrap,
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) draws
residuals with replacement; with i.i.d. innovations both are valid
([data-raw/sim_bootstrap.R](https://github.com/adaemmerp/lpirfs/blob/master/data-raw/sim_bootstrap.R),
[data-raw/sim_bootstrap_octave.R](https://github.com/adaemmerp/lpirfs/blob/master/data-raw/sim_bootstrap_octave.R)).

Code

``` r

sim <- fixture("boot_sim.rds")
sim_oct <- fixture("boot_sim_octave.rds")
hc1 <- sim$table1
oct <- sim_oct$results
cov_long <- rbind(
  data.frame(
    hc1[c("rho", "h")],
    series = "Table I (wild bootstrap)",
    coverage = hc1$coverage_published
  ),
  data.frame(
    hc1[c("rho", "h")],
    series = "lpirfs, HC1",
    coverage = hc1$coverage
  ),
  data.frame(
    oct[c("rho", "h")],
    series = "their code, i.i.d. bootstrap",
    coverage = oct$coverage
  )
)
cov_long$panel <- paste("rho =", cov_long$rho)
p <- ggplot2::ggplot(
  cov_long,
  ggplot2::aes(h, coverage, colour = series, shape = series)
) +
  ggplot2::geom_hline(yintercept = 0.9, colour = "grey60") +
  ggplot2::geom_line() +
  ggplot2::geom_point() +
  ggplot2::facet_wrap(~panel, ncol = 2) +
  ggplot2::scale_colour_manual(
    values = c("#000000", "#E69F00", "#009E73")
  ) +
  ggplot2::labs(x = "Horizon", y = "Coverage", colour = NULL, shape = NULL) +
  theme_replication(legend.position = "bottom")
with_source(
  p,
  "Coverage of 90% intervals; lpirfs with 5000 repetitions,
  their code with 500. Replicates column LP-LA_b of Table I of Montiel Olea
  and Plagborg-Møller (2021, p. 1797)."
)
```

![](replications_files/figure-html/unnamed-chunk-35-1.png)

Code

``` r

cov_table <- compare(
  rho = paste("rho =", hc1$rho),
  h = hc1$h,
  original = hc1$coverage_published,
  lpirfs = hc1$coverage
)
show_table(
  cov_table,
  group = "rho",
  decimals = 3,
  sci = NULL,
  labels = list(original = "Table I")
)
```

| h          | Table I | lpirfs | difference |
|------------|---------|--------|------------|
| rho = 0    |         |        |            |
| 1          | 0.902   | 0.895  | −0.007     |
| 6          | 0.908   | 0.899  | −0.009     |
| 12         | 0.909   | 0.900  | −0.009     |
| 36         | 0.903   | 0.901  | −0.002     |
| 60         | 0.898   | 0.897  | −0.001     |
| rho = 0.5  |         |        |            |
| 1          | 0.906   | 0.891  | −0.015     |
| 6          | 0.895   | 0.897  | 0.002      |
| 12         | 0.906   | 0.885  | −0.021     |
| 36         | 0.900   | 0.899  | −0.001     |
| 60         | 0.905   | 0.896  | −0.009     |
| rho = 0.95 |         |        |            |
| 1          | 0.892   | 0.896  | 0.004      |
| 6          | 0.903   | 0.891  | −0.012     |
| 12         | 0.889   | 0.876  | −0.013     |
| 36         | 0.885   | 0.870  | −0.015     |
| 60         | 0.892   | 0.893  | 0.001      |
| rho = 1    |         |        |            |
| 1          | 0.895   | 0.899  | 0.004      |
| 6          | 0.875   | 0.867  | −0.008     |
| 12         | 0.843   | 0.834  | −0.009     |
| 36         | 0.741   | 0.732  | −0.009     |
| 60         | 0.642   | 0.645  | 0.003      |

Every cell lies within 0.021 of the table, at most about three Monte
Carlo errors. As in the paper, the intervals cover clearly too rarely
only with a unit root at long horizons.

## Dube, Girardi, Jordà and Taylor (2025)

LP-DiD (`identify = diff_in_diff()`) estimates the effect of a staggered
binary treatment. The comparisons use the authors’ replication package
(JAE Data Archive, <doi:10.15456/jae.2025155.1159719289>) and their R
scripts. The data are not part of lpirfs, so the results were computed
in advance.

**The authors’ R scripts.** `LP_DiD_R_example_VW.R` and
`LP_DiD_R_example_EW.R` (github.com/danielegirardi/lpdid) estimate the
event study and the pooled effects on `lpdidtestdata1.dta` with `fixest`
([data-raw/make_lpdid_rscripts.R](https://github.com/adaemmerp/lpirfs/blob/master/data-raw/make_lpdid_rscripts.R)).
The same with
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md):

``` r

d <- haven::read_dta("http://fmwww.bc.edu/repec/bocode/l/lpdidtestdata1.dta")
fit <- lp(
  d,
  outcome = Y,
  shock = treat,
  horizons = 5,
  panel = panel(unit, time, fe = "time"),
  identify = diff_in_diff(
    pre = 5,
    weights = "variance",
    pooled = TRUE
  )
)
```

The tests download the data: all estimates and the variance-weighted
standard errors agree to 10^{-8}. The equally weighted standard errors
of the scripts treat the weights as known; those of
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) include
their estimation and agree with
[`did::att_gt()`](https://bcallaway11.github.io/did/reference/att_gt.html)
([Callaway and Sant’Anna 2021](#ref-callaway2021)).

**The simulations.** The replication package stores the authors’
estimates for each of 200 simulated panels in Section 5 and 200 in
Appendix D, where the treatment switches on and off. Section 5 with
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md):

``` r

lp(
  d,
  outcome = ln_y,
  shock = treat,
  horizons = 5,
  panel = panel(stateid, year, fe = "time"),
  identify = diff_in_diff(
    pre = 5,
    weights = "equal",
    baseline = "all"
  )
)
```

Appendix D

``` r

lp(
  d,
  outcome = y,
  shock = treat,
  controls = dy,
  lags = lag_lengths(0, controls = 1),
  horizons = 10,
  panel = panel(unit, time, fe = "time"),
  identify = diff_in_diff(
    pre = 10,
    stable_after = 9,
    unknown_history = "clean",
    baseline = 9
  )
)
```

The table gives the largest difference per estimator, relative to
`max(1, |stored|)`; the do-files store floats with a precision of about
6 \times 10^{-8}
([data-raw/make_lpdid_sim.R](https://github.com/adaemmerp/lpirfs/blob/master/data-raw/make_lpdid_sim.R)).

Code

``` r

sim_did_ref <- fixture("lpdid_sim.rds")
variants <- c(
  lp_did = "LP-DiD",
  rw_lp_did = "Reweighted LP-DiD",
  pmd_lpdid = "PMD LP-DiD",
  rw_pmd_lpdid = "Reweighted PMD LP-DiD"
)
simulations <- c(main = "Section 5", appendix = "Appendix D")
cells <- sim_did_ref$cells
cells$simulation <- simulations[cells$simulation]
cells$variant <- variants[cells$variant]
show_table(
  cells,
  group = "simulation",
  sci = "max_rel_diff",
  labels = list(
    variant = "estimator",
    n = "estimates",
    max_rel_diff = "largest difference",
    beyond_tol = "beyond 2.5e-7",
    stored_missing = "stored as missing"
  ),
  exact = c("n", "beyond_tol", "stored_missing")
)
```

| estimator | estimates | largest difference | beyond 2.5e-7 | stored as missing |
|----|----|----|----|----|
| Section 5 |  |  |  |  |
| LP-DiD | 2000 | 9.7 × 10⁻⁸ | 0 | 0 |
| Reweighted LP-DiD | 2000 | 1.1 × 10⁻⁷ | 0 | 0 |
| PMD LP-DiD | 2000 | 9.1 × 10⁻⁸ | 0 | 0 |
| Reweighted PMD LP-DiD | 2000 | 1.1 × 10⁻⁷ | 0 | 0 |
| Appendix D |  |  |  |  |
| LP-DiD | 4000 | 1.4 × 10⁻⁷ | 0 | 0 |
| Reweighted LP-DiD | 3800 | 1.9 × 10⁻⁷ | 0 | 200 |
| PMD LP-DiD | 4000 | 1.5 | 3600 | 0 |
| Reweighted PMD LP-DiD | 4000 | 1.5 | 3600 | 0 |

The differences in Appendix D are by design. At h = -2, the control
y\_{t-1} - y\_{t-2} reproduces the outcome; the do-files store a missing
value, [`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) the
value 0. And the PMD estimators of
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) require, as
the Stata command `lpdid`, that the periods of the pre-treatment mean
are themselves free of changes, which the do-files require for fewer
periods.

**Tables 1 and D.1 against lpirfs.** Root mean squared errors (times
100) from the estimates of
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md). In Table
D.1, the PMD rows differ for the reason above, and
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) has the
smaller error.

Code

``` r

rmse <- sim_did_ref$rmse
rmse$table <- c(main = "Table 1", appendix = "Table D.1")[rmse$simulation]
rmse$variant <- variants[rmse$variant]
wide <- side_by_side(
  rmse,
  c("table", "variant"),
  "event_time",
  "published",
  "lpirfs",
  sources = c("paper", "lpirfs")
)
wide$row <- paste(wide$variant, wide$source, sep = ", ")
wide$variant <- wide$source <- NULL
gt::gt(wide, groupname_col = "table", rowname_col = "row") |>
  gt::fmt_number(decimals = 2) |>
  gt::sub_missing(missing_text = "") |>
  gt::tab_spanner(
    "Periods relative to treatment",
    columns = -tidyselect::all_of(c("table", "row"))
  ) |>
  gt::tab_options(
    table.font.size = gt::pct(80),
    data_row.padding = gt::px(2),
    row_group.font.weight = "bold"
  )
```

[TABLE]

[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) needs about
15 milliseconds for one data set of Section 5.

**Figure 3: banking deregulation and the labor share.** Specification
(A) has no controls; (B) controls for the changes of the other reform
from t - 4 to t + h; (C) adds lags of the labor share; (D) adds four
lags of real state GDP, the corporate tax rate and union membership:

``` r

lp(
  bank,
  outcome = laborsh_private,
  shock = intbanking,
  lags = lag_lengths(4, outcome = 5),
  controls = c(grgsp, corptax, unionmem),
  horizons = 9,
  panel = panel(statenum, year, fe = "time"),
  identify = diff_in_diff(pre = 9)
)
```

Code

``` r

apps <- fixture("lpdid_apps.rds")
f3 <- apps$fig3
f3 <- f3[!(f3$spec == "B" & f3$h == 0), ]
f3$spec[f3$spec == "B, h = 0 as published"] <- "B"
f3$treatment <- factor(
  f3$treatment,
  c("intbanking", "intbranching"),
  c("Interstate banking", "Interstate branching")
)
f3_colours <- c(A = "#000000", B = "#0072B2", C = "#D55E00", D = "#009E73")
p <- ggplot2::ggplot(f3, ggplot2::aes(h, estimate, colour = spec)) +
  ggplot2::geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.3) +
  ggplot2::geom_pointrange(
    ggplot2::aes(ymin = conf.low, ymax = conf.high),
    position = ggplot2::position_dodge(width = 0.6),
    size = 0.2
  ) +
  ggplot2::facet_wrap(~treatment) +
  ggplot2::scale_colour_manual(values = f3_colours) +
  ggplot2::labs(
    x = "Years relative to the reform",
    y = "Labor share",
    colour = "Specification",
    caption = "95% intervals"
  ) +
  theme_replication(legend.position = "bottom")
with_source(
  p,
  "Replicates Figure 3 of Dube, Girardi, Jordà and Taylor
  (2025). At h = 0, (B) also controls for the change of the other reform in
  t + 1, as in figure_3.do."
)
```

![](replications_files/figure-html/unnamed-chunk-43-1.png)

**Figure 4: democracy and growth.** The effect of democratization on log
GDP per capita times 100, with the data of Acemoglu et al.
([2019](#ref-acemoglu2019)) and four lags of the outcome. Panel 1
compares new democracies with countries that were autocracies in t - 1
and t; panels 2 to 4 require 20 years without a change before t, panel 3
also clean controls up to t + h, and panel 4 weights all
democratizations equally:

``` r

lp(
  ddcg,
  outcome = y,
  shock = dem,
  lags = 4,
  horizons = 30,
  panel = panel(wbcode2, year, fe = "time"),
  identify = diff_in_diff(
    pre = 20,
    stable_after = 20,
    control = "untreated",
    future = "none",
    unknown_history = "clean",
    weights = "equal"
  ),
  vcov = "HC0"
)
```

Code

``` r

f4 <- apps$fig4
f4$panel <- factor(
  f4$panel,
  1:4,
  c(
    "1: autocracy in t - 1 and t",
    "2: 20 years without change",
    "3: as 2, controls clean to t + h",
    "4: as 2, equal weights"
  )
)
p <- ggplot2::ggplot(f4, ggplot2::aes(h, estimate)) +
  ggplot2::geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.3) +
  ggplot2::geom_ribbon(
    ggplot2::aes(ymin = conf.low, ymax = conf.high),
    fill = "#0072B2",
    alpha = 0.2
  ) +
  ggplot2::geom_line(colour = "#0072B2") +
  ggplot2::facet_wrap(~panel) +
  ggplot2::labs(
    x = "Years relative to democratization",
    y = "Log GDP per capita x 100"
  ) +
  theme_replication()
with_source(
  p,
  "Replicates Figure 4 of Dube, Girardi, Jordà and Taylor
  (2025)."
)
```

![](replications_files/figure-html/unnamed-chunk-45-1.png)

**The do-files and the figures against lpirfs.** An R transcription of
`figure_3.do` and `figure_4.do` runs the same regressions with
[`fixest::feols()`](https://lrberge.github.io/fixest/reference/feols.html)
(for panel 4 of Figure 4, the regression adjustment of `teffects ra`).
The published values are read from the vector paths of the PDF figures,
to the precision of the drawing
([data-raw/make_lpdid_apps.R](https://github.com/adaemmerp/lpirfs/blob/master/data-raw/make_lpdid_apps.R)).
The table gives the largest differences per line: relative for the
do-files, absolute for the figures.

Code

``` r

app_diff <- function(x, figure, line) {
  keep <- abs(x$ref_std.error) > 1e-10
  x <- x[keep, ]
  rel <- function(a, b) abs(a / b - 1)
  out <- stats::aggregate(
    cbind(
      do_file_estimate = rel(x$estimate, x$ref_estimate),
      do_file_std.error = rel(x$std.error, x$ref_std.error),
      figure_estimate = abs(x$estimate - x$pdf_estimate),
      figure_std.error = abs(x$std.error - x$pdf_std.error)
    ) ~ line,
    data.frame(line = line[keep]),
    max
  )
  cbind(figure = figure, out)
}
rbind(
  app_diff(
    apps$fig3,
    "Figure 3 (estimates about -0.04 to 0.01)",
    paste(apps$fig3$treatment, apps$fig3$spec)
  ),
  app_diff(
    apps$fig4,
    "Figure 4 (estimates about -8 to 30)",
    paste("panel", apps$fig4$panel)
  )
) |>
  show_table(
    group = "figure",
    sci = c("do_file_estimate", "do_file_std.error"),
    digits = 2,
    labels = list(
      do_file_estimate = "estimate",
      do_file_std.error = "std. error",
      figure_estimate = "estimate",
      figure_std.error = "std. error"
    )
  ) |>
  gt::tab_spanner(
    "do-file (relative)",
    columns = c("do_file_estimate", "do_file_std.error")
  ) |>
  gt::tab_spanner(
    "published figure (absolute)",
    columns = c("figure_estimate", "figure_std.error")
  )
```

[TABLE]

Horizons that the lags of the outcome set to zero are left out.

## Cameron, Gelbach and Miller (2008)

Cameron et al. ([2008](#ref-cameron2008)) introduce the wild cluster
bootstrap-t with the null hypothesis imposed, which
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) uses in
panels with `inference = "bootstrap"`. The bootstrap test is inverted
into a band as in boottest ([Roodman et al. 2019](#ref-roodman2019)).

**Original against lpirfs.** fwildclusterboot (version 0.14.3, Fischer
and Roodman, GPL-3) implements the same bootstrap for
[`lm()`](https://rdrr.io/r/stats/lm.html) regressions. Its `boottest()`
runs on the LP-DiD regressions of eight units of `sim_did`
([data-raw/make_wild_fwcb.R](https://github.com/adaemmerp/lpirfs/blob/master/data-raw/make_wild_fwcb.R)).
With eight clusters, both enumerate all 2^8 = 256 sign vectors, so the
bands must agree exactly:

``` r

fwcb <- fixture("wild_fwcb.rds")$did_enumerated
set.seed(1)
fit <- lp(
  sim_did[sim_did$unit %in% fwcb$units, ],
  outcome = y,
  shock = treat,
  horizons = 2,
  panel = panel(unit, time, fe = "time"),
  identify = diff_in_diff(pre = 2),
  inference = "bootstrap"
)
```

Code

``` r

bands <- do.call(
  rbind,
  lapply(fwcb$horizons, function(r) {
    ours <- tidy(fit, conf.level = r$levels)
    ours <- ours[ours$h == r$h, ]
    rbind(
      compare(
        h = paste("h =", r$h),
        level = r$levels,
        end = "low",
        original = r$ci[, 1],
        lpirfs = ours$conf.low
      ),
      compare(
        h = paste("h =", r$h),
        level = r$levels,
        end = "high",
        original = r$ci[, 2],
        lpirfs = ours$conf.high
      )
    )
  })
)
bands <- bands[order(bands$h, bands$level), ]
show_table(bands, group = "h", digits = 6)
```

[TABLE]

At h = 2 and 90%, fwildclusterboot returns no band; there the band of
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) agrees with
a transcription with [`lm()`](https://rdrr.io/r/stats/lm.html) and
[`sandwich::vcovCL()`](https://zeileis.codeberg.page/sandwich/reference/vcovCL.html)
([data-raw/make_wild_reference.R](https://github.com/adaemmerp/lpirfs/blob/master/data-raw/make_wild_reference.R)),
against which the tests check all cases to 10^{-8}. With 9999 random
draws, p-values differ by at most 0.003 and the ends of the bands by at
most 0.06 standard errors, which is simulation error.

**Table 2 of the paper** (p. 419) reports how often tests of a true null
reject at 5% with `G` clusters of 30 observations. Row 3 uses clustered
standard errors, row 13 the wild cluster bootstrap-t. In
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md), each
cluster is a panel unit, and the null is rejected when the true value
lies outside the 95% band; 1000 repetitions with 399 bootstrap samples,
as in the paper
([data-raw/sim_wild_cgm.R](https://github.com/adaemmerp/lpirfs/blob/master/data-raw/sim_wild_cgm.R)).

Code

``` r

cgm <- fixture("wild_cgm.rds")
rates <- rbind(
  data.frame(
    row = "Row 3 (clustered)",
    G = cgm$published$G,
    original = cgm$published$row3,
    lpirfs = cgm$lpirfs$row3
  ),
  data.frame(
    row = "Row 13 (wild cluster bootstrap)",
    G = cgm$published$G,
    original = cgm$published$row13,
    lpirfs = cgm$lpirfs$row13
  )
)
wide <- side_by_side(
  rates,
  "row",
  "G",
  "original",
  "lpirfs",
  sources = c("Table 2", "lpirfs")
)
gt::gt(wide, groupname_col = "row", rowname_col = "source") |>
  gt::fmt_number(decimals = 3) |>
  gt::tab_spanner(
    "Number of clusters G",
    columns = -tidyselect::all_of(c("row", "source"))
  ) |>
  gt::tab_options(
    table.font.size = gt::pct(85),
    data_row.padding = gt::px(2),
    row_group.font.weight = "bold"
  )
```

[TABLE]

All differences are within three Monte Carlo standard errors. As in the
paper, clustered standard errors reject far too often with few clusters,
and the wild cluster bootstrap stays close to 5%.

## Tenreyro and Thwaites (2016)

Tenreyro and Thwaites ([2016, sec. III.B](#ref-tenreyro2016)) let
monetary policy shocks of Romer and Romer ([2004](#ref-romer2004)) have
different effects when they raise and when they lower the federal funds
rate. For each horizon, they regress the outcome on the positive and the
negative part of the shock, \max(0, e) and \min(0, e), one lag of the
outcome and of the federal funds rate, a constant and a trend, 1969Q1 to
2002Q4. The coefficients of the two parts are what
`asymmetry(response = "conditional")` reports. The replication package
(code BSD-3-Clause, data CC BY 4.0) is not part of lpirfs, so the
results were computed in advance: its Matlab code builds the shocks and
estimates the regressions in Octave, and
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) estimates
them on the same data
([data-raw/make_tt_reference.R](https://github.com/adaemmerp/lpirfs/blob/master/data-raw/make_tt_reference.R)).

``` r

lp(
  d,
  outcome = c(GDP, Infl, FF),
  shock = shock,
  lags = lag_lengths(1, shock = 0),
  controls = FF,
  horizons = 20,
  asymmetry = asymmetry(
    response = "conditional",
    difference = TRUE
  ),
  options = lp_options(deterministic = "trend")
)
```

**Original against lpirfs.** The table gives the largest difference
between the coefficients of `stlpm2.m` and
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) over the 21
horizons, relative to the size of the coefficient:

Code

``` r

tt <- fixture("tt_asymmetry.rds")
oct <- tt$octave
ours <- tt$conditional[tt$conditional$conf.level == 0.9, ]
ours <- ours[match(
  paste(oct$variable, oct$part, oct$h),
  paste(ours$outcome, ours$asymmetry, ours$h)
), ]
rel <- abs(ours$estimate - oct$estimate) / abs(oct$estimate)
worst <- aggregate(
  list(difference = rel),
  list(outcome = oct$variable, part = oct$part),
  max
)
show_table(
  worst[order(match(worst$outcome, c("GDP", "Infl", "FF"))), ],
  labels = list(difference = "largest relative difference")
)
```

| outcome | part     | largest relative difference |
|---------|----------|-----------------------------|
| GDP     | negative | 4.2 × 10⁻¹⁰                 |
| GDP     | positive | 2.1 × 10⁻¹⁰                 |
| Infl    | negative | 2.8 × 10⁻¹⁴                 |
| Infl    | positive | 1.2 × 10⁻¹⁴                 |
| FF      | negative | 6.9 × 10⁻¹³                 |
| FF      | positive | 1.1 × 10⁻¹³                 |

**Table 2 of the paper** (p. 59) cumulates the responses of GDP and
inflation and scales them to a shock that moves the federal funds rate
by one point on impact; the response to a negative shock is turned in
sign, so that both describe a tightening:

Code

``` r

table2 <- function(variable, original_pos, original_neg) {
  coef <- function(part) {
    oct$estimate[oct$variable == variable & oct$part == part]
  }
  h <- c(4, 8, 12, 16)
  pos <- cumsum(coef("positive"))[h + 1] / tt$ff_impact[["positive"]]
  neg <- -cumsum(coef("negative"))[h + 1] / tt$ff_impact[["negative"]]
  rbind(
    compare(outcome = variable, shock = "positive", h = h,
            original = original_pos, lpirfs = pos),
    compare(outcome = variable, shock = "negative", h = h,
            original = original_neg, lpirfs = neg)
  )
}
show_table(
  rbind(
    table2("GDP", c(-0.0108, -0.0415, -0.0754, -0.0837),
           c(-0.0101, -0.0153, -0.0269, -0.0288)),
    table2("Infl", c(0.0018, -0.0097, -0.0254, -0.0420),
           c(-0.0098, -0.0185, -0.0039, 0.0141))
  ),
  group = "outcome",
  decimals = 4,
  sci = character(0),
  note = "The paper reports four decimals."
)
```

| shock                            | h   | original | lpirfs  | difference |
|----------------------------------|-----|----------|---------|------------|
| GDP                              |     |          |         |            |
| positive                         | 4   | −0.0108  | −0.0108 | 0.0000     |
| positive                         | 8   | −0.0415  | −0.0415 | 0.0000     |
| positive                         | 12  | −0.0754  | −0.0754 | 0.0000     |
| positive                         | 16  | −0.0837  | −0.0837 | 0.0000     |
| negative                         | 4   | −0.0101  | −0.0101 | 0.0000     |
| negative                         | 8   | −0.0153  | −0.0153 | 0.0000     |
| negative                         | 12  | −0.0269  | −0.0269 | 0.0000     |
| negative                         | 16  | −0.0288  | −0.0288 | 0.0000     |
| Infl                             |     |          |         |            |
| positive                         | 4   | 0.0018   | 0.0018  | 0.0000     |
| positive                         | 8   | −0.0097  | −0.0097 | 0.0000     |
| positive                         | 12  | −0.0254  | −0.0254 | 0.0000     |
| positive                         | 16  | −0.0420  | −0.0420 | 0.0000     |
| negative                         | 4   | −0.0098  | −0.0098 | 0.0000     |
| negative                         | 8   | −0.0185  | −0.0185 | 0.0000     |
| negative                         | 12  | −0.0039  | −0.0039 | 0.0000     |
| negative                         | 16  | 0.0141   | 0.0141  | 0.0000     |
| The paper reports four decimals. |     |          |         |            |

**Conditional and unconditional responses.** With an i.i.d. shock, the
coefficient of the positive part is the response to a shock of +1 given
that the shock is positive, and minus the coefficient of the negative
part is the response to a shock of -1 given that it is negative
([Gonçalves et al. 2021](#ref-goncalves2021), Remark 2). The default of
[`asymmetry()`](https://adaemmerp.github.io/lpirfs/reference/asymmetry.md)
is the response to a shock of +1 or -1 averaged over the distribution of
the shock ([Gonçalves et al. 2021, sec. 5](#ref-goncalves2021)), with
the lags of the shock and of its positive part in the regression. The
shock of Romer and Romer ([2004](#ref-romer2004)) has a standard
deviation of 0.62 points and ranges from -4 to 2.4, so shocks of one
point lie within the data; its first-order autocorrelation is -0.14.

``` r

lp(
  d,
  outcome = c(GDP, Infl, FF),
  shock = shock,
  lags = 1,
  controls = FF,
  horizons = 20,
  asymmetry = asymmetry(difference = TRUE),
  options = lp_options(deterministic = "trend")
)
```

Code

``` r

both <- function(x, response) {
  x <- x[x$conf.level == 0.9 & x$asymmetry %in% c("positive", "negative"), ]
  # Response to a shock of -1 given a negative shock: minus the coefficient
  if (response == "conditional") {
    neg <- x$asymmetry == "negative"
    x[neg, c("estimate", "conf.low", "conf.high")] <-
      -x[neg, c("estimate", "conf.high", "conf.low")]
  }
  x$response <- response
  x
}
irf <- rbind(
  both(tt$conditional, "conditional"),
  both(tt$unconditional, "unconditional")
)
irf$outcome <- factor(
  irf$outcome,
  c("GDP", "Infl", "FF"),
  c("GDP (log level)", "Inflation", "Federal funds rate")
)
irf$asymmetry <- factor(
  irf$asymmetry,
  c("positive", "negative"),
  c("Shock of +1", "Shock of -1")
)
colours <- c(conditional = "#0072B2", unconditional = "#E69F00")
p <- ggplot2::ggplot(irf, ggplot2::aes(h, estimate)) +
  ggplot2::geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.3) +
  ggplot2::geom_ribbon(
    ggplot2::aes(ymin = conf.low, ymax = conf.high, fill = response),
    alpha = 0.2
  ) +
  ggplot2::geom_line(ggplot2::aes(colour = response)) +
  ggplot2::facet_grid(outcome ~ asymmetry, scales = "free_y") +
  ggplot2::scale_colour_manual(
    values = colours,
    aesthetics = c("colour", "fill")
  ) +
  ggplot2::scale_x_continuous(breaks = c(0, 5, 10, 15, 20)) +
  ggplot2::labs(x = "Quarter", y = NULL, colour = NULL, fill = NULL,
                caption = "90% pointwise bands") +
  theme_replication(legend.position = "bottom")
with_source(
  p,
  "The conditional responses are the unscaled and unsmoothed coefficients
  behind Figure 6 of Tenreyro and Thwaites (2016, p. 58)."
)
```

![](replications_files/figure-html/unnamed-chunk-54-1.png)

The two responses differ in what they average over: the conditional ones
over the periods with a shock of the same sign, the unconditional ones
over all periods. The unconditional responses are consistent only for an
i.i.d. shock and the right lag order;
[`lp()`](https://adaemmerp.github.io/lpirfs/reference/lp.md) warns when
the first-order autocorrelation of the shock lies outside \pm
2/\sqrt{T}.

## References

Acemoglu, D., S. Naidu, P. Restrepo, and J. A. Robinson. 2019.
“Democracy Does Cause Growth.” *Journal of Political Economy* 127 (1):
47–100. <https://doi.org/10.1086/700936>.

Auerbach, A. J., and Y. Gorodnichenko. 2012. “Measuring the Output
Responses to Fiscal Policy.” *American Economic Journal: Economic
Policy* 4 (2): 1–27. <https://doi.org/10.1257/pol.4.2.1>.

Barnichon, R., and C. Brownlees. 2019. “Impulse Response Estimation by
Smooth Local Projections.” *Review of Economics and Statistics* 101 (3):
522–30. <https://doi.org/10.1162/rest_a_00778>.

Bauer, M. D., and E. T. Swanson. 2023. “A Reassessment of Monetary
Policy Surprises and High-Frequency Identification.” *NBER
Macroeconomics Annual* 37: 87–155. <https://doi.org/10.1086/723574>.

Blanchard, O., and R. Perotti. 2002. “An Empirical Characterization of
the Dynamic Effects of Changes in Government Spending and Taxes on
Output.” *Quarterly Journal of Economics* 117 (4): 1329–68.
<https://doi.org/10.1162/003355302320935043>.

Callaway, B., and P. H. C. Sant’Anna. 2021. “Difference-in-Differences
with Multiple Time Periods.” *Journal of Econometrics* 225 (2): 200–230.
<https://doi.org/10.1016/j.jeconom.2020.12.001>.

Cameron, A. C., J. B. Gelbach, and D. L. Miller. 2008. “Bootstrap-Based
Improvements for Inference with Clustered Errors.” *Review of Economics
and Statistics* 90 (3): 414–27. <https://doi.org/10.1162/rest.90.3.414>.

Dube, A., D. Girardi, Ò. Jordà, and A. M. Taylor. 2025. “A Local
Projections Approach to Difference-in-Differences.” *Journal of Applied
Econometrics* 40 (7): 741–58. <https://doi.org/10.1002/jae.70000>.

Gertler, M., and P. Karadi. 2015. “Monetary Policy Surprises, Credit
Costs, and Economic Activity.” *American Economic Journal:
Macroeconomics* 7 (1): 44–76. <https://doi.org/10.1257/mac.20130329>.

Gonçalves, S., A. M. Herrera, L. Kilian, and E. Pesavento. 2021.
“Impulse Response Analysis for Structural Dynamic Models with Nonlinear
Regressors.” *Journal of Econometrics* 225 (1): 107–30.
<https://doi.org/10.1016/j.jeconom.2021.06.009>.

Herbst, E. P., and B. K. Johannsen. 2024. “Bias in Local Projections.”
*Journal of Econometrics* 240 (1): 105655.
<https://doi.org/10.1016/j.jeconom.2024.105655>.

Inoue, A., Ò. Jordà, and G. M. Kuersteiner. 2026. “Inference for Local
Projections.” *Econometrics Journal* 29 (1): 2–26.
<https://doi.org/10.1093/ectj/utaf004>.

Jordà, Ò. 2005. “Estimation and Inference of Impulse Responses by Local
Projections.” *American Economic Review* 95 (1): 161–82.
<https://doi.org/10.1257/0002828053828518>.

Jordà, Ò., M. Schularick, and A. M. Taylor. 2017. “Macrofinancial
History and the New Business Cycle Facts.” *NBER Macroeconomics Annual
2016* 31: 213–63. <https://doi.org/10.1086/690241>.

Jordà, Ò., M. Schularick, and A. M. Taylor. 2020. “The Effects of
Quasi-Random Monetary Experiments.” *Journal of Monetary Economics* 112:
22–40. <https://doi.org/10.1016/j.jmoneco.2019.01.021>.

Montiel Olea, J. L., and M. Plagborg-Møller. 2019. “Simultaneous
Confidence Bands: Theory, Implementation, and an Application to SVARs.”
*Journal of Applied Econometrics* 34 (1): 1–17.
<https://doi.org/10.1002/jae.2656>.

Montiel Olea, J. L., and M. Plagborg-Møller. 2021. “Local Projection
Inference Is Simpler and More Robust Than You Think.” *Econometrica* 89
(4): 1789–823. <https://doi.org/10.3982/ECTA18756>.

Montiel Olea, J. L., M. Plagborg-Møller, E. Qian, and C. K. Wolf. 2026.
“Local Projections or Vector Autoregressions? A Primer for
Macroeconomists.” *NBER Macroeconomics Annual* 40: 111–52.
<https://doi.org/10.1086/738945>.

Pope, A. L. 1990. “Biases of Estimators in Multivariate Non-Gaussian
Autoregressions.” *Journal of Time Series Analysis* 11 (3): 249–58.
<https://doi.org/10.1111/j.1467-9892.1990.tb00056.x>.

Ramey, V. A., and S. Zubairy. 2018. “Government Spending Multipliers in
Good Times and in Bad: Evidence from US Historical Data.” *Journal of
Political Economy* 126 (2): 850–901. <https://doi.org/10.1086/696277>.

Romer, C. D., and D. H. Romer. 2004. “A New Measure of Monetary Shocks:
Derivation and Implications.” *American Economic Review* 94 (4):
1055–84. <https://doi.org/10.1257/0002828042002651>.

Roodman, D., M. Ø. Nielsen, J. G. MacKinnon, and M. D. Webb. 2019. “Fast
and Wild: Bootstrap Inference in Stata Using Boottest.” *Stata Journal*
19 (1): 4–60. <https://doi.org/10.1177/1536867X19830877>.

Tenreyro, S., and G. Thwaites. 2016. “Pushing on a String: US Monetary
Policy Is Less Powerful in Recessions.” *American Economic Journal:
Macroeconomics* 8 (4): 43–74. <https://doi.org/10.1257/mac.20150016>.

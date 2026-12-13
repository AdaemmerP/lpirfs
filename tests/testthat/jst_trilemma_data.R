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

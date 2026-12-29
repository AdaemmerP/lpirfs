#' @title Data to estimate fiscal multipliers
#' @description A tibble, containing data to estimate fiscal multipliers.
#'              This data was originally used by Auerbach and Gorodnichenko (2012).
#'              Ramey and Zubairy (2018) use this data to re-evaluate their results with local projections.
#'
#' @format A tibble with 248 quarterly observations (rows) and 7 variables (columns):
#' \describe{
#'   \item{Year}{Year of observation.}
#'   \item{Quarter}{Quarter of observation.}
#'   \item{Gov}{Logs of real government (federal, state, and local) purchases (consumption and investment).}
#'   \item{Tax}{Logs of real government receipts of direct and indirect taxes net of transfers to businesses
#'  and individuals.}
#'   \item{GDP}{Logs of real gross domestic product.}
#'   \item{GDP_MA}{7-quarter moving average growth rate of GDP.}
#'   \item{Gov_shock_mean}{Identified government spending shock. For details see Supplementary Appendix of Ramey and Zubairy (2018).}
#' }
#' Sample: 1947:I - 2008:IV
#' @references
#' Auerbach, A. J. and Gorodnichenko, Y. (2012). Measuring the Output
#' Responses to Fiscal Policy. *American Economic Journal: Economic Policy*
#' 4(2), 1-27. \doi{10.1257/pol.4.2.1}
#'
#' Jordà, Ò. (2005). Estimation and Inference of Impulse Responses by Local
#' Projections. *American Economic Review* 95(1), 161-182.
#' \doi{10.1257/0002828053828518}
#'
#' Ramey, V. A. and Zubairy, S. (2018). Government Spending Multipliers in
#' Good Times and in Bad: Evidence from US Historical Data. *Journal of
#' Political Economy* 126(2), 850-901. \doi{10.1086/696277}
#' @source \doi{10.1086/696277}
#' @examples
#' head(ag_data)
#'
#' # Government spending shock, after Ramey and Zubairy (2018)
#' lp(
#'   ag_data[-(1:6), ],
#'   outcome = c(Gov, GDP),
#'   shock = Gov_shock_mean,
#'   lags = 4,
#'   horizons = 12
#' )
"ag_data"



#' @title Data to estimate the effects of interest rate rules for monetary policy
#' @description A tibble, containing data to estimate the effects of interest rate rules for monetary policy.
#'              The data are used by Jordà (2005).
#' @format A tibble with 193 quarterly observations (rows) and 3 variables (columns):
#' \describe{
#'   \item{GDP_gap}{Percentage difference between real GDP and potential GDP (Congressional Budget Office).}
#'   \item{Infl}{Inflation: Percentage change in the GDP, chain weighted price index at annual rate.}
#'   \item{FF}{Federal funds rate: quarterly average of daily rates.}
#' }
#' Sample: 1955:I - 2003:I
#' @references
#' Jordà, Ò. (2005). Estimation and Inference of Impulse Responses by Local
#' Projections. *American Economic Review* 95(1), 161-182.
#' \doi{10.1257/0002828053828518}
#' @source \url{https://www.aeaweb.org/articles?id=10.1257/0002828053828518}
#' @examples
#' head(interest_rules_var_data)
#'
#' lp(
#'   interest_rules_var_data,
#'   outcome = c(GDP_gap, Infl, FF),
#'   lags = 4,
#'   horizons = 12,
#'   identify = recursive()
#' )
"interest_rules_var_data"


#' @title Data to estimate a standard monetary VAR
#'
#' @description A tibble, containing data to estimate a standard monetary VAR.
#'
#' @format A tibble with 494 monthly observations (rows) and 6 variables (columns):
#' \describe{
#'   \item{EM}{Log of non-agricultural payroll employment.}
#'   \item{P}{Log of personal consumption expenditures deflator (1996 = 100).}
#'   \item{POCM}{Annual growth rate of the index of sensitive materials
#'               prices issued by the Conference Board.}
#'    \item{FF}{Federal funds rate.}
#'    \item{NBRX}{Ratio of nonborrowed reserves plus extended credit to total reserves.}
#'    \item{M2}{Annual growth rate of M2 stock.}
#'
#'   }
#' Sample: 1960:01 - 2001:02.
#'
#' @references
#' Jordà, Ò. (2005). Estimation and Inference of Impulse Responses by Local
#' Projections. *American Economic Review* 95(1), 161-182.
#' \doi{10.1257/0002828053828518}
#' @source \url{https://www.aeaweb.org/articles?id=10.1257/0002828053828518}
#' @examples
#' head(monetary_var_data)
#'
#' # The response to a monetary policy shock, ordered after the
#' # slow-moving variables
#' lp(
#'   monetary_var_data,
#'   outcome = c(EM, P, FF),
#'   shock = FF,
#'   lags = 12,
#'   horizons = 24,
#'   identify = recursive(order = c(EM, P, POCM, FF, NBRX, M2))
#' )
"monetary_var_data"





#' @title Simulated panel data with a known impulse response
#' @description A balanced panel of 20 units over 60 years, simulated from a
#'   dynamic model with unit and time fixed effects. Because the true impulse
#'   response is known, the data serve for examples and for tests of panel
#'   local projections.
#'
#' @format A data frame with 1200 rows and 7 variables:
#' \describe{
#'   \item{id}{Unit identifier, 1 to 20.}
#'   \item{year}{Year, 1961 to 2020.}
#'   \item{y}{Outcome.}
#'   \item{x}{Shock, independent and standard normal.}
#'   \item{z}{Instrument for \code{x}, \eqn{z_{it} = 0.8 x_{it} + \eta_{it}}.}
#'   \item{w}{Control variable, \eqn{w_{it} = 0.5 w_{i,t-1} + v_{it}}.}
#'   \item{a}{Aggregate shock, the same for all units in a year.}
#' }
#'
#' @details The outcome follows
#'   \deqn{y_{it} = \alpha_i + \delta_t + 0.5 y_{i,t-1} + x_{it} + 0.5 w_{it}
#'   + 0.5 a_t + e_{it},}
#'   with unit effects \eqn{\alpha_i}, time effects \eqn{\delta_t} and
#'   standard normal errors. The response of \eqn{y_{i,t+h}} to a unit change
#'   in \eqn{x_{it}} is \eqn{0.5^h}; the response to \eqn{a_t} is
#'   \eqn{0.5^{h+1}}, which time fixed effects absorb. The data are generated
#'   by \code{data-raw/make_sim_panel.R} in the package sources with a fixed
#'   seed.
#' @examples
#' head(sim_panel)
#'
#' # The true response is 0.5^h
#' lp(
#'   sim_panel,
#'   outcome = y,
#'   shock = x,
#'   lags = 2,
#'   horizons = 5,
#'   panel = panel(id, year, fe = "twoways")
#' )
"sim_panel"


#' @title Simulated panel with a staggered treatment
#'
#' @description A simulated panel of 40 units over 30 periods for
#'   difference-in-differences with local projections ([diff_in_diff()]),
#'   with known effects. It has two treatments: `treat`, which is absorbing
#'   and adopted at different times, and `policy`, which switches on and
#'   off.
#'
#' @format A data frame with 1,200 rows (40 units times 30 periods) and 7
#'   variables:
#' \describe{
#'   \item{unit}{Unit, 1 to 40.}
#'   \item{time}{Period, 1 to 30.}
#'   \item{treat}{Absorbing treatment: 0 before and 1 from the period of
#'     adoption on. Eight units each adopt in period 8, 12, 16 or 20; eight
#'     never do.}
#'   \item{y}{Outcome of `treat`.}
#'   \item{effect}{The true effect of `treat` on `y`.}
#'   \item{policy}{Treatment that switches on and off: a two-state Markov
#'     chain that starts off and switches with probability 0.1 per period.}
#'   \item{z}{Outcome of `policy`.}
#' }
#'
#' @details The untreated outcomes have unit effects, time effects and
#'   AR(1) errors with coefficient 0.6. The effect of `treat` grows over
#'   four periods and then stays constant; it is larger for earlier
#'   adopters: \eqn{-s_g \min(t - g + 1, 4) / 4} for adoption in period
#'   \eqn{g}, with \eqn{s_g = 1 + (20 - g)/12}. Its average over the
#'   treated units, the equally weighted ATT, is \eqn{-1.5 \min(h + 1, 4)/4}
#'   at horizon \eqn{h}. The design follows the simulation of Dube,
#'   Girardi, Jordà and Taylor (2025, Section 5.1) on a smaller scale.
#'
#'   `z` responds to the current and the two previous values of `policy`,
#'   each with weight 1/3, so the effect of a change is stable after two
#'   periods (`diff_in_diff(stable_after = 2)`). A unit that enters
#'   treatment and stays treated has the effect \eqn{\min(h + 1, 3)/3} at
#'   horizon \eqn{h}.
#'
#'   The data are generated by \code{data-raw/make_sim_did.R} in the package
#'   sources with a fixed seed.
#'
#' @references
#' Dube, A., Girardi, D., Jordà, Ò. and Taylor, A. M. (2025). A Local
#' Projections Approach to Difference-in-Differences. *Journal of Applied
#' Econometrics* 40(7), 741-758. \doi{10.1002/jae.70000}
#' @examples
#' head(sim_did)
#'
#' # The equally weighted effect of the treatment, -1.5 min(h + 1, 4) / 4
#' lp(
#'   sim_did,
#'   outcome = y,
#'   shock = treat,
#'   horizons = 5,
#'   panel = panel(unit, time, fe = "time"),
#'   identify = diff_in_diff(
#'     pre = 3,
#'     weights = "equal"
#'   )
#' )
"sim_did"


#' @title US output growth, inflation and interest rate of Barnichon and Brownlees (2019)
#'
#' @description Quarterly US data from the replication files of Barnichon
#'   and Brownlees (2019), used in their demonstration of smooth local
#'   projections: the response of GDP growth to a monetary policy shock,
#'   identified by ordering the interest rate last.
#'
#' @format A data frame with 194 quarterly observations (rows) and 4
#'   variables (columns):
#' \describe{
#'   \item{date}{First day of the quarter.}
#'   \item{yg}{GDP growth.}
#'   \item{pi}{Inflation, as supplied by the authors; the replication files
#'     do not define the series further.}
#'   \item{ir}{Interest rate.}
#' }
#' Sample: 1959:I - 2007:II. Barnichon and Brownlees (2019, Section III)
#' describe the system as GDP growth, inflation of personal consumption
#' expenditures and the federal funds rate; the replication files contain no
#' definitions of the series. Their empirical illustration (Section IV,
#' Figure 3) uses the sample 1966:I - 2007:IV.
#'
#' @references
#' Barnichon, R. and Brownlees, C. (2019). Impulse Response Estimation by
#' Smooth Local Projections. *Review of Economics and Statistics* 101(3),
#' 522-530. \doi{10.1162/rest_a_00778}
#' @source File `us_macro.tab` of Barnichon, R. and Brownlees, C.,
#'   "Replication Data for: Impulse Response Estimation by Smooth Local
#'   Projections", Harvard Dataverse, version 1.2, \doi{10.7910/DVN/8KQJBJ}.
#'   License CC0 1.0 (public domain dedication).
#' @examples
#' head(us_macro)
#'
#' # The demonstration of the authors: GDP growth on a monetary policy
#' # shock of one standard deviation, smoothed towards a line
#' lp(
#'   us_macro,
#'   outcome = yg,
#'   shock = ir,
#'   lags = 4,
#'   horizons = 20,
#'   identify = recursive(order = c(yg, pi, ir)),
#'   shock_size = "sd",
#'   estimator = "smooth",
#'   options = lp_options(smooth_order = 2)
#' )
"us_macro"

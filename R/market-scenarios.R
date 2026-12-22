#' Simulated Monthly Financial Market Scenarios
#'
#' @description
#' A simulated dataset containing monthly asset returns, inflation,
#' and corporate credit spreads over a 30-year period.
#'
#' The dataset illustrates how changes in economic conditions can affect
#' asset return distributions, portfolio risk, and diversification under
#' Fully Flexible Probabilities.
#'
#' @format
#' A tibble with 360 rows and 6 columns:
#'
#' \describe{
#'   \item{date}{Monthly scenario index represented by the first
#'     calendar day of each month.}
#'
#'   \item{stocks}{Monthly simple return on a broad equity portfolio,
#'     expressed in decimal units.}
#'
#'   \item{bonds}{Monthly simple return on a government bond portfolio,
#'     expressed in decimal units.}
#'
#'   \item{oil}{Monthly simple return on crude oil, expressed in
#'     decimal units.}
#'
#'   \item{inflation}{Year-over-year inflation rate, expressed in
#'     decimal units.}
#'
#'   \item{credit_spread}{Corporate credit spread over government
#'     securities, expressed in basis points.}
#' }
#'
#' @details
#' Each row represents a joint financial market scenario. The dataset
#' covers January 1995 through December 2024.
#'
#' The simulation combines persistent credit conditions, occasional
#' credit shocks, oil supply shocks, and common financial risk factors.
#'
#' Credit conditions follow a persistent autoregressive process in
#' logarithmic spread space, allowing abrupt increases in credit
#' spreads followed by gradual normalization.
#'
#' Credit shocks tend to reduce equity returns and increase government
#' bond returns. Oil supply shocks tend to increase oil prices and
#' inflationary pressure while adversely affecting both equity and
#' government bond returns.
#'
#' These mechanisms allow the dependence structure between stocks
#' and bonds to change as probabilities are reassigned across scenarios.
#'
#' Inflation is constructed from simulated monthly changes in the
#' logarithm of a price index and accumulated over a rolling
#' twelve-month window.
#'
#' @section Units:
#'
#' Asset returns are monthly simple returns. A value of `0.05`
#' represents a monthly return of five percent.
#'
#' Inflation is a year-over-year rate. A value of `0.04` represents
#' annual inflation of four percent.
#'
#' Credit spreads are measured in basis points. A value of `300`
#' represents a spread of three percentage points.
#'
#' @section Intended use:
#'
#' The dataset is designed for examples involving:
#'
#' * Flexible prior probabilities.
#' * Entropy Pooling and economic views.
#' * Financial distress and oil supply shocks.
#' * Partial confidence and opinion pooling.
#' * Portfolio diversification and stress testing.
#' * Probability-weighted portfolio construction.
#'
#' The date column is automatically recognized by [ffp_model()] as
#' the temporal index and excluded from the scenario variables.
#'
#' @source
#' Simulated data generated with a fixed random seed.
#'
#' The observations are entirely synthetic. Calendar dates provide
#' a temporal index and do not correspond to historical market events.
#'
#' The simulation code is available in
#' `data-raw/market_scenarios.R` in the package source repository.
#'
#' @seealso
#' [ffp_model()], [ffp_prior()], [ffp_view()], [ffp_fit()],
#' [ffp_opinion_pooling()], [ffp_moments()].
#'
#' @examples
#' # Inspect the simulated scenarios
#' head(market_scenarios)
#'
#' # Assign equal probability to every historical scenario
#' model <- ffp_model(market_scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Evaluate the prior probability of financial distress
#' ffp_probability(
#'   model,
#'   financial_distress = credit_spread > 300,
#'   oil_shock = oil > 0.20
#' )
#'
#' # Incorporate two economic views
#' fit <- model |>
#'   ffp_view(
#'     view_probability(credit_spread > 300, target = 0.30),
#'     view_mean(oil, target = 0.05)
#'   ) |>
#'   ffp_fit()
#'
#' # Assess changes in stock-bond diversification
#' ffp_correlation(fit, stocks, bonds)
#'
#' # Incorporate partial confidence
#' pool <- ffp_opinion_pooling(fit, confidence = 0.70)
#'
#' # Evaluate a traditional balanced portfolio
#' ffp_mean(
#'   pool,
#'   balanced = 0.60 * stocks + 0.40 * bonds
#' )
#'
#' ffp_volatility(
#'   pool,
#'   balanced = 0.60 * stocks + 0.40 * bonds
#' )
#'
#' # Extract moments for portfolio construction
#' ffp_moments(pool, cols = c(stocks, bonds))
#'
"market_scenarios"

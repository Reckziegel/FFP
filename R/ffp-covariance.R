# Probability-weighted covariances ----------------------------------------


#' Compute probability-weighted covariances
#'
#' Calculate the covariances between scenario variables and derived
#' quantities under the probability distributions available in an
#' `ffp` model.
#'
#' @inheritParams ffp_variance
#'
#' @details
#' Let \eqn{X_t} and \eqn{Y_t} denote the realizations of two variables
#' of interest in scenario \eqn{t}, and let \eqn{p_t} denote the
#' probability assigned to that scenario.
#'
#' The probability-weighted covariance is:
#'
#' \deqn{
#'   \sigma_{XY} =
#'   \sum_{t = 1}^{T}
#'   p_t (X_t - \mu_X)(Y_t - \mu_Y)
#' }
#'
#' where \eqn{T} is the number of scenarios and
#' \eqn{\mu_X} and \eqn{\mu_Y} are the probability-weighted means
#' of the corresponding variables.
#'
#' The means are computed separately under each available probability
#' distribution.
#'
#' The calculation uses population covariances without a
#' degrees-of-freedom correction.
#'
#' Under uniform probabilities, covariance is therefore computed
#' with denominator \eqn{T}, whereas [stats::cov()] uses
#' \eqn{T - 1}.
#'
#' Covariance is expressed in the product of the original units
#' of the two variables. No annualization is performed.
#'
#' @section Interpreting covariance:
#'
#' A positive covariance indicates that the two variables tend to
#' move in the same direction relative to their respective means.
#' A negative covariance indicates that they tend to move in
#' opposite directions.
#'
#' A covariance of zero indicates the absence of linear association.
#' The variables may still exhibit nonlinear dependence.
#'
#' The magnitude of covariance depends on the scale of both variables.
#' Use [ffp_correlation()] to obtain a standardized measure of
#' linear association.
#'
#' @section Scenario expressions:
#'
#' Expressions are evaluated against the original scenario variables
#' and the environment in which they were supplied.
#'
#' This allows covariances to be calculated between individual assets,
#' portfolios, economic variables, and nonlinear payoffs.
#'
#' Each resulting variable must contain exactly one finite numeric
#' value per scenario.
#'
#' External vectors and multivariate objects are matched to the
#' original scenarios by position. Their ordering must be consistent
#' with the scenario model.
#'
#' Named expressions retain their supplied names. For named
#' multivariate expressions, the supplied name is used as a prefix
#' for the original variable names.
#'
#' @section Covariance pairs:
#'
#' For \eqn{k} variables, the function returns the
#' \eqn{k(k + 1)/2} unique entries of the covariance matrix,
#' including the diagonal.
#'
#' Diagonal entries correspond to the variances of individual
#' variables, as computed by [ffp_variance()].
#'
#' Because covariance is symmetric, each pair is reported only once.
#' Pairs are constructed following the order of the supplied variables.
#'
#' For example, `ffp_covariance(x, stocks, bonds)` returns three rows:
#'
#' | Variable | Interpretation |
#' |:---------|:---------------|
#' | `cov(stocks, stocks)` | Equity variance |
#' | `cov(stocks, bonds)` | Equity-bond covariance |
#' | `cov(bonds, bonds)` | Bond variance |
#'
#' The number of reported covariances increases quadratically with
#' the number of variables.
#'
#' | Variables | Unique covariances |
#' |----------:|-------------------:|
#' | 2 | 3 |
#' | 3 | 6 |
#' | 5 | 15 |
#' | 10 | 55 |
#' | 20 | 210 |
#' | 50 | 1,275 |
#' | 100 | 5,050 |
#'
#' When working with many variables, consider selecting only the
#' exposures of interest.
#'
#' Use [ffp_moments()] to obtain covariance matrices suitable for
#' matrix operations and portfolio optimization.
#'
#' @section Portfolio variance:
#'
#' Covariance determines how individual asset risks combine within
#' a portfolio.
#'
#' Consider a portfolio with return:
#'
#' \deqn{
#'   R_P = w_X X + w_Y Y
#' }
#'
#' where \eqn{w_X} and \eqn{w_Y} are the portfolio weights.
#'
#' The portfolio variance is:
#'
#' \deqn{
#'   \sigma_P^2 =
#'   w_X^2 \sigma_X^2 +
#'   w_Y^2 \sigma_Y^2 +
#'   2 w_X w_Y \sigma_{XY}
#' }
#'
#' For two long positions, a lower covariance reduces portfolio
#' variance when the individual variances and portfolio weights
#' remain unchanged.
#'
#' Investment views may affect both individual asset variances and
#' their covariance, changing the diversification properties of
#' an existing portfolio.
#'
#' Portfolio variance can also be evaluated directly using
#' [ffp_variance()] with a portfolio return expression.
#'
#' @section Available distributions:
#'
#' The probability distributions available for evaluation depend
#' on the supplied object.
#'
#' | Object | `prior` | `full_confidence` | `posterior` |
#' |:-------|:-------:|:-----------------:|:-----------:|
#' | `ffp_model` | Yes | No | No |
#' | `ffp_fit` | Yes | Yes | No |
#' | `ffp_opinion_pool` | Yes | Yes | Yes |
#'
#' The full-confidence distribution is obtained from [ffp_fit()].
#' The confidence-weighted posterior distribution is obtained from
#' [ffp_opinion_pooling()].
#'
#' Unavailable distributions are represented by `NA_real_`.
#'
#' An `ffp_model` must have an explicitly assigned prior.
#'
#' @section Covariance views and realized covariance:
#'
#' A covariance view constructed with [view_covariance()] imposes
#' constraints on second raw moments, using the prior means as
#' references.
#'
#' For a covariance target \eqn{v_{XY}}, the corresponding equality
#' constraint is:
#'
#' \deqn{
#'   \mathbb{E}_{\mathrm{full}}[XY] =
#'   \mu_{X,\mathrm{prior}}
#'   \mu_{Y,\mathrm{prior}} + v_{XY}
#' }
#'
#' When the constraint is satisfied, the resulting covariance under
#' the full-confidence distribution is:
#'
#' \deqn{
#'   \begin{aligned}
#'   \sigma_{XY,\mathrm{full}}
#'   &= v_{XY} \\
#'   &\quad + \mu_{X,\mathrm{prior}}
#'            \mu_{Y,\mathrm{prior}} \\
#'   &\quad - \mu_{X,\mathrm{full}}
#'            \mu_{Y,\mathrm{full}}
#'   \end{aligned}
#' }
#'
#' Consequently, the realized covariance may differ from the
#' specified target whenever the product of the means changes
#' after Entropy Pooling.
#'
#' To preserve the prior means, additional [view_mean()] constraints
#' can be imposed, provided that the resulting constraints are
#' jointly feasible.
#'
#' Use [ffp_diagnostics()] to assess numerical constraint satisfaction
#' and `ffp_covariance()` to inspect the covariance of the resulting
#' distribution.
#'
#' @section Partial confidence:
#'
#' Under [ffp_opinion_pooling()], posterior covariance depends on
#' both the covariances and the expected values of the prior and
#' full-confidence distributions.
#'
#' Let \eqn{\Delta\mu_X} and \eqn{\Delta\mu_Y} denote the changes
#' in expected values between the prior and full-confidence
#' distributions.
#'
#' For a confidence level \eqn{c \in [0, 1]}:
#'
#' \deqn{
#'   \begin{aligned}
#'   \sigma_{XY,\mathrm{posterior}}
#'   = (1 - c)\sigma_{XY,\mathrm{prior}}
#'   + c\sigma_{XY,\mathrm{full}}
#'   + c(1 - c)\Delta\mu_X\Delta\mu_Y
#'   \end{aligned}
#' }
#'
#' The first two terms represent the weighted average of the
#' individual covariances.
#'
#' The final term captures the contribution of changes in the
#' expected values of the two variables.
#'
#' This contribution is positive when both expected values move
#' in the same direction and negative when they move in opposite
#' directions, provided that confidence is strictly between zero
#' and one.
#'
#' When either expected value remains unchanged, the posterior
#' covariance reduces to the weighted average of the individual
#' covariances.
#'
#' @return
#' A tibble with classes `ffp_covariance` and `ffp_statistic`,
#' containing one row per unique variable pair and four columns:
#'
#' \describe{
#'   \item{variable}{The variable pair, formatted as `cov(x, y)`.}
#'   \item{prior}{Covariance under the prior probabilities.}
#'   \item{full_confidence}{Covariance under the full-confidence
#'   probabilities.}
#'   \item{posterior}{Covariance under the confidence-weighted
#'   posterior probabilities.}
#' }
#'
#' The result stores the statistic name in the `statistic` attribute,
#' the number of scenarios in `n_scenarios`, and the confidence level
#' in `confidence`, when applicable.
#'
#' Use [tibble::as_tibble()] to obtain a conventional tibble without
#' the statistical classes and associated metadata.
#'
#' @seealso
#' [ffp_mean()], [ffp_variance()], [ffp_volatility()],
#' [ffp_correlation()], [ffp_moments()], [view_covariance()],
#' [ffp_diagnostics()].
#'
#' @export
#'
#' @examples
#' # Assign equal probabilities to the simulated monthly scenarios
#' model <- ffp_model(market_scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Inspect the prior covariance structure of three asset classes
#' ffp_covariance(model, stocks, bonds, oil)
#'
#' # An investor assigns a 30% probability to credit stress
#' fit <- model |>
#'   ffp_view(
#'     view_probability(credit_spread > 300, target = 0.30)
#'   ) |>
#'   ffp_fit()
#'
#' # How does credit stress affect the covariance between
#' # equities and government bonds?
#' ffp_covariance(fit, stocks, bonds)
#'
#' # Incorporate 70% confidence in the investment view
#' pool <- ffp_opinion_pooling(fit, confidence = 0.70)
#'
#' # Compare covariance structures across all three distributions
#' ffp_covariance(pool, stocks, bonds, oil)
#'
#' # Compare the covariance structure of two portfolio allocations
#' ffp_covariance(
#'   pool,
#'   balanced = 0.60 * stocks + 0.40 * bonds,
#'   diversified = 0.50 * stocks + 0.40 * bonds + 0.10 * oil
#' )
#'
#' # Examine the covariance between oil and a balanced portfolio
#' ffp_covariance(
#'   pool,
#'   oil,
#'   balanced = 0.60 * stocks + 0.40 * bonds
#' )
#'
#' # Reconstruct the posterior variance of a balanced portfolio
#' covariance <- ffp_covariance(pool, stocks, bonds)
#'
#' equity_variance <- covariance$posterior[1]
#' equity_bond_covariance <- covariance$posterior[2]
#' bond_variance <- covariance$posterior[3]
#'
#' portfolio_variance <- 0.60^2 * equity_variance +
#'   0.40^2 * bond_variance +
#'   2 * 0.60 * 0.40 * equity_bond_covariance
#'
#' portfolio_variance
#'
#' # Calculate the same quantity directly from portfolio returns
#' portfolio <- ffp_variance(
#'   pool,
#'   balanced = 0.60 * stocks + 0.40 * bonds
#' )
#'
#' portfolio$posterior
#'
#' # Both approaches produce the same portfolio variance
#' all.equal(portfolio_variance, portfolio$posterior)
#'
#' # Diagonal entries correspond to individual asset variances
#' ffp_variance(pool, stocks, bonds)
#'
#' # Extract the corresponding covariance matrices
#' ffp_moments(pool, cols = c(stocks, bonds))
ffp_covariance <- function(x, ...) {
  call <- rlang::caller_env()

  expressions <- rlang::enquos(..., .ignore_empty = "none")

  validate_analysis_arguments(
    expressions = expressions,
    call = call
  )

  inputs <- prepare_analysis_inputs(
    x = x,
    expressions = expressions,
    type = "numeric",
    call = call
  )

  compute_analysis_pair_statistic(
    inputs = inputs,
    statistic = "covariance",
    call = call
  )
}

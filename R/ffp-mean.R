# Probability-weighted means ----------------------------------------------


#' Compute probability-weighted means
#'
#' Calculate the expected values of scenario variables and derived
#' quantities under the probability distributions available in an
#' `ffp` model.
#'
#' @param x An `ffp_model` object with an assigned prior, an `ffp_fit`
#'   object, or an `ffp_opinion_pool` object.
#'
#' @param ... <[data-masking][rlang::args_data_masking]> Numeric scenario
#'   variables, expressions, or multivariate numeric objects.
#'   Expressions may be named to identify the corresponding results.
#'   When omitted, all eligible numeric scenario variables are evaluated.
#'
#' @details
#' Let \eqn{X_t} denote the realization of a variable of interest
#' in scenario \eqn{t}, and let \eqn{p_t} denote the probability
#' assigned to that scenario.
#'
#' The probability-weighted mean is:
#'
#' \deqn{
#'   \mu_X =
#'   \sum_{t = 1}^{T} p_t X_t
#' }
#'
#' where \eqn{T} is the number of scenarios and
#' \eqn{\sum_{t = 1}^{T} p_t = 1}.
#'
#' Under uniform probabilities, this expression reduces to the
#' arithmetic mean.
#'
#' The calculation is performed independently under each available
#' probability distribution. Expected values retain the original units
#' and frequency of the scenario variables. No annualization is performed.
#'
#' @section Scenario expressions:
#'
#' Expressions are evaluated against the original scenario variables
#' and the environment in which they were supplied.
#'
#' This allows expected values to be calculated for derived quantities,
#' including portfolio returns, return spreads, and nonlinear payoffs.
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
#' @section Investment views:
#'
#' When an expected value is specified through [view_mean()], the
#' corresponding full-confidence expectation can be inspected
#' directly with `ffp_mean()`.
#'
#' Because Entropy Pooling reweights the original joint scenarios,
#' a view on one variable may also affect the expected values of
#' other variables, even when no views are imposed on them.
#'
#' Under partial confidence, the posterior expectation reflects
#' both the prior distribution and the full-confidence distribution.
#'
#' Numerical constraint satisfaction can be examined separately
#' using [ffp_diagnostics()].
#'
#' @return
#' A tibble with classes `ffp_mean` and `ffp_statistic`, containing
#' one row per variable and four columns:
#'
#' \describe{
#'   \item{variable}{The variable name or expression label.}
#'   \item{prior}{Expected value under the prior probabilities.}
#'   \item{full_confidence}{Expected value under the full-confidence
#'   probabilities.}
#'   \item{posterior}{Expected value under the confidence-weighted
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
#' [ffp_probability()], [ffp_variance()], [ffp_volatility()],
#' [ffp_stats()], [ffp_moments()], [ffp_probabilities()],
#' [view_mean()], [ffp_diagnostics()].
#'
#' @export
#'
#' @examples
#' # Assign equal probabilities to the simulated monthly scenarios
#' model <- ffp_model(market_scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Expected monthly returns under the prior distribution
#' ffp_mean(model, stocks, bonds, oil)
#'
#' # An investor expects a monthly oil return of 5%
#' fit <- model |>
#'   ffp_view(
#'     view_mean(oil, target = 0.05)
#'   ) |>
#'   ffp_fit()
#'
#' # Inspect the expected return implied by the view
#' ffp_mean(fit, oil)
#'
#' # How does the oil view affect other asset classes?
#' ffp_mean(fit, stocks, bonds)
#'
#' # Incorporate 70% confidence in the investment view
#' pool <- ffp_opinion_pooling(fit, confidence = 0.70)
#'
#' # Compare expected returns across all three distributions
#' ffp_mean(pool, stocks, bonds, oil)
#'
#' # Compare a traditional balanced portfolio with an alternative
#' # allocation that replaces part of the equity exposure with oil
#' ffp_mean(
#'   pool,
#'   balanced = 0.60 * stocks + 0.40 * bonds,
#'   diversified = 0.50 * stocks + 0.40 * bonds + 0.10 * oil
#' )
#'
#' # Expected return spread between equities and bonds
#' ffp_mean(
#'   pool,
#'   spread = stocks - bonds
#' )
#'
#' # Expected payoff of a protective put with a strike 5% below
#' # the initial equity price, expressed per unit of initial value
#' ffp_mean(
#'   pool,
#'   put_payoff = pmax(-0.05 - stocks, 0)
#' )
#'
#' # Use a portfolio weight defined outside the scenario model
#' equity_weight <- 0.60
#'
#' ffp_mean(
#'   pool,
#'   portfolio = .env$equity_weight * stocks +
#'     (1 - .env$equity_weight) * bonds
#' )
#'
#' # Evaluate an external panel of asset returns
#' assets <- market_scenarios[c("stocks", "bonds", "oil")]
#'
#' ffp_mean(
#'   pool,
#'   assets,
#'   balanced = 0.60 * stocks + 0.40 * bonds
#' )
ffp_mean <- function(x, ...) {
  call <- rlang::caller_env()

  expressions <- rlang::enquos(
    ...,
    .ignore_empty = "none"
  )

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

  compute_analysis_statistic(
    inputs = inputs,
    estimator = reference_mean,
    statistic = "mean",
    call = call
  )
}

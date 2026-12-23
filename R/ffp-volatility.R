# Probability-weighted volatilities ---------------------------------------


#' Compute probability-weighted volatilities
#'
#' Calculate the standard deviations of scenario variables and derived
#' quantities under the probability distributions available in an
#' `ffp` model.
#'
#' @inheritParams ffp_variance
#'
#' @details
#' Let \eqn{X_t} denote the realization of a variable of interest
#' in scenario \eqn{t}, and let \eqn{p_t} denote the probability
#' assigned to that scenario.
#'
#' The probability-weighted volatility is:
#'
#' \deqn{
#'   \sigma_X =
#'   \sqrt{
#'     \sum_{t = 1}^{T} p_t (X_t - \mu_X)^2
#'   }
#' }
#'
#' where \eqn{T} is the number of scenarios and
#' \eqn{\mu_X} is the probability-weighted mean:
#'
#' \deqn{
#'   \mu_X =
#'   \sum_{t = 1}^{T} p_t X_t
#' }
#'
#' The mean is computed separately under each available probability
#' distribution.
#'
#' Volatility is the square root of the population variance returned
#' by [ffp_variance()]. No degrees-of-freedom correction is applied.
#'
#' Under uniform probabilities, the standard deviation is therefore
#' computed using denominator \eqn{T} inside the square root, whereas
#' [stats::sd()] uses \eqn{T - 1}.
#'
#' @section Units and frequency:
#'
#' Volatility is expressed in the same units and at the same frequency
#' as the original scenario variable.
#'
#' For example, when monthly returns are expressed in decimal units,
#' a volatility of `0.04` corresponds to a monthly standard deviation
#' of 4%.
#'
#' When credit spreads are expressed in basis points, their standard
#' deviation is also expressed in basis points.
#'
#' No annualization is performed.
#'
#' @section Scenario expressions:
#'
#' Expressions are evaluated against the original scenario variables
#' and the environment in which they were supplied.
#'
#' This allows volatility to be calculated for derived quantities,
#' including portfolio returns, leveraged exposures, return spreads,
#' and nonlinear payoffs.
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
#' @section Portfolio exposures:
#'
#' For constants \eqn{a} and \eqn{b}, volatility satisfies:
#'
#' \deqn{
#'   \sigma(aX + b) = |a|\sigma(X)
#' }
#'
#' Consequently, doubling an exposure doubles its volatility, while
#' adding a constant to every scenario leaves volatility unchanged.
#'
#' Long and short positions of equal magnitude have identical
#' volatility, even when their downside risks differ.
#'
#' For an assessment of downside risk, see [ffp_quantile()],
#' [ffp_probability()], and [ffp_risk()].
#'
#' Portfolio volatility can be evaluated directly from an expression
#' combining multiple scenario variables. This calculation incorporates
#' their joint distribution and dependence structure.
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
#' @section Volatility views and realized volatility:
#'
#' A volatility view constructed with [view_volatility()] imposes a
#' constraint on the second raw moment, using the prior mean as a
#' reference.
#'
#' For a volatility target \eqn{s}, the corresponding equality
#' constraint is:
#'
#' \deqn{
#'   \mathbb{E}_{\mathrm{full}}[X^2] =
#'   \mu_{\mathrm{prior}}^2 + s^2
#' }
#'
#' When the constraint is satisfied, the resulting volatility under
#' the full-confidence distribution is:
#'
#' \deqn{
#'   \sigma_{\mathrm{full}} =
#'   \sqrt{
#'     s^2 +
#'     \mu_{\mathrm{prior}}^2 -
#'     \mu_{\mathrm{full}}^2
#'   }
#' }
#'
#' Consequently, the realized volatility may differ from the specified
#' target whenever the squared mean changes after Entropy Pooling.
#'
#' A volatility target of `0.05` is equivalent to a variance target
#' of `0.05^2`.
#'
#' See [ffp_variance()] for a detailed derivation and a numerical
#' example illustrating this distinction.
#'
#' Use [ffp_diagnostics()] to assess numerical constraint satisfaction
#' and `ffp_volatility()` to inspect the volatility of the resulting
#' distribution.
#'
#' @section Partial confidence:
#'
#' Under [ffp_opinion_pooling()], posterior volatility is computed
#' directly from the confidence-weighted scenario probabilities.
#'
#' In general, posterior volatility differs from the weighted average
#' of the prior and full-confidence volatilities.
#'
#' The resulting volatility reflects both the dispersion within each
#' distribution and the difference between their expected values.
#'
#' See [ffp_variance()] for the corresponding variance decomposition.
#'
#' @return
#' A tibble with classes `ffp_volatility` and `ffp_statistic`,
#' containing one row per variable and four columns:
#'
#' \describe{
#'   \item{variable}{The variable name or expression label.}
#'   \item{prior}{Volatility under the prior probabilities.}
#'   \item{full_confidence}{Volatility under the full-confidence
#'   probabilities.}
#'   \item{posterior}{Volatility under the confidence-weighted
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
#' [ffp_mean()], [ffp_variance()], [ffp_covariance()],
#' [ffp_correlation()], [ffp_risk()], [ffp_moments()],
#' [view_volatility()], [ffp_diagnostics()].
#'
#' @export
#'
#' @examples
#' # Assign equal probabilities to the simulated monthly scenarios
#' model <- ffp_model(market_scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Monthly asset volatilities under the prior distribution
#' ffp_volatility(model, stocks, bonds, oil)
#'
#' # An investor assigns a 30% probability to credit stress
#' fit <- model |>
#'   ffp_view(
#'     view_probability(credit_spread > 300, target = 0.30)
#'   ) |>
#'   ffp_fit()
#'
#' # How does credit stress affect individual asset volatilities?
#' ffp_volatility(fit, stocks, bonds, oil)
#'
#' # Incorporate 70% confidence in the investment view
#' pool <- ffp_opinion_pooling(fit, confidence = 0.70)
#'
#' # Compare monthly portfolio volatilities
#' ffp_volatility(
#'   pool,
#'   balanced = 0.60 * stocks + 0.40 * bonds,
#'   diversified = 0.50 * stocks + 0.40 * bonds + 0.10 * oil
#' )
#'
#' # Volatility of the return spread between equities and bonds
#' ffp_volatility(
#'   pool,
#'   spread = stocks - bonds
#' )
#'
#' # Examine the effect of exposure direction and leverage
#' ffp_volatility(
#'   pool,
#'   long = stocks,
#'   short = -stocks,
#'   leveraged = 2 * stocks
#' )
#'
#' # Long and short positions have identical volatility,
#' # but their downside quantiles may differ
#' ffp_quantile(
#'   pool,
#'   long = stocks,
#'   short = -stocks,
#'   level = 0.05
#' )
#'
#' # Evaluate a hypothetical downside floor of 5%,
#' # ignoring the cost of protection
#' ffp_volatility(
#'   pool,
#'   unhedged = stocks,
#'   protected = pmax(stocks, -0.05)
#' )
#'
#' # Use a portfolio weight defined outside the scenario model
#' equity_weight <- 0.65
#'
#' ffp_volatility(
#'   pool,
#'   portfolio = .env$equity_weight * stocks +
#'     (1 - .env$equity_weight) * bonds
#' )
#'
#' # Verify the relationship between volatility and variance
#' volatility <- ffp_volatility(pool, stocks)
#' variance <- ffp_variance(pool, stocks)
#'
#' volatility$posterior
#' sqrt(variance$posterior)
ffp_volatility <- function(x, ...) {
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

  compute_analysis_statistic(
    inputs = inputs,
    estimator = reference_sd,
    statistic = "volatility",
    call = call
  )
}

#' Compute Volatility Under Flexible Probabilities
#'
#' @description
#' Computes the probability-weighted standard deviation of scenario
#' variables or user-defined expressions under the probability
#' distributions available in an `ffp_model`, `ffp_fit`, or
#' `ffp_opinion_pool` object.
#'
#' When no expressions are supplied, volatility is computed for all
#' numeric scenario variables.
#'
#' @inheritParams ffp_variance
#'
#' @details
#' For a scenario variable \eqn{X_t} and a probability distribution
#' \eqn{p_t}, volatility is defined as
#'
#' \deqn{
#'   \sigma_p =
#'   \sqrt{\sum_{t = 1}^{T} p_t (X_t - \mu_p)^2}
#' }
#'
#' where
#'
#' \deqn{
#'   \mu_p = \sum_{t = 1}^{T} p_t X_t.
#' }
#'
#' The mean is computed separately for each available probability
#' distribution.
#'
#' The calculation uses the population standard deviation associated
#' with the scenario distribution. No degrees-of-freedom correction
#' is applied.
#'
#' Volatility is expressed in the same units and at the same frequency
#' as the original scenario variable. No annualization is performed.
#'
#' @section Volatility views and realized volatility:
#'
#' A volatility view constructed with [view_volatility()] imposes a
#' constraint on the second raw moment using the prior mean as a
#' reference.
#'
#' For a volatility target \eqn{s}, the corresponding equality
#' constraint is
#'
#' \deqn{
#'   \sum_{t = 1}^{T} q_t X_t^2 = \mu_p^2 + s^2,
#' }
#'
#' where \eqn{p_t} denotes the prior probabilities and \eqn{q_t} denotes
#' the full-confidence probabilities.
#'
#' Since the mean may change after Entropy Pooling, the resulting
#' volatility may differ from the specified target even when the
#' constraint is satisfied.
#'
#' Use [ffp_diagnostics()] to assess constraint satisfaction and
#' [ffp_volatility()] to evaluate the resulting scenario distribution.
#'
#' @return
#' A tibble with classes `ffp_volatility` and `ffp_statistic`, containing
#' one row per feature and four columns:
#'
#' \describe{
#'   \item{variable}{The variable name or expression label.}
#'   \item{prior}{Volatility under the prior probabilities.}
#'   \item{full_confidence}{Volatility under full-confidence probabilities.}
#'   \item{posterior}{Volatility under the posterior probabilities.}
#' }
#'
#' Unavailable probability distributions are represented by `NA_real_`.
#'
#' @seealso
#' [ffp_mean()], [ffp_variance()], [ffp_moments()],
#' [view_volatility()], [ffp_diagnostics()].
#'
#' @examples
#' scenarios <- tibble::tibble(
#'   stocks = c(-0.10, -0.06, -0.03, 0.01, 0.02, 0.04, 0.06, 0.09),
#'   bonds = c(-0.04, -0.02, 0.02, 0.01, 0.00, 0.01, -0.01, 0.02),
#'   oil = c(0.35, 0.25, -0.15, 0.03, -0.05, 0.08, 0.12, -0.10)
#' )
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Volatility under the prior distribution
#' ffp_volatility(model)
#'
#' # Increase the probability of an oil supply shock
#' fit <- model |>
#'   ffp_view(
#'     view_probability(oil > 0.20, target = 0.50)
#'   ) |>
#'   ffp_fit()
#'
#' pool <- ffp_opinion_pooling(fit, confidence = 0.70)
#'
#' # Compare individual asset volatilities
#' ffp_volatility(pool, stocks, bonds, oil)
#'
#' # Evaluate alternative portfolio allocations
#' ffp_volatility(
#'   pool,
#'   balanced = 0.60 * stocks + 0.40 * bonds,
#'   diversified = 0.50 * stocks + 0.40 * bonds + 0.10 * oil
#' )
#'
#' # Evaluate a nonlinear exposure with a downside floor
#' ffp_volatility(
#'   pool,
#'   unhedged = stocks,
#'   protected = pmax(stocks, -0.05)
#' )
#'
#' # Use portfolio weights from the calling environment
#' equity_weight <- 0.65
#'
#' ffp_volatility(
#'   pool,
#'   portfolio = .env$equity_weight * stocks +
#'     (1 - .env$equity_weight) * bonds
#' )
#' @export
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

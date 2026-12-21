#' Compute Variance Under Flexible Probabilities
#'
#' @description
#' Computes the probability-weighted variance of scenario variables or
#' user-defined expressions under the probability distributions available
#' in an `ffp_model`, `ffp_fit`, or `ffp_opinion_pool` object.
#'
#' When no expressions are supplied, the variance is computed for all
#' numeric scenario variables.
#'
#' @param x An `ffp_model` with a specified prior, an `ffp_fit`, or an
#'   `ffp_opinion_pool` object.
#'
#' @param ... <[data-masking][rlang::args_data_masking]> Numeric scenario
#'   variables or expressions evaluated within the original scenario data.
#'   Expressions may be named to customize their labels in the output.
#'   Each expression must return one or more numeric features with one
#'   observation per scenario.
#'
#' @details
#' For a scenario variable \eqn{X_t} and a probability distribution
#' \eqn{p_t}, the probability-weighted variance is defined as
#'
#' \deqn{
#'   \sigma_p^2 =
#'   \sum_{t = 1}^{T} p_t (X_t - \mu_p)^2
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
#' The calculation uses the population variance associated with the
#' scenario distribution. No degrees-of-freedom correction is applied.
#'
#' The resulting variance is expressed in squared units of the original
#' variable and is not annualized.
#'
#' @section Variance views and realized variance:
#'
#' A variance view constructed with [view_variance()] imposes a constraint
#' on the second raw moment using the prior mean as a reference.
#'
#' For a variance target \eqn{v}, the corresponding equality constraint is
#'
#' \deqn{
#'   \sum_{t = 1}^{T} q_t X_t^2 = \mu_p^2 + v,
#' }
#'
#' where \eqn{p_t} denotes the prior probabilities and \eqn{q_t} denotes
#' the full-confidence probabilities.
#'
#' Since the mean may change after Entropy Pooling, the resulting variance
#' may differ from the specified target even when the constraint is
#' satisfied.
#'
#' Use [ffp_diagnostics()] to assess constraint satisfaction and
#' [ffp_variance()] to evaluate the resulting scenario distribution.
#'
#' @return
#' A tibble with classes `ffp_variance` and `ffp_statistic`, containing
#' one row per feature and four columns:
#'
#' \describe{
#'   \item{variable}{The variable name or expression label.}
#'   \item{prior}{Variance under the prior probabilities.}
#'   \item{full_confidence}{Variance under the full-confidence probabilities.}
#'   \item{posterior}{Variance under the posterior probabilities.}
#' }
#'
#' Unavailable probability distributions are represented by `NA_real_`.
#'
#' @seealso
#' [ffp_mean()], [ffp_volatility()], [ffp_moments()],
#' [view_variance()], [ffp_diagnostics()].
#'
#' @examples
#' scenarios <- tibble::tibble(
#'   stocks = c(-0.12, -0.06, -0.02, 0.01, 0.03, 0.05, 0.08, 0.10),
#'   bonds = c(0.04, 0.02, 0.01, 0.00, 0.01, -0.01, -0.02, -0.03),
#'   credit_spread = c(450, 380, 280, 240, 210, 180, 160, 140)
#' )
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Variance of all numeric scenario variables
#' ffp_variance(model)
#'
#' # Increase the probability of financial distress
#' fit <- model |>
#'   ffp_view(
#'     view_probability(credit_spread > 300, target = 0.50)
#'   ) |>
#'   ffp_fit()
#'
#' # Compare asset variances
#' ffp_variance(fit, stocks, bonds)
#'
#' # Incorporate partial confidence
#' pool <- ffp_opinion_pooling(fit, confidence = 0.60)
#'
#' # Compare portfolio allocations
#' ffp_variance(
#'   pool,
#'   conservative = 0.20 * stocks + 0.80 * bonds,
#'   balanced = 0.60 * stocks + 0.40 * bonds,
#'   aggressive = 0.90 * stocks + 0.10 * bonds
#' )
#'
#' # Evaluate relative exposures
#' ffp_variance(
#'   pool,
#'   equity = stocks,
#'   equity_premium = stocks - bonds
#' )
#'
#' @export
ffp_variance <- function(x, ...) {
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
    estimator = reference_variance,
    statistic = "variance",
    call = call
  )
}

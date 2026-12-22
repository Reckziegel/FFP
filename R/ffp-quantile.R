#' Compute Quantiles Under Flexible Probabilities
#'
#' @description
#' Computes probability-weighted empirical quantiles of scenario
#' variables or user-defined expressions under the probability
#' distributions available in an `ffp_model`, `ffp_fit`, or
#' `ffp_opinion_pool` object.
#'
#' Multiple quantile levels can be evaluated simultaneously for
#' each feature.
#'
#' When no expressions are supplied, all numeric scenario variables
#' are included.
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
#' @param level A numeric vector of unique quantile levels strictly
#'   between zero and one. Each requested level is evaluated for every
#'   feature. This argument must be supplied by name.
#'
#' @details
#' For a scenario variable \eqn{X_t} and a probability distribution
#' \eqn{p_t}, the weighted empirical distribution function is
#'
#' \deqn{
#'   F_p(x) =
#'   \sum_{t = 1}^{T} p_t \mathbf{1}_{\{X_t \leq x\}}.
#' }
#'
#' The quantile at probability level \eqn{\alpha} is defined as
#'
#' \deqn{
#'   Q_p(\alpha) =
#'   \inf\{x : F_p(x) \geq \alpha\}.
#' }
#'
#' The function returns the smallest observed value whose cumulative
#' probability reaches the requested level, subject to a small numerical
#' tolerance.
#'
#' Scenarios with zero probability are excluded from the calculation.
#' No interpolation between observations is performed.
#'
#' Under uniform probabilities, this definition corresponds to
#' [stats::quantile()] with `type = 1`.
#'
#' The order of the features and the order of the requested quantile
#' levels are preserved.
#'
#' @section Quantile views and observed quantiles:
#'
#' A quantile view constructed with [view_quantile()] imposes two
#' probability constraints for a target \eqn{z} and a level
#' \eqn{\alpha}:
#'
#' \deqn{
#'   P_q(X < z) \leq \alpha
#' }
#'
#' \deqn{
#'   P_q(X > z) \leq 1 - \alpha.
#' }
#'
#' For discrete distributions, more than one value may satisfy these
#' inequalities. The generalized inverse of the distribution function
#' selects the lower endpoint of the corresponding quantile interval.
#'
#' Consequently, the reported quantile may differ from the specified
#' target even when both constraints are satisfied.
#'
#' Use [ffp_diagnostics()] to assess constraint satisfaction.
#'
#' @section Relationship with Value at Risk:
#'
#' Quantiles retain the original units and sign of the scenario variable.
#'
#' For a return variable and a lower-tail probability \eqn{\alpha},
#' the Value at Risk convention used by [ffp_risk()] is
#'
#' \deqn{
#'   \operatorname{VaR}_{\alpha}(X) = -Q_p(\alpha).
#' }
#'
#' @return
#' A tibble with classes `ffp_quantile` and `ffp_statistic`,
#' containing one row per feature and quantile level and four columns:
#'
#' \describe{
#'   \item{variable}{The quantile label, formatted as `quantile(x, level)`.}
#'   \item{prior}{Quantile under the prior probabilities.}
#'   \item{full_confidence}{Quantile under full-confidence probabilities.}
#'   \item{posterior}{Quantile under the posterior probabilities.}
#' }
#'
#' Unavailable probability distributions are represented by `NA_real_`.
#'
#' The requested quantile levels are stored in the `level` attribute.
#'
#' @seealso
#' [ffp_median()], [ffp_probability()], [ffp_risk()],
#' [view_quantile()], [ffp_diagnostics()].
#'
#' @examples
#' scenarios <- tibble::tibble(
#'   stocks = c(-0.12, -0.08, -0.04, -0.01, 0.02, 0.04, 0.06, 0.10),
#'   bonds = c(-0.05, -0.02, 0.03, 0.02, 0.01, 0.00, -0.01, 0.02),
#'   oil = c(0.40, 0.30, -0.15, 0.05, -0.08, 0.10, 0.15, -0.12)
#' )
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Evaluate the lower quartile of all numeric variables
#' ffp_quantile(model, level = 0.25)
#'
#' # Inspect the interquartile range of stock and bond returns
#' ffp_quantile(
#'   model,
#'   stocks,
#'   bonds,
#'   level = c(0.25, 0.50, 0.75)
#' )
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
#' # Assess changes in the distribution of equity returns
#' ffp_quantile(
#'   pool,
#'   stocks,
#'   level = c(0.20, 0.50, 0.80)
#' )
#'
#' # Compare downside risk across portfolio allocations
#' ffp_quantile(
#'   pool,
#'   traditional = 0.60 * stocks + 0.40 * bonds,
#'   diversified = 0.50 * stocks + 0.40 * bonds + 0.10 * oil,
#'   level = c(0.20, 0.50, 0.80)
#' )
#'
#' # Evaluate the effect of a downside floor
#' ffp_quantile(
#'   pool,
#'   unhedged = stocks,
#'   protected = pmax(stocks, -0.05),
#'   level = c(0.10, 0.25)
#' )
#'
#' @export
ffp_quantile <- function(x, ..., level) {
  call <- rlang::caller_env()

  level <- validate_analysis_levels(
    level = level,
    call = call
  )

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

  compute_analysis_quantile_statistic(
    inputs = inputs,
    level = level,
    statistic = "quantile"
  )
}

#' Compute Medians Under Flexible Probabilities
#'
#' @description
#' Computes the probability-weighted median of scenario variables
#' or user-defined expressions under the probability distributions
#' available in an `ffp_model`, `ffp_fit`, or `ffp_opinion_pool` object.
#'
#' When no expressions are supplied, all numeric scenario variables
#' are included.
#'
#' @inheritParams ffp_quantile
#'
#' @details
#' For a scenario variable \eqn{X_t} and a probability distribution
#' \eqn{p_t}, the weighted median is defined as the empirical quantile
#' at probability level 0.5:
#'
#' \deqn{
#'   \operatorname{Med}_p(X) =
#'   \inf\{x : F_p(x) \geq 0.5\},
#' }
#'
#' where
#'
#' \deqn{
#'   F_p(x) =
#'   \sum_{t = 1}^{T} p_t \mathbf{1}_{\{X_t \leq x\}}.
#' }
#'
#' The median is the smallest observed value whose cumulative
#' probability reaches 0.5, subject to a small numerical tolerance.
#'
#' Scenarios with zero probability are excluded from the calculation.
#' No interpolation between observations is performed.
#'
#' For an even number of equally weighted observations, the lower
#' of the two central observations is returned. This convention
#' corresponds to [stats::quantile()] with `type = 1`.
#'
#' @section Median views and observed medians:
#'
#' A median view constructed with [view_median()] requires that
#' no more than half of the probability mass lies strictly below
#' the target and no more than half lies strictly above it.
#'
#' A discrete distribution may admit an interval of valid medians.
#' The generalized inverse convention selects the lower endpoint
#' of that interval.
#'
#' Consequently, the reported median may differ from the target
#' even when the corresponding constraints are satisfied.
#'
#' @return
#' A tibble with classes `ffp_median` and `ffp_statistic`,
#' containing one row per feature and four columns:
#'
#' \describe{
#'   \item{variable}{The variable name or expression label.}
#'   \item{prior}{Median under the prior probabilities.}
#'   \item{full_confidence}{Median under full-confidence probabilities.}
#'   \item{posterior}{Median under the posterior probabilities.}
#' }
#'
#' Unavailable probability distributions are represented by `NA_real_`.
#'
#' The `level` attribute is set to 0.5.
#'
#' @seealso
#' [ffp_mean()], [ffp_quantile()], [ffp_probability()],
#' [view_median()], [ffp_diagnostics()].
#'
#' @examples
#' scenarios <- tibble::tibble(
#'   stocks = c(-0.12, -0.08, -0.04, -0.01, 0.02, 0.04, 0.06, 0.10),
#'   bonds = c(0.04, 0.03, 0.02, 0.01, 0.00, -0.01, -0.02, -0.03),
#'   credit_spread = c(480, 390, 280, 250, 220, 190, 170, 140)
#' )
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Inspect the prior medians
#' ffp_median(model)
#'
#' # Increase the probability of financial distress
#' fit <- model |>
#'   ffp_view(
#'     view_probability(credit_spread > 300, target = 0.60)
#'   ) |>
#'   ffp_fit()
#'
#' pool <- ffp_opinion_pooling(fit, confidence = 0.70)
#'
#' # Compare the mean and median of equity returns
#' ffp_mean(pool, stocks)
#' ffp_median(pool, stocks)
#'
#' # Evaluate alternative portfolio allocations
#' ffp_median(
#'   pool,
#'   conservative = 0.20 * stocks + 0.80 * bonds,
#'   balanced = 0.60 * stocks + 0.40 * bonds,
#'   aggressive = 0.90 * stocks + 0.10 * bonds
#' )
#'
#' # Evaluate the median credit spread under each distribution
#' ffp_median(pool, credit_spread)
#'
#' @export
ffp_median <- function(x, ...) {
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

  compute_analysis_quantile_statistic(
    inputs = inputs,
    level = 0.50,
    statistic = "median"
  )
}

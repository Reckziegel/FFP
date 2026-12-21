#' Compute Correlation Under Flexible Probabilities
#'
#' @description
#' Computes probability-weighted Pearson correlations between scenario
#' variables or user-defined expressions under the probability
#' distributions available in an `ffp_model`, `ffp_fit`, or
#' `ffp_opinion_pool` object.
#'
#' When no expressions are supplied, all numeric scenario variables
#' are included.
#'
#' @inheritParams ffp_covariance
#'
#' @details
#' For two scenario variables \eqn{X_t} and \eqn{Y_t} and a probability
#' distribution \eqn{p_t}, the probability-weighted correlation is
#'
#' \deqn{
#'   \rho_p(X, Y) =
#'   \frac{\operatorname{Cov}_p(X, Y)}
#'   {\sigma_{X,p}\sigma_{Y,p}}.
#' }
#'
#' The means, variances, and covariances are computed separately for
#' each available probability distribution.
#'
#' For \eqn{k} features, the function returns the
#' \eqn{k(k - 1)/2} unique off-diagonal entries of the correlation
#' matrix. At least two numeric features are required.
#'
#' Symmetric pairs and diagonal entries are omitted.
#'
#' If either feature has zero variance under a probability distribution,
#' the corresponding correlation is undefined and returned as `NA_real_`.
#' Other feature pairs remain available.
#'
#' @section Correlation views and realized correlation:
#'
#' A correlation view constructed with [view_correlation()] imposes
#' constraints on cross moments using the prior means and standard
#' deviations as references.
#'
#' For a correlation target \eqn{r}, the corresponding equality
#' constraint is
#'
#' \deqn{
#'   \sum_{t = 1}^{T} q_t X_t Y_t =
#'   \mu_{X,p}\mu_{Y,p} +
#'   r \sigma_{X,p}\sigma_{Y,p},
#' }
#'
#' where \eqn{p_t} denotes the prior probabilities and \eqn{q_t}
#' denotes the full-confidence probabilities.
#'
#' Since means and standard deviations may change after Entropy Pooling,
#' the resulting correlation may differ from the specified target even
#' when the corresponding constraint is satisfied.
#'
#' Use [ffp_diagnostics()] to assess constraint satisfaction and
#' [ffp_correlation()] to evaluate the resulting scenario distribution.
#'
#' @return
#' A tibble with classes `ffp_correlation` and `ffp_statistic`,
#' containing one row per distinct feature pair and four columns:
#'
#' \describe{
#'   \item{variable}{The feature pair, formatted as `cor(x, y)`.}
#'   \item{prior}{Correlation under the prior probabilities.}
#'   \item{full_confidence}{Correlation under full-confidence probabilities.}
#'   \item{posterior}{Correlation under the posterior probabilities.}
#' }
#'
#' Unavailable probability distributions and undefined correlations
#' are represented by `NA_real_`.
#'
#' @seealso
#' [ffp_covariance()], [ffp_volatility()], [ffp_moments()],
#' [view_correlation()], [ffp_diagnostics()].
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
#' # Inspect all pairwise correlations
#' ffp_correlation(model)
#'
#' # Increase the probability of an oil supply shock
#' fit <- model |>
#'   ffp_view(
#'     view_probability(oil > 0.20, target = 0.50)
#'   ) |>
#'   ffp_fit()
#'
#' # Assess the diversification relationship between stocks and bonds
#' ffp_correlation(fit, stocks, bonds)
#'
#' pool <- ffp_opinion_pooling(fit, confidence = 0.70)
#'
#' # Compare all three probability distributions
#' ffp_correlation(pool, stocks, bonds, oil)
#'
#' # Evaluate portfolio exposure to oil returns
#' ffp_correlation(
#'   pool,
#'   balanced = 0.60 * stocks + 0.40 * bonds,
#'   oil
#' )
#'
#' # Compare linear and nonlinear exposures
#' ffp_correlation(
#'   pool,
#'   unhedged = stocks,
#'   protected = pmax(stocks, -0.05),
#'   bonds
#' )
#'
#' # Use portfolio weights from the calling environment
#' equity_weight <- 0.65
#'
#' ffp_correlation(
#'   pool,
#'   portfolio = .env$equity_weight * stocks +
#'     (1 - .env$equity_weight) * bonds,
#'   oil
#' )
#'
#' @export
ffp_correlation <- function(x, ...) {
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
    statistic = "correlation",
    call = call
  )
}

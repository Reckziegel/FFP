#' Compute Covariance Under Flexible Probabilities
#'
#' @description
#' Computes probability-weighted covariances between scenario variables
#' or user-defined expressions under the probability distributions
#' available in an `ffp_model`, `ffp_fit`, or `ffp_opinion_pool` object.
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
#' @details
#' For two scenario variables \eqn{X_t} and \eqn{Y_t} and a probability
#' distribution \eqn{p_t}, the probability-weighted covariance is
#'
#' \deqn{
#'   \operatorname{Cov}_p(X, Y) =
#'   \sum_{t = 1}^{T}
#'   p_t (X_t - \mu_{X,p})(Y_t - \mu_{Y,p}).
#' }
#'
#' The means are computed separately for each available probability
#' distribution.
#'
#' The calculation uses population covariances without a
#' degrees-of-freedom correction. No annualization is performed.
#'
#' For \eqn{k} features, the function returns the
#' \eqn{k(k + 1)/2} unique entries of the covariance matrix,
#' including the diagonal.
#'
#' Diagonal entries correspond to the variances of individual features.
#' Symmetric pairs are reported only once.
#'
#' @section Covariance views and realized covariance:
#'
#' A covariance view constructed with [view_covariance()] imposes
#' constraints on second raw moments using the prior means as references.
#'
#' For a covariance target \eqn{c}, the corresponding equality
#' constraint is
#'
#' \deqn{
#'   \sum_{t = 1}^{T} q_t X_t Y_t =
#'   \mu_{X,p}\mu_{Y,p} + c,
#' }
#'
#' where \eqn{p_t} denotes the prior probabilities and \eqn{q_t}
#' denotes the full-confidence probabilities.
#'
#' If the product of the means changes after Entropy Pooling, the
#' resulting covariance may differ from the specified target even
#' when the constraint is satisfied.
#'
#' Use [ffp_diagnostics()] to assess constraint satisfaction and
#' [ffp_covariance()] to evaluate the resulting scenario distribution.
#'
#' @return
#' A tibble with classes `ffp_covariance` and `ffp_statistic`,
#' containing one row per unique feature pair and four columns:
#'
#' \describe{
#'   \item{variable}{The feature pair, formatted as `cov(x, y)`.}
#'   \item{prior}{Covariance under the prior probabilities.}
#'   \item{full_confidence}{Covariance under full-confidence probabilities.}
#'   \item{posterior}{Covariance under the posterior probabilities.}
#' }
#'
#' Unavailable probability distributions are represented by `NA_real_`.
#'
#' @seealso
#' [ffp_variance()], [ffp_correlation()], [ffp_moments()],
#' [view_covariance()], [ffp_diagnostics()].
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
#' # Inspect the prior covariance structure
#' ffp_covariance(model)
#'
#' # Increase the probability of financial distress
#' fit <- model |>
#'   ffp_view(
#'     view_probability(credit_spread > 300, target = 0.50)
#'   ) |>
#'   ffp_fit()
#'
#' # Evaluate the covariance between stocks and bonds
#' ffp_covariance(fit, stocks, bonds)
#'
#' pool <- ffp_opinion_pooling(fit, confidence = 0.60)
#'
#' # Compare the covariance structure of alternative portfolios
#' ffp_covariance(
#'   pool,
#'   conservative = 0.20 * stocks + 0.80 * bonds,
#'   balanced = 0.60 * stocks + 0.40 * bonds,
#'   aggressive = 0.90 * stocks + 0.10 * bonds
#' )
#'
#' # Evaluate the covariance between an asset and a portfolio
#' ffp_covariance(
#'   pool,
#'   stocks,
#'   portfolio = 0.60 * stocks + 0.40 * bonds
#' )
#'
#' @export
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
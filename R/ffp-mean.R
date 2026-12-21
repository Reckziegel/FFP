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
#' @param ... <[data-masking][rlang::args_data_masking]> Scenario
#'   variables, numeric expressions, or multivariate numeric objects.
#'   Expressions may be named to identify the corresponding results.
#'   When omitted, all numeric scenario variables are evaluated.
#'
#' @details
#' Let \eqn{X_j} denote the realization of a quantity of interest
#' in scenario \eqn{j}, and let \eqn{p_j} denote the probability
#' assigned to that scenario.
#'
#' The probability-weighted expectation is
#'
#' \deqn{
#'   \mathbb{E}_{\mathbf{p}}[X]
#'   =
#'   \sum_{j=1}^{J} p_j X_j,
#' }
#'
#' where \eqn{J} is the number of scenarios.
#'
#' The same calculation is performed independently under each
#' available probability distribution.
#'
#' @section Scenario expressions:
#'
#' Expressions are evaluated against the original scenario variables
#' and the environment in which they were supplied.
#'
#' This allows expected values to be calculated for quantities derived
#' from the original scenarios, including portfolio returns, return
#' spreads, and nonlinear payoffs.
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
#' The probability distributions depend on the supplied object.
#'
#' - `prior`: the original scenario probabilities.
#' - `full_confidence`: the posterior probabilities obtained from
#'   [ffp_fit()].
#' - `posterior`: the confidence-weighted probabilities obtained
#'   from [ffp_opinion_pooling()].
#'
#' Unavailable distributions are represented by `NA_real_`.
#'
#' An `ffp_model` must have an explicitly assigned prior.
#'
#' @section Investment views:
#'
#' When an expected value has been specified through [view_mean()],
#' the corresponding full-confidence expectation can be inspected
#' directly with `ffp_mean()`.
#'
#' This function evaluates statistical properties of the resulting
#' distributions. Numerical constraint satisfaction can be examined
#' separately using [ffp_diagnostics()].
#'
#' @return
#' An `ffp_mean` object inheriting from `ffp_statistic` and `tbl_df`,
#' with one row per variable and four columns:
#'
#' - `variable`: the variable name or expression label.
#' - `prior`: the expectation under the prior distribution.
#' - `full_confidence`: the expectation under the full-confidence
#'   posterior distribution.
#' - `posterior`: the expectation under the confidence-weighted
#'   posterior distribution.
#'
#' @seealso
#' [ffp_probability()], [ffp_stats()], [ffp_moments()],
#' [ffp_probabilities()], [view_mean()].
#'
#' @export
#'
#' @examples
#' # Monthly returns and economic scenarios
#' scenarios <- data.frame(
#'   stocks = c(-0.08, -0.04, -0.01, 0.02, 0.04, 0.07),
#'   bonds = c(0.03, 0.02, 0.01, 0.00, -0.01, -0.02),
#'   oil = c(0.18, 0.12, -0.08, -0.03, 0.04, -0.10)
#' )
#'
#' model <- scenarios |>
#'   ffp_model() |>
#'   ffp_prior(prior_uniform())
#'
#' # Expected values under the prior distribution
#' ffp_mean(model)
#'
#' # An investor expects a positive return on oil
#' fit <- model |>
#'   ffp_view(
#'     view_mean(oil, target = 0.06)
#'   ) |>
#'   ffp_fit()
#'
#' # Inspect the expected return implied by the view
#' ffp_mean(fit, oil)
#'
#' # Examine the implications for the remaining assets
#' ffp_mean(fit, stocks, bonds)
#'
#' # Incorporate partial confidence
#' pooled <- ffp_opinion_pooling(fit, confidence = 0.75)
#'
#' # Compare alternative portfolio allocations
#' ffp_mean(
#'   pooled,
#'   conservative = 0.30 * stocks + 0.70 * bonds,
#'   balanced = 0.60 * stocks + 0.40 * bonds,
#'   aggressive = 0.90 * stocks + 0.10 * bonds
#' )
#'
#' # Expected return spread
#' ffp_mean(
#'   pooled,
#'   spread = stocks - bonds
#' )
#'
#' # Expected payoff of a protective put
#' ffp_mean(
#'   pooled,
#'   put_payoff = pmax(-0.05 - stocks, 0)
#' )
#'
#' # Use an external portfolio weight
#' equity_weight <- 0.60
#'
#' ffp_mean(
#'   pooled,
#'   portfolio = .env$equity_weight * stocks +
#'     (1 - .env$equity_weight) * bonds
#' )
#'
#' # Evaluate a multivariate panel of asset returns
#' assets <- scenarios[c("stocks", "bonds")]
#'
#' ffp_mean(
#'   pooled,
#'   assets,
#'   portfolio = 0.60 * stocks + 0.40 * bonds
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

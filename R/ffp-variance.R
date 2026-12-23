# Probability-weighted variances ------------------------------------------


#' Compute probability-weighted variances
#'
#' Calculate the variances of scenario variables and derived quantities
#' under the probability distributions available in an `ffp` model.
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
#' The probability-weighted variance is:
#'
#' \deqn{
#'   \sigma_X^2 =
#'   \sum_{t = 1}^{T} p_t (X_t - \mu_X)^2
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
#' The calculation uses the population variance associated with the
#' scenario distribution. No degrees-of-freedom correction is applied.
#'
#' Under uniform probabilities, the variance is therefore computed
#' with denominator \eqn{T}, whereas [stats::var()] uses
#' \eqn{T - 1}.
#'
#' Variances are expressed in squared units of the original scenario
#' variables. No annualization is performed.
#'
#' Use [ffp_volatility()] to obtain the corresponding standard
#' deviations in the original units.
#'
#' @section Scenario expressions:
#'
#' Expressions are evaluated against the original scenario variables
#' and the environment in which they were supplied.
#'
#' This allows variances to be calculated for derived quantities,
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
#' @section Variance views and realized variance:
#'
#' A variance view constructed with [view_variance()] imposes a
#' constraint on the second raw moment, using the prior mean as
#' a reference.
#'
#' For a variance target \eqn{v}, the corresponding equality
#' constraint is:
#'
#' \deqn{
#'   \mathbb{E}_{\mathrm{full}}[X^2] =
#'   \mu_{\mathrm{prior}}^2 + v
#' }
#'
#' where \eqn{\mu_{\mathrm{prior}}} is the expected value under
#' the prior distribution.
#'
#' The variance under the full-confidence distribution is:
#'
#' \deqn{
#'   \sigma_{\mathrm{full}}^2 =
#'   \mathbb{E}_{\mathrm{full}}[X^2] -
#'   \mu_{\mathrm{full}}^2
#' }
#'
#' When the constraint is satisfied, substituting the targeted
#' second raw moment gives:
#'
#' \deqn{
#'   \sigma_{\mathrm{full}}^2 =
#'   v + \mu_{\mathrm{prior}}^2 - \mu_{\mathrm{full}}^2
#' }
#'
#' Consequently, the realized variance may differ from the specified
#' target whenever the squared mean changes after Entropy Pooling.
#'
#' To preserve the prior mean, an additional [view_mean()] constraint
#' can be imposed, provided that the resulting constraints are
#' jointly feasible.
#'
#' Use [ffp_diagnostics()] to assess numerical constraint satisfaction
#' and `ffp_variance()` to inspect the variance of the resulting
#' distribution.
#'
#' @section Partial confidence:
#'
#' Under [ffp_opinion_pooling()], the posterior variance depends on
#' both the variances and the expected values of the prior and
#' full-confidence distributions.
#'
#' For a confidence level \eqn{c \in [0, 1]}:
#'
#' \deqn{
#'   \begin{aligned}
#'   \sigma_{\mathrm{posterior}}^2 = (1 - c)\sigma_{\mathrm{prior}}^2 +
#'   c\sigma_{\mathrm{full}}^2 +
#'   c(1 - c) (\mu_{\mathrm{prior}} - \mu_{\mathrm{full}})^2
#'   \end{aligned}
#' }
#'
#' The first two terms represent the weighted average of the
#' individual variances. The final term captures the dispersion
#' between the two expected values.
#'
#' When the expected values coincide, the posterior variance reduces
#' to the weighted average of the individual variances.
#'
#' When the expected values differ, the additional dispersion may
#' cause the posterior variance to exceed both individual variances.
#'
#' @return
#' A tibble with classes `ffp_variance` and `ffp_statistic`, containing
#' one row per variable and four columns:
#'
#' \describe{
#'   \item{variable}{The variable name or expression label.}
#'   \item{prior}{Variance under the prior probabilities.}
#'   \item{full_confidence}{Variance under the full-confidence
#'   probabilities.}
#'   \item{posterior}{Variance under the confidence-weighted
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
#' [ffp_mean()], [ffp_volatility()], [ffp_covariance()],
#' [ffp_stats()], [ffp_moments()], [view_variance()],
#' [view_mean()], [ffp_diagnostics()].
#'
#' @export
#'
#' @examples
#' # Assign equal probabilities to the simulated monthly scenarios
#' model <- ffp_model(market_scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Monthly return variances under the prior distribution
#' ffp_variance(model, stocks, bonds, oil)
#'
#' # An investor assigns a 30% probability to credit stress
#' fit <- model |>
#'   ffp_view(
#'     view_probability(credit_spread > 300, target = 0.30)
#'   ) |>
#'   ffp_fit()
#'
#' # How does credit stress affect individual asset variances?
#' ffp_variance(fit, stocks, bonds, oil)
#'
#' # Incorporate 70% confidence in the investment view
#' pool <- ffp_opinion_pooling(fit, confidence = 0.70)
#'
#' # Compare portfolio variances across all three distributions
#' ffp_variance(
#'   pool,
#'   balanced = 0.60 * stocks + 0.40 * bonds,
#'   diversified = 0.50 * stocks + 0.40 * bonds + 0.10 * oil
#' )
#'
#' # Variance of the return spread between equities and bonds
#' ffp_variance(
#'   pool,
#'   spread = stocks - bonds
#' )
#'
#' # A small example illustrating the distinction between
#' # a variance target and the realized variance
#' scenarios <- data.frame(
#'   asset = c(0, 0, 2, 2)
#' )
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # The prior mean and population variance are both equal to 1
#' ffp_mean(model, asset)
#' ffp_variance(model, asset)
#'
#' # Specify a variance target of 2
#' fit <- model |>
#'   ffp_view(
#'     view_variance(asset, target = 2)
#'   ) |>
#'   ffp_fit()
#'
#' # The second raw moment satisfies the constraint: 1^2 + 2 = 3
#' ffp_mean(fit, second_moment = asset^2)
#'
#' # The expected value increases from 1 to 1.5
#' ffp_mean(fit, asset)
#'
#' # The resulting variance is 3 - 1.5^2 = 0.75
#' ffp_variance(fit, asset)
#'
#' # Inspect numerical constraint satisfaction
#' ffp_diagnostics(fit)
#'
#' # Incorporate partial confidence
#' pool <- ffp_opinion_pooling(fit, confidence = 0.50)
#'
#' # The posterior variance includes the dispersion between
#' # the prior and full-confidence expected values
#' ffp_mean(pool, asset)
#' ffp_variance(pool, asset)
#'
#' # Reconstruct the posterior variance directly
#' location <- ffp_mean(pool, asset)
#' variance <- ffp_variance(pool, asset)
#'
#' confidence <- 0.50
#'
#' within_variance <- (1 - confidence) * variance$prior +
#'   confidence * variance$full_confidence
#'
#' between_variance <- confidence * (1 - confidence) *
#'   (location$prior - location$full_confidence)^2
#'
#' # The posterior variance is 0.875 + 0.0625 = 0.9375
#' within_variance + between_variance
#' variance$posterior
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

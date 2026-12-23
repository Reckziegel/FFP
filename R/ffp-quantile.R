# Probability-weighted quantiles ------------------------------------------


#' Compute probability-weighted quantiles
#'
#' Calculate empirical quantiles of scenario variables and derived
#' quantities under the probability distributions available in an
#' `ffp` model.
#'
#' Multiple quantile levels can be evaluated simultaneously for
#' each variable.
#'
#' @inheritParams ffp_variance
#'
#' @param level A non-empty numeric vector of unique quantile levels
#'   strictly between zero and one. Each requested level is evaluated
#'   for every variable. This argument must be supplied by name.
#'
#' @details
#' Let \eqn{X_t} denote the realization of a variable of interest
#' in scenario \eqn{t}, and let \eqn{p_t} denote the probability
#' assigned to that scenario.
#'
#' The probability-weighted empirical distribution function is:
#'
#' \deqn{
#'   F_p(x) =
#'   \sum_{t = 1}^{T}
#'   p_t \mathbf{1}(X_t \leq x)
#' }
#'
#' where \eqn{T} is the number of scenarios and
#' \eqn{\mathbf{1}(\cdot)} is the indicator function.
#'
#' The quantile at probability level \eqn{\alpha} is defined through
#' the generalized inverse of the distribution function:
#'
#' \deqn{
#'   Q_p(\alpha) =
#'   \inf\{x : F_p(x) \geq \alpha\}
#' }
#'
#' The function returns the smallest observed value whose cumulative
#' probability reaches the requested level, subject to a small
#' numerical tolerance.
#'
#' The calculation is performed independently under each available
#' probability distribution.
#'
#' Quantiles retain the original units, sign, and frequency of the
#' scenario variables. No annualization is performed.
#'
#' @section Empirical quantiles:
#'
#' Consider a hypothetical distribution of asset returns:
#'
#' | Return | Probability | Cumulative probability |
#' |-------:|------------:|-----------------------:|
#' | -0.12 | 0.05 | 0.05 |
#' | -0.08 | 0.10 | 0.15 |
#' | -0.03 | 0.20 | 0.35 |
#' |  0.02 | 0.30 | 0.65 |
#' |  0.06 | 0.25 | 0.90 |
#' |  0.10 | 0.10 | 1.00 |
#'
#' The 10th percentile is -0.08 because this is the first return
#' whose cumulative probability reaches or exceeds 0.10.
#'
#' The median is 0.02 because this is the first return whose
#' cumulative probability reaches or exceeds 0.50.
#'
#' The resulting quantiles are:
#'
#' | Quantile level | Quantile |
#' |---------------:|---------:|
#' | 0.01 | -0.12 |
#' | 0.05 | -0.12 |
#' | 0.10 | -0.08 |
#' | 0.25 | -0.03 |
#' | 0.50 |  0.02 |
#' | 0.75 |  0.06 |
#' | 0.95 |  0.10 |
#'
#' Because the distribution is discrete, several quantile levels
#' may correspond to the same observed value.
#'
#' @section Interpolation and scenario probabilities:
#'
#' Quantiles are computed directly from the discrete distribution
#' represented by the scenarios and their probabilities.
#'
#' Scenarios with zero probability are excluded from the calculation.
#' No interpolation between observations is performed.
#'
#' Consequently, every reported quantile corresponds to an observed
#' value with positive probability under the distribution being
#' evaluated.
#'
#' Under uniform probabilities, this definition corresponds to
#' [stats::quantile()] with `type = 1`.
#'
#' The default method of [stats::quantile()] uses `type = 7`,
#' which generally interpolates between adjacent observations
#' and may produce different results.
#'
#' @section Scenario expressions:
#'
#' Expressions are evaluated against the original scenario variables
#' and the environment in which they were supplied.
#'
#' This allows quantiles to be calculated for derived quantities,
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
#' @section Multiple quantile levels:
#'
#' Each requested quantile level is evaluated for every supplied
#' variable.
#'
#' For \eqn{k} variables and \eqn{m} quantile levels, the number
#' of rows in the resulting table is:
#'
#' \deqn{
#'   k \times m
#' }
#'
#' Both the order of the supplied variables and the order of the
#' requested quantile levels are preserved.
#'
#' For example, `ffp_quantile(x, stocks, bonds, level = c(0.05, 0.95))`
#' returns four rows:
#'
#' | Variable | Interpretation |
#' |:---------|:---------------|
#' | `quantile(stocks, 0.05)` | Equity 5th percentile |
#' | `quantile(stocks, 0.95)` | Equity 95th percentile |
#' | `quantile(bonds, 0.05)` | Bond 5th percentile |
#' | `quantile(bonds, 0.95)` | Bond 95th percentile |
#'
#' Use [ffp_median()] to evaluate the quantile at level 0.50
#' without explicitly supplying a quantile level.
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
#' @section Quantile views and realized quantiles:
#'
#' A quantile view constructed with [view_quantile()] specifies
#' a target \eqn{z} at a probability level \eqn{\alpha}.
#'
#' The corresponding full-confidence distribution must satisfy
#' two probability constraints:
#'
#' \deqn{
#'   \mathbb{P}_{\mathrm{full}}(X < z) \leq \alpha
#' }
#'
#' \deqn{
#'   \mathbb{P}_{\mathrm{full}}(X > z) \leq 1 - \alpha
#' }
#'
#' Equivalently, the target must satisfy:
#'
#' \deqn{
#'   F_{\mathrm{full}}(z^-) \leq
#'   \alpha \leq
#'   F_{\mathrm{full}}(z)
#' }
#'
#' For discrete distributions, more than one value may satisfy
#' these inequalities.
#'
#' The generalized inverse used by `ffp_quantile()` selects the
#' lower endpoint of the corresponding quantile interval.
#'
#' For example, consider four equally probable returns:
#'
#' \deqn{
#'   X = (-0.08, -0.02, 0.01, 0.05)
#' }
#'
#' At level 0.25, every value between -0.08 and -0.02 satisfies
#' the two quantile constraints.
#'
#' A target of -0.05 is therefore compatible with this distribution,
#' while the empirical quantile returned by `ffp_quantile()` is -0.08.
#'
#' Consequently, the reported quantile may differ from the specified
#' target even when both constraints are satisfied.
#'
#' Use [ffp_diagnostics()] to assess numerical constraint satisfaction
#' and [ffp_probability()] to inspect the probability mass strictly
#' below and above the target.
#'
#' @section Partial confidence:
#'
#' Under [ffp_opinion_pooling()], the posterior cumulative distribution
#' function is a weighted average of the prior and full-confidence
#' cumulative distribution functions.
#'
#' For a confidence level \eqn{c \in [0, 1]}:
#'
#' \deqn{
#'   F_{\mathrm{posterior}}(x) =
#'   (1 - c)F_{\mathrm{prior}}(x) +
#'   cF_{\mathrm{full}}(x)
#' }
#'
#' Quantiles are obtained by applying the generalized inverse to
#' the resulting distribution.
#'
#' In general, the posterior quantile differs from the weighted
#' average of the prior and full-confidence quantiles:
#'
#' \deqn{
#'   Q_{\mathrm{posterior}}(\alpha)
#'   \neq
#'   (1 - c)Q_{\mathrm{prior}}(\alpha) +
#'   cQ_{\mathrm{full}}(\alpha)
#' }
#'
#' Because scenario values are fixed, a quantile may remain unchanged
#' as confidence varies, even when the underlying scenario
#' probabilities change substantially.
#'
#' A change occurs when the cumulative probability associated with
#' an observed value crosses the requested quantile level.
#'
#' @section Relationship with Value at Risk:
#'
#' For a return variable, lower quantiles describe the downside
#' of the return distribution.
#'
#' For a lower-tail probability \eqn{\alpha}, the Value at Risk
#' convention used by [ffp_risk()] is:
#'
#' \deqn{
#'   \operatorname{VaR}_{\alpha}(X) = -Q_p(\alpha)
#' }
#'
#' For example, a monthly return quantile of -0.08 at level 0.05
#' corresponds to a 95% Value at Risk of 8%.
#'
#' The `level` argument of `ffp_quantile()` corresponds to the
#' `tail_prob` argument of [ffp_risk()] when evaluating lower-tail
#' return quantiles.
#'
#' | Quantile level | VaR confidence level |
#' |---------------:|---------------------:|
#' | 0.10 | 90% |
#' | 0.05 | 95% |
#' | 0.01 | 99% |
#'
#' Quantiles identify return thresholds. Use [ffp_risk()] to
#' evaluate Expected Shortfall and examine the severity of losses
#' within the lower tail.
#'
#' @return
#' A tibble with classes `ffp_quantile` and `ffp_statistic`,
#' containing one row per variable and quantile level and four columns:
#'
#' \describe{
#'   \item{variable}{The quantile label, formatted as
#'   `quantile(x, level)`.}
#'   \item{prior}{Quantile under the prior probabilities.}
#'   \item{full_confidence}{Quantile under the full-confidence
#'   probabilities.}
#'   \item{posterior}{Quantile under the confidence-weighted
#'   posterior probabilities.}
#' }
#'
#' The result stores the statistic name in the `statistic` attribute,
#' the number of scenarios in `n_scenarios`, the requested quantile
#' levels in `level`, and the confidence level in `confidence`,
#' when applicable.
#'
#' Use [tibble::as_tibble()] to obtain a conventional tibble without
#' the statistical classes and associated metadata.
#'
#' @seealso
#' [ffp_median()], [ffp_probability()], [ffp_risk()],
#' [ffp_mean()], [view_quantile()], [view_median()],
#' [ffp_opinion_pooling()], [ffp_diagnostics()].
#'
#' @export
#'
#' @examples
#' # A small example illustrating weighted empirical quantiles
#' scenarios <- data.frame(
#'   asset = c(-0.12, -0.08, -0.03, 0.02, 0.06, 0.10)
#' )
#'
#' probabilities <- c(0.05, 0.10, 0.20, 0.30, 0.25, 0.10)
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_custom(probabilities))
#'
#' # Each quantile corresponds to an observed scenario value
#' ffp_quantile(
#'   model,
#'   asset,
#'   level = c(0.01, 0.05, 0.10, 0.25, 0.50, 0.75, 0.95)
#' )
#'
#' # Inspect the cumulative probabilities directly
#' data.frame(
#'   asset = scenarios$asset,
#'   probability = probabilities,
#'   cumulative = cumsum(probabilities)
#' )
#'
#' # Assign equal probabilities to the simulated monthly scenarios
#' model <- ffp_model(market_scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Inspect the distribution of monthly equity and bond returns
#' ffp_quantile(
#'   model,
#'   stocks,
#'   bonds,
#'   level = c(0.05, 0.25, 0.50, 0.75, 0.95)
#' )
#'
#' # Verify the empirical quantile convention
#' ffp_quantile(model, stocks, level = 0.05)
#'
#' stats::quantile(
#'   market_scenarios$stocks,
#'   probs = 0.05,
#'   type = 1
#' )
#'
#' # An investor assigns a 30% probability to credit stress
#' fit <- model |>
#'   ffp_view(
#'     view_probability(credit_spread > 300, target = 0.30)
#'   ) |>
#'   ffp_fit()
#'
#' # Incorporate 70% confidence in the investment view
#' pool <- ffp_opinion_pooling(fit, confidence = 0.70)
#'
#' # How does credit stress affect the tails of equity returns?
#' ffp_quantile(
#'   pool,
#'   stocks,
#'   level = c(0.01, 0.05, 0.50, 0.95, 0.99)
#' )
#'
#' # Compare downside risk across portfolio allocations
#' ffp_quantile(
#'   pool,
#'   balanced = 0.60 * stocks + 0.40 * bonds,
#'   diversified = 0.50 * stocks + 0.40 * bonds + 0.10 * oil,
#'   level = c(0.01, 0.05, 0.50)
#' )
#'
#' # Evaluate a hypothetical downside floor of 5%,
#' # ignoring the cost of protection
#' ffp_quantile(
#'   pool,
#'   unhedged = stocks,
#'   protected = pmax(stocks, -0.05),
#'   level = c(0.01, 0.05, 0.10)
#' )
#'
#' # Compare lower-tail quantiles with Value at Risk
#' ffp_quantile(pool, stocks, level = 0.05)
#' ffp_risk(pool, tail_prob = 0.05)
#'
#' # A quantile target may belong to an interval of admissible
#' # values under a discrete distribution
#' scenarios <- data.frame(
#'   asset = c(-0.08, -0.02, 0.01, 0.05)
#' )
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Specify a target of -5% for the 25th percentile
#' fit <- model |>
#'   ffp_view(
#'     view_quantile(asset, target = -0.05, level = 0.25)
#'   ) |>
#'   ffp_fit()
#'
#' # Inspect the probability mass on each side of the target
#' ffp_probability(
#'   fit,
#'   below_target = asset < -0.05,
#'   above_target = asset > -0.05
#' )
#'
#' # Both probability constraints are satisfied
#' ffp_diagnostics(fit)
#'
#' # The generalized inverse selects the lower endpoint
#' ffp_quantile(fit, asset, level = 0.25)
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

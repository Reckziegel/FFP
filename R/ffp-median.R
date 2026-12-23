# Probability-weighted medians --------------------------------------------


#' Compute probability-weighted medians
#'
#' Calculate the empirical medians of scenario variables and derived
#' quantities under the probability distributions available in an
#' `ffp` model.
#'
#' @inheritParams ffp_quantile
#'
#' @details
#' Let \eqn{X_t} denote the realization of a variable of interest
#' in scenario \eqn{t}, and let \eqn{p_t} denote the probability
#' assigned to that scenario.
#'
#' The probability-weighted median is defined as the empirical
#' quantile at probability level 0.50:
#'
#' \deqn{
#'   \operatorname{Med}_p(X) =
#'   Q_p(0.50)
#' }
#'
#' Using the generalized inverse of the cumulative distribution
#' function, the median is:
#'
#' \deqn{
#'   \operatorname{Med}_p(X) =
#'   \inf\{x : F_p(x) \geq 0.50\}
#' }
#'
#' where the probability-weighted empirical distribution function
#' is:
#'
#' \deqn{
#'   F_p(x) =
#'   \sum_{t = 1}^{T}
#'   p_t \mathbf{1}(X_t \leq x)
#' }
#'
#' The median is the smallest observed value whose cumulative
#' probability reaches or exceeds 0.50, subject to a small
#' numerical tolerance.
#'
#' Scenarios with zero probability are excluded from the calculation.
#' No interpolation between observations is performed.
#'
#' The calculation is performed independently under each available
#' probability distribution.
#'
#' Medians retain the original units, sign, and frequency of the
#' scenario variables. No annualization is performed.
#'
#' @section Relationship with empirical quantiles:
#'
#' `ffp_median()` uses the same estimator as [ffp_quantile()] with
#' `level = 0.50`.
#'
#' Both functions return the same numerical estimates. Their
#' variable labels and statistical classes differ.
#'
#' For example, `ffp_median(x, stocks)` reports the variable as
#' `stocks`, while `ffp_quantile(x, stocks, level = 0.50)` reports
#' the corresponding quantile label.
#'
#' See [ffp_quantile()] for additional details on weighted empirical
#' distributions, interpolation, and quantile estimation.
#'
#' @section Comparison with stats::median():
#'
#' Under uniform probabilities, an odd number of observations
#' produces the same result as [stats::median()].
#'
#' For an even number of observations, [stats::median()] averages
#' the two central observations, while `ffp_median()` selects
#' the lower of the two.
#'
#' Consider four equally probable observations:
#'
#' \deqn{
#'   X = (1, 2, 3, 4)
#' }
#'
#' The conventional sample median is:
#'
#' \deqn{
#'   \frac{2 + 3}{2} = 2.5
#' }
#'
#' The lower empirical median is:
#'
#' \deqn{
#'   Q_p(0.50) = 2
#' }
#'
#' Both values are valid medians of the discrete distribution.
#'
#' | Function | Result |
#' |:---------|-------:|
#' | `stats::median(x)` | 2.5 |
#' | `stats::quantile(x, 0.50, type = 7)` | 2.5 |
#' | `stats::quantile(x, 0.50, type = 1)` | 2 |
#' | `ffp_quantile(model, x, level = 0.50)` | 2 |
#' | `ffp_median(model, x)` | 2 |
#'
#' The convention used by `ffp_median()` ensures consistency with
#' the other empirical quantiles computed by the package.
#'
#' @section The effect of scenario probabilities:
#'
#' Changing scenario probabilities can shift the median without
#' changing any of the original scenario values.
#'
#' Consider the following hypothetical return distribution under
#' two alternative probability specifications:
#'
#' | Return | Uniform probabilities | Alternative probabilities |
#' |-------:|----------------------:|--------------------------:|
#' | -0.10 | 0.20 | 0.40 |
#' | -0.05 | 0.20 | 0.25 |
#' |  0.02 | 0.20 | 0.15 |
#' |  0.06 | 0.20 | 0.10 |
#' |  0.12 | 0.20 | 0.10 |
#'
#' Under uniform probabilities, the median return is 2%.
#'
#' Under the alternative probabilities, the two negative returns
#' account for 65% of the total probability mass, and the median
#' return decreases to -5%.
#'
#' @section Mean and median:
#'
#' The probability-weighted mean and median describe different
#' aspects of the central tendency of a distribution.
#'
#' The mean incorporates the magnitude of every scenario outcome
#' in proportion to its probability.
#'
#' The median depends on the ordering of the outcomes and their
#' cumulative probabilities.
#'
#' Changes in extreme scenario values may substantially affect
#' the mean while leaving the median unchanged.
#'
#' Comparing [ffp_mean()] and `ffp_median()` can therefore help
#' identify how investment views affect the central tendency
#' of an asymmetric return distribution.
#'
#' @section Scenario expressions:
#'
#' Expressions are evaluated against the original scenario variables
#' and the environment in which they were supplied.
#'
#' This allows medians to be calculated for derived quantities,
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
#' @section Median views and realized medians:
#'
#' A median view constructed with [view_median()] specifies a
#' target \eqn{m} that must satisfy two probability constraints:
#'
#' \deqn{
#'   \mathbb{P}_{\mathrm{full}}(X < m) \leq 0.50
#' }
#'
#' \deqn{
#'   \mathbb{P}_{\mathrm{full}}(X > m) \leq 0.50
#' }
#'
#' These constraints require that no more than half of the
#' probability mass lies strictly below the target and no more
#' than half lies strictly above it.
#'
#' A discrete distribution may admit an interval of valid medians.
#'
#' For four equally probable observations of 1, 2, 3, and 4,
#' every value in the interval from 2 to 3 satisfies the median
#' constraints.
#'
#' A target of 2.5 is therefore compatible with this distribution,
#' while the generalized inverse selects the lower endpoint of
#' the interval.
#'
#' Consequently, the reported median may differ from the specified
#' target even when both probability constraints are satisfied.
#'
#' Use [ffp_diagnostics()] to assess numerical constraint satisfaction
#' and [ffp_probability()] to inspect the probability mass strictly
#' below and above the target.
#'
#' @section Partial confidence:
#'
#' Under [ffp_opinion_pooling()], the posterior median is computed
#' directly from the confidence-weighted scenario probabilities.
#'
#' In general, the posterior median differs from the weighted
#' average of the prior and full-confidence medians.
#'
#' Because the scenario values are fixed, the median may remain
#' unchanged across a range of confidence levels and then change
#' when the cumulative probability crosses 0.50.
#'
#' See [ffp_quantile()] for additional details on quantiles under
#' partial confidence.
#'
#' @return
#' A tibble with classes `ffp_median` and `ffp_statistic`, containing
#' one row per variable and four columns:
#'
#' \describe{
#'   \item{variable}{The variable name or expression label.}
#'   \item{prior}{Median under the prior probabilities.}
#'   \item{full_confidence}{Median under the full-confidence
#'   probabilities.}
#'   \item{posterior}{Median under the confidence-weighted
#'   posterior probabilities.}
#' }
#'
#' The result stores the statistic name in the `statistic` attribute,
#' the number of scenarios in `n_scenarios`, and the confidence level
#' in `confidence`, when applicable.
#'
#' The `level` attribute is set to 0.50.
#'
#' Use [tibble::as_tibble()] to obtain a conventional tibble without
#' the statistical classes and associated metadata.
#'
#' @seealso
#' [ffp_mean()], [ffp_quantile()], [ffp_probability()],
#' [view_median()], [view_quantile()], [ffp_diagnostics()].
#'
#' @export
#'
#' @examples
#' # Compare alternative definitions of the sample median
#' scenarios <- data.frame(
#'   asset = c(1, 2, 3, 4)
#' )
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Conventional sample median
#' stats::median(scenarios$asset)
#'
#' # Lower empirical median
#' stats::quantile(
#'   scenarios$asset,
#'   probs = 0.50,
#'   type = 1
#' )
#'
#' # Both FFP estimators return the lower empirical median
#' ffp_median(model, asset)
#' ffp_quantile(model, asset, level = 0.50)
#'
#' # Examine the effect of changing scenario probabilities
#' scenarios <- data.frame(
#'   asset = c(-0.10, -0.05, 0.02, 0.06, 0.12)
#' )
#'
#' uniform_model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' alternative_model <- ffp_model(scenarios) |>
#'   ffp_prior(
#'     prior_custom(c(0.40, 0.25, 0.15, 0.10, 0.10))
#'   )
#'
#' # The median decreases from 2% to -5%
#' ffp_median(uniform_model, asset)
#' ffp_median(alternative_model, asset)
#'
#' # Assign equal probabilities to the simulated monthly scenarios
#' model <- ffp_model(market_scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Inspect the prior medians of monthly asset returns
#' ffp_median(model, stocks, bonds, oil)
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
#' # Compare the expected and median equity returns
#' ffp_mean(pool, stocks)
#' ffp_median(pool, stocks)
#'
#' # Compare median returns across portfolio allocations
#' ffp_median(
#'   pool,
#'   balanced = 0.60 * stocks + 0.40 * bonds,
#'   diversified = 0.50 * stocks + 0.40 * bonds + 0.10 * oil
#' )
#'
#' # Examine the effect of credit stress on the median credit spread
#' ffp_median(pool, credit_spread)
#'
#' # A discrete distribution may admit multiple valid medians
#' scenarios <- data.frame(
#'   asset = c(1, 2, 3, 4)
#' )
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Specify a median target between the two central observations
#' fit <- model |>
#'   ffp_view(
#'     view_median(asset, target = 2.5)
#'   ) |>
#'   ffp_fit()
#'
#' # Inspect the probability mass on each side of the target
#' ffp_probability(
#'   fit,
#'   below_target = asset < 2.5,
#'   above_target = asset > 2.5
#' )
#'
#' # Assess the satisfaction of the median constraints
#' ffp_diagnostics(fit)
#'
#' # The reported median is an observed scenario value
#' ffp_median(fit, asset)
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

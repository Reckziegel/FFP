# Probability-weighted correlations ---------------------------------------


#' Compute probability-weighted correlations
#'
#' Calculate Pearson correlations between scenario variables and
#' derived quantities under the probability distributions available
#' in an `ffp` model.
#'
#' @inheritParams ffp_covariance
#'
#' @details
#' Let \eqn{X_t} and \eqn{Y_t} denote the realizations of two variables
#' of interest in scenario \eqn{t}, and let \eqn{p_t} denote the
#' probability assigned to that scenario.
#'
#' The probability-weighted Pearson correlation is:
#'
#' \deqn{
#'   \rho_{XY} =
#'   \frac{\sigma_{XY}}{\sigma_X \sigma_Y}
#' }
#'
#' where \eqn{\sigma_{XY}} is the probability-weighted covariance:
#'
#' \deqn{
#'   \sigma_{XY} =
#'   \sum_{t = 1}^{T}
#'   p_t (X_t - \mu_X)(Y_t - \mu_Y)
#' }
#'
#' The quantities \eqn{\sigma_X} and \eqn{\sigma_Y} are the
#' probability-weighted standard deviations of the corresponding
#' variables.
#'
#' Means, variances, and covariances are computed separately under
#' each available probability distribution.
#'
#' Under uniform probabilities, the resulting correlation agrees
#' with the Pearson correlation computed by [stats::cor()] whenever
#' both variables have positive variance.
#'
#' @section Interpreting correlation:
#'
#' Correlation is a dimensionless measure of linear association
#' bounded between -1 and 1.
#'
#' | Correlation | Interpretation |
#' |:------------|:---------------|
#' | `-1` | Perfect negative linear relationship |
#' | `0` | Absence of linear association |
#' | `1` | Perfect positive linear relationship |
#'
#' A correlation of zero does not imply statistical independence.
#' Variables may exhibit strong nonlinear dependence even when
#' their Pearson correlation is zero.
#'
#' Correlation is invariant to changes in location and positive
#' changes in scale. Reversing the sign of one exposure reverses
#' the sign of its correlation with other variables.
#'
#' For applications involving dependence beyond linear correlation,
#' see [view_joint_distribution()] and [view_copula()].
#'
#' @section Scenario expressions:
#'
#' Expressions are evaluated against the original scenario variables
#' and the environment in which they were supplied.
#'
#' This allows correlations to be calculated between individual assets,
#' portfolios, economic variables, and nonlinear payoffs.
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
#' @section Correlation pairs:
#'
#' At least two numeric variables are required.
#'
#' For \eqn{k} variables, the number of distinct correlation pairs is:
#'
#' \deqn{
#'   \frac{k(k - 1)}{2}
#' }
#'
#' The diagonal of the correlation matrix is excluded, and each
#' symmetric pair is reported only once.
#'
#' Pairs are constructed following the order of the supplied variables.
#'
#' For example, `ffp_correlation(x, stocks, bonds, oil)` returns
#' three rows:
#'
#' | Variable | Interpretation |
#' |:---------|:---------------|
#' | `cor(stocks, bonds)` | Equity-bond correlation |
#' | `cor(stocks, oil)` | Equity-oil correlation |
#' | `cor(bonds, oil)` | Bond-oil correlation |
#'
#' The number of reported correlations increases quadratically with
#' the number of variables.
#'
#' | Variables | Unique correlations |
#' |----------:|--------------------:|
#' | 2 | 1 |
#' | 3 | 3 |
#' | 5 | 10 |
#' | 10 | 45 |
#' | 20 | 190 |
#' | 50 | 1,225 |
#' | 100 | 4,950 |
#'
#' When working with many variables, consider selecting only the
#' exposures of interest.
#'
#' @section Undefined correlations:
#'
#' Correlation is undefined whenever either variable has zero
#' variance under the probability distribution being evaluated.
#'
#' This occurs when a variable is constant across all scenarios
#' with positive probability.
#'
#' A variable may therefore exhibit dispersion in the original
#' scenario data while having zero variance under a particular
#' probability distribution.
#'
#' Undefined correlations are returned as `NA_real_`.
#' Correlations between other variables remain available.
#'
#' A correlation of zero and an undefined correlation have different
#' interpretations. A zero correlation indicates an absence of linear
#' association between variables with positive dispersion.
#'
#' @section Portfolio diversification:
#'
#' Correlation is a key determinant of portfolio diversification.
#'
#' For a portfolio containing two assets with weights \eqn{w_X}
#' and \eqn{w_Y}, portfolio variance can be expressed as:
#'
#' \deqn{
#'   \sigma_P^2 =
#'   w_X^2 \sigma_X^2 +
#'   w_Y^2 \sigma_Y^2 +
#'   2 w_X w_Y \rho_{XY} \sigma_X \sigma_Y
#' }
#'
#' For two long positions, a lower correlation reduces portfolio
#' variance when individual volatilities and portfolio weights
#' remain unchanged.
#'
#' Investment views may simultaneously affect asset volatilities
#' and correlations.
#'
#' For example, assigning a higher probability to financial distress
#' may change the correlation between equities and government bonds,
#' even when no correlation view is explicitly imposed.
#'
#' Use [ffp_volatility()] to examine the combined effect of these
#' changes on portfolio risk.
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
#' @section Correlation views and realized correlation:
#'
#' A correlation view constructed with [view_correlation()] imposes
#' constraints on second raw moments, using the prior means and
#' standard deviations as references.
#'
#' For a target correlation \eqn{r} between two variables, the
#' corresponding equality constraint is:
#'
#' \deqn{
#'   \mathbb{E}_{\mathrm{full}}[XY] =
#'   \mu_{X,\mathrm{prior}}
#'   \mu_{Y,\mathrm{prior}} +
#'   r \sigma_{X,\mathrm{prior}}
#'   \sigma_{Y,\mathrm{prior}}
#' }
#'
#' The diagonal entries of the target correlation matrix also
#' impose constraints that preserve the individual second raw
#' moments of the original variables.
#'
#' The realized correlation under the full-confidence distribution
#' is computed using the resulting means and standard deviations:
#'
#' \deqn{
#'   \rho_{XY,\mathrm{full}} =
#'   \frac{
#'     \mathbb{E}_{\mathrm{full}}[XY] -
#'     \mu_{X,\mathrm{full}}
#'     \mu_{Y,\mathrm{full}}
#'   }{
#'     \sigma_{X,\mathrm{full}}
#'     \sigma_{Y,\mathrm{full}}
#'   }
#' }
#'
#' Consequently, the realized correlation may differ from the
#' specified target even when the corresponding constraints
#' are satisfied.
#'
#' Preserving the prior means through additional [view_mean()]
#' constraints also preserves the individual variances implied
#' by the diagonal constraints, provided that the resulting
#' constraints are jointly feasible.
#'
#' Use [ffp_diagnostics()] to assess numerical constraint satisfaction
#' and `ffp_correlation()` to inspect the correlation of the resulting
#' distribution.
#'
#' @section Partial confidence:
#'
#' Under [ffp_opinion_pooling()], posterior correlation is computed
#' directly from the confidence-weighted scenario probabilities.
#'
#' In general, posterior correlation differs from the weighted
#' average of the prior and full-confidence correlations.
#'
#' Changes in expected values, variances, and covariances all
#' contribute to the resulting correlation.
#'
#' Consequently, posterior correlation may lie outside the interval
#' defined by the prior and full-confidence correlations.
#'
#' See [ffp_variance()] and [ffp_covariance()] for the corresponding
#' moment decompositions.
#'
#' @return
#' A tibble with classes `ffp_correlation` and `ffp_statistic`,
#' containing one row per distinct variable pair and four columns:
#'
#' \describe{
#'   \item{variable}{The variable pair, formatted as `cor(x, y)`.}
#'   \item{prior}{Correlation under the prior probabilities.}
#'   \item{full_confidence}{Correlation under the full-confidence
#'   probabilities.}
#'   \item{posterior}{Correlation under the confidence-weighted
#'   posterior probabilities.}
#' }
#'
#' Unavailable distributions and undefined correlations are
#' represented by `NA_real_`.
#'
#' The result stores the statistic name in the `statistic` attribute,
#' the number of scenarios in `n_scenarios`, and the confidence level
#' in `confidence`, when applicable.
#'
#' Use [tibble::as_tibble()] to obtain a conventional tibble without
#' the statistical classes and associated metadata.
#'
#' @seealso
#' [ffp_mean()], [ffp_variance()], [ffp_volatility()],
#' [ffp_covariance()], [ffp_moments()], [view_correlation()],
#' [view_copula()], [ffp_diagnostics()].
#'
#' @export
#'
#' @examples
#' # Assign equal probabilities to the simulated monthly scenarios
#' model <- ffp_model(market_scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Inspect the prior correlation structure
#' ffp_correlation(model, stocks, bonds, oil)
#'
#' # An investor assigns a 30% probability to credit stress
#' fit <- model |>
#'   ffp_view(
#'     view_probability(credit_spread > 300, target = 0.30)
#'   ) |>
#'   ffp_fit()
#'
#' # Does a higher probability of credit stress change the
#' # diversification relationship between equities and bonds?
#' ffp_correlation(fit, stocks, bonds)
#'
#' # Incorporate 70% confidence in the investment view
#' pool <- ffp_opinion_pooling(fit, confidence = 0.70)
#'
#' # Compare correlations across all three distributions
#' ffp_correlation(pool, stocks, bonds, oil)
#'
#' # Examine the corresponding changes in portfolio volatility
#' ffp_volatility(
#'   pool,
#'   balanced = 0.60 * stocks + 0.40 * bonds,
#'   diversified = 0.50 * stocks + 0.40 * bonds + 0.10 * oil
#' )
#'
#' # How does an allocation to oil change the correlation
#' # between portfolio returns and oil returns?
#' ffp_correlation(
#'   pool,
#'   oil,
#'   balanced = 0.60 * stocks + 0.40 * bonds,
#'   diversified = 0.50 * stocks + 0.40 * bonds + 0.10 * oil
#' )
#'
#' # Examine the relationship between asset returns and inflation
#' ffp_correlation(pool, inflation, stocks, bonds, oil)
#'
#' # Compare linear and nonlinear equity exposures
#' ffp_correlation(
#'   pool,
#'   bonds,
#'   unhedged = stocks,
#'   protected = pmax(stocks, -0.05)
#' )
#'
#' # Positive rescaling preserves correlation
#' # Reversing an exposure reverses its correlation sign
#' ffp_correlation(
#'   pool,
#'   bonds,
#'   long = stocks,
#'   leveraged = 2 * stocks,
#'   short = -stocks
#' )
#'
#' # Reconstruct correlation from covariance and volatility
#' covariance <- ffp_covariance(pool, stocks, bonds)
#' volatility <- ffp_volatility(pool, stocks, bonds)
#'
#' equity_bond_covariance <- covariance$posterior[2]
#' equity_volatility <- volatility$posterior[1]
#' bond_volatility <- volatility$posterior[2]
#'
#' correlation <- equity_bond_covariance /
#'   (equity_volatility * bond_volatility)
#'
#' # Compare with the direct calculation
#' correlation
#' ffp_correlation(pool, stocks, bonds)
#'
#' # Zero correlation does not imply independence
#' scenarios <- data.frame(
#'   asset = c(-2, -1, 0, 1, 2),
#'   cash = rep(0.01, 5)
#' )
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # A deterministic nonlinear relationship with zero correlation
#' ffp_correlation(
#'   model,
#'   asset,
#'   squared = asset^2
#' )
#'
#' # A constant exposure has undefined correlation
#' # Other correlations remain available
#' ffp_correlation(
#'   model,
#'   asset,
#'   squared = asset^2,
#'   cash
#' )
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

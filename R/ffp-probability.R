# Event probabilities -----------------------------------------------------


#' Compute event probabilities
#'
#' Calculate the probability of one or more events under the probability
#' distributions available in an `ffp` model.
#'
#' @param x An `ffp_model` object with an assigned prior, an `ffp_fit`
#'   object, or an `ffp_opinion_pool` object.
#'
#' @param ... <[data-masking][rlang::args_data_masking]> Logical scenario
#'   variables, event expressions, or multivariate logical objects.
#'   Expressions may be named to identify the corresponding events.
#'   When omitted, all eligible logical scenario variables are evaluated.
#'
#' @details
#' Let \eqn{A} denote an event and let \eqn{A_t} indicate whether
#' the event occurs in scenario \eqn{t}.
#'
#' Under scenario probabilities \eqn{\mathbf{p}}, the probability
#' of the event is:
#'
#' \deqn{
#'   \mathbb{P}_{\mathbf{p}}(A) =
#'   \sum_{t = 1}^{T} p_t \mathbf{1}(A_t)
#' }
#'
#' where \eqn{T} is the number of scenarios, \eqn{p_t} is the
#' probability assigned to scenario \eqn{t}, and
#' \eqn{\mathbf{1}(A_t)} equals one when the event occurs and
#' zero otherwise.
#'
#' An event probability is therefore the total probability assigned
#' to the scenarios in which the event occurs.
#'
#' Under uniform probabilities, this expression reduces to the
#' proportion of scenarios satisfying the event.
#'
#' Probabilities are expressed as decimal values between zero and one.
#' For example, a probability of `0.30` corresponds to 30%.
#'
#' @section Defining events:
#'
#' Events are defined using ordinary logical operations in R.
#' Expressions are evaluated against the original scenario variables
#' and the environment in which they were supplied.
#'
#' Each event must contain exactly one logical value per scenario.
#' Missing values are not permitted.
#'
#' Multiple conditions can be combined using logical operators.
#'
#' | Expression | Interpretation |
#' |:-----------|:---------------|
#' | `stocks < 0` | Equities decline. |
#' | `credit_spread > 300` | Credit spreads exceed 300 basis points. |
#' | `stocks < 0 & bonds < 0` | Both equities and bonds decline. |
#' | `!(stocks < 0)` | Equities do not decline. |
#'
#' Use `&` for intersections, `|` for unions, and `!` for complements.
#'
#' External logical vectors and multivariate objects are matched to
#' the original scenarios by position. Their ordering must be consistent
#' with the scenario model.
#'
#' Named expressions retain their supplied names. For named
#' multivariate expressions, the supplied name is used as a prefix
#' for the original variable names.
#'
#' Events that never occur have probability zero. Events that occur
#' in every scenario have probability one.
#'
#' @section Scenario and event probabilities:
#'
#' [ffp_probabilities()] returns the probability assigned to each
#' individual scenario.
#'
#' `ffp_probability()` aggregates those probabilities over the
#' scenarios satisfying a specified event.
#'
#' For example, the probability of an equity loss is obtained by
#' summing the probabilities of all scenarios in which the equity
#' return is negative.
#'
#' Multiple events are evaluated independently. Their probabilities
#' need not sum to one because events may overlap or leave some
#' scenarios uncovered.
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
#' @section Investment views:
#'
#' When an event probability is specified through [view_probability()],
#' the corresponding full-confidence probability can be inspected
#' directly with `ffp_probability()`.
#'
#' Because Entropy Pooling reweights the original joint scenarios,
#' a view on one event may also affect the probabilities of other
#' events, even when no views are imposed on them.
#'
#' For example, assigning a higher probability to financial distress
#' may affect the probability of equity losses, simultaneous declines
#' in equities and bonds, or losses on a diversified portfolio.
#'
#' Numerical constraint satisfaction can be examined separately
#' using [ffp_diagnostics()].
#'
#' @section Partial confidence:
#'
#' Under [ffp_opinion_pooling()], the posterior probability of an
#' event is a weighted average of its prior and full-confidence
#' probabilities.
#'
#' For a confidence level \eqn{c \in [0, 1]}:
#'
#' \deqn{
#'   \mathbb{P}_{\mathrm{posterior}}(A) =
#'   (1 - c)\mathbb{P}_{\mathrm{prior}}(A) +
#'   c\mathbb{P}_{\mathrm{full}}(A)
#' }
#'
#' For example, if an event has a prior probability of 10% and a
#' full-confidence probability of 30%, a confidence level of 70%
#' produces a posterior probability of 24%.
#'
#' This relationship holds for every event, including events that
#' were not explicitly specified through investment views.
#'
#' @return
#' A tibble with classes `ffp_probability` and `ffp_statistic`,
#' containing one row per event and four columns:
#'
#' \describe{
#'   \item{variable}{The event name or expression label.}
#'   \item{prior}{Event probability under the prior probabilities.}
#'   \item{full_confidence}{Event probability under the full-confidence
#'   probabilities.}
#'   \item{posterior}{Event probability under the confidence-weighted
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
#' [ffp_probabilities()], [ffp_mean()], [ffp_quantile()],
#' [ffp_risk()], [view_probability()], [ffp_opinion_pooling()],
#' [ffp_diagnostics()].
#'
#' @export
#'
#' @examples
#' # Assign equal probabilities to the simulated monthly scenarios
#' model <- ffp_model(market_scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Probability of credit stress under the prior distribution
#' ffp_probability(
#'   model,
#'   credit_stress = credit_spread > 300
#' )
#'
#' # Under uniform probabilities, the result equals the
#' # proportion of scenarios satisfying the event
#' mean(market_scenarios$credit_spread > 300)
#'
#' # An investor assigns a 30% probability to credit stress
#' fit <- model |>
#'   ffp_view(
#'     view_probability(credit_spread > 300, target = 0.30)
#'   ) |>
#'   ffp_fit()
#'
#' # Inspect the probability implied by the investment view
#' ffp_probability(
#'   fit,
#'   credit_stress = credit_spread > 300
#' )
#'
#' # Incorporate 70% confidence in the investment view
#' pool <- ffp_opinion_pooling(fit, confidence = 0.70)
#'
#' # Compare event probabilities across all three distributions
#' ffp_probability(
#'   pool,
#'   credit_stress = credit_spread > 300,
#'   oil_shock = oil > 0.20,
#'   joint_shock = credit_spread > 300 & oil > 0.20
#' )
#'
#' # How does credit stress affect the probability of asset losses?
#' ffp_probability(
#'   pool,
#'   equity_loss = stocks < 0,
#'   bond_loss = bonds < 0,
#'   joint_loss = stocks < 0 & bonds < 0
#' )
#'
#' # Compare the probability of a monthly loss across portfolios
#' ffp_probability(
#'   pool,
#'   balanced = 0.60 * stocks + 0.40 * bonds < 0,
#'   diversified = 0.50 * stocks + 0.40 * bonds + 0.10 * oil < 0
#' )
#'
#' # Compare alternative monthly equity loss thresholds
#' ffp_probability(
#'   pool,
#'   loss_2pct = stocks < -0.02,
#'   loss_5pct = stocks < -0.05,
#'   loss_10pct = stocks < -0.10
#' )
#'
#' # Intersections, unions, and complementary events
#' ffp_probability(
#'   pool,
#'   both_assets_decline = stocks < 0 & bonds < 0,
#'   at_least_one_declines = stocks < 0 | bonds < 0,
#'   neither_asset_declines = !(stocks < 0 | bonds < 0)
#' )
#'
#' # Use a loss threshold defined outside the scenario model
#' loss_threshold <- -0.05
#'
#' ffp_probability(
#'   pool,
#'   equity_loss = stocks < .env$loss_threshold
#' )
#'
#' # Evaluate an external panel of logical events
#' events <- data.frame(
#'   credit_stress = market_scenarios$credit_spread > 300,
#'   equity_loss = market_scenarios$stocks < 0
#' )
#'
#' ffp_probability(pool, events)
ffp_probability <- function(x, ...) {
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
    type = "logical",
    call = call
  )

  compute_analysis_statistic(
    inputs = inputs,
    estimator = analysis_event_probability,
    statistic = "probability",
    call = call
  )
}


# Event probability estimator ---------------------------------------------

#' @noRd
analysis_event_probability <- function(x, p) {
  sum(p[x]) / sum(p)
}

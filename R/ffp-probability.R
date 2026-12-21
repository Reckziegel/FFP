# Event probabilities -----------------------------------------------------


#' Compute event probabilities
#'
#' Calculate the probability of one or more events under the
#' probability distributions available in an `ffp` model.
#'
#' @param x An `ffp_model` object with an assigned prior, an `ffp_fit`
#'   object, or an `ffp_opinion_pool` object.
#'
#' @param ... <[data-masking][rlang::args_data_masking]> Logical
#'   scenario variables, event expressions, or multivariate logical
#'   objects. Expressions may be named to identify the corresponding
#'   events. When omitted, all logical scenario variables are evaluated.
#'
#' @details
#' Let \eqn{A} denote an event, and let \eqn{A_j} indicate whether
#' the event occurs in scenario \eqn{j}.
#'
#' Under scenario probabilities \eqn{\mathbf{p}}, the probability
#' of the event is
#'
#' \deqn{
#'   P_{\mathbf{p}}(A)
#'   =
#'   \sum_{j=1}^{J}p_j\mathbb{1}(A_j),
#' }
#'
#' where \eqn{J} is the number of scenarios and
#' \eqn{\mathbb{1}(\cdot)} is the indicator function.
#'
#' Equivalently, the event probability is the total probability
#' assigned to the scenarios in which the event occurs.
#'
#' @section Defining events:
#'
#' Events are expressed using ordinary logical operations in R.
#' Each event must evaluate to a logical vector containing exactly
#' one value per scenario.
#'
#' The operators `&` and `|` can be used to express intersections
#' and unions of events, respectively.
#'
#' Missing logical values are not permitted. Every scenario must
#' unambiguously determine whether the event occurs.
#'
#' External event vectors and multivariate objects are matched to
#' the original scenarios by position.
#'
#' Events that never occur have probability zero. Events that
#' occur in every scenario have probability one.
#'
#' @section Scenario and event probabilities:
#'
#' [ffp_probabilities()] returns the probability assigned to each
#' individual scenario.
#'
#' `ffp_probability()` aggregates those probabilities over the
#' scenarios satisfying an event.
#'
#' @section Available distributions:
#'
#' Event probabilities are evaluated independently under the
#' available distributions.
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
#' Event probabilities specified through [view_probability()] can
#' be inspected directly after fitting the model.
#'
#' The same probability distribution can also be used to evaluate
#' events that were not explicitly constrained during optimization.
#'
#' @return
#' An `ffp_probability` object inheriting from `ffp_statistic` and
#' `tbl_df`, with one row per event and four columns:
#'
#' - `variable`: the event name or expression label.
#' - `prior`: the event probability under the prior distribution.
#' - `full_confidence`: the event probability under the
#'   full-confidence posterior distribution.
#' - `posterior`: the event probability under the
#'   confidence-weighted posterior distribution.
#'
#' @seealso
#' [ffp_probabilities()], [ffp_mean()], [ffp_risk()],
#' [ffp_diagnostics()], [view_probability()].
#'
#' @export
#'
#' @examples
#' scenarios <- data.frame(
#'   stocks = c(-0.12, -0.07, -0.03, 0.01, 0.04, 0.08),
#'   bonds = c(-0.04, 0.03, 0.02, 0.01, -0.01, -0.02),
#'   credit_spread = c(450, 350, 250, 200, 150, 100)
#' )
#'
#' model <- scenarios |>
#'   ffp_model() |>
#'   ffp_prior(prior_uniform())
#'
#' # Probability of credit stress under the prior
#' ffp_probability(
#'   model,
#'   credit_spread > 300
#' )
#'
#' # The investor assigns a 50% probability to credit stress
#' fit <- model |>
#'   ffp_view(
#'     view_probability(credit_spread > 300, target = 0.50)
#'   ) |>
#'   ffp_fit()
#'
#' # Verify the probability implied by the fitted distribution
#' ffp_probability(
#'   fit,
#'   credit_stress = credit_spread > 300
#' )
#'
#' # Incorporate partial confidence
#' pooled <- ffp_opinion_pooling(fit, confidence = 0.75)
#'
#' # Evaluate multiple events simultaneously
#' ffp_probability(
#'   pooled,
#'   credit_stress = credit_spread > 300,
#'   equity_loss = stocks < 0,
#'   bond_loss = bonds < 0,
#'   joint_loss = stocks < 0 & bonds < 0
#' )
#'
#' # Probability of a portfolio loss
#' ffp_probability(
#'   pooled,
#'   portfolio_loss = 0.60 * stocks + 0.40 * bonds < 0
#' )
#'
#' # Compare alternative loss thresholds
#' ffp_probability(
#'   pooled,
#'   loss_2pct = stocks < -0.02,
#'   loss_5pct = stocks < -0.05,
#'   loss_10pct = stocks < -0.10
#' )
#'
#' # Intersections and unions of events
#' ffp_probability(
#'   pooled,
#'   both_assets_decline = stocks < 0 & bonds < 0,
#'   either_asset_declines = stocks < 0 | bonds < 0
#' )
#'
#' # Evaluate an external panel of logical events
#' events <- data.frame(
#'   credit_stress = scenarios$credit_spread > 300,
#'   stock_loss = scenarios$stocks < 0
#' )
#'
#' ffp_probability(pooled, events)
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

# Scenario probabilities --------------------------------------------------

#' Extract scenario probabilities
#'
#' @description
#' Extracts the probabilities assigned to each scenario throughout
#' the Fully Flexible Probabilities workflow.
#'
#' @param fit An `ffp_model`, `ffp_fit`, or `ffp_opinion_pool` object.
#'
#' @details
#' Fully Flexible Probabilities preserve the original joint scenarios
#' while allowing their associated probabilities to change as new
#' information becomes available.
#'
#' Let \eqn{p_t} denote the prior probability of scenario
#' \eqn{t = 1, \ldots, T}, and let \eqn{\widetilde{p}_t} denote its
#' full-confidence posterior probability. The change in probability
#' associated with each scenario is:
#'
#' \deqn{
#'   \Delta p_t = \widetilde{p}_t - p_t
#' }
#'
#' Positive values identify scenarios that gain probability after
#' incorporating the views. Since both distributions have unit probability
#' mass:
#'
#' \deqn{
#'   \sum_{t = 1}^{T} \Delta p_t = 0
#' }
#'
#' When opinion pooling is applied with confidence
#' \eqn{c \in [0,1]}, the confidence-weighted posterior probability
#' is:
#'
#' \deqn{
#'   p_{c,t} = (1 - c)p_t + c\widetilde{p}_t
#' }
#'
#' Equivalently:
#'
#' \deqn{
#'   p_{c,t} - p_t
#'   =
#'   c\left(\widetilde{p}_t - p_t\right)
#' }
#'
#' The confidence level determines the fraction of each probability
#' change incorporated into the confidence-weighted posterior.
#'
#' @section Available distributions:
#' The same tabular structure is returned at every stage of the
#' modeling workflow.
#'
#' | Object | `prior` | `full_confidence` | `posterior` |
#' |:-------|:-------:|:-----------------:|:-----------:|
#' | `ffp_model` without a prior | `NA` | `NA` | `NA` |
#' | `ffp_model` with a prior | Available | `NA` | `NA` |
#' | `ffp_fit` | Available | Available | `NA` |
#' | `ffp_opinion_pool` | Available | Available | Available |
#'
#' The `full_confidence` column contains the posterior probabilities
#' obtained from [ffp_fit()]. The `posterior` column contains the
#' confidence-weighted probabilities obtained from
#' [ffp_opinion_pooling()].
#'
#' Distributions that have not yet been computed are represented by
#' `NA_real_`. Extracting probabilities from a model does not evaluate
#' pending views or trigger an optimization.
#'
#' Scenario positions and the original scenario index are preserved
#' throughout the workflow, allowing probabilities to be associated
#' with the original observations or external scenario-level data.
#'
#' The same tabular representation is available through
#' `tibble::as_tibble()`.
#'
#' @section Scenario and event probabilities:
#' `ffp_probabilities()` extracts the probability assigned to each
#' individual scenario.
#'
#' [ffp_probability()] computes the probability of one or more events
#' by aggregating the probabilities of the scenarios in which those
#' events occur.
#'
#' For an event \eqn{A} and a probability distribution \eqn{p},
#' the corresponding event probability is:
#'
#' \deqn{
#'   \mathbb{P}_p(A)
#'   =
#'   \sum_{t = 1}^{T}
#'   p_t \mathbf{1}_{\{X_t \in A\}}
#' }
#'
#' where \eqn{X_t} denotes the realization of the scenario variables
#' in scenario \eqn{t}, and \eqn{\mathbf{1}_{\{\cdot\}}} denotes the
#' indicator function.
#'
#' @return
#' A tibble with one row per scenario and five columns:
#'
#' - `scenario`: One-based position in the original scenario data.
#' - `index`: Original scenario index, when available, or `NA`
#'   otherwise.
#' - `prior`: Prior probability, \eqn{p_t}.
#' - `full_confidence`: Full-confidence posterior probability,
#'   \eqn{\widetilde{p}_t}.
#' - `posterior`: Confidence-weighted posterior probability,
#'   \eqn{p_{c,t}}.
#'
#' @seealso
#' [ffp_model()], [ffp_prior()], [ffp_fit()],
#' [ffp_opinion_pooling()], [ffp_probability()], and [ffp_ens()].
#'
#' @export
#'
#' @examples
#' # Example 1: Recession probabilities
#' # -----------------------------------------------------------------
#' # Consider ten hypothetical scenarios for annual GDP growth.
#'
#' scenarios <- data.frame(
#'   year = as.Date(paste0(2010:2019, "-12-31")),
#'   gdp_growth = c(
#'     0.030, 0.025, -0.015, 0.018, 0.022,
#'     0.035, 0.012, -0.025, 0.028, 0.020
#'   )
#' )
#'
#' # Under a uniform prior, two out of ten scenarios imply
#' # negative annual GDP growth.
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' ffp_probabilities(model)
#'
#' # An economist assigns a 50% probability to a recession,
#' # defined here as negative annual GDP growth.
#'
#' fit <- model |>
#'   ffp_view(
#'     view_probability(
#'       gdp_growth < 0,
#'       target = 0.50
#'     )
#'   ) |>
#'   ffp_fit()
#'
#' ffp_probabilities(fit)
#'
#' # Assign 50% confidence to the economist's assessment.
#' pool <- ffp_opinion_pooling(
#'   fit,
#'   confidence = 0.50
#' )
#'
#' probabilities <- ffp_probabilities(pool)
#' probabilities
#'
#' # Each recession scenario receives a prior probability of 10%,
#' # a full-confidence probability of 25%, and a confidence-weighted
#' # probability of 17.5%.
#' #
#' # The corresponding probabilities for each remaining scenario
#' # are 10%, 6.25%, and 8.125%, respectively.
#'
#' # Compare the aggregate recession probabilities.
#' ffp_probability(
#'   pool,
#'   recession = gdp_growth < 0
#' )
#'
#' # The probability of a recession increases from 20% to 50%
#' # under full confidence and to 35% under partial confidence.
#'
#' # Examine changes in individual scenario probabilities.
#' tibble::as_tibble(pool) |>
#'   dplyr::mutate(
#'     full_confidence_change = full_confidence - prior,
#'     posterior_change = posterior - prior
#'   )
#'
#' # With 50% confidence, each posterior probability change is half
#' # the corresponding full-confidence probability change.
#'
#'
#' # Example 2: Repricing merger arbitrage scenarios
#' # -----------------------------------------------------------------
#' # A merger arbitrage fund is evaluating an acquisition in which
#' # the target company's shares currently trade at USD 95.
#' #
#' # The investment team identifies four possible outcomes and
#' # estimates the terminal share price under each scenario.
#'
#' outcomes <- c(
#'   "Acquisition completed",
#'   "Competing offer",
#'   "Renegotiated agreement",
#'   "Acquisition blocked"
#' )
#'
#' scenarios <- data.frame(
#'   terminal_price = c(100, 110, 90, 65),
#'   blocked = c(0, 0, 0, 1)
#' )
#'
#' prior <- c(0.60, 0.10, 0.20, 0.10)
#'
#' # Following an unfavorable statement from the antitrust authority,
#' # the legal team revises the probability of the acquisition being
#' # blocked from 10% to 30%.
#'
#' fit <- ffp_model(scenarios) |>
#'   ffp_prior(prior_custom(prior)) |>
#'   ffp_view(
#'     view_probability(blocked == 1, target = 0.30)
#'   ) |>
#'   ffp_fit()
#'
#' # The investment team assigns 75% confidence to the revised
#' # assessment.
#'
#' pool <- ffp_opinion_pooling(
#'   fit,
#'   confidence = 0.75
#' )
#'
#' # Extract scenario probabilities and associate them with the
#' # corresponding transaction outcomes and terminal share prices.
#'
#' probabilities <- ffp_probabilities(pool) |>
#'   dplyr::mutate(
#'     outcome = outcomes,
#'     terminal_price = scenarios$terminal_price,
#'     probability_change = posterior - prior
#'   )
#'
#' probabilities |>
#'   dplyr::select(
#'     outcome,
#'     terminal_price,
#'     prior,
#'     full_confidence,
#'     posterior,
#'     probability_change
#'   )
#'
#' # The confidence-weighted probability of the acquisition being
#' # blocked increases from 10% to 25%.
#' #
#' # The probability of completing the acquisition under the
#' # original terms declines from 60% to 50%.
#'
#' # Use the extracted probabilities in a scenario-based valuation.
#'
#' ffp_mean(pool)
#'
#' # The expected terminal share price declines from USD 95.50
#' # to approximately USD 88.72 under full confidence and
#' # USD 90.42 under partial confidence.
#'
#' # Evaluate the expected investment return at the current
#' # market price.
#'
#' market_price <- 95
#'
#' ffp_mean(
#'   pool,
#'   investment_return = terminal_price / market_price - 1
#' )
#'
#' # The expected investment return declines from approximately
#' # 0.53% to -6.61% under full confidence and -4.82% under
#' # partial confidence.
#' #
#' # The revised assessment of regulatory risk changes the expected
#' # profitability of the transaction without changing any of the
#' # scenario-specific terminal share prices.
#' #
#' # This hypothetical example ignores the time value of money,
#' # dividends, and transaction costs.
ffp_probabilities <- function(fit) {
  UseMethod("ffp_probabilities")
}


#' @export
#' @noRd
ffp_probabilities.default <- function(fit) {
  ffp_abort(
    c(
      "{.fn ffp_probabilities} does not support objects of class {.cls {class(fit)}}.",
      "i" = paste0(
        "Supported classes are {.cls ffp_model}, ",
        "{.cls ffp_fit}, and {.cls ffp_opinion_pool}."
      )
    ),
    class = "ffp_error_invalid_fit",
    .envir = environment()
  )
}


#' @rdname ffp_probabilities
#' @export
ffp_probabilities.ffp_model <- function(fit) {
  validate_ffp_model(fit)

  ffp_probability_table(
    model = fit
  )
}


#' @rdname ffp_probabilities
#' @export
ffp_probabilities.ffp_fit <- function(fit) {
  validate_ffp_fit(fit)

  ffp_probability_table(
    model = fit$model,
    full_confidence = fit$posterior
  )
}


#' @rdname ffp_probabilities
#' @export
ffp_probabilities.ffp_opinion_pool <- function(fit) {
  validate_ffp_opinion_pool(fit)

  ffp_probability_table(
    model = fit$fit$model,
    full_confidence = fit$full_confidence_posterior,
    posterior = fit$posterior
  )
}


# Tabular representation --------------------------------------------------

#' @importFrom tibble as_tibble
#' @export
as_tibble.ffp_model <- function(x, ...) {
  ffp_probabilities(x)
}


#' @importFrom tibble as_tibble
#' @export
as_tibble.ffp_fit <- function(x, ...) {
  ffp_probabilities(x)
}


#' @importFrom tibble as_tibble
#' @export
as_tibble.ffp_opinion_pool <- function(x, ...) {
  ffp_probabilities(x)
}


# Internal helpers --------------------------------------------------------

ffp_probability_table <- function(model, full_confidence = NULL, posterior = NULL) {
  n_scenarios <- scenario_count(model$scenarios)

  index <- model$metadata$index

  if (is.null(index)) {
    index <- rep(NA_real_, n_scenarios)
  }

  tibble::tibble(
    scenario = seq_len(n_scenarios),
    index = index,
    prior = ffp_probability_column(model$prior, n_scenarios),
    full_confidence = ffp_probability_column(full_confidence, n_scenarios),
    posterior = ffp_probability_column(posterior, n_scenarios)
  )
}


ffp_probability_column <- function(p, n_scenarios) {
  if (is.null(p)) {
    return(rep(NA_real_, n_scenarios))
  }

  as.double(p)
}

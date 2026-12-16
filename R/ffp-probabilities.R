# FFP probabilities -------------------------------------------------------

#' Extract scenario probabilities
#'
#' Compare the probabilities assigned to each scenario before and after
#' incorporating views.
#'
#' @param fit An [ffp_fit()] or [ffp_opinion_pooling()] result.
#'
#' @details
#' Let \eqn{p_j} denote the prior probability of scenario \eqn{j} and
#' \eqn{\widetilde p_j} its full-confidence posterior probability.
#'
#' The change in probability assigned to each scenario is:
#'
#' \deqn{
#'   \Delta p_j = \widetilde p_j - p_j
#' }
#'
#' Positive values identify scenarios that gain probability after
#' incorporating the views. Negative values identify scenarios that
#' lose probability.
#'
#' Since both distributions have unit probability mass:
#'
#' \deqn{
#'   \sum_{j=1}^{J} \Delta p_j = 0
#' }
#'
#' When opinion pooling is applied with confidence \eqn{c}, the
#' confidence-weighted posterior probability is:
#'
#' \deqn{
#'   p_{c,j} = (1-c)p_j + c\widetilde p_j
#' }
#'
#' The `difference` column always measures the full-confidence probability
#' update. The confidence-weighted change can be obtained by subtracting
#' `prior` from `posterior`.
#'
#' @return
#' A tibble with one row per scenario and the following columns:
#'
#' - `scenario`: scenario position in the original data.
#' - `index`: original scenario index, when available, or `NA` otherwise.
#' - `prior`: prior probability, \eqn{p_j}.
#' - `full_confidence`: full-confidence posterior probability,
#'   \eqn{\widetilde p_j}.
#' - `difference`: change in probability, \eqn{\widetilde p_j - p_j}.
#'
#' For an `ffp_opinion_pool` object, an additional column is returned:
#'
#' - `posterior`: confidence-weighted posterior probability,
#'   \eqn{p_{c,j}}.
#'
#' @examples
#' # Ten historical scenarios for annual GDP growth
#' scenarios <- data.frame(
#'   year = as.Date(paste0(2010:2019, "-12-31")),
#'   gdp_growth = c(
#'     0.030, 0.025, -0.015, 0.018, 0.022,
#'     0.035, 0.012, -0.025, 0.028, 0.020
#'   )
#' )
#'
#' # Under a uniform prior, two out of ten scenarios imply a recession
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Increase the probability of a recession from 20% to 50%
#' fit <- model |>
#'   ffp_view(
#'     view_probability(gdp_growth < 0, target = 0.50)
#'   ) |>
#'   ffp_fit()
#'
#' # Inspect how probability is redistributed across scenarios
#' ffp_probabilities(fit)
#'
#' # Assign 50% confidence to the recession view
#' pooled <- ffp_opinion_pooling(fit, confidence = 0.50)
#'
#' probabilities <- ffp_probabilities(pooled)
#' probabilities
#'
#' # Compare recession probabilities across the three distributions
#' recession <- scenarios$gdp_growth < 0
#'
#' c(
#'   prior = sum(probabilities$prior[recession]),
#'   full_confidence = sum(probabilities$full_confidence[recession]),
#'   posterior = sum(probabilities$posterior[recession])
#' )
#'
#' @seealso
#' [ffp_fit()], [ffp_opinion_pooling()], [ffp_stats()], [ens()]
#'
#' @export
ffp_probabilities <- function(fit) {
  UseMethod("ffp_probabilities")
}


#' @export
#' @noRd
ffp_probabilities.ffp_fit <- function(fit) {
  validate_ffp_fit(fit)

  index <- ffp_probability_index(fit)

  tibble::tibble(
    scenario = seq_len(fit$n_scenarios),
    index = index,
    prior = fit$prior,
    full_confidence = fit$posterior,
    difference = fit$posterior - fit$prior
  )
}


#' @export
#' @noRd
ffp_probabilities.ffp_opinion_pool <- function(fit) {
  validate_ffp_opinion_pool(fit)

  index <- ffp_probability_index(fit$fit)

  tibble::tibble(
    scenario = seq_len(fit$n_scenarios),
    index = index,
    prior = fit$prior,
    full_confidence = fit$full_confidence_posterior,
    difference = fit$full_confidence_posterior - fit$prior,
    posterior = fit$posterior
  )
}


#' @export
#' @noRd
ffp_probabilities.default <- function(fit) {
  validate_ffp_fit(fit)
}


# Internal helpers --------------------------------------------------------

ffp_probability_index <- function(fit) {
  index <- fit$model$metadata$index

  if (is.null(index)) {
    return(rep(NA_real_, fit$n_scenarios))
  }

  index
}

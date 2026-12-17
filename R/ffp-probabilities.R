# Scenario probabilities --------------------------------------------------

#' Extract scenario probabilities
#'
#' Inspect the probabilities assigned to each scenario throughout
#' the Fully Flexible Probabilities workflow.
#'
#' @param fit An `ffp_model`, `ffp_fit`, or `ffp_opinion_pool` object.
#'
#' @details
#' Fully Flexible Probabilities preserve the original joint scenarios
#' while allowing their associated probabilities to change as new
#' information becomes available.
#'
#' Let \eqn{p_j} denote the prior probability of scenario \eqn{j} and
#' \eqn{\widetilde p_j} its full-confidence posterior probability.
#'
#' The change in probability associated with each scenario is:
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
#' @section Available distributions:
#'
#' The same tabular structure is returned at every stage of the
#' modeling workflow.
#'
#' - An `ffp_model` provides the prior probabilities, when specified.
#' - An `ffp_fit` additionally provides the full-confidence posterior.
#' - An `ffp_opinion_pool` provides all three distributions.
#'
#' Distributions that have not yet been computed are represented
#' by `NA_real_`.
#'
#' Scenario positions and the original scenario index are preserved
#' throughout the workflow.
#'
#' The same representation is available through `tibble::as_tibble()`.
#'
#' @return
#' A tibble with one row per scenario and five columns:
#'
#' - `scenario`: one-based position in the original scenario data.
#' - `index`: original scenario index, when available, or `NA` otherwise.
#' - `prior`: prior probability, \eqn{p_j}.
#' - `full_confidence`: full-confidence posterior probability,
#'   \eqn{\widetilde p_j}.
#' - `posterior`: confidence-weighted posterior probability,
#'   \eqn{p_{c,j}}.
#'
#' @seealso
#' [ffp_model()], [ffp_prior()], [ffp_fit()],
#' [ffp_opinion_pooling()], [ffp_ens()]
#'
#' @export
#'
#' @examples
#' # Ten hypothetical scenarios for annual GDP growth
#' scenarios <- data.frame(
#'   year = as.Date(paste0(2010:2019, "-12-31")),
#'   gdp_growth = c(
#'     0.030, 0.025, -0.015, 0.018, 0.022,
#'     0.035, 0.012, -0.025, 0.028, 0.020
#'   )
#' )
#'
#' # 1. Prior probabilities ---------------------------------------------
#'
#' # Under a uniform prior, two out of ten scenarios imply a recession
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' ffp_probabilities(model)
#'
#' # 2. Full-confidence posterior ---------------------------------------
#'
#' # Suppose an economist assigns a 50% probability to a recession
#' fit <- model |>
#'   ffp_view(
#'     view_probability(gdp_growth < 0, target = 0.50)
#'   ) |>
#'   ffp_fit()
#'
#' ffp_probabilities(fit)
#'
#' # 3. Confidence-weighted posterior -----------------------------------
#'
#' # Assign 50% confidence to the economist's assessment
#' pooled <- ffp_opinion_pooling(fit, confidence = 0.50)
#'
#' probabilities <- ffp_probabilities(pooled)
#'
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
#' # 4. Examine changes in individual scenario probabilities ------------
#'
#' tibble::as_tibble(pooled) |>
#'   dplyr::mutate(
#'     full_confidence_change = full_confidence - prior,
#'     posterior_change = posterior - prior
#'   )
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

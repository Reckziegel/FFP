#' Effective number of scenarios
#'
#' @description
#' Measures how evenly probability is distributed across scenarios before
#' and after incorporating views.
#'
#' @param x An `ffp_model` with an assigned prior, an `ffp_fit` returned by
#'   [ffp_fit()], or an `ffp_opinion_pool` returned by [ffp_opinion_pooling()].
#' @param ... Reserved for future extensions. Must be empty.
#'
#' @details
#' The effective number of scenarios (ENS) is the number of equally probable
#' scenarios that would have the same Shannon entropy as the distribution
#' being evaluated.
#'
#' For a probability vector \eqn{p} over \eqn{T} scenarios, the ENS is:
#'
#' \deqn{
#'   \mathrm{ENS}(p) =
#'   \exp\left(-\sum_{t=1}^{T} p_t \log p_t\right)
#' }
#'
#' Scenarios with zero probability contribute nothing to entropy, following
#' the convention \eqn{0 \log 0 = 0}. The bounds are:
#'
#' \deqn{
#'   1 \leq \mathrm{ENS}(p) \leq T
#' }
#'
#' The ENS is one when a single scenario receives all the probability mass.
#' If exactly \eqn{K} scenarios have positive and equal probabilities, the
#' ENS is \eqn{K}. A uniform distribution over all scenarios attains the
#' upper bound.
#'
#' @section Interpreting the results:
#'
#' A lower ENS indicates greater concentration of probability mass.
#' For example, an ENS of 250 across 5,000 scenarios implies the same
#' entropy as 250 equally probable scenarios, even if all 5,000 scenarios
#' have positive probabilities.
#'
#' The ENS measures probability concentration. It does not measure forecast
#' accuracy, model quality, or the number of independent observations.
#'
#' For any distribution \eqn{q}, the effective share of all \eqn{T} scenarios,
#' including those with zero probability, is:
#'
#' \deqn{
#'   \frac{\mathrm{ENS}(q)}{T}
#' }
#'
#' The relative change in ENS from the prior distribution \eqn{p} is:
#'
#' \deqn{
#'   \frac{\mathrm{ENS}(q)}{\mathrm{ENS}(p)} - 1
#' }
#'
#' @section Confidence and probability concentration:
#'
#' A view can increase the ENS when it redistributes probability more
#' evenly across scenarios. Under opinion pooling, the ENS is computed
#' from the confidence-weighted probabilities. It can reach its maximum
#' at an intermediate confidence level and exceed the ENS of both the
#' prior and the full-confidence posterior.
#'
#' @return
#' A tibble of class `ffp_ens` with three rows and four columns:
#'
#' - `distribution`: `"prior"`, `"full_confidence"`, or `"posterior"`.
#' - `ens`: Effective number of scenarios.
#' - `scenario_share`: ENS divided by the total number of scenarios.
#' - `ens_change`: Relative change in ENS from the prior, expressed as a
#'   proportion. A value of 0.20 represents a 20% increase.
#'
#' A model with a prior provides the first row of statistics. Fitting the
#' model adds the full-confidence results. Opinion pooling also provides
#' the confidence-weighted posterior. Unavailable statistics are `NA_real_`.
#'
#' @seealso
#' [ens()] returns a single ENS value for an `ffp` probability vector.
#' [ffp_probabilities()] reports individual scenario probabilities.
#' [ffp_diagnostics()] checks whether the fitted constraints are satisfied.
#'
#' @export
#'
#' @examples
#' # An analyst assigns a 70% probability to unchanged oil prices.
#' scenarios <- data.frame(oil = c(-0.25, 0.00, 0.15, 0.40))
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_custom(c(0.10, 0.70, 0.10, 0.10)))
#'
#' # The prior has about 2.56 effective scenarios out of four.
#' ffp_ens(model)
#'
#' # A portfolio manager assigns only 10% to unchanged prices.
#' fit <- model |>
#'   ffp_view(view_probability(oil == 0, target = 0.10)) |>
#'   ffp_fit()
#'
#' # At full confidence, each of the other outcomes receives 30%.
#' ffp_probabilities(fit)
#' ffp_ens(fit)
#'
#' # At 50% confidence, the probabilities are 20%, 40%, 20%, and 20%.
#' pooled <- ffp_opinion_pooling(fit, confidence = 0.50)
#'
#' ffp_probabilities(pooled)
#' ffp_ens(pooled)
#'
#' # The posterior ENS is about 3.79, compared with 3.72 at full
#' # confidence. This represents an increase of about 48% from the prior.
#'
#' # At 75% confidence, all four outcomes are equally probable.
#' ffp_opinion_pooling(fit, confidence = 0.75) |>
#'   ffp_ens()
#'
#' # Compare the posterior ENS with the two fixed reference values.
#' library(ggplot2)
#'
#' confidence_path <- seq(0, 1, by = 0.05) |>
#'   purrr::map(function(weight) {
#'     ffp_opinion_pooling(fit, confidence = weight) |>
#'       ffp_ens() |>
#'       dplyr::mutate(confidence = weight)
#'   }) |>
#'   purrr::list_rbind()
#'
#' peak <- confidence_path |>
#'   dplyr::filter(distribution == "posterior") |>
#'   dplyr::slice_max(ens, n = 1)
#'
#' series <- c(prior = "Prior", full_confidence = "Full confidence", posterior = "Posterior")
#'
#' ggplot(confidence_path, aes(confidence, ens, colour = distribution)) +
#'   geom_line(aes(linetype = distribution), linewidth = 1) +
#'   geom_point(data = peak, size = 3, show.legend = FALSE) +
#'   scale_colour_ffp(breaks = names(series), labels = series) +
#'   scale_linetype_manual(
#'     values = c(prior = "dotted", full_confidence = "dashed", posterior = "solid"),
#'     breaks = names(series),
#'     labels = series
#'   ) +
#'   scale_x_continuous(breaks = seq(0, 1, 0.25), labels = scales::label_percent()) +
#'   scale_y_continuous(breaks = seq(2.5, 4, 0.25)) +
#'   labs(
#'     title = "Confidence and oil price scenarios",
#'     subtitle = "At 75% confidence, all four outcomes are equally probable",
#'     x = "Confidence in the view",
#'     y = "Effective number of scenarios",
#'     colour = NULL,
#'     linetype = NULL
#'   ) +
#'   theme_ffp()
ffp_ens <- function(x, ...) {
  UseMethod("ffp_ens")
}


# Methods -----------------------------------------------------------------

#' @export
#' @noRd
ffp_ens.default <- function(x, ...) {
  ffp_abort(
    c(
      "{.fn ffp_ens} does not support objects of class {.cls {class(x)}}.",
      "i" = paste0(
        "Supported classes are {.cls ffp_model}, ",
        "{.cls ffp_fit}, and {.cls ffp_opinion_pool}."
      ),
      "i" = "Use {.fn ens} for an {.cls ffp} probability vector."
    ),
    class = "ffp_error_invalid_ens",
    .envir = environment()
  )
}


#' @rdname ffp_ens
#' @export
ffp_ens.ffp_model <- function(x, ...) {
  rlang::check_dots_empty()

  ffp_ens_table(
    ffp_probabilities(x)
  )
}


#' @rdname ffp_ens
#' @export
ffp_ens.ffp_fit <- function(x, ...) {
  rlang::check_dots_empty()

  ffp_ens_table(
    ffp_probabilities(x)
  )
}


#' @rdname ffp_ens
#' @export
ffp_ens.ffp_opinion_pool <- function(x, ...) {
  rlang::check_dots_empty()

  ffp_ens_table(
    ffp_probabilities(x)
  )
}


# Effective number of scenarios -------------------------------------------

ffp_ens_table <- function(probabilities) {
  distributions <- c(
    "prior",
    "full_confidence",
    "posterior"
  )

  n_scenarios <- nrow(probabilities)

  if (all(is.na(probabilities$prior))) {
    ffp_abort(
      c(
        "The model does not contain a prior distribution.",
        "i" = "Assign a prior with {.fn ffp_prior} before computing the ENS."
      ),
      class = "ffp_error_missing_prior"
    )
  }

  values <- vapply(
    probabilities[distributions],
    function(p) {
      if (all(is.na(p))) {
        return(NA_real_)
      }

      ens(as_ffp(p))
    },
    FUN.VALUE = numeric(1L),
    USE.NAMES = FALSE
  )

  tibble::new_tibble(
    list(
      distribution = distributions,
      ens = values,
      scenario_share = values / n_scenarios,
      ens_change = values / values[[1L]] - 1
    ),
    nrow = length(distributions),
    n_scenarios = n_scenarios,
    class = "ffp_ens"
  )
}


# Printing ----------------------------------------------------------------

#' @export
print.ffp_ens <- function(x, ...) {
  print(tibble::as_tibble(x), ...)

  invisible(x)
}


# Tibble integration ------------------------------------------------------

#' @importFrom tibble as_tibble
#' @export
as_tibble.ffp_ens <- function(x, ...) {
  tibble::new_tibble(
    lapply(x, identity),
    nrow = nrow(x)
  )
}


#' @export
`[.ffp_ens` <- function(x, ...) {
  x <- tibble::as_tibble(x)

  NextMethod("[")
}


#' @export
`names<-.ffp_ens` <- function(x, value) {
  x <- tibble::as_tibble(x)

  names(x) <- value

  x
}


#' @importFrom dplyr dplyr_reconstruct
#' @export
dplyr_reconstruct.ffp_ens <- function(data, template) {
  tibble::new_tibble(
    lapply(data, identity),
    nrow = nrow(data)
  )
}

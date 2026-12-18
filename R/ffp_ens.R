#' Effective Number of Scenarios
#'
#' Measure how evenly probability is distributed across scenarios
#' and how this changes when views are incorporated.
#'
#' @param x An [ffp_model()] object with an assigned prior, an
#'   [ffp_fit()] object, or an [ffp_opinion_pooling()] object.
#' @param ... Additional arguments. Currently unused.
#'
#' @details
#' The effective number of scenarios (ENS) is the number of equally
#' probable scenarios that would produce the same Shannon entropy
#' as the observed probability distribution.
#'
#' For a probability distribution \eqn{p} over \eqn{J} scenarios,
#' the effective number of scenarios is:
#'
#' \deqn{
#' \mathrm{ENS}(p) =
#' \exp\left(
#' -\sum_{j=1}^{J} p_j \log p_j
#' \right)
#' }
#'
#' Scenarios with zero probability make no contribution to entropy,
#' following the convention \eqn{0 \log 0 = 0}.
#'
#' The effective number of scenarios satisfies:
#'
#' \deqn{
#' 1 \leq \mathrm{ENS}(p) \leq J
#' }
#'
#' The lower bound is attained when all probability is concentrated
#' on a single scenario. The upper bound is attained when all scenarios
#' are equally probable.
#'
#' The effective share of available scenarios is:
#'
#' \deqn{
#' \frac{\mathrm{ENS}(p)}{J}
#' }
#'
#' For any distribution \eqn{q}, the relative change in ENS with
#' respect to the prior distribution \eqn{p} is:
#'
#' \deqn{
#' \frac{\mathrm{ENS}(q)}{\mathrm{ENS}(p)} - 1
#' }
#'
#' Incorporating views can increase the effective number of scenarios
#' when the resulting probabilities are more evenly distributed
#' than the prior probabilities.
#'
#' @return A tibble of class `ffp_ens` with one row per probability
#'   distribution and the following columns:
#'
#'   - `distribution`: the prior, full-confidence posterior, or
#'     confidence-weighted posterior distribution.
#'   - `ens`: the effective number of scenarios.
#'   - `scenario_share`: the effective number of scenarios divided
#'     by the total number of scenarios.
#'   - `ens_change`: the relative change in the effective number
#'     of scenarios compared with the prior.
#'
#'   Statistics for distributions that are not yet available are
#'   returned as `NA_real_`.
#'
#' @seealso
#' [ens()] for a single flexible probability vector.
#'
#' [ffp_probabilities()] for scenario probabilities.
#'
#' [ffp_diagnostics()] for entropy pooling diagnostics.
#'
#' @export
#'
#' @examples
#' # An analyst considers four possible outcomes for oil prices
#' scenarios <- data.frame(
#'   oil = c(-0.25, 0.00, 0.15, 0.40)
#' )
#'
#' # Under a uniform prior, all four scenarios are equally likely
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' ffp_ens(model)
#'
#' # The analyst assigns a 70% probability to stable oil prices
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(
#'     prior_custom(c(0.10, 0.70, 0.10, 0.10))
#'   )
#'
#' ffp_ens(model)
#'
#' # A portfolio manager believes that the probability of stable
#' # oil prices should be reduced to 25%
#' fit <- model |>
#'   ffp_view(
#'     view_probability(oil == 0, target = 0.25)
#'   ) |>
#'   ffp_fit()
#'
#' # The view distributes probability more evenly across scenarios
#' ffp_probabilities(fit)
#' ffp_ens(fit)
#'
#' # Assign 50% confidence to the manager's assessment
#' pooled <- ffp_opinion_pooling(fit, confidence = 0.50)
#'
#' ffp_probabilities(pooled)
#' ffp_ens(pooled)
#'
#' # Examine the effective share of scenarios across distributions
#' ffp_ens(pooled) |>
#'   dplyr::select(distribution, scenario_share, ens_change)
#'
#' # Explore how confidence affects the effective number of scenarios
#' library(ggplot2)
#'
#' confidence_path <- purrr::map_dfr(seq(0, 1, by = 0.10), function(confidence) {
#'   ffp_opinion_pooling(fit, confidence = confidence) |>
#'     ffp_ens() |>
#'     dplyr::filter(distribution == "posterior") |>
#'     dplyr::mutate(confidence = confidence, .before = 1)
#' })
#'
#' ggplot(confidence_path, aes(x = confidence, y = ens)) +
#'   geom_hline(yintercept = 4, linetype = "dashed", color = "grey60") +
#'   geom_line(linewidth = 1.1, color = "#2563EB") +
#'   geom_point(
#'     data = dplyr::filter(confidence_path, confidence %in% c(0, 0.5, 1)),
#'     size = 3, color = "#1E3A8A"
#'   ) +
#'   scale_x_continuous(labels = scales::label_percent()) +
#'   scale_y_continuous(breaks = seq(2.5, 4, by = 0.25)) +
#'   labs(
#'     title = "Confidence and scenario diversity",
#'     subtitle = "Reducing the probability of stable oil prices",
#'     x = "Confidence in the view",
#'     y = "Effective number of scenarios"
#'   ) +
#'   theme_minimal(base_size = 12) +
#'   theme(panel.grid.minor = element_blank())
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

#' Compare Scenario Probabilities Across Distributions
#'
#' Stack probability vectors in a long-format tibble to compare the
#' weights assigned to the same scenarios under different assumptions.
#'
#' @param ... One or more `ffp` objects of equal length. Supply scenarios
#'   in the same order in every object. Names identify distributions and
#'   must be unique. Unnamed inputs are labeled by position, such as
#'   `distribution_1` and `distribution_2`.
#'
#' @details
#' Scenarios are matched by position. The function checks vector lengths
#' but cannot verify that the underlying observations are aligned.
#' Each distribution keeps its original weights, including zeros.
#'
#' @section Lifecycle:
#'
#' `r lifecycle::badge("superseded")`
#'
#' This function is retained for backward compatibility.
#' For new applications, use [ffp_model()] together with [ffp_prior()]
#' to associate probabilities with scenario data.
#'
#' @return A tibble with one row per scenario and distribution:
#'
#' - `scenario`: one-based position in the original scenario data.
#' - `distribution`: supplied name or generated label.
#' - `probability`: probability assigned to the scenario.
#'
#' @seealso [as_ffp()], [exp_decay()], [crisp()], [ffp_probabilities()]
#'
#' @export
#'
#' @examples
# # Legacy API
#' base_case <- as_ffp(c(0.20, 0.60, 0.20))
#' stress <- as_ffp(c(0.50, 0.40, 0.10))
#'
#' bind_probs(
#'    base_case = base_case,
#'    stress = stress
#' )
#'
#' # Modern API
#' scenarios <- data.frame(
#'    equity = c(-0.05, 0.00, 0.04)
#' )
#'
#' model <- ffp_model(scenarios)
#'
#' base_model <- model |>
#'   ffp_prior(prior_custom(c(0.20, 0.60, 0.20)))
#'
#' stress_model <- model |>
#'   ffp_prior(prior_custom(c(0.50, 0.40, 0.10)))
#'
#' dplyr::bind_rows(
#'   base_case = ffp_probabilities(base_model),
#'   stress = ffp_probabilities(stress_model),
#'   .id = "distribution"
#'   ) |>
#'   dplyr::select(scenario, distribution, probability = prior)
bind_probs <- function(...) {
    dots <- rlang::list2(...)

    if (length(dots) == 0L) {
        cli::cli_abort("{.fn bind_probs} requires at least one {.cls ffp} object.")
    }

    valid <- vapply(dots, is_ffp, logical(1))

    if (!all(valid)) {
        invalid <- which(!valid)

        cli::cli_abort(
            c(
                "All inputs to {.fn bind_probs} must be {.cls ffp} objects.",
                "x" = "Invalid input position(s): {.val {invalid}}.",
                "i" = paste0(
                    "Use {.fn ffp_probabilities} to inspect probabilities ",
                    "from fitted FFP objects."
                )
            )
        )
    }

    sizes <- vapply(dots, vctrs::vec_size, integer(1))

    if (length(unique(sizes)) != 1L) {
        cli::cli_abort(
            c(
                "Probability distributions must have the same number of scenarios.",
                "x" = "Received sizes: {.val {sizes}}."
            )
        )
    }

    labels  <- rlang::names2(dots)
    unnamed <- !nzchar(labels)
    labels[unnamed] <- paste0("distribution_", which(unnamed))

    if (anyDuplicated(labels)) {
        cli::cli_abort("Probability distribution names must be unique.")
    }

    tables <- Map(
        function(probability, label) {
            tibble::tibble(
                scenario     = seq_len(vctrs::vec_size(probability)),
                distribution = label,
                probability  = vctrs::vec_data(probability)
            )
        },
        dots,
        labels
    )

    dplyr::bind_rows(tables)
}



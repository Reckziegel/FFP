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
#' # Compare two assessments of the same three scenarios
#' base_case <- as_ffp(c(0.20, 0.60, 0.20))
#' stress <- as_ffp(c(0.50, 0.40, 0.10))
#'
#' bind_probs(base_case = base_case, stress = stress)
#'
#' # A Brazilian importer pays for oil in US dollars.
#' # How likely is a cost increase of more than 10% in local currency?
#' # Hypothetical monthly changes, ordered from oldest to newest
#' oil_usd <- c(-0.06, 0.04, -0.03, 0.08, -0.02, 0.12)
#' usd_brl <- c(0.02, -0.01, 0.05, 0.04, 0.01, -0.01)
#' cost_brl <- (1 + oil_usd) * (1 + usd_brl) - 1
#'
#' weights <- bind_probs(
#'   uniform = as_ffp(rep(1 / 6, 6)),
#'   recent = exp_decay(cost_brl, lambda = log(2) / 2),
#'   oil_up = crisp(cost_brl, oil_usd > 0)
#' )
#'
#' # Compare equal weights, a two-month half-life, and rising oil prices
#' weights |>
#'   dplyr::group_by(distribution) |>
#'   dplyr::summarise(
#'     prob_cost_spike = sum(probability[cost_brl[scenario] > 0.10])
#'   )
#'
#' # Under uniform weights, two of six scenarios exceed the threshold.
#' # Conditional on rising oil prices, 2/3 do.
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



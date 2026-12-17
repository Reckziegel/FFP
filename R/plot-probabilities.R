#' Plot Scenario Probabilities
#'
#' Visualize how views change the probability assigned to each scenario.
#'
#' @param object An [ffp_model()] object with an assigned prior,
#'   an [ffp_fit()] object, or an [ffp_opinion_pooling()] object.
#' @param distributions An optional character vector selecting the
#'   distributions to display. Available values are `"prior"`,
#'   `"full_confidence"`, and `"posterior"`. When `NULL`, all available
#'   distributions are displayed.
#' @param facet A logical value indicating whether to display distributions
#'   in separate panels. Defaults to `TRUE`.
#' @param show_info A logical value indicating whether to display the
#'   number of scenarios, the effective number of scenarios (ENS), and
#'   summary statistics of the scenario probabilities. Defaults to `TRUE`.
#' @param ... Additional arguments. Currently unused.
#'
#' @details
#' Each point along a line represents the probability assigned to an
#' individual scenario.
#'
#' When a complete, unique temporal index is available, probabilities
#' are plotted against their corresponding dates. Otherwise, the
#' horizontal axis represents scenario positions.
#'
#' The available distributions depend on the modeling stage.
#'
#' * An `ffp_model` displays the prior probabilities.
#' * An `ffp_fit` also includes the probabilities implied by the views
#'   under full confidence.
#' * An `ffp_opinion_pool` additionally includes the confidence-weighted
#'   posterior probabilities.
#'
#' Separate panels share the same probability scale to facilitate
#' comparisons across distributions.
#'
#' When `show_info = TRUE`, the mean, median, and standard deviation
#' describe the scenario probabilities. These statistics summarize
#' how probability is distributed across scenarios.
#'
#' Use [theme_ffp()] and [scale_colour_ffp()] to customize the appearance
#' of the plot.
#'
#' @return A `ggplot` object.
#'
#' @seealso
#' [ffp_probabilities()] for the underlying scenario probabilities.
#'
#' [ffp_ens()] for the effective number of scenarios.
#'
#' [ffp_plot_distribution()] for the distribution of a scenario
#' variable under flexible probabilities.
#'
#' @export
#'
#' @examples
#' library(ggplot2)
#'
#' # Hypothetical weekly withdrawals from natural gas storage,
#' # measured in billion cubic feet (Bcf)
#' scenarios <- data.frame(
#'   date = seq(
#'     from = as.Date("2025-11-07"),
#'     by = "week",
#'     length.out = 24
#'   ),
#'   withdrawal = c(
#'     84,  92, 117, 161, 138, 104,
#'     173, 112, 98, 126, 142, 109,
#'     158, 130, 121, 101, 96, 89,
#'     122, 114, 100, 93, 75, 79
#'   )
#' )
#'
#' # Give greater weight to recent observations
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_exp_decay(half_life = 12))
#'
#' ffp_plot_probabilities(model)
#'
#' # Suppose an energy analyst expects colder weather and assigns
#' # a 30% probability to weekly withdrawals exceeding 150 Bcf
#' fit <- model |>
#'   ffp_view(
#'     view_probability(withdrawal > 150, target = 0.30)
#'   ) |>
#'   ffp_fit()
#'
#' # Identify the weeks that receive greater probability
#' ffp_plot_probabilities(fit) +
#'   theme_ffp() +
#'   scale_colour_ffp()
#'
#' # Assign 50% confidence to the analyst's assessment
#' pooled <- ffp_opinion_pooling(fit, confidence = 0.50)
#'
#' # Compare the three distributions on a common probability scale
#' ffp_plot_probabilities(pooled) +
#'   theme_ffp() +
#'   scale_colour_ffp()
#'
#' # Overlay the prior and the confidence-weighted posterior
#' ffp_plot_probabilities(
#'   pooled,
#'   distributions = c("prior", "posterior"),
#'   facet = FALSE
#' ) +
#'   theme_ffp() +
#'   scale_colour_ffp(palette = "institutional")
#'
#' # Estimate the probability of a large withdrawal under
#' # each distribution
#' large_withdrawal <- scenarios$withdrawal > 150
#'
#' probabilities <- ffp_probabilities(pooled)
#'
#' c(
#'   prior = sum(probabilities$prior[large_withdrawal]),
#'   full_confidence = sum(probabilities$full_confidence[large_withdrawal]),
#'   posterior = sum(probabilities$posterior[large_withdrawal])
#' )
#'
#' # Customize the plot for a research report
#' ffp_plot_probabilities(
#'   pooled,
#'   facet = FALSE,
#'   show_info = FALSE
#' ) +
#'   labs(
#'     title = "Natural gas storage risk",
#'     subtitle = "Scenario probabilities under a colder winter outlook",
#'     caption = "Source: Hypothetical weekly withdrawals"
#'   ) +
#'   theme_classic() +
#'   scale_colour_brewer(palette = "Dark2")
ffp_plot_probabilities <- function(
    object,
    distributions = NULL,
    facet = TRUE,
    show_info = TRUE,
    ...
) {
  rlang::check_dots_empty()

  validate_probability_plot_facet(facet)

  probabilities <- ffp_probabilities(object)

  selected <- ffp_plot_probability_selection(
    probabilities = probabilities,
    distributions = distributions
  )

  data <- ffp_probability_plot_data(
    probabilities = probabilities,
    distributions = selected
  )

  ffp_probability_plot(
    data = data,
    facet = facet,
    show_info = show_info
  )
}


# Validation --------------------------------------------------------------

validate_probability_plot_facet <- function(facet) {
  if (!rlang::is_bool(facet)) {
    cli::cli_abort(
      "{.arg facet} must be either TRUE or FALSE."
    )
  }

  invisible(facet)
}


ffp_plot_probability_selection <- function(
    probabilities,
    distributions
) {
  choices <- names(ffp_colour_labels())

  available <- choices[
    vapply(
      probabilities[choices],
      function(p) !all(is.na(p)),
      logical(1L)
    )
  ]

  if (!length(available)) {
    ffp_abort(
      c(
        "The model does not contain a prior distribution.",
        "i" = "Assign a prior with {.fn ffp_prior} before plotting."
      ),
      class = c(
        "ffp_error_missing_prior",
        "ffp_error_invalid_plot"
      )
    )
  }

  if (is.null(distributions)) {
    return(available)
  }

  error_class <- c(
    "ffp_error_invalid_plot_distributions",
    "ffp_error_invalid_plot"
  )

  valid <- is.character(distributions) &&
    is.null(dim(distributions)) &&
    length(distributions) > 0L &&
    !anyNA(distributions) &&
    all(nzchar(distributions))

  if (!valid) {
    ffp_abort(
      c(
        "{.arg distributions} must be a non-empty character vector.",
        "i" = "Available distributions are {.val {available}}."
      ),
      class = error_class,
      .envir = environment()
    )
  }

  if (anyDuplicated(distributions) > 0L) {
    ffp_abort(
      "{.arg distributions} must contain unique values.",
      class = error_class
    )
  }

  unavailable <- setdiff(
    distributions,
    available
  )

  if (length(unavailable) > 0L) {
    ffp_abort(
      c(
        "The requested distributions are not available.",
        "x" = "Unavailable distributions: {.val {unavailable}}.",
        "i" = "Available distributions: {.val {available}}."
      ),
      class = error_class,
      .envir = environment()
    )
  }

  unname(distributions)
}


# Data preparation --------------------------------------------------------

ffp_probability_plot_data <- function(
    probabilities,
    distributions
) {
  index <- probabilities$index

  temporal <- inherits(
    index,
    c("Date", "POSIXct", "POSIXlt")
  ) &&
    !anyNA(index) &&
    anyDuplicated(index) == 0L

  position <- if (temporal) {
    index
  } else {
    probabilities$scenario
  }

  data <- probabilities[
    c("scenario", distributions)
  ]

  data$position <- position

  data <- tidyr::pivot_longer(
    data,
    cols = dplyr::all_of(distributions),
    names_to = "distribution",
    values_to = "probability"
  )

  data$distribution <- factor(
    data$distribution,
    levels = distributions
  )

  data
}


# Compatibility helpers ---------------------------------------------------

ffp_probability_plot_labels <- function() {
  ffp_colour_labels()
}


ffp_probability_plot_colors <- function() {
  ffp_colour_palette("classic")
}


# Plot builder ------------------------------------------------------------

#' @importFrom rlang .data
ffp_probability_plot <- function(
    data,
    facet,
    show_info = TRUE
) {
  distributions <- levels(data$distribution)

  single <- length(distributions) == 1L

  panels <- facet && !single

  temporal <- inherits(
    data$position,
    c("Date", "POSIXct", "POSIXlt")
  )

  info <- ffp_plot_info(
    probabilities = split(
      data$probability,
      data$distribution
    ),
    facet = panels,
    show_info = show_info
  )

  subtitle <- info$subtitle

  if (single) {
    label <- unname(info$labels[distributions])

    subtitle <- paste(
      c(label, subtitle),
      collapse = "  |  "
    )
  }

  plot <- ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = .data$position,
      y = .data$probability,
      colour = .data$distribution,
      group = .data$distribution
    )
  ) +
    ggplot2::scale_y_continuous(
      labels = scales::label_percent(),
      limits = c(0, NA),
      expand = ggplot2::expansion(
        mult = c(0.02, 0.08)
      )
    ) +
    ggplot2::labs(
      title = "Scenario probabilities",
      subtitle = subtitle,
      x = if (temporal) "Date" else "Scenario",
      y = "Probability",
      colour = NULL
    ) +
    ffp_info_guide(info)

  if (length(unique(data$scenario)) == 1L) {
    plot <- plot +
      ggplot2::geom_point()
  } else {
    plot <- plot +
      ggplot2::geom_line(
        linewidth = 0.45
      )
  }

  if (panels) {
    plot <- plot +
      ggplot2::facet_wrap(
        ggplot2::vars(distribution),
        ncol = 1L,
        scales = "fixed",
        labeller = ffp_info_labeller(info$labels)
      )
  }

  if (panels || single) {
    plot <- plot +
      ggplot2::guides(
        colour = "none"
      )
  }

  plot
}

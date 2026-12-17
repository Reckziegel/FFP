#' Plot Scenario Probabilities
#'
#' Visualize how probability is distributed across scenarios and
#' how scenario weights change when views are incorporated.
#'
#' @param object An [ffp_model()] object with an assigned prior,
#'   an [ffp_fit()] object, or an [ffp_opinion_pooling()] object.
#' @param distributions An optional character vector selecting the
#'   probability distributions to display. Available values are
#'   `"prior"`, `"full_confidence"`, and `"posterior"`.
#'   When `NULL`, all available distributions are displayed.
#' @param facet A logical value indicating whether distributions
#'   should be displayed in separate panels. Defaults to `TRUE`.
#' @param ... Additional arguments. Currently unused.
#'
#' @details
#' Each point along a line represents the probability assigned to
#' an individual scenario.
#'
#' When a complete, unique temporal index is available, probabilities
#' are plotted against their corresponding dates. Otherwise, the
#' horizontal axis represents scenario positions.
#'
#' The available distributions depend on the modeling stage:
#'
#' - An `ffp_model` displays the prior probabilities.
#' - An `ffp_fit` also includes the full-confidence posterior.
#' - An `ffp_opinion_pool` additionally includes the
#'   confidence-weighted posterior.
#'
#' Separate panels share the same probability scale to facilitate
#' comparisons across distributions.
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
#' # Simulate exchange rate returns with a period of elevated volatility
#' set.seed(123)
#'
#' n <- 500
#'
#' scenarios <- data.frame(
#'   date = as.Date("2023-01-01") + seq_len(n) - 1L,
#'   fx = c(
#'     rnorm(200, mean = 0.0002, sd = 0.006),
#'     rnorm(100, mean = 0.0015, sd = 0.020),
#'     rnorm(200, mean = 0.0002, sd = 0.008)
#'   )
#' )
#'
#' # Positive returns represent depreciation of the domestic currency
#'
#' # Assign equal probability to all observations
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' ffp_plot_probabilities(model)
#'
#' # Give greater weight to recent observations
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_exp_decay(half_life = 100))
#'
#' ffp_plot_probabilities(model)
#'
#' # A currency strategist assigns a 15% probability to a daily
#' # depreciation greater than 2%
#' fit <- model |>
#'   ffp_view(
#'     view_probability(fx > 0.02, target = 0.15)
#'   ) |>
#'   ffp_fit()
#'
#' # Identify the scenarios that receive greater probability
#' ffp_plot_probabilities(fit)
#'
#' # Assign 60% confidence to the strategist's assessment
#' pooled <- ffp_opinion_pooling(fit, confidence = 0.60)
#'
#' ffp_plot_probabilities(pooled)
#'
#' # Compare the prior and confidence-weighted posterior
#' ffp_plot_probabilities(
#'   pooled,
#'   distributions = c("prior", "posterior")
#' )
#'
#' # Overlay the selected distributions
#' ffp_plot_probabilities(
#'   pooled,
#'   distributions = c("prior", "posterior"),
#'   facet = FALSE
#' )
#'
#' #' # Customize the plot with ggplot2
#' ffp_plot_probabilities(pooled) +
#'   labs(
#'     title = "Exchange rate depreciation risk",
#'     subtitle = "Scenario probabilities under alternative distributions",
#'     caption = "Source: Simulated data"
#'   ) +
#'   theme(
#'     plot.title = element_text(face = "bold", size = 14),
#'     plot.subtitle = element_text(color = "grey40"),
#'     panel.spacing.y = grid::unit(1, "lines")
#'   )
ffp_plot_probabilities <- function(
    object,
    distributions = NULL,
    facet = TRUE,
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
    facet = facet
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
  choices <- c(
    "prior",
    "full_confidence",
    "posterior"
  )

  available <- choices[
    vapply(
      probabilities[choices],
      function(p) !all(is.na(p)),
      logical(1L)
    )
  ]

  if (length(available) == 0L) {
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
      class = c(
        "ffp_error_invalid_plot_distributions",
        "ffp_error_invalid_plot"
      ),
      .envir = environment()
    )
  }

  if (anyDuplicated(distributions) > 0L) {
    ffp_abort(
      "{.arg distributions} must contain unique values.",
      class = c(
        "ffp_error_invalid_plot_distributions",
        "ffp_error_invalid_plot"
      )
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
      class = c(
        "ffp_error_invalid_plot_distributions",
        "ffp_error_invalid_plot"
      ),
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


# Distribution labels and colors ------------------------------------------

ffp_probability_plot_labels <- function() {
  c(
    prior = "Prior",
    full_confidence = "Full confidence",
    posterior = "Posterior"
  )
}


ffp_probability_plot_colors <- function() {
  c(
    prior = "#64748B",
    full_confidence = "#2563EB",
    posterior = "#D97706"
  )
}


# Plot builder ------------------------------------------------------------

#' @importFrom rlang .data
ffp_probability_plot <- function(data, facet) {
  distributions <- levels(data$distribution)

  labels <- ffp_probability_plot_labels()
  colors <- ffp_probability_plot_colors()

  single <- length(distributions) == 1L

  temporal <- inherits(
    data$position,
    c("Date", "POSIXct", "POSIXlt")
  )

  x_label <- if (temporal) {
    "Date"
  } else {
    "Scenario"
  }

  subtitle <- if (single) {
    unname(labels[distributions])
  } else {
    NULL
  }

  legend_position <- if (facet || single) {
    "none"
  } else {
    "bottom"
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
    ggplot2::scale_colour_manual(
      values = colors,
      labels = labels
    ) +
    ggplot2::scale_y_continuous(
      labels = scales::label_percent(),
      limits = c(0, NA),
      expand = ggplot2::expansion(
        mult = c(0.02, 0.08)
      )
    ) +
    ggplot2::labs(
      x = x_label,
      y = "Probability",
      colour = NULL,
      subtitle = subtitle
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(
        face = "bold",
        hjust = 0
      ),
      legend.position = legend_position
    )

  if (length(unique(data$scenario)) == 1L) {
    plot <- plot +
      ggplot2::geom_point()
  } else {
    plot <- plot +
      ggplot2::geom_line(
        linewidth = 0.45
      )
  }

  if (facet && !single) {
    plot <- plot +
      ggplot2::facet_wrap(
        ggplot2::vars(distribution),
        ncol = 1L,
        scales = "fixed",
        labeller = ggplot2::as_labeller(labels)
      )
  }

  plot
}

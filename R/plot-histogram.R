# Weighted histogram plots ------------------------------------------------

ffp_plot_histogram <- function(object, feature, distributions = NULL, facet = FALSE, bins = NULL, ...) {
  rlang::check_dots_empty()

  validate_probability_plot_facet(facet)

  probabilities <- ffp_probabilities(object)

  selected <- ffp_plot_probability_selection(
    probabilities = probabilities,
    distributions = distributions
  )

  model <- if (inherits(object, "ffp_model")) {
    object
  } else {
    distribution_plot_model(object)
  }

  feature <- validate_distribution_feature_name(feature)

  values <- distribution_feature_values(
    model = model,
    feature = feature
  )

  histogram <- weighted_distribution_histograms(
    values = values,
    probabilities = probabilities,
    bins = bins
  )

  plot_histogram_mass(
    histogram = histogram,
    feature = feature,
    distributions = selected,
    facet = facet
  )
}


# Histogram coordinates ---------------------------------------------------

histogram_mass_path <- function(histogram, distributions) {
  paths <- lapply(distributions, function(key) {
    bins <- histogram[
      histogram$distribution == key,
    ]

    bins <- bins[order(bins$bin), ]

    edges <- c(
      bins$lower,
      bins$upper[[nrow(bins)]]
    )

    tibble::tibble(
      distribution = key,
      x = rep(edges, each = 2L),
      mass = c(
        0,
        rep(bins$mass, each = 2L),
        0
      )
    )
  })

  data <- dplyr::bind_rows(paths)

  data$distribution <- factor(
    data$distribution,
    levels = distributions
  )

  data
}


# Plot builder ------------------------------------------------------------

#' @importFrom rlang .data
plot_histogram_mass <- function(
    histogram,
    feature,
    distributions,
    facet
) {
  data <- histogram_mass_path(
    histogram = histogram,
    distributions = distributions
  )

  labels <- ffp_probability_plot_labels()
  colors <- ffp_probability_plot_colors()

  single <- length(distributions) == 1L

  subtitle <- if (single) {
    unname(labels[distributions])
  } else {
    NULL
  }

  legend_position <- if (single || facet) {
    "none"
  } else {
    "bottom"
  }

  plot <- ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = .data$x,
      y = .data$mass,
      colour = .data$distribution,
      group = .data$distribution
    )
  ) +
    ggplot2::geom_path(
      linewidth = 0.65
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
      x = feature,
      y = "Probability per bin",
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

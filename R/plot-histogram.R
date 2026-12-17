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
    distributions
) {
  data <- histogram_mass_path(
    histogram = histogram,
    distributions = distributions
  )

  ggplot2::ggplot(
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
    ggplot2::scale_y_continuous(
      labels = scales::label_percent(),
      limits = c(0, NA),
      expand = ggplot2::expansion(
        mult = c(0.02, 0.08)
      )
    ) +
    ggplot2::labs(
      y = "Probability per bin"
    )
}

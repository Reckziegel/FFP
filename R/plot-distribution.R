#' Plot a Distribution Under Flexible Probabilities
#'
#' Visualize how views reshape the distribution of a scenario variable.
#'
#' @param object An [ffp_model()] object with an assigned prior,
#'   an [ffp_fit()] object, or an [ffp_opinion_pooling()] object.
#' @param feature A single character string identifying the numeric
#'   scenario variable to plot.
#' @param distributions An optional character vector selecting the
#'   distributions to display. Available values are `"prior"`,
#'   `"full_confidence"`, and `"posterior"`. When `NULL`, all available
#'   distributions are displayed.
#' @param type The graphical representation. Either `"histogram"` for
#'   a weighted empirical histogram or `"density"` for a weighted
#'   Gaussian kernel density estimate.
#' @param facet A logical value indicating whether to display distributions
#'   in separate panels. Defaults to `FALSE`.
#' @param bins An optional positive integer specifying the number of
#'   equally spaced histogram intervals. When `NULL`, the number of
#'   intervals is determined from the number of scenarios.
#'   Available only for histograms.
#' @param adjust A positive number multiplying the common kernel
#'   bandwidth. Larger values produce smoother density estimates.
#'   Defaults to `1`. Applies only to density plots.
#' @param statistics An optional character vector specifying which
#'   statistics to highlight with vertical segments. Supported values
#'   are `"mean"` and `"median"`. Defaults to `NULL`.
#' @param quantiles An optional numeric vector of unique probabilities
#'   strictly between zero and one. For example, `c(0.05, 0.95)`
#'   highlights the 5th and 95th percentiles. Defaults to `NULL`.
#' @param show_info A logical value indicating whether to display the
#'   number of scenarios and the weighted mean, standard deviation,
#'   skewness, and excess kurtosis of each distribution.
#'   Defaults to `TRUE`.
#' @param ... Additional arguments. Currently unused.
#'
#' @details
#' Flexible probabilities change the contribution of each scenario
#' to the distribution while preserving its original realization.
#'
#' The available distributions depend on the modeling stage.
#'
#' * An `ffp_model` displays the prior distribution.
#' * An `ffp_fit` also includes the distribution implied by the views
#'   under full confidence.
#' * An `ffp_opinion_pool` additionally includes the confidence-weighted
#'   posterior distribution.
#'
#' ## Weighted histograms
#'
#' Let \eqn{X_j} denote the realization of a variable in scenario
#' \eqn{j}, with probability \eqn{p_j}.
#'
#' The height of each histogram interval \eqn{B_k} represents its
#' probability mass.
#'
#' \deqn{
#' m_k =
#' \sum_{j=1}^{J}
#' p_j \mathbf{1}_{\{X_j \in B_k\}}.
#' }
#'
#' Each scenario belongs to exactly one interval, ensuring that
#'
#' \deqn{
#' \sum_{k=1}^{K} m_k = 1.
#' }
#'
#' The default number of intervals is
#'
#' \deqn{
#' K = \max\left(1,
#' \operatorname{round}(10\log J)\right).
#' }
#'
#' A constant variable is represented by a single interval.
#' All distributions share the same interval boundaries.
#'
#' ## Weighted densities
#'
#' The weighted Gaussian kernel density estimate is
#'
#' \deqn{
#' \widehat{f}(x) =
#' \frac{1}{h}
#' \sum_{j=1}^{J}
#' p_j
#' \phi\left(\frac{x-X_j}{h}\right),
#' }
#'
#' where \eqn{\phi} is the standard normal density and \eqn{h}
#' is the kernel bandwidth.
#'
#' All distributions share the same bandwidth and evaluation grid.
#' The bandwidth is computed from the scenario values using
#' [stats::bw.nrd0()] and multiplied by `adjust`.
#'
#' ## Statistics and quantiles
#'
#' Summary statistics and quantiles are computed directly from the
#' scenario values and their respective probabilities. Their values
#' are independent of the histogram intervals and kernel bandwidth.
#'
#' Vertical segments extend from zero to the corresponding histogram
#' mass or kernel density estimate.
#'
#' Use [theme_ffp()] and [scale_colour_ffp()] to customize the appearance
#' of the plot.
#'
#' @return A `ggplot` object.
#'
#' @seealso
#' [ffp_plot_probabilities()] for individual scenario probabilities.
#'
#' [ffp_stats()] for weighted descriptive statistics.
#'
#' [ffp_risk()] for tail risk measures.
#'
#' @export
#'
#' @examples
#' library(ggplot2)
#'
#' # Suppose an economist considers three possible inflation regimes
#' set.seed(123)
#'
#' n <- 5000
#'
#' regime <- sample(
#'   c("disinflation", "baseline", "persistent"),
#'   size = n,
#'   replace = TRUE,
#'   prob = c(0.20, 0.65, 0.15)
#' )
#'
#' inflation_mean <- c(
#'   disinflation = 0.025,
#'   baseline = 0.040,
#'   persistent = 0.065
#' )
#'
#' inflation_sd <- c(
#'   disinflation = 0.005,
#'   baseline = 0.007,
#'   persistent = 0.009
#' )
#'
#' scenarios <- data.frame(
#'   inflation = rnorm(
#'     n,
#'     mean = inflation_mean[regime],
#'     sd = inflation_sd[regime]
#'   )
#' )
#'
#' # Inspect the prior distribution of twelve-month inflation
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' ffp_plot_distribution(
#'   model,
#'   feature = "inflation"
#' )
#'
#' # Suppose the economist assigns a 40% probability to
#' # twelve-month inflation exceeding 5.5%
#' fit <- model |>
#'   ffp_view(
#'     view_probability(inflation > 0.055, target = 0.40)
#'   ) |>
#'   ffp_fit()
#'
#' # Examine how probability shifts toward higher inflation outcomes
#' ffp_plot_distribution(
#'   fit,
#'   feature = "inflation"
#' ) +
#'   theme_ffp() +
#'   scale_colour_ffp()
#'
#' # Assign 60% confidence to the economist's assessment
#' pooled <- ffp_opinion_pooling(fit, confidence = 0.60)
#'
#' # Compare the three inflation distributions
#' ffp_plot_distribution(
#'   pooled,
#'   feature = "inflation"
#' ) +
#'   theme_ffp() +
#'   scale_colour_ffp()
#'
#' # Compare the prior and confidence-weighted posterior
#' ffp_plot_distribution(
#'   pooled,
#'   feature = "inflation",
#'   distributions = c("prior", "posterior"),
#'   bins = 50,
#'   statistics = "mean",
#'   quantiles = 0.95
#' ) +
#'   scale_x_continuous(
#'     labels = scales::label_percent(accuracy = 0.1)
#'   ) +
#'   labs(
#'     title = "Inflation persistence risk",
#'     x = "Twelve-month inflation"
#'   ) +
#'   theme_ffp() +
#'   scale_colour_ffp()
#'
#' # Compare smoothed distributions
#' ffp_plot_distribution(
#'   pooled,
#'   feature = "inflation",
#'   type = "density"
#' ) +
#'   theme_ffp() +
#'   scale_colour_ffp(palette = "institutional")
#'
#' # Examine how expected inflation and the upper tail change
#' ffp_plot_distribution(
#'   pooled,
#'   feature = "inflation",
#'   type = "density",
#'   statistics = "mean",
#'   quantiles = 0.95,
#'   facet = TRUE
#' ) +
#'   scale_x_continuous(
#'     labels = scales::label_percent(accuracy = 0.1)
#'   ) +
#'   labs(
#'     title = "Inflation persistence risk",
#'     subtitle = "Expected inflation and the 95th percentile",
#'     x = "Twelve-month inflation",
#'     caption = "Source: Simulated inflation scenarios"
#'   ) +
#'   theme_ffp() +
#'   scale_colour_ffp()
#'
#' # Display only the distribution curves
#' ffp_plot_distribution(
#'   pooled,
#'   feature = "inflation",
#'   type = "density",
#'   show_info = FALSE
#' ) +
#'   theme_classic() +
#'   scale_colour_brewer(palette = "Dark2")
ffp_plot_distribution <- function(
    object,
    feature = NULL,
    distributions = NULL,
    type = c("histogram", "density"),
    facet = FALSE,
    bins = NULL,
    adjust = 1,
    statistics = NULL,
    quantiles = NULL,
    show_info = TRUE,
    ...
) {
  rlang::check_dots_empty()

  type <- match.arg(type)

  validate_probability_plot_facet(facet)

  feature <- validate_distribution_feature_name(feature)

  validate_distribution_plot_statistics(statistics)
  validate_distribution_plot_quantiles(quantiles)

  if (type == "density" && !is.null(bins)) {
    cli::cli_abort(
      "{.arg bins} is only available for histograms."
    )
  }

  if (
    type == "histogram" &&
    !identical(adjust, 1) &&
    !identical(adjust, 1L)
  ) {
    cli::cli_abort(
      "{.arg adjust} only controls density smoothing."
    )
  }

  # Scenario probabilities and realizations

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

  values <- distribution_feature_values(
    model = model,
    feature = feature
  )

  # Distribution representation

  histogram <- NULL
  bandwidth <- NULL

  if (type == "histogram") {
    histogram <- weighted_distribution_histograms(
      values = values,
      probabilities = probabilities,
      bins = bins
    )

    plot <- plot_histogram_mass(
      histogram = histogram,
      distributions = selected
    )
  } else {
    bandwidth <- weighted_density_bandwidth(
      values = values,
      adjust = adjust
    )

    plot <- plot_distribution_density(
      values = values,
      probabilities = probabilities,
      selected = selected,
      bandwidth = bandwidth
    )
  }

  # Statistical markers

  if (length(statistics) || length(quantiles)) {
    markers <- distribution_plot_markers(
      values = values,
      probabilities = probabilities,
      selected = selected,
      statistics = statistics,
      quantiles = quantiles,
      bandwidth = bandwidth,
      histogram = histogram
    )

    plot <- add_distribution_markers(
      plot = plot,
      markers = markers
    )
  }

  # Summary information

  single <- length(selected) == 1L

  panels <- facet && !single

  info <- ffp_plot_info(
    probabilities = as.list(probabilities[selected]),
    values = values,
    facet = panels,
    show_info = show_info
  )

  subtitle <- info$subtitle

  if (single) {
    subtitle <- paste(
      c(info$labels[selected], subtitle),
      collapse = "  |  "
    )
  }

  # Facets and legends

  if (panels) {
    plot <- plot +
      ggplot2::facet_wrap(
        ggplot2::vars(.data$distribution),
        ncol = 1L,
        scales = "fixed",
        labeller = ffp_info_labeller(info$labels)
      )
  }

  if (single || panels) {
    plot <- plot +
      ggplot2::guides(
        colour = "none"
      )
  }

  plot +
    ggplot2::labs(
      x = feature,
      colour = NULL,
      subtitle = subtitle
    ) +
    ffp_info_guide(info)
}


# Density plots -----------------------------------------------------------

#' @importFrom rlang .data
plot_distribution_density <- function(
    values,
    probabilities,
    selected,
    bandwidth
) {
  grid <- weighted_density_grid(
    values = values,
    bandwidth = bandwidth,
    n = 512L
  )

  curves <- lapply(selected, function(key) {
    curve <- weighted_density(
      values = values,
      probabilities = probabilities[[key]],
      grid = grid,
      bandwidth = bandwidth
    )

    curve$distribution <- key

    curve
  })

  data <- dplyr::bind_rows(curves)

  data$distribution <- factor(
    data$distribution,
    levels = selected
  )

  ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = .data$x,
      y = .data$density,
      colour = .data$distribution,
      group = .data$distribution
    )
  ) +
    ggplot2::geom_line(
      linewidth = 0.65
    ) +
    ggplot2::scale_y_continuous(
      limits = c(0, NA),
      expand = ggplot2::expansion(
        mult = c(0.02, 0.08)
      )
    ) +
    ggplot2::labs(
      y = "Density"
    )
}


# Distribution markers ---------------------------------------------------

distribution_plot_markers <- function(
    values,
    probabilities,
    selected,
    statistics,
    quantiles,
    bandwidth,
    histogram
) {
  labels <- unname(
    distribution_plot_statistic_labels(
      statistics = statistics,
      quantiles = quantiles
    )
  )

  tables <- lapply(selected, function(key) {
    p <- probabilities[[key]]

    quantile_at <- function(prob) {
      ffp_stats_lower_tail(
        x = values,
        p = p,
        prob = prob
      )[["quantile"]]
    }

    locations <- vapply(
      statistics,
      function(statistic) {
        switch(
          statistic,
          mean = sum(values * p),
          median = quantile_at(0.50)
        )
      },
      FUN.VALUE = numeric(1L)
    )

    positions <- c(
      locations,
      vapply(
        quantiles,
        quantile_at,
        FUN.VALUE = numeric(1L)
      )
    )

    data <- tibble::tibble(
      distribution = key,
      statistic = factor(
        labels,
        levels = unique(labels)
      ),
      value = unname(positions)
    )

    if (!is.null(histogram)) {
      bins <- histogram[
        histogram$distribution == key,
      ]

      bins <- bins[order(bins$bin), ]

      breaks <- c(
        bins$lower,
        bins$upper[[nrow(bins)]]
      )

      index <- cut(
        data$value,
        breaks = breaks,
        labels = FALSE,
        include.lowest = TRUE,
        right = TRUE
      )

      data$height <- bins$mass[index]
    } else {
      data$height <- weighted_density_at(
        values = values,
        probabilities = p,
        x = data$value,
        bandwidth = bandwidth
      )
    }

    data
  })

  markers <- dplyr::bind_rows(tables)

  markers$distribution <- factor(
    markers$distribution,
    levels = selected
  )

  markers
}


# Marker layers -----------------------------------------------------------

#' @importFrom rlang .data
add_distribution_markers <- function(
    plot,
    markers
) {
  styles <- c(
    "dashed",
    "dotted",
    "dotdash",
    "longdash",
    "twodash"
  )

  plot +
    ggplot2::geom_segment(
      data = markers,
      mapping = ggplot2::aes(
        x = .data$value,
        xend = .data$value,
        y = 0,
        yend = .data$height,
        colour = .data$distribution,
        linetype = .data$statistic
      ),
      inherit.aes = FALSE,
      linewidth = 0.5,
      show.legend = c(
        colour = FALSE,
        linetype = TRUE
      )
    ) +
    ggplot2::scale_linetype_manual(
      name = NULL,
      values = rep_len(
        styles,
        nlevels(markers$statistic)
      )
    )
}

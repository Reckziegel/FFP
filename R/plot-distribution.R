#' Plot a Distribution Under Flexible Probabilities
#'
#' Visualize how flexible probabilities affect the distribution
#' of a scenario variable.
#'
#' @param object An [ffp_model()] object with an assigned prior,
#'   an [ffp_fit()] object, or an [ffp_opinion_pooling()] object.
#' @param feature A single character string identifying the numeric
#'   scenario variable to plot.
#' @param distributions An optional character vector selecting the
#'   distributions to display. Available values are `"prior"`,
#'   `"full_confidence"`, and `"posterior"`. When `NULL`, all
#'   available distributions are displayed.
#' @param type The graphical representation. Either `"histogram"`
#'   for a weighted empirical histogram or `"density"` for a
#'   weighted Gaussian kernel density estimate.
#' @param facet A logical value indicating whether distributions
#'   should be displayed in separate panels. Defaults to `FALSE`.
#' @param bins An optional positive integer specifying the number
#'   of equally spaced histogram intervals. When `NULL`, the number
#'   of intervals is determined from the number of scenarios.
#'   Available only for histograms.
#' @param adjust A positive number multiplying the common kernel
#'   bandwidth. Larger values produce smoother density estimates.
#'   Defaults to `1`. Applies only to density plots.
#' @param statistics An optional character vector specifying the
#'   location statistics to display. Supported values are `"mean"`
#'   and `"median"`. Defaults to `NULL`.
#' @param quantiles An optional numeric vector of unique probabilities
#'   strictly between zero and one. For example, `c(0.05, 0.95)`
#'   displays the 5th and 95th percentiles. Defaults to `NULL`.
#' @param ... Additional arguments. Currently unused.
#'
#' @details
#' Flexible probabilities change the contribution of each scenario
#' to the distribution while preserving its original realization.
#'
#' The available distributions depend on the modeling stage:
#'
#' - An `ffp_model` displays the prior distribution.
#' - An `ffp_fit` also includes the full-confidence posterior.
#' - An `ffp_opinion_pool` additionally includes the
#'   confidence-weighted posterior.
#'
#' ## Weighted histograms
#'
#' Let \eqn{x_j} denote the realization of a variable in scenario
#' \eqn{j}, with probability \eqn{p_j}.
#'
#' The height of each histogram interval \eqn{B_k} represents
#' its probability mass:
#'
#' \deqn{
#' m_k =
#' \sum_{j=1}^{J}
#' p_j \mathbf{1}_{\{x_j \in B_k\}}
#' }
#'
#' Each scenario belongs to exactly one interval, so that:
#'
#' \deqn{
#' \sum_{k=1}^{K} m_k = 1
#' }
#'
#' By default, the number of intervals is
#'
#' \deqn{
#' K = \max\left(1,
#' \operatorname{round}(10\log J)\right)
#' }
#'
#' A constant variable is represented by a single interval.
#' All distributions share the same interval boundaries.
#'
#' ## Weighted densities
#'
#' The weighted Gaussian kernel density estimate is:
#'
#' \deqn{
#' \widehat{f}(x) =
#' \frac{1}{h}
#' \sum_{j=1}^{J}
#' p_j
#' \phi\left(\frac{x-x_j}{h}\right)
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
#' Location statistics and quantiles are computed directly from
#' the scenario values and their respective probabilities.
#' They are independent of the histogram intervals and kernel
#' bandwidth.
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
#' # The economist assigns a 40% probability to inflation above 5.5%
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
#' )
#'
#' # Assign 60% confidence to the economist's assessment
#' pooled <- ffp_opinion_pooling(fit, confidence = 0.60)
#'
#' # Compare all three distributions
#' ffp_plot_distribution(
#'   pooled,
#'   feature = "inflation"
#' )
#'
#' # Compare the prior and confidence-weighted posterior
#' ffp_plot_distribution(
#'   pooled,
#'   feature = "inflation",
#'   distributions = c("prior", "posterior"),
#'   bins = 50
#' ) +
#'   ggplot2::geom_vline(
#'     xintercept = 0.055,
#'     linetype = "dashed",
#'     colour = "grey35"
#'   ) +
#'   ggplot2::scale_x_continuous(
#'     labels = scales::label_percent()
#'   ) +
#'   ggplot2::labs(
#'     title = "Inflation persistence risk",
#'     x = "Twelve-month inflation"
#'   )
#'
#' # Compare smoothed distributions
#' ffp_plot_distribution(
#'   pooled,
#'   feature = "inflation",
#'   type = "density"
#' )
#'
#' # Examine how the mean and upper quantile change
#' ffp_plot_distribution(
#'   pooled,
#'   feature = "inflation",
#'   type = "density",
#'   statistics = "mean",
#'   quantiles = 0.95,
#'   facet = TRUE
#' )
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

  bandwidth <- NULL

  if (type == "histogram") {
    histogram <- weighted_distribution_histograms(
      values = values,
      probabilities = probabilities,
      bins = bins
    )

    plot <- plot_histogram_mass(
      histogram = histogram,
      feature = feature,
      distributions = selected,
      facet = facet
    )
  } else {
    bandwidth <- weighted_density_bandwidth(
      values = values,
      adjust = adjust
    )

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

    plot <- plot_distribution_density(
      data = data,
      feature = feature,
      distributions = selected,
      facet = facet
    )
  }

  if (!length(statistics) && !length(quantiles)) {
    return(plot)
  }

  markers <- distribution_plot_markers(
    values = values,
    probabilities = probabilities,
    selected = selected,
    statistics = statistics,
    quantiles = quantiles,
    bandwidth = bandwidth
  )

  add_distribution_markers(
    plot = plot,
    markers = markers,
    type = type,
    hide_colour = facet || length(selected) == 1L
  )
}


# Density plots -----------------------------------------------------------

#' @importFrom rlang .data
plot_distribution_density <- function(
    data,
    feature,
    distributions,
    facet
) {
  labels <- ffp_probability_plot_labels()

  single <- length(distributions) == 1L

  plot <- ggplot2::ggplot(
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
    ggplot2::scale_colour_manual(
      values = ffp_probability_plot_colors(),
      labels = labels
    ) +
    ggplot2::scale_y_continuous(
      limits = c(0, NA),
      expand = ggplot2::expansion(
        mult = c(0.02, 0.08)
      )
    ) +
    ggplot2::labs(
      x = feature,
      y = "Density",
      colour = NULL,
      subtitle = if (single) unname(labels[distributions])
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(
        face = "bold",
        hjust = 0
      ),
      legend.position = if (single || facet) {
        "none"
      } else {
        "bottom"
      }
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


# Distribution markers ---------------------------------------------------

distribution_plot_markers <- function(
    values,
    probabilities,
    selected,
    statistics,
    quantiles,
    bandwidth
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

    if (!is.null(bandwidth)) {
      data$density <- weighted_density_at(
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
    markers,
    type,
    hide_colour
) {
  if (type == "histogram") {
    plot <- plot +
      ggplot2::geom_vline(
        data = markers,
        mapping = ggplot2::aes(
          xintercept = .data$value,
          colour = .data$distribution,
          linetype = .data$statistic
        ),
        linewidth = 0.5,
        show.legend = c(
          colour = FALSE,
          linetype = TRUE
        )
      )
  } else {
    plot <- plot +
      ggplot2::geom_segment(
        data = markers,
        mapping = ggplot2::aes(
          x = .data$value,
          xend = .data$value,
          y = 0,
          yend = .data$density,
          colour = .data$distribution,
          linetype = .data$statistic
        ),
        inherit.aes = FALSE,
        linewidth = 0.5,
        show.legend = c(
          colour = FALSE,
          linetype = TRUE
        )
      )
  }

  styles <- c(
    "dashed",
    "dotted",
    "dotdash",
    "longdash",
    "twodash"
  )

  plot <- plot +
    ggplot2::scale_linetype_manual(
      name = NULL,
      values = rep_len(
        styles,
        nlevels(markers$statistic)
      )
    ) +
    ggplot2::theme(
      legend.position = "bottom"
    )

  if (hide_colour) {
    plot <- plot +
      ggplot2::guides(colour = "none")
  }

  plot
}

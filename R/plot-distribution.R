#' Plot a Distribution Under Flexible Probabilities
#'
#' Visualize the distribution of a scenario variable under flexible
#' probabilities using weighted histograms or kernel density estimates.
#'
#' @param object An [ffp_model()] object with an assigned prior, an
#'   [ffp_fit()] object or an [ffp_opinion_pooling()] object.
#' @param feature A single character string identifying the numeric
#'   variable in the scenario data whose distribution should be plotted.
#' @param distributions An optional character vector selecting the
#'   distributions to display. Available values are `"prior"`,
#'   `"full_confidence"` and `"posterior"`. When `NULL`, all available
#'   distributions are displayed.
#' @param type The graphical representation. Either `"histogram"` for
#'   a weighted empirical histogram displaying the probability mass
#'   of each interval or `"density"` for a weighted Gaussian kernel
#'   density estimate. Defaults to `"histogram"`.
#' @param facet A logical value indicating whether to display distributions
#'   in separate panels (`TRUE`) or overlay them in a single panel
#'   (`FALSE`). Defaults to `FALSE`.
#' @param bins An optional positive integer specifying the number of
#'   equally spaced histogram intervals. When `NULL`, the number of
#'   intervals is determined from the number of scenarios. Larger values
#'   reveal finer details of the empirical distribution but may produce
#'   a more irregular histogram. Available only for histograms.
#' @param adjust A positive number multiplying the common kernel
#'   bandwidth. Values below `1` reduce smoothing, while values above
#'   `1` produce smoother density estimates. Defaults to `1`.
#'   Applies only to density plots.
#' @param statistics An optional character vector specifying which
#'   statistics to highlight with vertical segments. Supported values
#'   are `"mean"` and `"median"`. Defaults to `NULL`.
#' @param quantiles An optional numeric vector of unique quantile levels
#'   strictly between zero and one. For example, `c(0.05, 0.95)`
#'   highlights the 5th and 95th percentiles. Defaults to `NULL`.
#' @param show_info A logical value indicating whether to display the
#'   number of scenarios and the weighted mean, standard deviation,
#'   skewness and excess kurtosis of the scenario variable under each
#'   probability distribution. Defaults to `TRUE`.
#' @param ... Additional arguments. Currently unused.
#'
#' @section Probability-weighted distributions:
#'
#' Consider a variable \eqn{X} with realizations
#' \eqn{x_1, \ldots, x_N} and corresponding scenario probabilities
#' \eqn{p_1, \ldots, p_N}. Its weighted empirical cumulative distribution
#' function is:
#'
#' \deqn{
#'   F_{\boldsymbol{p}}(x)
#'   =
#'   \sum_{i=1}^{N}
#'   p_i \mathbf{1}_{\{x_i \leq x\}}
#' }
#'
#' Incorporating views changes the probabilities assigned to the
#' scenarios while preserving their original realizations. This
#' redistribution of probability can affect the location, dispersion,
#' asymmetry and tail behavior of the variable under consideration.
#'
#' The available distributions depend on the modeling stage.
#'
#' * An `ffp_model` displays the prior distribution.
#' * An `ffp_fit` also includes the distribution implied by the views
#'   under full confidence.
#' * An `ffp_opinion_pool` additionally includes the confidence-weighted
#'   posterior distribution.
#'
#' Overlaying distributions facilitates direct comparisons of their
#' shapes. Separate panels can improve readability when distributions
#' overlap substantially or several statistical markers are displayed.
#'
#' Use [ffp_plot_probabilities()] to identify the individual scenarios
#' responsible for changes in the distribution.
#'
#' @section Weighted histograms:
#'
#' A weighted histogram partitions the range of observed values into
#' \eqn{K} intervals. The height of each interval \eqn{B_k} represents
#' its probability mass:
#'
#' \deqn{
#'   m_k
#'   =
#'   \sum_{i=1}^{N}
#'   p_i \mathbf{1}_{\{x_i \in B_k\}}
#' }
#'
#' Each scenario belongs to exactly one interval. Consequently, the
#' sum of the interval heights is equal to one:
#'
#' \deqn{
#'   \sum_{k=1}^{K} m_k = 1
#' }
#'
#' For example, a histogram interval with a height of 0.04 contains
#' scenarios whose combined probability is 4%.
#'
#' When `bins = NULL`, the number of intervals is determined by:
#'
#' \deqn{
#'   K =
#'   \max\left(
#'     1,
#'     \operatorname{round}(10 \log N)
#'   \right)
#' }
#'
#' All distributions share the same interval boundaries, allowing
#' changes in probability mass to be compared directly across
#' corresponding intervals. A constant variable is represented by
#' a single interval.
#'
#' @section Weighted densities:
#'
#' A weighted kernel density estimate provides a smooth representation
#' of the empirical distribution. Using a Gaussian kernel, the estimated
#' density is:
#'
#' \deqn{
#'   \widehat{f}_{\boldsymbol{p}}(x)
#'   =
#'   \frac{1}{h}
#'   \sum_{i=1}^{N}
#'   p_i
#'   \phi\left(
#'     \frac{x-x_i}{h}
#'   \right)
#' }
#'
#' where \eqn{\phi} is the standard normal density and \eqn{h}
#' is the kernel bandwidth.
#'
#' The bandwidth is computed from the original scenario values using
#' [stats::bw.nrd0()] and multiplied by `adjust`. All distributions
#' share the same bandwidth and evaluation grid, ensuring that
#' differences between the curves reflect changes in scenario
#' probabilities.
#'
#' Smaller bandwidths reveal more local features of the distribution.
#' Larger bandwidths produce smoother curves but may obscure relevant
#' characteristics, such as multiple modes.
#'
#' The vertical axis represents probability density. The estimated
#' probability of an interval \eqn{[a,b]} corresponds to the area
#' under the density curve over that interval:
#'
#' \deqn{
#'   \widehat{\mathbb{P}}(a \leq X \leq b)
#'   =
#'   \int_a^b
#'   \widehat{f}_{\boldsymbol{p}}(x)\,dx
#' }
#'
#' Density values can therefore exceed one, particularly when the
#' distribution is concentrated over a narrow range of values.
#'
#' Gaussian kernels may assign density outside the range of observed
#' values. Smoothing can also shift probability mass across event
#' thresholds, so probabilities obtained by integrating the estimated
#' density may differ from the corresponding empirical probabilities.
#'
#' Use [ffp_probability()] to evaluate event probabilities directly
#' from the weighted scenarios, particularly when verifying views
#' specified with [view_probability()].
#'
#' Kernel density estimation requires variation in the scenario values.
#' Use a histogram to visualize a constant variable.
#'
#' @section Statistics and quantiles:
#'
#' When `show_info = TRUE`, the plot reports the number of scenarios
#' and the weighted descriptive statistics of the variable under each
#' selected probability distribution. These statistics correspond to
#' those computed by [ffp_stats()].
#'
#' The `statistics` and `quantiles` arguments add vertical segments
#' identifying selected characteristics of each distribution.
#'
#' * `"mean"` identifies the weighted arithmetic mean.
#' * `"median"` identifies the weighted quantile at level 0.50.
#' * `quantiles` identifies the weighted quantiles at the supplied levels.
#'
#' Quantiles follow the discrete empirical definition used by
#' [ffp_quantile()], without interpolation between scenario values.
#'
#' All statistics and quantiles are computed directly from the scenario
#' values and their associated probabilities. Their horizontal positions
#' are therefore independent of the number of histogram intervals,
#' the kernel bandwidth and the selected graphical representation.
#'
#' Vertical segments extend from zero to the corresponding histogram
#' mass or estimated kernel density.
#'
#' @return A `ggplot` object that can be customized using standard
#'   ggplot2 layers, scales, labels and themes.
#'
#' @seealso
#' [ffp_plot_probabilities()] for individual scenario probabilities.
#'
#' [ffp_probability()] for computing the probability of an event.
#'
#' [ffp_mean()], [ffp_median()] and [ffp_quantile()] for evaluating
#' the statistics highlighted in the plot.
#'
#' [ffp_stats()] for weighted descriptive statistics.
#'
#' [ffp_risk()] for tail risk measures.
#'
#' [theme_ffp()] and [scale_colour_ffp()] for customizing the appearance
#' of the plot.
#'
#' @export
#'
#' @examples
#' library(ggplot2)
#'
#' # Inflation persistence risk ------------------------------------------
#'
#' # An economist is assessing the risk that inflation remains elevated
#' # over the next twelve months.
#' #
#' # Consider three possible macroeconomic regimes, each associated
#' # with a different level of expected inflation and uncertainty.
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
#' # Inspecting the prior distribution ----------------------------------
#'
#' # Assign equal probability to each simulated scenario.
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Express inflation rates as percentages throughout the analysis.
#'
#' inflation_axis <- scale_x_continuous(
#'   name = "Twelve-month inflation",
#'   labels = scales::label_percent(accuracy = 0.1)
#' )
#'
#' # The prior distribution reflects the three underlying regimes,
#' # with most probability concentrated around the baseline outlook.
#'
#' ffp_plot_distribution(
#'   model,
#'   feature = "inflation",
#'   show_info = FALSE
#' ) +
#'   inflation_axis +
#'   labs(
#'     title = "Prior distribution of inflation"
#'   ) +
#'   theme_ffp() +
#'   scale_colour_ffp()
#'
#' # Incorporating a view on inflation persistence -----------------------
#'
#' # The economist believes that persistent inflationary pressures
#' # are more likely than suggested by the prior distribution and
#' # assigns a 40% probability to twelve-month inflation exceeding 5.5%.
#'
#' fit <- model |>
#'   ffp_view(
#'     view_probability(inflation > 0.055, target = 0.40)
#'   ) |>
#'   ffp_fit()
#'
#' # Mark the inflation threshold associated with the view.
#'
#' inflation_threshold <- geom_vline(
#'   xintercept = 0.055,
#'   linetype = "dashed",
#'   colour = "grey40"
#' )
#'
#' # Under full confidence, scenarios above the threshold receive
#' # greater probability at the expense of lower inflation outcomes.
#'
#' ffp_plot_distribution(
#'   fit,
#'   feature = "inflation"
#' ) +
#'   inflation_axis +
#'   inflation_threshold +
#'   theme_ffp() +
#'   scale_colour_ffp()
#'
#' # Accounting for uncertainty in the inflation outlook -----------------
#'
#' # Assign 60% confidence to the economist's assessment.
#'
#' pooled <- ffp_opinion_pooling(fit, confidence = 0.60)
#'
#' # Evaluate the probability of inflation exceeding 5.5% directly
#' # from the weighted scenarios.
#'
#' ffp_probability(
#'   pooled,
#'   high_inflation = inflation > 0.055
#' )
#'
#' # The probability of inflation exceeding 5.5% increases from
#' # approximately 13.4% under the prior to 40.0% under full confidence.
#' # With partial confidence, the posterior probability is 29.4%.
#'
#' # Examining expected inflation and the upper tail ---------------------
#'
#' # Compare the prior and posterior distributions using 50 common
#' # intervals. Highlight expected inflation and the 95th percentile.
#' ffp_plot_distribution(
#'   pooled,
#'   feature = "inflation",
#'   distributions = c("prior", "posterior"),
#'   bins = 50,
#'   statistics = "mean",
#'   quantiles = 0.95
#' ) +
#'   inflation_axis +
#'   labs(
#'     title = "Inflation persistence risk"
#'   ) +
#'   theme_ffp() +
#'   scale_colour_ffp()
#'
#' # Quantify the changes highlighted by the vertical segments.
#'
#' ffp_mean(
#'   pooled,
#'   inflation
#' )
#'
#' ffp_quantile(
#'   pooled,
#'   inflation,
#'   level = 0.95
#' )
#'
#' # Expected inflation increases from approximately 4.06% to 4.54%,
#' # while the 95th percentile increases from 6.90% to 7.36%.
#' #
#' # A single view on the probability of elevated inflation affects
#' # both the central tendency and the upper tail of the distribution.
#'
#' # Comparing weighted kernel densities ---------------------------------
#'
#' # Examine how the relative importance of the inflation regimes
#' # changes across the three probability distributions.
#' #
#' # All curves use the same bandwidth and evaluation grid.
#' ffp_plot_distribution(
#'   pooled,
#'   feature = "inflation",
#'   type = "density"
#' ) +
#'   inflation_axis +
#'   theme_ffp() +
#'   scale_colour_ffp(palette = "institutional")
#'
#' # Display each distribution in a separate panel to examine the
#' # movement of the mean and the 95th percentile more closely.
#' #
#' # The statistical markers retain their original values when
#' # switching from histograms to kernel density estimates.
#' ffp_plot_distribution(
#'   pooled,
#'   feature = "inflation",
#'   type = "density",
#'   statistics = "mean",
#'   quantiles = 0.95,
#'   facet = TRUE,
#'   show_info = FALSE
#' ) +
#'   inflation_axis +
#'   labs(
#'     title = "Inflation persistence risk"
#'   ) +
#'   theme_ffp() +
#'   scale_colour_ffp()
#'
#' # Customizing the plot for a macroeconomic research report ------------
#'
#' # Highlight the change in inflation persistence risk using the
#' # empirical event probabilities computed above.
#' ffp_plot_distribution(
#'   pooled,
#'   feature = "inflation",
#'   distributions = c("prior", "posterior"),
#'   type = "density",
#'   show_info = FALSE
#' ) +
#'   aes(linetype = distribution) +
#'   scale_linetype_manual(
#'     name = NULL,
#'     values = c(
#'       prior = "dotted",
#'       posterior = "solid"
#'     ),
#'     labels = c(
#'       prior = "Prior",
#'       posterior = "Posterior"
#'     )
#'   ) +
#'   inflation_axis +
#'   inflation_threshold +
#'   labs(
#'     title = "Inflation persistence risk",
#'     subtitle = paste(
#'       "Probability of inflation above 5.5%:",
#'       "13.4% under the prior and 29.4% under the posterior."
#'     ),
#'     caption = "Source: Simulated inflation scenarios"
#'   ) +
#'   theme_ffp() +
#'   scale_colour_ffp()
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

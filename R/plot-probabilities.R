#' Plot Scenario Probabilities
#'
#' Visualize the probability assigned to each scenario and compare how
#' scenario weights change across probability distributions.
#'
#' @param object An [ffp_model()] object with an assigned prior, an
#'   [ffp_fit()] object or an [ffp_opinion_pooling()] object.
#' @param distributions An optional character vector selecting the
#'   distributions to display. Available values are `"prior"`,
#'   `"full_confidence"` and `"posterior"`. When `NULL`, all available
#'   distributions are displayed. The order of the supplied values
#'   determines the order of the panels.
#' @param facet A logical value indicating whether to display distributions
#'   in separate panels (`TRUE`) or overlay them in a single panel
#'   (`FALSE`). Defaults to `TRUE`.
#' @param show_info A logical value indicating whether to display the
#'   number of scenarios, the effective number of scenarios (ENS) and
#'   summary statistics of the individual scenario probabilities.
#'   Defaults to `TRUE`.
#' @param ... Additional arguments. Currently unused.
#'
#' @section Scenario probabilities:
#'
#' Consider a set of \eqn{N} scenarios with associated probabilities:
#'
#' \deqn{
#'   \boldsymbol{p} = (p_1, \ldots, p_N)^\top
#' }
#'
#' Each probability distribution satisfies:
#'
#' \deqn{
#'   p_i \geq 0
#'   \qquad
#'   \sum_{i=1}^{N} p_i = 1
#' }
#'
#' Incorporating views changes the probabilities assigned to the
#' scenarios while preserving their observed values. Scenarios that
#' receive greater probability become more influential in subsequent
#' calculations, including expected returns, risk measures and portfolio
#' allocations.
#'
#' `ffp_plot_probabilities()` displays the individual probabilities
#' \eqn{p_i}, allowing users to identify which scenarios gain or lose
#' probability and assess how concentrated a distribution becomes
#' after incorporating views.
#'
#' When a complete, unique temporal index is available, probabilities
#' are plotted against their corresponding dates. Otherwise, the
#' horizontal axis represents scenario positions. Lines connect
#' consecutive observations to facilitate visual comparisons without
#' implying interpolation between scenarios.
#'
#' @section Comparing distributions:
#'
#' The available probability distributions depend on the modeling stage.
#'
#' * An `ffp_model` displays the prior probabilities.
#' * An `ffp_fit` also includes the probabilities implied by the views
#'   under full confidence.
#' * An `ffp_opinion_pool` additionally includes the confidence-weighted
#'   posterior probabilities.
#'
#' For a single set of views, partial confidence produces a posterior
#' distribution whose individual probabilities lie between their prior
#' and full-confidence counterparts. Increasing confidence places
#' greater weight on the probabilities implied by the views.
#'
#' Separate panels share a common probability scale, facilitating
#' comparisons of the shape and concentration of each distribution.
#' Overlaying distributions with `facet = FALSE` makes it easier to
#' identify the scenarios most affected by the views.
#'
#' Use [ffp_plot_distribution()] to examine how these changes in
#' scenario probabilities affect the distribution of a particular
#' variable or portfolio return.
#'
#' @section Summary information:
#'
#' When `show_info = TRUE`, the plot reports the number of scenarios
#' and the following statistics for each selected distribution:
#'
#' * **ENS**: the effective number of scenarios, which measures the
#'   degree of diversification of the probability distribution.
#' * **Mean**: the arithmetic mean of the scenario probabilities.
#' * **Median**: the median of the scenario probabilities.
#' * **SD**: the sample standard deviation of the scenario probabilities.
#'
#' Since scenario probabilities sum to one, their arithmetic mean is
#' identical across distributions defined over the same set of scenarios:
#'
#' \deqn{
#'   \bar{p}
#'   = \frac{1}{N}\sum_{i=1}^{N} p_i
#'   = \frac{1}{N}
#' }
#'
#' This value corresponds to the probability assigned to each scenario
#' under a uniform distribution and provides a natural reference for
#' identifying scenarios with relatively high or low probabilities.
#'
#' Changes in the median, standard deviation and ENS provide additional
#' information about how probability is distributed across scenarios.
#' In particular, a lower ENS indicates that probability is concentrated
#' among fewer effective scenarios.
#'
#' These statistics describe the scenario probabilities themselves.
#' Use [ffp_stats()] to examine the corresponding statistics of the
#' underlying scenario variables.
#'
#' @return A `ggplot` object that can be customized using standard
#'   ggplot2 layers, scales, labels and themes.
#'
#' @seealso
#' [ffp_probabilities()] for extracting individual scenario probabilities.
#'
#' [ffp_probability()] for computing the probability of an event.
#'
#' [ffp_ens()] for the effective number of scenarios.
#'
#' [ffp_opinion_pooling()] for incorporating partial confidence in views.
#'
#' [ffp_plot_distribution()] for weighted histograms and density plots.
#'
#' [theme_ffp()] and [scale_colour_ffp()] for customizing the appearance
#' of the plot.
#'
#' @export
#'
#' @examples
#' library(ggplot2)
#'
#' # Natural gas storage withdrawals --------------------------------------
#'
#' # An energy analyst is assessing the risk of unusually large
#' # withdrawals from natural gas storage during the winter.
#' #
#' # Consider 24 hypothetical weekly withdrawals, measured in
#' # billion cubic feet (Bcf).
#'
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
#' # Give greater weight to recent observations using an exponential
#' # decay prior with a half-life of 12 weeks.
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_exp_decay(half_life = 12))
#'
#' ffp_plot_probabilities(model) +
#'   theme_ffp() +
#'   scale_colour_ffp()
#'
#' # Incorporating a colder winter outlook -------------------------------
#'
#' # The analyst expects colder weather to increase heating demand
#' # and assigns a 30% probability to weekly withdrawals exceeding
#' # 150 Bcf.
#'
#' fit <- model |>
#'   ffp_view(
#'     view_probability(withdrawal > 150, target = 0.30)
#'   ) |>
#'   ffp_fit()
#'
#' # Only three historical scenarios exhibit withdrawals above 150 Bcf.
#' # These scenarios receive greater probability under full confidence,
#' # producing three distinct peaks in the probability distribution.
#'
#' ffp_plot_probabilities(fit) +
#'   theme_ffp() +
#'   scale_colour_ffp()
#'
#' # Accounting for uncertainty in the forecast -------------------------
#'
#' # Assign 50% confidence to the analyst's assessment.
#'
#' pooled <- ffp_opinion_pooling(fit, confidence = 0.50)
#'
#' # Compare the three distributions on a common probability scale.
#' # Partial confidence moderates the increase in probability assigned
#' # to scenarios with unusually large withdrawals.
#'
#' ffp_plot_probabilities(pooled) +
#'   theme_ffp() +
#'   scale_colour_ffp()
#'
#' # Overlay the prior and posterior to identify the weeks most
#' # affected by the revised outlook.
#'
#' ffp_plot_probabilities(
#'   pooled,
#'   distributions = c("prior", "posterior"),
#'   facet = FALSE
#' ) +
#'   theme_ffp() +
#'   scale_colour_ffp(palette = "institutional")
#'
#' # Quantifying the change in withdrawal risk --------------------------
#'
#' # Aggregate the probabilities of all scenarios in which weekly
#' # withdrawals exceed 150 Bcf.
#'
#' ffp_probability(
#'   pooled,
#'   large_withdrawal = withdrawal > 150
#' )
#'
#' # The probability of a large withdrawal increases from approximately
#' # 9.1% under the prior to 30.0% under full confidence.
#' # With 50% confidence, the posterior probability is approximately
#' # 19.6%.
#'
#' # Customizing the plot for a research report -------------------------
#'
#' ffp_plot_probabilities(
#'   pooled,
#'   facet = FALSE,
#'   show_info = FALSE
#' ) +
#'   aes(linetype = distribution) +
#'   scale_colour_ffp() +
#'   scale_linetype_manual(
#'     name = NULL,
#'     values = c(
#'       prior = "dotted",
#'       full_confidence = "dashed",
#'       posterior = "solid"
#'     ),
#'     labels = c(
#'       prior = "Prior",
#'       full_confidence = "Full confidence",
#'       posterior = "Posterior"
#'     )
#'   ) +
#'   labs(
#'     title = "Natural gas storage withdrawals",
#'     subtitle = paste(
#'       "The probability of withdrawals above 150 Bcf",
#'       "increases from 9.1% to 19.6%"
#'     ),
#'     caption = "Source: Hypothetical weekly withdrawals"
#'   ) +
#'   theme_ffp()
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
        ggplot2::vars(.data$distribution),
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

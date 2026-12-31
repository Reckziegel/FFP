#' Plot Flexible Probabilities
#'
#' Visualize the probability assigned to each scenario or compare
#' two probability distributions over the same set of scenarios.
#'
#' @param object An `ffp` probability vector.
#' @param x An `ffp` probability vector.
#' @param color A logical value indicating whether scenario probabilities
#'   should be mapped to a continuous colour scale. Defaults to `TRUE`.
#'   Applies only when `prior = NULL`.
#' @param prior An optional `ffp` object or numeric probability vector
#'   representing the prior distribution. Must contain non-negative
#'   probabilities summing to one and have the same length and scenario
#'   ordering as `object`.
#' @param facet A logical value indicating whether to display the prior
#'   and posterior probabilities in separate panels (`TRUE`) or overlay
#'   them in a single panel (`FALSE`). Defaults to `FALSE`.
#'   Applies only when `prior` is supplied.
#' @param show_info A logical value indicating whether to display the
#'   number of scenarios, the effective number of scenarios (ENS) and
#'   summary statistics of the individual scenario probabilities.
#'   Defaults to `TRUE`.
#' @param ... For `plot()`, arguments passed to `autoplot()`.
#'   For `autoplot()`, additional arguments are not supported.
#'
#' @section Summary information:
#'
#' When `show_info = TRUE`, the plot reports the number of scenarios
#' and the following statistics for each distribution:
#'
#' * **ENS**: the effective number of scenarios, computed using [ens()].
#' * **Mean**: the arithmetic mean of the scenario probabilities.
#' * **Median**: the median of the scenario probabilities.
#' * **SD**: the sample standard deviation of the scenario probabilities.
#'
#' Since scenario probabilities sum to one, their arithmetic mean is
#' identical across distributions defined over the same set of
#' \eqn{N} scenarios:
#'
#' \deqn{
#'   \bar{p}
#'   = \frac{1}{N}\sum_{i=1}^{N} p_i
#'   = \frac{1}{N}
#' }
#'
#' Changes in the median, standard deviation and ENS provide additional
#' information about how probability is distributed across scenarios.
#' In particular, a lower ENS indicates greater probability concentration.
#'
#' These statistics describe the scenario probabilities themselves
#' rather than the underlying scenario variables.
#'
#' @section Lifecycle:
#'
#' `r lifecycle::badge("superseded")`
#'
#' These methods are retained for backward compatibility with the
#' vector-based workflow. For new applications, use
#' [ffp_plot_probabilities()] to visualize scenario probabilities
#' directly from a flexible probability model, fitted result or
#' opinion pool.
#'
#' @return `autoplot()` returns a `ggplot` object that can be customized
#'   using standard ggplot2 layers, scales, labels and themes.
#'   `plot()` displays the graph and returns it invisibly.
#'
#' @seealso
#' [ffp_plot_probabilities()] for model-based probability plots.
#'
#' [ffp_plot_distribution()] for weighted histograms and density plots.
#'
#' [ens()] and [ffp_ens()] for the effective number of scenarios.
#'
#' [theme_ffp()] and [scale_colour_ffp()] for graphical customization.
#'
#' @importFrom ggplot2 autoplot
#' @importFrom rlang .data
#' @rdname autoplot
#' @export
#'
#' @examples
#' library(ggplot2)
#'
#' # Commodity portfolio -------------------------------------------------
#'
#' # Consider 12 hypothetical monthly returns on a commodity portfolio,
#' # ordered from the lowest to the highest return.
#' returns <- c(
#'   -0.12, -0.08, -0.05, -0.03, -0.01,
#'   0.00, 0.01, 0.02, 0.04, 0.06,
#'   0.08, 0.10
#' )
#'
#' n <- length(returns)
#'
#' # Assign equal probability to all scenarios.
#' prior <- as_ffp(rep(1 / n, n))
#'
#' # Suppose an analyst expects a monthly return of -2%.
#' posterior <- entropy_pooling(
#'   p = prior,
#'   Aeq = rbind(
#'     rep(1, n),
#'     returns
#'   ),
#'   beq = c(1, -0.02)
#' )
#'
#' # Visualizing individual probabilities --------------------------------
#'
#' # Inspect the updated scenario probabilities.
#' autoplot(posterior)
#'
#' # Use darker shades for scenarios with higher probabilities.
#' autoplot(posterior) +
#'   theme_ffp() +
#'   scale_colour_ffp_gradient(
#'     breaks = c(0.05, 0.10, 0.15),
#'     labels = scales::label_percent()
#'   )
#'
#' # Display a monochromatic probability line.
#' autoplot(posterior, color = FALSE) +
#'   theme_ffp()
#'
#' # Display the plot directly without summary information.
#' plot(
#'   posterior,
#'   color = FALSE,
#'   show_info = FALSE
#' )
#'
#' # Comparing prior and posterior probabilities -------------------------
#'
#' # The negative return expectation increases the probabilities
#' # assigned to scenarios with lower returns.
#' autoplot(posterior, prior = prior) +
#'   theme_ffp() +
#'   scale_colour_ffp()
#'
#' # Display the distributions in separate panels.
#' autoplot(
#'   posterior,
#'   prior = prior,
#'   facet = TRUE
#' ) +
#'   theme_ffp() +
#'   scale_colour_ffp(palette = "institutional")
#'
#' # Modern API ----------------------------------------------------------
#'
#' # Express the same view using the model-based workflow.
#' scenarios <- data.frame(commodity = returns)
#'
#' fit <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform()) |>
#'   ffp_view(
#'     view_mean(commodity, target = -0.02)
#'   ) |>
#'   ffp_fit()
#'
#' # The full-confidence distribution corresponds to the posterior
#' # probabilities obtained directly from entropy_pooling().
#' ffp_plot_probabilities(fit) +
#'   theme_ffp() +
#'   scale_colour_ffp()
autoplot.ffp <- function(
    object,
    color = TRUE,
    prior = NULL,
    ...,
    facet = FALSE,
    show_info = TRUE
) {
  rlang::check_dots_empty()

  validate_probability_plot_facet(facet)

  if (!rlang::is_bool(color)) {
    cli::cli_abort(
      "{.arg color} must be either TRUE or FALSE."
    )
  }

  weights <- as.numeric(
    vctrs::vec_data(object)
  )

  if (!length(weights)) {
    cli::cli_abort(
      "{.arg object} must contain at least one probability."
    )
  }

  if (!is.null(prior)) {
    return(
      ffp_compare_probabilities(
        weights = weights,
        prior = prior,
        facet = facet,
        show_info = show_info
      )
    )
  }

  info <- ffp_plot_info(
    probabilities = list(object),
    show_info = show_info
  )

  data <- tibble::tibble(
    id = seq_along(weights),
    probability = weights
  )

  plot <- ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = .data$id,
      y = .data$probability,
      group = 1
    )
  )

  if (color) {
    plot <- plot +
      ggplot2::aes(
        colour = .data$probability
      ) +
      ggplot2::labs(
        colour = "Probability"
      )
  }

  if (length(weights) == 1L) {
    plot <- plot +
      ggplot2::geom_point()
  } else {
    plot <- plot +
      ggplot2::geom_line(
        linewidth = 0.45
      )
  }

  plot +
    ggplot2::scale_y_continuous(
      labels = scales::label_percent(),
      limits = c(0, NA),
      expand = ggplot2::expansion(
        mult = c(0.02, 0.08)
      )
    ) +
    ggplot2::labs(
      title = "Scenario probabilities",
      subtitle = info$subtitle,
      x = "Scenario",
      y = "Probability"
    )
}


# Probability comparison --------------------------------------------------

ffp_compare_probabilities <- function(
    weights,
    prior,
    facet,
    show_info
) {
  if (is_ffp(prior)) {
    prior <- vctrs::vec_data(prior)
  }

  if (
    !is.numeric(prior) ||
    !is.null(dim(prior)) ||
    any(!is.finite(prior)) ||
    any(prior < 0) ||
    abs(sum(prior) - 1) > 1e-8
  ) {
    cli::cli_abort(
      paste(
        "{.arg prior} must be a non-negative probability vector",
        "summing to one."
      )
    )
  }

  if (length(prior) != length(weights)) {
    cli::cli_abort(
      "{.arg prior} and {.arg object} must have the same length."
    )
  }

  probabilities <- tibble::tibble(
    scenario = seq_along(weights),
    index = NA_real_,
    prior = as.numeric(prior),
    posterior = weights
  )

  data <- ffp_probability_plot_data(
    probabilities = probabilities,
    distributions = c("prior", "posterior")
  )

  ffp_probability_plot(
    data = data,
    facet = facet,
    show_info = show_info
  )
}


# Base plotting interface -------------------------------------------------

#' @rdname autoplot
#' @importFrom graphics plot
#' @exportS3Method
plot.ffp <- function(x, ...) {
  plot <- ggplot2::autoplot(x, ...)

  print(plot)

  invisible(plot)
}

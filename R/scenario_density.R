#' Plot Scenario Distributions
#'
#' Compare the distribution of a scenario variable under uniform and
#' flexible probabilities using bootstrap resampling.
#'
#' @param x A numeric vector of scenario values.
#' @param p An `ffp` probability vector with one probability per scenario.
#' @param n A positive integer specifying the number of bootstrap draws
#'   per distribution. Defaults to `10000`.
#'
#' @details
#' Both functions use [bootstrap_scenarios()] to resample observations
#' with replacement under uniform probabilities and the flexible
#' probabilities supplied in `p`.
#'
#' `scenario_density()` displays kernel density estimates, while
#' `scenario_histogram()` displays histograms of the resampled values.
#'
#' Dashed vertical lines indicate sample means. In density plots,
#' points indicate sample medians and horizontal intervals represent
#' the central 95% of each bootstrap sample. Results may vary across
#' calls due to random resampling. Increasing `n` reduces Monte Carlo
#' variability. Use [set.seed()] for reproducibility.
#'
#' @section Lifecycle:
#'
#' `r lifecycle::badge("superseded")`
#'
#' These functions are retained for backward compatibility.
#' For new applications, use [ffp_plot_distribution()] to visualize
#' distributions directly from scenario values and their associated
#' probabilities without bootstrap resampling.
#'
#' @return A `ggplot` object.
#'
#' @seealso
#' [bootstrap_scenarios()] for resampling scenarios under flexible
#' probabilities.
#'
#' [ffp_plot_distribution()] for weighted histograms and kernel
#' density estimates.
#'
#' @export
#'
#' @examples
#' # Daily log returns on the German stock market.
#' x <- diff(log(EuStockMarkets))[, 1]
#'
#' # Legacy API ----------------------------------------------------------
#'
#' # Assign greater probability to recent observations.
#' p <- exp_decay(x, 0.005)
#'
#' set.seed(123)
#'
#' scenario_density(x, p)
#' scenario_histogram(x, p)
#'
#' # Modern API ----------------------------------------------------------
#'
#' # Associate the same flexible probabilities with the original returns.
#' model <- ffp_model(data.frame(dax = as.numeric(x))) |>
#'   ffp_prior(prior_custom(as.numeric(p)))
#'
#' # Estimate the weighted density without bootstrap resampling.
#' ffp_plot_distribution(
#'   model,
#'   feature = "dax",
#'   type = "density"
#' ) +
#'   theme_ffp() +
#'   scale_colour_ffp()
scenario_density <- function(x, p, n = 10000) {
  if (!is_ffp(p)) {
    cli::cli_abort("{.arg p} must be an {.cls ffp} object.")
  }

  assert_is_positive_integer(n)
  assert_is_equal_size(x, p)

  size <- vctrs::vec_size(x)
  uniform <- as_ffp(rep(1 / size, size))

  flexible_draws <- bootstrap_scenarios(x, p, n)[[1L]]
  uniform_draws <- bootstrap_scenarios(x, uniform, n)[[1L]]

  draws <- tibble::tibble(
    value = c(as.numeric(uniform_draws), as.numeric(flexible_draws)),
    distribution = factor(
      rep(c("Uniform", "Flexible"), each = n),
      levels = c("Uniform", "Flexible")
    )
  )

  means <- dplyr::summarise(
    draws,
    average = mean(.data$value),
    .by = "distribution"
  )

  palette <- ffp_colour_palette("classic")

  colours <- c(
    Uniform = palette[["prior"]],
    Flexible = palette[["posterior"]]
  )

  ggplot2::ggplot(
    draws,
    ggplot2::aes(
      x = .data$value,
      fill = .data$distribution,
      colour = .data$distribution
    )
  ) +
    ggdist::stat_slab(
      alpha = 0.55,
      scale = 0.9
    ) +
    ggdist::stat_pointinterval(
      point_interval = ggdist::median_qi,
      .width = 0.95,
      position = ggplot2::position_dodge(
        width = 0.4,
        preserve = "single"
      ),
      show.legend = FALSE
    ) +
    ggplot2::geom_vline(
      data = means,
      ggplot2::aes(
        xintercept = .data$average,
        colour = .data$distribution
      ),
      linetype = "dashed",
      linewidth = 0.6,
      show.legend = FALSE
    ) +
    ggplot2::scale_colour_manual(
      values = colours
    ) +
    ggplot2::scale_fill_manual(
      values = colours
    ) +
    ggplot2::labs(
      title = "Scenario distributions under flexible probabilities",
      x = "Value",
      y = NULL,
      fill = NULL,
      colour = NULL,
      caption = "Dashed lines indicate sample means."
    ) +
    theme_ffp() +
    ggplot2::theme(
      axis.text.y = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank()
    )
}

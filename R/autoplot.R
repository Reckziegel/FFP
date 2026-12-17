# Autoplot methods --------------------------------------------------------

#' Plot Flexible Probabilities and Scenario Distributions
#'
#' Visualize scenario probabilities or the distribution of a selected
#' variable under flexible probabilities.
#'
#' @param object An [ffp_model()] object with an assigned prior,
#'   an [ffp_fit()] object, or an [ffp_opinion_pooling()] object.
#' @param feature An optional character string identifying the numeric
#'   scenario variable to plot. When `NULL`, individual scenario
#'   probabilities are displayed.
#' @param bins An optional positive integer specifying the number of
#'   histogram intervals. Available only when a feature is supplied
#'   and the histogram representation is selected.
#' @param ... Additional arguments passed to [ffp_plot_probabilities()]
#'   or [ffp_plot_distribution()].
#'
#' @details
#' When `feature` is omitted, `autoplot()` displays the probabilities
#' assigned to individual scenarios. Supplying a feature displays
#' its weighted distribution.
#'
#' The available distributions depend on the modeling stage:
#'
#' - An `ffp_model` displays the prior distribution.
#' - An `ffp_fit` also includes the full-confidence posterior.
#' - An `ffp_opinion_pool` additionally includes the
#'   confidence-weighted posterior.
#'
#' Use `type = "density"` to display a weighted kernel density
#' instead of the default histogram.
#'
#' Probability vectors of class `ffp`, including those returned by
#' [entropy_pooling()], can also be plotted directly with
#' `autoplot()`.
#'
#' @section Model-based workflow:
#'
#' When working with flexible probability models, you can pass
#' the model, fitted object, or opinion pool directly to `autoplot()`.
#'
#' This workflow allows you to compare probability distributions
#' across modeling stages without extracting probability vectors
#' manually.
#'
#' See [ffp_plot_probabilities()] and [ffp_plot_distribution()]
#' for additional visualization options.
#'
#' @return A `ggplot` object.
#'
#' @seealso
#' [ffp_plot_probabilities()] for individual scenario probabilities.
#'
#' [ffp_plot_distribution()] for weighted histograms and densities.
#'
#' [ffp_probabilities()] for the underlying probability distributions.
#'
#' @importFrom ggplot2 autoplot
#' @export
#'
#' @examples
#' library(ggplot2)
#'
#' # Simulate monthly equity and government bond returns
#' set.seed(123)
#'
#' n <- 500
#'
#' growth <- rnorm(n)
#'
#' scenarios <- data.frame(
#'   equity = 0.008 + 0.035 * growth + rnorm(n, sd = 0.025),
#'   bonds = 0.004 - 0.010 * growth + rnorm(n, sd = 0.012)
#' )
#'
#' # Assign greater importance to recent observations
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_exp_decay(half_life = 100))
#'
#' # Inspect the prior probabilities
#' autoplot(model)
#'
#' # Inspect the implied distribution of equity returns
#' autoplot(model, feature = "equity", type = "density")
#'
#' # Suppose an investor expects weaker equity performance
#' fit <- model |>
#'   ffp_view(
#'     view_mean(equity, target = -0.01)
#'   ) |>
#'   ffp_fit()
#'
#' # Examine how scenario probabilities change
#' autoplot(fit)
#'
#' # Compare the prior and full-confidence distributions
#' autoplot(fit, feature = "equity", type = "density")
#'
#' # Assign 60% confidence to the investor's assessment
#' pooled <- ffp_opinion_pooling(fit, confidence = 0.60)
#'
#' autoplot(pooled)
#'
#' # Compare expected equity returns across distributions
#' autoplot(
#'   pooled,
#'   feature = "equity",
#'   type = "density",
#'   statistics = "mean"
#' )
#'
#' # Examine the implications for government bond returns
#' autoplot(
#'   pooled,
#'   feature = "bonds",
#'   distributions = c("prior", "posterior"),
#'   bins = 50
#' )
#'
#' # Probability vectors can also be plotted directly
#' p <- as_ffp(c(0.10, 0.15, 0.25, 0.20, 0.30))
#'
#' autoplot(p)
autoplot.ffp_model <- function(
    object,
    feature = NULL,
    bins = NULL,
    ...
) {
  autoplot_ffp_object(
    object = object,
    feature = feature,
    bins = bins,
    ...
  )
}


#' @rdname autoplot.ffp_model
#' @export
autoplot.ffp_fit <- function(
    object,
    feature = NULL,
    bins = NULL,
    ...
) {
  autoplot_ffp_object(
    object = object,
    feature = feature,
    bins = bins,
    ...
  )
}


#' @rdname autoplot.ffp_model
#' @export
autoplot.ffp_opinion_pool <- function(
    object,
    feature = NULL,
    bins = NULL,
    ...
) {
  autoplot_ffp_object(
    object = object,
    feature = feature,
    bins = bins,
    ...
  )
}


# Plot dispatch -----------------------------------------------------------

autoplot_ffp_object <- function(
    object,
    feature,
    bins,
    ...
) {
  if (is.null(feature)) {
    if (!is.null(bins)) {
      cli::cli_abort(
        "Supply {.arg feature} to use {.arg bins}."
      )
    }

    return(
      ffp_plot_probabilities(
        object = object,
        ...
      )
    )
  }

  ffp_plot_distribution(
    object = object,
    feature = feature,
    bins = bins,
    ...
  )
}

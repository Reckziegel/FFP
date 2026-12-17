#' Colour scales for flexible probabilities
#'
#' Assign consistent colours to probability distributions or use a blue
#' gradient to highlight differences in scenario probabilities.
#'
#' @param palette A character string specifying the colour palette.
#'   Either `"classic"` (default) or `"institutional"`.
#' @param ... Additional arguments passed to
#'   [ggplot2::scale_colour_manual()] or
#'   [ggplot2::scale_colour_gradient()].
#' @param labels A character vector or function specifying the legend
#'   labels for the probability distributions.
#' @param low,high Colours for the lowest and highest probabilities.
#'
#' @details
#' `scale_colour_ffp()` assigns a fixed colour to each distribution.
#' Colours remain consistent when only a subset of distributions is shown.
#'
#' Both palettes use grey for the prior distribution.
#'
#' * `"classic"` uses blue for full confidence and gold for the posterior.
#' * `"institutional"` uses blue for full confidence and green for the
#'   posterior.
#'
#' `scale_colour_ffp_gradient()` maps individual scenario probabilities
#' to a continuous colour scale. Higher probabilities receive darker
#' shades of blue.
#'
#' @return A ggplot2 colour scale.
#'
#' @seealso [theme_ffp()]
#'
#' @export
#'
#' @examples
#' library(ggplot2)
#'
#' weights <- data.frame(
#'   scenario = rep(1:5, 3),
#'   distribution = rep(
#'     c("prior", "full_confidence", "posterior"),
#'     each = 5
#'   ),
#'   probability = c(
#'     0.20, 0.20, 0.20, 0.20, 0.20,
#'     0.05, 0.10, 0.15, 0.30, 0.40,
#'     0.11, 0.14, 0.17, 0.26, 0.32
#'   )
#' )
#'
#' p <- ggplot(weights, aes(scenario, probability, colour = distribution)) +
#'   geom_line() +
#'   geom_point() +
#'   scale_y_continuous(labels = scales::label_percent()) +
#'   labs(
#'     x = "Scenario",
#'     y = "Probability",
#'     colour = NULL
#'   ) +
#'   theme_ffp()
#'
#' # Classic palette
#' p + scale_colour_ffp()
#'
#' # Institutional palette
#' p + scale_colour_ffp(palette = "institutional")
#'
#' # Highlight scenarios with higher probabilities
#' posterior <- subset(weights, distribution == "posterior")
#'
#' ggplot(posterior, aes(scenario, probability, colour = probability)) +
#'   geom_point(size = 3) +
#'   scale_y_continuous(labels = scales::label_percent()) +
#'   scale_colour_ffp_gradient(labels = scales::label_percent()) +
#'   theme_ffp()
scale_colour_ffp <- function(
    palette = c("classic", "institutional"),
    ...,
    labels = ffp_colour_labels()
) {
  palette <- match.arg(palette)

  ggplot2::scale_colour_manual(
    values = ffp_colour_palette(palette),
    labels = labels,
    ...
  )
}


#' @rdname scale_colour_ffp
#' @export
scale_color_ffp <- scale_colour_ffp


#' @rdname scale_colour_ffp
#' @export
scale_colour_ffp_gradient <- function(
    ...,
    low = "#93C5FD",
    high = "#153E91"
) {
  ggplot2::scale_colour_gradient(
    low = low,
    high = high,
    ...
  )
}


#' @rdname scale_colour_ffp
#' @export
scale_color_ffp_gradient <- scale_colour_ffp_gradient


# Internal helpers --------------------------------------------------------


ffp_colour_palette <- function(palette) {
  switch(
    palette,
    classic = c(
      prior = "#737373",
      full_confidence = "#0068B5",
      posterior = "#F2A900"
    ),
    institutional = c(
      prior = "#737373",
      full_confidence = "#2980B9",
      posterior = "#16A085"
    )
  )
}


ffp_colour_labels <- function() {
  c(
    prior = "Prior",
    full_confidence = "Full confidence",
    posterior = "Posterior"
  )
}

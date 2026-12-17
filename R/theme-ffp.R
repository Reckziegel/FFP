#' A minimal theme for flexible probability plots
#'
#' Use a white background, light grid lines, and left-aligned facet labels.
#'
#' @param base_size Base font size in points.
#' @param base_family Font family used throughout the plot.
#'
#' @return A complete ggplot2 theme.
#'
#' @seealso [scale_colour_ffp()] for probability distribution colours.
#'
#' @export
#'
#' @examples
#' library(ggplot2)
#'
#' yields <- data.frame(
#'   maturity = c(1, 2, 5, 10, 20, 30),
#'   yield = c(0.048, 0.045, 0.041, 0.042, 0.044, 0.045)
#' )
#'
#' ggplot(yields, aes(maturity, yield)) +
#'   geom_line() +
#'   geom_point() +
#'   scale_y_continuous(labels = scales::label_percent()) +
#'   labs(
#'     title = "Government bond yield curve",
#'     x = "Maturity (years)",
#'     y = "Yield"
#'   ) +
#'   theme_ffp()
theme_ffp <- function(base_size = 11, base_family = "sans") {
  ggplot2::theme_minimal(
    base_size = base_size,
    base_family = base_family
  ) +
    ggplot2::theme(
      text = ggplot2::element_text(
        colour = "#182537"
      ),
      plot.background = ggplot2::element_rect(
        fill = "white",
        colour = NA
      ),
      plot.title.position = "plot",
      plot.title = ggplot2::element_text(
        face = "bold",
        size = ggplot2::rel(1.27),
        margin = ggplot2::margin(b = 4)
      ),
      plot.subtitle = ggplot2::element_text(
        colour = "#475569",
        margin = ggplot2::margin(b = 10)
      ),
      plot.caption = ggplot2::element_text(
        colour = "#475569",
        size = ggplot2::rel(0.75)
      ),
      axis.title = ggplot2::element_text(
        size = ggplot2::rel(0.91)
      ),
      axis.text = ggplot2::element_text(
        colour = "#475569",
        size = ggplot2::rel(0.82)
      ),
      panel.grid.major = ggplot2::element_line(
        colour = "#E5EAF0"
      ),
      panel.grid.minor = ggplot2::element_blank(),
      strip.background = ggplot2::element_blank(),
      strip.text.x = ggplot2::element_text(
        face = "bold",
        colour = "#182537",
        hjust = 0
      ),
      legend.position = "bottom",
      legend.justification.top = "left",
      legend.box.spacing = grid::unit(6, "pt"),
      legend.title = ggplot2::element_text(
        face = "bold"
      ),
      plot.margin = ggplot2::margin(10, 12, 10, 12)
    )
}

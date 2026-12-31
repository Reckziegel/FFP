#' @rdname scenario_density
#' @export
scenario_histogram <- function(x, p, n = 10000) {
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
    ggdist::stat_histinterval(
      alpha = 0.55,
      breaks = max(1L, round(10 * log(size))),
      outline_bars = TRUE,
      slab_colour = NA,
      show_interval = FALSE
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

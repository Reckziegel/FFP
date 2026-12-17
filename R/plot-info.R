# Plot information --------------------------------------------------------

ffp_plot_info <- function(
    probabilities,
    values = NULL,
    facet = FALSE,
    show_info = TRUE
) {
  if (!is.logical(show_info) || length(show_info) != 1L || is.na(show_info)) {
    cli::cli_abort(
      "{.arg show_info} must be either {.val TRUE} or {.val FALSE}."
    )
  }

  labels <- ffp_colour_labels()

  result <- list(
    subtitle = NULL,
    labels = labels,
    table = NULL
  )

  if (!show_info) {
    return(result)
  }

  if (!is.list(probabilities) || !length(probabilities)) {
    cli::cli_abort(
      "{.arg probabilities} must be a non-empty list."
    )
  }

  keys <- names(probabilities)
  single <- length(probabilities) == 1L

  if ((!single && is.null(keys)) ||
      anyDuplicated(keys) ||
      !all(keys %in% names(labels))) {
    cli::cli_abort(
      "Supply one probability vector per selected distribution."
    )
  }

  n <- length(probabilities[[1L]])

  if (n == 0L ||
      any(lengths(probabilities) != n) ||
      (!is.null(values) && length(values) != n)) {
    cli::cli_abort(
      "All inputs must refer to the same non-empty set of scenarios."
    )
  }

  fields <- lapply(
    probabilities,
    function(p) {
      if (!is_ffp(p)) {
        p <- as_ffp(p)
      }

      if (is.null(values)) {
        ffp_probability_info(p)
      } else {
        ffp_distribution_info(
          ffp_stats(values, p = p)
        )
      }
    }
  )

  result$subtitle <- paste(
    format(n, big.mark = ",", scientific = FALSE),
    if (n == 1L) "scenario" else "scenarios"
  )

  if (single) {
    result$subtitle <- paste(
      c(result$subtitle, fields[[1L]]),
      collapse = "  |  "
    )
  } else if (facet) {
    summaries <- vapply(
      fields,
      paste,
      character(1),
      collapse = "  |  "
    )

    result$labels[keys] <- paste(
      labels[keys],
      summaries,
      sep = "\n"
    )
  } else {
    result$table <- cbind(
      distribution = labels[keys],
      do.call(rbind, fields)
    )
  }

  result
}


# Probability information ------------------------------------------------

ffp_probability_info <- function(p) {
  weights <- vctrs::vec_data(p)

  digits <- max(
    2L,
    ceiling(log10(length(weights)))
  )

  percent <- function(x) {
    if (!is.finite(x)) {
      return("NA")
    }

    if (x > 0 && 100 * x < 10^(-digits)) {
      return(
        sprintf("<%.*f%%", digits, 10^(-digits))
      )
    }

    sprintf("%.*f%%", digits, 100 * x)
  }

  effective <- format(
    round(ens(p), 1),
    big.mark = ",",
    scientific = FALSE
  )

  c(
    ens = paste("ENS", effective),
    mean = paste("Mean", percent(mean(weights))),
    median = paste("Median", percent(stats::median(weights))),
    sd = paste("SD", percent(stats::sd(weights)))
  )
}


# Distribution information -----------------------------------------------

ffp_distribution_info <- function(statistics) {

  number <- function(x) {
    if (!is.finite(x)) {
      return("NA")
    }

    sprintf("%.4g", x)
  }

  c(
    mean = paste("Mean", number(statistics$mean)),
    sd = paste("SD", number(statistics$sd)),
    skewness = paste("Skewness", number(statistics$skewness)),
    excess_kurtosis = paste(
      "Excess kurtosis",
      number(statistics$excess_kurtosis)
    )
  )
}


# Facet labels ------------------------------------------------------------

ffp_info_labeller <- function(labels) {
  force(labels)

  function(data) {
    keys <- as.character(data[[1L]])

    text <- unname(labels[keys])

    lines <- strsplit(
      text,
      "\n",
      fixed = TRUE
    )

    if (all(lengths(lines) == 1L)) {
      return(list(text))
    }

    titles <- lapply(
      lines,
      function(x) {
        bquote(bold(.(x[[1L]])))
      }
    )

    details <- lapply(
      lines,
      function(x) {
        detail <- if (length(x) > 1L) x[[2L]] else ""

        bquote(plain(.(detail)))
      }
    )

    list(titles, details)
  }
}


# Information guide -------------------------------------------------------

ffp_info_guide <- function(
    info,
    family = "sans",
    size = 9,
    colour = "#182537"
) {
  cells <- info$table

  if (is.null(cells)) {
    return(NULL)
  }

  gp <- grid::gpar(
    fontfamily = family,
    fontsize = size,
    col = colour
  )

  width <- function(x) {
    grid::grobWidth(
      grid::textGrob(x, gp = gp)
    )
  }

  gap <- grid::unit(size * 0.6, "pt")
  step <- grid::unit(size * 1.45, "pt")

  height <- nrow(cells) * step

  y <- height - (seq_len(nrow(cells)) - 0.5) * step

  x <- grid::unit(0, "pt")

  parts <- list()

  for (j in seq_len(ncol(cells))) {

    if (j > 1L) {
      x <- x + gap

      separator <- grid::textGrob(
        label = rep("|", nrow(cells)),
        x = x,
        y = y,
        just = "left",
        gp = gp
      )

      parts <- c(parts, list(separator))

      x <- x + width("|") + gap
    }

    column <- cells[, j]

    text <- grid::textGrob(
      label = column,
      x = x,
      y = y,
      just = "left",
      gp = gp
    )

    parts <- c(parts, list(text))

    # Measure each cell using the selected font and graphics device.
    column_width <- do.call(
      grid::unit.pmax,
      lapply(column, width)
    )

    x <- x + column_width
  }

  guide <- ggplot2::guide_custom(
    grob = grid::grobTree(
      children = do.call(grid::gList, parts),
      name = "ffp-info"
    ),
    width = x,
    height = height,
    position = "top",
    theme = ggplot2::theme(
      legend.margin = ggplot2::margin()
    )
  )

  ggplot2::guides(
    ffp_info = guide
  )
}

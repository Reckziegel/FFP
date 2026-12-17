# Distribution statistic labels ------------------------------------------

distribution_plot_statistic_labels <- function(
    statistics,
    quantiles
) {
  statistic_labels <- vapply(
    statistics,
    distribution_plot_statistic_label,
    FUN.VALUE = character(1L),
    USE.NAMES = FALSE
  )

  quantile_labels <- vapply(
    quantiles,
    distribution_plot_quantile_label,
    FUN.VALUE = character(1L),
    USE.NAMES = FALSE
  )

  c(
    statistic_labels,
    quantile_labels
  )
}


distribution_plot_statistic_label <- function(statistic) {
  switch(
    statistic,
    mean = "Mean",
    median = "Median"
  )
}


distribution_plot_quantile_label <- function(probability) {
  percentage <- format(
    100 * probability,
    trim = TRUE,
    scientific = FALSE,
    digits = 6
  )

  paste0(
    percentage,
    "% quantile"
  )
}


# Validation --------------------------------------------------------------

validate_distribution_plot_statistics <- function(
    statistics,
    call = rlang::caller_env()
) {
  if (is.null(statistics)) {
    return(invisible(statistics))
  }

  valid <- is.character(statistics) &&
    is.null(dim(statistics)) &&
    !anyNA(statistics) &&
    all(nzchar(statistics)) &&
    anyDuplicated(statistics) == 0L

  if (!valid) {
    ffp_abort(
      c(
        "{.arg statistics} must contain unique statistic names.",
        "i" = "Supported statistics are {.val mean} and {.val median}."
      ),
      class = "ffp_error_invalid_plot_statistics",
      call = call
    )
  }

  supported <- c(
    "mean",
    "median"
  )

  unknown <- setdiff(
    statistics,
    supported
  )

  if (length(unknown) > 0L) {
    ffp_abort(
      c(
        "{.arg statistics} contains unsupported statistics.",
        "x" = "Unsupported statistics: {.val {unknown}}.",
        "i" = "Supported statistics are {.val mean} and {.val median}."
      ),
      class = "ffp_error_invalid_plot_statistics",
      call = call,
      .envir = environment()
    )
  }

  invisible(statistics)
}


validate_distribution_plot_quantiles <- function(
    quantiles,
    call = rlang::caller_env()
) {
  if (is.null(quantiles)) {
    return(invisible(quantiles))
  }

  valid <- is.numeric(quantiles) &&
    is.null(dim(quantiles)) &&
    !anyNA(quantiles) &&
    all(is.finite(quantiles)) &&
    all(quantiles > 0) &&
    all(quantiles < 1) &&
    anyDuplicated(quantiles) == 0L

  if (!valid) {
    ffp_abort(
      c(
        "{.arg quantiles} must contain unique probabilities strictly between 0 and 1.",
        "i" = "For example, use {.code quantiles = c(0.01, 0.05)}."
      ),
      class = "ffp_error_invalid_plot_quantiles",
      call = call
    )
  }

  invisible(quantiles)
}

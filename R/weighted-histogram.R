# Weighted empirical histograms -------------------------------------------

weighted_histogram_breaks <- function(
    values,
    bins = NULL,
    call = rlang::caller_env()
) {
  validate_histogram_values(
    values,
    call = call
  )

  validate_histogram_bins(
    bins,
    call = call
  )

  limits <- range(values)

  # A constant variable requires a single interval with positive width.
  if (limits[1L] == limits[2L]) {
    center <- limits[1L]

    pad <- if (center == 0) {
      0.5
    } else {
      max(abs(center) * 0.01, .Machine$double.xmin)
    }

    limits <- center + c(-pad, pad)

    limits[!is.finite(limits)] <- center

    bins <- 1L
  }

  # Meucci's logarithmic rule for the number of histogram bins.
  if (is.null(bins)) {
    bins <- max(
      1L,
      round(10 * log(length(values)))
    )
  }

  breaks <- seq(
    from = limits[1L],
    to = limits[2L],
    length.out = bins + 1
  )

  validate_histogram_breaks(
    breaks,
    values = values,
    call = call
  )

  breaks
}


weighted_histogram <- function(
    values,
    probabilities,
    breaks,
    call = rlang::caller_env()
) {
  validate_histogram_values(
    values,
    call = call
  )

  validate_histogram_probabilities(
    probabilities,
    n_values = length(values),
    call = call
  )

  validate_histogram_breaks(
    breaks,
    values = values,
    call = call
  )

  grid <- histogram_grid(
    values = values,
    breaks = breaks
  )

  histogram_mass_table(
    grid = grid,
    probabilities = probabilities
  )
}


# Histogram grid ----------------------------------------------------------

histogram_grid <- function(values, breaks) {
  list(
    bin = cut(
      values,
      breaks = breaks,
      labels = FALSE,
      include.lowest = TRUE,
      right = TRUE
    ),
    lower = breaks[-length(breaks)],
    upper = breaks[-1L]
  )
}


# Probability aggregation -------------------------------------------------

histogram_mass_table <- function(grid, probabilities) {
  groups <- split(
    as.double(probabilities),
    grid$bin
  )

  mass <- numeric(length(grid$lower))

  mass[as.integer(names(groups))] <- vapply(
    groups,
    sum,
    numeric(1L)
  )

  tibble::tibble(
    bin = seq_along(mass),
    lower = grid$lower,
    upper = grid$upper,
    midpoint = lower / 2 + upper / 2,
    width = upper - lower,
    mass = mass,
    density = mass / width
  )
}


# Multiple probability distributions -------------------------------------

weighted_distribution_histograms <- function(
    values,
    probabilities,
    bins = NULL,
    call = rlang::caller_env()
) {
  breaks <- weighted_histogram_breaks(
    values = values,
    bins = bins,
    call = call
  )

  validate_histogram_probability_table(
    probabilities = probabilities,
    n_values = length(values),
    call = call
  )

  grid <- histogram_grid(
    values = values,
    breaks = breaks
  )

  distributions <- histogram_distribution_names(
    probabilities
  )

  tables <- lapply(distributions, function(key) {
    data <- histogram_mass_table(
      grid = grid,
      probabilities = probabilities[[key]]
    )

    tibble::add_column(
      data,
      distribution = factor(
        rep(key, nrow(data)),
        levels = distributions
      ),
      .before = 1L
    )
  })

  dplyr::bind_rows(tables)
}


# Distribution availability -----------------------------------------------

histogram_distribution_names <- function(probabilities) {
  keys <- intersect(
    c("prior", "full_confidence", "posterior"),
    names(probabilities)
  )

  keys[
    vapply(
      probabilities[keys],
      function(p) !all(is.na(p)),
      logical(1L)
    )
  ]
}


# Validation --------------------------------------------------------------

validate_histogram_values <- function(
    values,
    call = rlang::caller_env()
) {
  valid <- is.numeric(values) &&
    is.null(dim(values)) &&
    length(values) > 0L &&
    all(is.finite(values))

  if (!valid) {
    cli::cli_abort(
      "{.arg values} must be a non-empty finite numeric vector.",
      class = "ffp_error_invalid_histogram_values",
      call = call
    )
  }

  invisible(values)
}


validate_histogram_probabilities <- function(
    probabilities,
    n_values,
    call = rlang::caller_env()
) {
  valid <- is.numeric(probabilities) &&
    is.null(dim(probabilities)) &&
    length(probabilities) == n_values &&
    all(is.finite(probabilities)) &&
    all(probabilities >= 0)

  if (!valid) {
    cli::cli_abort(
      "Supply one finite, non-negative probability per scenario.",
      class = "ffp_error_invalid_histogram_probabilities",
      call = call
    )
  }

  invisible(probabilities)
}


validate_histogram_probability_table <- function(
    probabilities,
    n_values,
    call = rlang::caller_env()
) {
  valid <- is.data.frame(probabilities) &&
    nrow(probabilities) == n_values &&
    all(c("prior", "full_confidence") %in% names(probabilities))

  if (!valid) {
    cli::cli_abort(
      paste(
        "Supply a table with one row per scenario and columns",
        "{.field prior} and {.field full_confidence}."
      ),
      class = "ffp_error_invalid_histogram_probability_table",
      call = call
    )
  }

  keys <- histogram_distribution_names(probabilities)

  if (!"prior" %in% keys) {
    cli::cli_abort(
      "Assign a prior with {.fn ffp_prior} before plotting.",
      class = "ffp_error_missing_prior",
      call = call
    )
  }

  for (key in keys) {
    validate_histogram_probabilities(
      probabilities = probabilities[[key]],
      n_values = n_values,
      call = call
    )
  }

  invisible(probabilities)
}


validate_histogram_bins <- function(
    bins,
    call = rlang::caller_env()
) {
  if (is.null(bins)) {
    return(invisible(bins))
  }

  valid <- is.numeric(bins) &&
    is.null(dim(bins)) &&
    length(bins) == 1L &&
    is.finite(bins) &&
    bins >= 1 &&
    bins < .Machine$integer.max &&
    bins == floor(bins)

  if (!valid) {
    cli::cli_abort(
      "{.arg bins} must be a positive integer or {.code NULL}.",
      class = "ffp_error_invalid_histogram_bins",
      call = call
    )
  }

  invisible(bins)
}


validate_histogram_breaks <- function(
    breaks,
    values,
    call = rlang::caller_env()
) {
  valid <- is.numeric(breaks) &&
    is.null(dim(breaks)) &&
    length(breaks) >= 2L &&
    all(is.finite(breaks)) &&
    all(diff(as.double(breaks)) > 0) &&
    min(breaks) <= min(values) &&
    max(breaks) >= max(values)

  if (!valid) {
    cli::cli_abort(
      paste(
        "{.arg breaks} must be finite, strictly increasing",
        "and cover all scenarios."
      ),
      class = "ffp_error_invalid_histogram_breaks",
      call = call
    )
  }

  invisible(breaks)
}

# Quantile level validation -----------------------------------------------

validate_analysis_levels <- function(
    level,
    call = rlang::caller_env()) {
  if (missing(level)) {
    ffp_abort(
      c(
        "{.fn ffp_quantile} requires {.arg level}.",
        "i" = "Supply one or more quantile levels strictly between 0 and 1."
      ),
      class = "ffp_error_missing_analysis_level",
      call = call
    )
  }

  valid <- is.numeric(level) &&
    is.null(dim(level)) &&
    length(level) > 0L &&
    all(is.finite(level))

  if (!valid) {
    ffp_abort(
      c(
        "{.arg level} must be a non-empty numeric vector.",
        "i" = "All quantile levels must be finite."
      ),
      class = "ffp_error_invalid_analysis_level",
      call = call
    )
  }

  level <- unname(as.double(level))

  if (any(level <= 0 | level >= 1)) {
    ffp_abort(
      "{.arg level} must contain values strictly between 0 and 1.",
      class = "ffp_error_invalid_analysis_level",
      call = call
    )
  }

  if (anyDuplicated(level)) {
    ffp_abort(
      c(
        "{.arg level} must contain unique quantile levels.",
        "i" = "Remove duplicated quantile levels."
      ),
      class = "ffp_error_duplicate_analysis_levels",
      call = call
    )
  }

  level
}


# Quantile labels ---------------------------------------------------------

analysis_quantile_labels <- function(features, level, statistic) {
  feature_names <- features$names

  if (statistic == "median") {
    return(feature_names)
  }

  level_labels <- vapply(
    level,
    function(probability) {
      format(
        probability,
        trim = TRUE,
        scientific = FALSE,
        digits = 15,
        decimal.mark = "."
      )
    },
    character(1),
    USE.NAMES = FALSE
  )

  if (anyDuplicated(level_labels)) {
    level_labels <- sprintf("%.17g", level)
  }

  paste0(
    "quantile(",
    rep(feature_names, each = length(level)),
    ", ",
    rep(level_labels, times = length(feature_names)),
    ")"
  )
}


# Weighted empirical quantiles --------------------------------------------

analysis_weighted_quantiles <- function(x, p, level) {
  keep <- p > 0

  x <- x[keep]
  p <- p[keep] / sum(p[keep])

  ordering <- order(x)

  x <- x[ordering]
  p <- p[ordering]

  cumulative_probability <- cumsum(p)
  cumulative_probability[length(p)] <- 1

  # Match the numerical convention used by ffp_stats_lower_tail().
  tolerance <- 8 * .Machine$double.eps * level

  indices <- findInterval(
    level - tolerance,
    cumulative_probability,
    left.open = TRUE
  ) + 1L

  unname(as.double(x[indices]))
}


# Distribution-specific quantiles -----------------------------------------

analysis_quantile_values <- function(features, probabilities, level) {
  n_features <- feature_count(features)
  n_levels <- length(level)

  if (all(is.na(probabilities))) {
    return(rep(NA_real_, n_features * n_levels))
  }

  estimates <- vapply(
    seq_len(n_features),
    function(i) {
      analysis_weighted_quantiles(
        x = feature_column(features, i),
        p = probabilities,
        level = level
      )
    },
    numeric(n_levels),
    USE.NAMES = FALSE
  )

  as.double(estimates)
}


# Quantile statistic construction -----------------------------------------

compute_analysis_quantile_statistic <- function(
    inputs,
    level,
    statistic = c("quantile", "median")) {
  statistic <- match.arg(statistic)

  features <- inputs$features

  labels <- analysis_quantile_labels(
    features = features,
    level = level,
    statistic = statistic
  )

  estimates <- lapply(
    inputs$probabilities,
    function(probabilities) {
      analysis_quantile_values(
        features = features,
        probabilities = probabilities,
        level = level
      )
    }
  )

  data <- tibble::tibble(
    variable = labels,
    prior = estimates$prior,
    full_confidence = estimates$full_confidence,
    posterior = estimates$posterior
  )

  result <- new_ffp_statistic(
    data = data,
    statistic = statistic,
    n_scenarios = inputs$n_scenarios,
    confidence = inputs$confidence
  )

  attr(result, "level") <- level

  result
}

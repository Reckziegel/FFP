# Pairwise feature selection ----------------------------------------------

analysis_feature_pairs <- function(
    features,
    statistic,
    call = rlang::caller_env()) {
  n_features <- feature_count(features)

  if (statistic == "correlation" && n_features < 2L) {
    ffp_abort(
      c(
        "Correlation requires at least two numeric features.",
        "i" = paste0(
          "Supply two or more scenario variables or expressions ",
          "to {.fn ffp_correlation}."
        )
      ),
      class = "ffp_error_insufficient_analysis_features",
      call = call
    )
  }

  pairs <- matrix_constraint_pairs(n_features)

  if (statistic == "correlation") {
    pairs <- pairs[
      pairs[, "row"] != pairs[, "col"],
      ,
      drop = FALSE
    ]
  }

  pairs
}


# Pairwise feature labels -------------------------------------------------

analysis_pair_labels <- function(features, pairs, statistic) {
  prefix <- switch(
    statistic,
    covariance = "cov",
    correlation = "cor"
  )

  first <- features$names[pairs[, "row"]]
  second <- features$names[pairs[, "col"]]

  paste0(prefix, "(", first, ", ", second, ")")
}


# Correlation matrix ------------------------------------------------------

analysis_correlation_matrix <- function(sigma) {
  variances <- diag(sigma)
  volatility <- sqrt(pmax(variances, 0))

  denominator <- tcrossprod(volatility)

  correlation <- matrix(
    NA_real_,
    nrow = nrow(sigma),
    ncol = ncol(sigma),
    dimnames = dimnames(sigma)
  )

  valid <- denominator > 0

  correlation[valid] <- sigma[valid] / denominator[valid]

  # Protect against small floating-point deviations from [-1, 1].
  correlation[valid] <- pmax(
    -1,
    pmin(1, correlation[valid])
  )

  correlation
}


# Distribution-specific pairwise statistics -------------------------------

analysis_pair_values <- function(
    values,
    probabilities,
    pairs,
    statistic,
    call = rlang::caller_env()) {
  if (all(is.na(probabilities))) {
    return(rep(NA_real_, nrow(pairs)))
  }

  moments <- weighted_moments(
    x = values,
    p = probabilities,
    call = call
  )

  sigma <- moments$sigma

  # Constant features have exactly zero dispersion on the active support.
  support <- probabilities > 0

  constant <- vapply(
    seq_len(ncol(values)),
    function(i) {
      observations <- values[support, i]

      all(observations == observations[[1L]])
    },
    logical(1)
  )

  if (any(constant)) {
    sigma[constant, ] <- 0
    sigma[, constant] <- 0
  }

  result <- switch(
    statistic,
    covariance = sigma,
    correlation = analysis_correlation_matrix(sigma)
  )

  matrix_target_entries(
    target = result,
    pairs = pairs
  )
}


# Pairwise statistic construction -----------------------------------------

compute_analysis_pair_statistic <- function(
    inputs,
    statistic = c("covariance", "correlation"),
    call = rlang::caller_env()) {
  statistic <- match.arg(statistic)

  features <- inputs$features

  pairs <- analysis_feature_pairs(
    features = features,
    statistic = statistic,
    call = call
  )

  labels <- analysis_pair_labels(
    features = features,
    pairs = pairs,
    statistic = statistic
  )

  values <- feature_set_matrix(features)

  estimates <- lapply(
    inputs$probabilities,
    function(probabilities) {
      analysis_pair_values(
        values = values,
        probabilities = probabilities,
        pairs = pairs,
        statistic = statistic,
        call = call
      )
    }
  )

  data <- tibble::tibble(
    variable = labels,
    prior = estimates$prior,
    full_confidence = estimates$full_confidence,
    posterior = estimates$posterior
  )

  new_ffp_statistic(
    data = data,
    statistic = statistic,
    n_scenarios = inputs$n_scenarios,
    confidence = inputs$confidence
  )
}

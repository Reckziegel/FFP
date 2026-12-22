# Numerical infrastructure ------------------------------------------------


# Active probability support ----------------------------------------------

#' @noRd
active_probability_support <- function(
    x,
    p,
    call = rlang::caller_env()) {
  p <- as.double(p)
  
  validate_reference_prior(
    prior = p,
    n_scenarios = length(x),
    call = call
  )
  
  keep <- p > 0
  
  values <- as.double(x[keep])
  probabilities <- p[keep]
  
  probabilities <- probabilities / sum(probabilities)
  
  list(
    values = values,
    probabilities = probabilities
  )
}


# Stable Euclidean norm ---------------------------------------------------

#' @noRd
stable_euclidean_norm <- function(x) {
  scale <- max(abs(x))
  
  if (scale == 0) {
    return(0)
  }
  
  if (!is.finite(scale)) {
    return(scale)
  }
  
  scale * sqrt(sum((x / scale)^2))
}


# Weighted location -------------------------------------------------------

#' @noRd
stable_weighted_mean <- function(x, p) {
  if (min(x) == max(x)) {
    return(x[[1L]])
  }
  
  location <- sum(p * x) / sum(p)
  
  if (is.finite(location)) {
    return(location)
  }
  
  scale <- max(abs(x))
  
  scale * (sum(p * (x / scale)) / sum(p))
}


# Weighted dispersion -----------------------------------------------------

#' @noRd
stable_weighted_dispersion <- function(x, p, location) {
  if (min(x) == max(x)) {
    return(0)
  }
  
  centered <- x - location
  
  if (all(is.finite(centered))) {
    return(
      stable_euclidean_norm(
        sqrt(p) * centered
      )
    )
  }
  
  # Rescale before centering when subtraction exceeds double precision.
  scale <- max(abs(x))
  
  centered <- x / scale - location / scale
  
  scale * stable_euclidean_norm(
    sqrt(p) * centered
  )
}


# Weighted univariate moments ---------------------------------------------

#' @noRd
stable_weighted_moments <- function(
    x,
    p,
    call = rlang::caller_env()) {
  support <- active_probability_support(
    x = x,
    p = p,
    call = call
  )
  
  values <- support$values
  probabilities <- support$probabilities
  
  location <- stable_weighted_mean(
    x = values,
    p = probabilities
  )
  
  dispersion <- stable_weighted_dispersion(
    x = values,
    p = probabilities,
    location = location
  )
  
  list(
    mean = location,
    sd = dispersion
  )
}


# Standardized weighted moments -------------------------------------------

#' @noRd
stable_standardized_moments <- function(
    x,
    p,
    call = rlang::caller_env()) {
  support <- active_probability_support(
    x = x,
    p = p,
    call = call
  )
  
  values <- support$values
  probabilities <- support$probabilities
  
  location <- stable_weighted_mean(
    x = values,
    p = probabilities
  )
  
  if (min(values) == max(values)) {
    return(
      c(location, 0, NA_real_, NA_real_)
    )
  }
  
  centered <- values - location
  
  if (all(is.finite(centered))) {
    scale <- max(abs(centered))
    
    normalized <- centered / scale
  } else {
    scale <- max(abs(values))
    
    normalized <- values / scale - location / scale
  }
  
  weighted <- sqrt(probabilities) * normalized
  
  norm <- stable_euclidean_norm(weighted)
  
  if (norm == 0) {
    return(
      c(location, 0, NA_real_, NA_real_)
    )
  }
  
  dispersion <- scale * norm
  
  standardized <- normalized / norm
  weighted_standardized <- weighted / norm
  
  # Factor the probability weights before forming higher powers.
  skewness <- sum(
    weighted_standardized^2 * standardized
  )
  
  excess_kurtosis <- sum(
    (weighted_standardized * standardized)^2
  ) - 3
  
  c(
    location,
    dispersion,
    skewness,
    excess_kurtosis
  )
}
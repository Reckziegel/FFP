#' Compute Weighted Distribution Statistics
#'
#' Compute the mean, standard deviation, skewness, and excess kurtosis
#' of each variable under flexible probabilities.
#'
#' @param x A numeric vector, matrix, data frame, [ffp_fit()] object,
#'   or [ffp_opinion_pooling()] object. Rows represent scenarios and
#'   columns represent variables. Non-numeric data frame columns are
#'   ignored.
#' @param p An optional probability vector with one probability per
#'   scenario. Probabilities must be non-negative and sum to one.
#'   When `NULL`, scenarios receive equal probabilities. Available only
#'   when `x` contains scenario data.
#' @param ... Additional arguments. Currently unused.
#'
#' @details
#' Let \eqn{x_j} denote the realization of a variable in scenario
#' \eqn{j}, with probability \eqn{p_j}.
#'
#' The mean and standard deviation are:
#'
#' \deqn{
#' \mu = \sum_{j=1}^{J} p_j x_j
#' }
#'
#' \deqn{
#' \sigma =
#' \sqrt{\sum_{j=1}^{J} p_j (x_j - \mu)^2}
#' }
#'
#' Skewness and excess kurtosis describe the shape of the distribution.
#' For \eqn{\sigma > 0}, they are defined as:
#'
#' \deqn{
#' \gamma_1 =
#' \sum_{j=1}^{J} p_j
#' \left(\frac{x_j - \mu}{\sigma}\right)^3
#' }
#'
#' \deqn{
#' \gamma_2 =
#' \sum_{j=1}^{J} p_j
#' \left(\frac{x_j - \mu}{\sigma}\right)^4 - 3
#' }
#'
#' A normal distribution has zero skewness and zero excess kurtosis.
#' Both statistics are undefined when the standard deviation is zero
#' and are returned as `NA_real_`.
#'
#' All statistics describe the probability distribution represented
#' by the scenarios. No finite-sample corrections are applied.
#'
#' @return A tibble of class `ffp_stats` with one row per variable
#'   and probability distribution.
#'
#'   The columns `mean`, `sd`, `skewness`, and `excess_kurtosis`
#'   contain the weighted statistics.
#'
#'   For fitted models and opinion pools, the `distribution` column
#'   identifies the probabilities used in each calculation:
#'
#'   - `prior`: the original prior probabilities.
#'   - `full_confidence`: the probabilities obtained from [ffp_fit()].
#'   - `posterior`: the probabilities obtained from
#'     [ffp_opinion_pooling()].
#'
#'   The `posterior` statistics are `NA_real_` until opinion pooling
#'   is performed.
#'
#'   Use `summary()` to inspect a specific variable or statistic.
#'   The results can also be manipulated directly with `dplyr`.
#'
#' @seealso
#' [ffp_moments()] for multivariate moments.
#'
#' [ffp_risk()] for tail risk measures.
#'
#' [ffp_ens()] for the effective number of scenarios.
#'
#' @export
#'
#' @examples
#' # Compare two strategies with opposite return asymmetries
#' strategies <- data.frame(
#'   trend_following = c(
#'     -0.012, -0.008, -0.005, -0.003, 0.001,
#'     0.004, 0.008, 0.012, 0.025, 0.065
#'   ),
#'   carry = c(
#'     -0.065, -0.025, -0.012, -0.008, -0.004,
#'     -0.001, 0.003, 0.005, 0.008, 0.012
#'   )
#' )
#'
#' ffp_stats(strategies)
#'
#' # Assign greater probability to the first two scenarios
#' p <- c(0.20, 0.20, rep(0.075, 8))
#'
#' ffp_stats(strategies, p = p)
#'
#' # Suppose market disruptions benefit trend following
#' # but generate losses for the carry strategy
#' set.seed(123)
#'
#' n <- 1000
#' disruption <- rbinom(n, size = 1, prob = 0.10)
#'
#' scenarios <- data.frame(
#'   trend_following = rnorm(n, mean = 0.003, sd = 0.020) +
#'     disruption * rnorm(n, mean = 0.035, sd = 0.025),
#'   carry = rnorm(n, mean = 0.007, sd = 0.012) -
#'     disruption * rnorm(n, mean = 0.060, sd = 0.030),
#'   disruption = disruption
#' )
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # A manager assigns a 25% probability to a market disruption
#' fit <- model |>
#'   ffp_view(
#'     view_probability(disruption == 1, target = 0.25)
#'   ) |>
#'   ffp_fit()
#'
#' # Compare the prior and full-confidence distributions
#' ffp_stats(fit)
#'
#' # Inspect the impact of the view on the carry strategy
#' ffp_stats(fit) |>
#'   summary(variable = "carry")
#'
#' # Assign 60% confidence to the manager's assessment
#' pooled <- ffp_opinion_pooling(fit, confidence = 0.60)
#'
#' stats <- ffp_stats(pooled)
#' stats
#'
#' # Compare changes in return asymmetry
#' summary(stats, statistic = "skewness")
#'
#' # Extract the posterior statistics for both strategies
#' stats |>
#'   dplyr::filter(distribution == "posterior", variable != "disruption")
#'
#' # Compare expected returns across distributions
#' stats |>
#'   dplyr::filter(variable != "disruption") |>
#'   dplyr::select(variable, distribution, mean) |>
#'   tidyr::pivot_wider(
#'     names_from = distribution,
#'     values_from = mean
#'   )
ffp_stats <- function(x, ...) {
  UseMethod("ffp_stats")
}


# Methods -----------------------------------------------------------------

#' @rdname ffp_stats
#' @export
ffp_stats.default <- function(x, p = NULL, ...) {
  rlang::check_dots_empty()

  x <- ffp_stats_prepare_data(x)

  p <- ffp_stats_prepare_probabilities(
    p = p,
    n_scenarios = nrow(x)
  )

  new_ffp_stats(
    data = ffp_stats_compute(x, p),
    n_scenarios = nrow(x)
  )
}


#' @rdname ffp_stats
#' @export
ffp_stats.ffp_fit <- function(x, ...) {
  rlang::check_dots_empty()

  validate_ffp_fit(x)

  ffp_stats_compare(
    x = x$model$scenarios,
    prior = x$prior,
    full_confidence = x$posterior
  )
}


#' @rdname ffp_stats
#' @export
ffp_stats.ffp_opinion_pool <- function(x, ...) {
  rlang::check_dots_empty()

  validate_ffp_opinion_pool(x)

  ffp_stats_compare(
    x = x$fit$model$scenarios,
    prior = x$prior,
    full_confidence = x$full_confidence_posterior,
    posterior = x$posterior,
    confidence = x$confidence
  )
}


# Constructor -------------------------------------------------------------

new_ffp_stats <- function(data, n_scenarios, confidence = NULL) {
  tibble::new_tibble(
    as.list(data),
    nrow = nrow(data),
    n_scenarios = n_scenarios,
    confidence = confidence,
    class = "ffp_stats"
  )
}


# Distribution comparison -------------------------------------------------

ffp_stats_compare <- function(
    x,
    prior,
    full_confidence,
    posterior = NULL,
    confidence = NULL
) {
  x <- ffp_stats_prepare_data(x)

  n_scenarios <- nrow(x)

  prior <- ffp_stats_prepare_probabilities(
    p = prior,
    n_scenarios = n_scenarios
  )

  full_confidence <- ffp_stats_prepare_probabilities(
    p = full_confidence,
    n_scenarios = n_scenarios
  )

  prior_stats <- ffp_stats_compute(
    x = x,
    p = prior
  )

  full_confidence_stats <- ffp_stats_compute(
    x = x,
    p = full_confidence
  )

  if (is.null(posterior)) {
    posterior_stats <- ffp_stats_empty(prior_stats)
  } else {
    posterior <- ffp_stats_prepare_probabilities(
      p = posterior,
      n_scenarios = n_scenarios
    )

    posterior_stats <- ffp_stats_compute(
      x = x,
      p = posterior
    )
  }

  prior_stats <- tibble::add_column(
    prior_stats,
    distribution = "prior",
    .after = "variable"
  )

  full_confidence_stats <- tibble::add_column(
    full_confidence_stats,
    distribution = "full_confidence",
    .after = "variable"
  )

  posterior_stats <- tibble::add_column(
    posterior_stats,
    distribution = "posterior",
    .after = "variable"
  )

  data <- dplyr::bind_rows(
    prior_stats,
    full_confidence_stats,
    posterior_stats
  )

  new_ffp_stats(
    data = data,
    n_scenarios = n_scenarios,
    confidence = confidence
  )
}


ffp_stats_empty <- function(statistics) {
  statistic_names <- ffp_stats_statistic_names()

  statistics[statistic_names] <- lapply(
    statistics[statistic_names],
    function(x) rep(NA_real_, length(x))
  )

  statistics
}


# Input preparation -------------------------------------------------------

ffp_stats_prepare_data <- function(x) {
  if (is.data.frame(x)) {
    is_numeric <- vapply(x, is.numeric, logical(1))

    if (!any(is_numeric)) {
      cli::cli_abort(
        "{.arg x} must contain at least one numeric column."
      )
    }

    x <- as.matrix(x[, is_numeric, drop = FALSE])
  } else if (is.numeric(x) && is.null(dim(x))) {
    x <- matrix(
      as.double(x),
      ncol = 1L,
      dimnames = list(NULL, "x")
    )
  } else {
    x <- as.matrix(x)
  }

  if (!is.numeric(x)) {
    cli::cli_abort(
      "{.arg x} must contain numeric scenarios."
    )
  }

  if (nrow(x) == 0L) {
    cli::cli_abort(
      "{.arg x} must contain at least one scenario."
    )
  }

  if (ncol(x) == 0L) {
    cli::cli_abort(
      "{.arg x} must contain at least one variable."
    )
  }

  if (any(!is.finite(x))) {
    cli::cli_abort(
      "{.arg x} must contain only finite values."
    )
  }

  storage.mode(x) <- "double"

  variable_names <- colnames(x)

  if (is.null(variable_names)) {
    variable_names <- if (ncol(x) == 1L) {
      "x"
    } else {
      paste0("variable_", seq_len(ncol(x)))
    }

    colnames(x) <- variable_names
  }

  if (
    anyNA(variable_names) ||
    any(!nzchar(variable_names)) ||
    anyDuplicated(variable_names) > 0L
  ) {
    cli::cli_abort(
      "Variables in {.arg x} must have unique, non-empty names."
    )
  }

  x
}


ffp_stats_prepare_probabilities <- function(p, n_scenarios) {
  if (is.null(p)) {
    return(
      as_ffp(rep(1 / n_scenarios, n_scenarios))
    )
  }

  if (vctrs::vec_size(p) != n_scenarios) {
    cli::cli_abort(c(
      "{.arg p} must have the same number of observations as {.arg x}.",
      "i" = "{.arg x} has {n_scenarios} scenarios.",
      "i" = "{.arg p} has {vctrs::vec_size(p)} probabilities."
    ))
  }

  if (is_ffp(p)) {
    return(p)
  }

  as_ffp(p)
}


# Statistical calculations ------------------------------------------------

ffp_stats_statistic_names <- function() {
  c(
    "mean",
    "sd",
    "skewness",
    "excess_kurtosis"
  )
}


ffp_stats_compute <- function(x, p) {
  p <- vctrs::vec_data(p)

  statistics <- vapply(
    seq_len(ncol(x)),
    function(column) {
      ffp_stats_moments(
        x = x[, column],
        p = p
      )
    },
    FUN.VALUE = numeric(4L)
  )

  tibble::tibble(
    variable = colnames(x),
    mean = unname(statistics[1L, ]),
    sd = unname(statistics[2L, ]),
    skewness = unname(statistics[3L, ]),
    excess_kurtosis = unname(statistics[4L, ])
  )
}


ffp_stats_moments <- function(x, p) {
  keep <- p > 0

  x <- x[keep]
  p <- p[keep] / sum(p[keep])

  if (min(x) == max(x)) {
    return(
      c(x[[1L]], 0, NA_real_, NA_real_)
    )
  }

  mu <- sum(p * x)

  centered <- x - mu
  scale <- max(abs(centered))

  sigma <- scale * sqrt(sum(p * (centered / scale)^2))

  z <- centered / sigma

  c(
    mu,
    sigma,
    sum(p * z^3),
    sum(p * z^4) - 3
  )
}


# Shared lower-tail calculation -------------------------------------------

ffp_stats_lower_tail <- function(x, p, prob) {
  keep <- p > 0

  x <- x[keep]
  p <- p[keep] / sum(p[keep])

  ordering <- order(x)

  x <- x[ordering]
  p <- p[ordering]

  tolerance <- 8 * .Machine$double.eps * prob

  cumulative_probability <- cumsum(p)
  cumulative_probability[length(p)] <- 1

  quantile_index <- which(
    cumulative_probability >= prob - tolerance
  )[1L]

  quantile <- x[[quantile_index]]

  below_quantile <- x < quantile

  remaining_probability <- prob - sum(p[below_quantile])

  expected_shortfall <- (
    sum(x[below_quantile] * p[below_quantile]) +
      quantile * remaining_probability
  ) / prob

  c(
    quantile = unname(quantile),
    expected_shortfall = unname(expected_shortfall)
  )
}


# Printing ----------------------------------------------------------------

#' @export
print.ffp_stats <- function(x, ...) {
  print(tibble::as_tibble(x), ...)

  invisible(x)
}


# Tibble integration ------------------------------------------------------

#' @importFrom tibble as_tibble
#' @export
as_tibble.ffp_stats <- function(x, ...) {
  tibble::new_tibble(
    lapply(x, identity),
    nrow = nrow(x)
  )
}


#' @export
`[.ffp_stats` <- function(x, ...) {
  x <- tibble::as_tibble(x)
  NextMethod("[")
}


#' @export
`names<-.ffp_stats` <- function(x, value) {
  x <- tibble::as_tibble(x)
  names(x) <- value
  x
}


#' @importFrom dplyr dplyr_reconstruct
#' @export
dplyr_reconstruct.ffp_stats <- function(data, template) {
  tibble::new_tibble(
    lapply(data, identity),
    nrow = nrow(data)
  )
}


# Summary -----------------------------------------------------------------

#' Inspect Distribution Statistics
#'
#' Inspect all statistics for one variable or compare a single statistic
#' across variables.
#'
#' @param object An object returned by [ffp_stats()].
#' @param variable A single variable name.
#' @param statistic A single statistic name. One of `"mean"`, `"sd"`,
#'   `"skewness"`, or `"excess_kurtosis"`.
#' @param ... Additional arguments. Currently unused.
#'
#' @details
#' Supply exactly one of `variable` or `statistic`.
#'
#' For fitted models and opinion pools, changes are measured relative
#' to the prior distribution.
#'
#' Let \eqn{s} denote a distribution statistic. Its change under
#' full confidence is:
#'
#' \deqn{
#' \Delta s_{\mathrm{full}} =
#' s(\widetilde{p}) - s(p)
#' }
#'
#' After opinion pooling, the corresponding change is:
#'
#' \deqn{
#' \Delta s_c = s(p_c) - s(p)
#' }
#'
#' @return An object of class `summary_ffp_stats`. Use
#'   [tibble::as_tibble()] to extract the comparison table.
#'
#' @seealso [ffp_stats()]
#'
#' @export
#'
#' @examples
#' returns <- data.frame(
#'   equities = c(-0.08, -0.02, 0.01, 0.04, 0.06),
#'   bonds = c(0.03, 0.01, 0.00, -0.01, -0.02)
#' )
#'
#' stats <- ffp_stats(returns)
#'
#' summary(stats, variable = "equities")
#' summary(stats, statistic = "sd")
summary.ffp_stats <- function(
    object,
    variable = NULL,
    statistic = NULL,
    ...
) {
  rlang::check_dots_empty()

  if (is.null(variable) == is.null(statistic)) {
    cli::cli_abort(
      "Supply exactly one of {.arg variable} or {.arg statistic}."
    )
  }

  data <- tibble::as_tibble(object)

  metrics <- ffp_stats_statistic_names()
  variables <- unique(data$variable)

  by_variable <- !is.null(variable)

  label <- if (by_variable) variable else statistic
  choices <- if (by_variable) variables else metrics

  if (!rlang::is_string(label) || !label %in% choices) {
    cli::cli_abort(
      "Choose one of {.val {choices}}."
    )
  }

  extract <- function(tbl) {
    if (by_variable) {
      row <- tbl[tbl$variable == variable, metrics]

      return(
        unlist(row, use.names = FALSE)
      )
    }

    tbl[[statistic]][match(variables, tbl$variable)]
  }

  if (by_variable) {
    result <- tibble::tibble(
      statistic = metrics
    )
  } else {
    result <- tibble::tibble(
      variable = variables
    )
  }

  if ("distribution" %in% names(data)) {
    distributions <- c(
      "prior",
      "full_confidence",
      "posterior"
    )

    for (key in distributions) {
      result[[key]] <- extract(data[data$distribution == key, ])
    }

    result$full_confidence_change <- result$full_confidence - result$prior
    result$posterior_change       <- result$posterior - result$prior
  } else {
    result$value <- extract(data)
  }

  structure(
    list(
      data = result,
      view = if (by_variable) "variable" else "statistic",
      label = label
    ),
    class = "summary_ffp_stats"
  )
}


# Summary printing --------------------------------------------------------

#' @export
print.summary_ffp_stats <- function(x, ...) {
  cli::cli_text("<{.cls summary_ffp_stats}>")

  if (identical(x$view, "variable")) {
    cli::cli_text("Variable:  {x$label}")
  } else {
    labels <- c(
      mean = "Mean",
      sd = "Standard deviation",
      skewness = "Skewness",
      excess_kurtosis = "Excess kurtosis"
    )

    label <- unname(labels[[x$label]])

    cli::cli_text("Statistic: {label}")
  }

  cli::cli_text("")

  print(x$data, ...)

  invisible(x)
}


#' @importFrom tibble as_tibble
#' @export
as_tibble.summary_ffp_stats <- function(x, ...) {
  x$data
}

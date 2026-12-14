#' Distribution Statistics Under Flexible Probabilities
#'
#' Computes marginal distribution statistics under flexible scenario
#' probabilities.
#'
#' `ffp_stats()` can be used directly with scenario data and a probability
#' vector, or with fitted FFP objects.
#'
#' @param x Scenario data or an object supported by an `ffp_stats()` method,
#'   such as an [ffp_fit] or `ffp_opinion_pool`.
#' @param ... Additional arguments passed to methods.
#' @param p An optional probability vector for scenario data. It may be an
#'   `ffp` object or a numeric vector that can be converted to `ffp`. If
#'   `NULL`, equal probabilities are used.
#' @param prob A single number strictly between 0 and 1 defining the lower-tail
#'   probability used for `quantile` and `expected_shortfall`. Defaults to
#'   `0.01`.
#'
#' @return An object of class `ffp_stats`.
#'
#' For a single probability distribution, the object contains the marginal
#' statistics and effective-number-of-scenarios diagnostics.
#'
#' For an [ffp_fit], it additionally contains prior statistics, posterior
#' statistics, their change computed as posterior minus prior, and the
#' effective number of scenarios under both distributions.
#'
#' For an `ffp_opinion_pool`, it compares the prior, full-confidence posterior,
#' and confidence-weighted posterior.
#'
#' Use `tibble::as_tibble()` to extract the statistics in tabular form and
#' `summary()` to inspect one variable or one statistic at a time.
#'
#' @section Statistics:
#'
#' Statistics are computed separately for each numeric scenario variable using
#' the supplied flexible probabilities.
#'
#' The reported statistics are:
#'
#' - `mean`: probability-weighted mean;
#' - `sd`: probability-weighted standard deviation;
#' - `skewness`: standardized third central moment;
#' - `kurtosis`: standardized fourth central moment;
#' - `quantile`: lower-tail discrete quantile at probability `prob`;
#' - `expected_shortfall`: probability-weighted mean of exactly the lower
#'   `prob` probability mass.
#'
#' `kurtosis` is Pearson kurtosis, so a Gaussian distribution has theoretical
#' kurtosis 3 rather than 0. Skewness and kurtosis are returned as `NA` for
#' degenerate variables with zero standard deviation.
#'
#' Quantiles are evaluated on the discrete scenario distribution without
#' interpolation. Expected shortfall uses exactly the requested tail
#' probability, including only the required fraction of the probability mass
#' located at the quantile when necessary.
#'
#' @section Effective number of scenarios:
#'
#' The effective number of scenarios (ENS) measures how concentrated the
#' probability distribution is and is computed as:
#'
#' \deqn{
#' ENS = \exp\left(-\sum_t p_t \log p_t\right)
#' }
#'
#' A uniform distribution over `T` scenarios has `ENS = T`. More concentrated
#' probability distributions have lower ENS.
#'
#' For comparisons, `ens_retained` reports posterior ENS relative to prior ENS.
#'
#' @section Scenario data:
#'
#' When `x` is supplied directly, numeric vectors, matrices, and tabular data
#' are supported. For data frames and tibbles, only numeric columns are used;
#' non-numeric columns such as dates are excluded from the statistics.
#'
#' Scenario values must be finite and variable names must be unique and
#' non-empty.
#'
#' @seealso [ffp_fit()], [ffp_opinion_pooling()], [ffp_risk()], [ffp_moments()], [ens()]
#'
#' @export
#'
#' @examples
#' # Statistics under equal probabilities
#' scenarios <- data.frame(
#'   equity = c(-0.08, -0.03, 0.01, 0.04, 0.06),
#'   bonds = c(0.03, 0.02, 0.01, 0.00, -0.01)
#' )
#'
#' stats <- ffp_stats(scenarios, prob = 0.20)
#' stats
#'
#' # Extract a `tidy` tibble
#' tibble::as_tibble(stats)
#'
#' # Supply flexible probabilities directly
#' p <- c(0.10, 0.15, 0.20, 0.25, 0.30)
#'
#' weighted_stats <- ffp_stats(scenarios, p = p, prob = 0.20)
#' weighted_stats
#'
#' # Extract a `tidy` tibble
#' tibble::as_tibble(weighted_stats)
#'
#' # Compare the prior and posterior distributions of a fitted FFP model
#' fit <- scenarios |>
#'   ffp_model() |>
#'   ffp_prior(
#'     prior_uniform()
#'   ) |>
#'   ffp_view(
#'     view_mean(equity, target = 0.02)
#'   ) |>
#'   ffp_fit()
#'
#' fit_stats <- ffp_stats(fit, prob = 0.20)
#' fit_stats
#'
#' # Extract a `tidy` tibble
#' tibble::as_tibble(fit_stats)
#'
#' # Inspect all statistics for one variable
#' summary(fit_stats, variable = "equity")
#'
#' # Or compare one statistic across variables
#' summary(fit_stats, statistic = "mean")
ffp_stats <- function(x, ...) {
  UseMethod("ffp_stats")
}
ffp_stats <- function(x, ...) {
  UseMethod("ffp_stats")
}


#' @rdname ffp_stats
#' @export
ffp_stats.default <- function(x, p = NULL, prob = 0.01, ...) {

  x    <- ffp_stats_prepare_data(x)
  prob <- ffp_stats_validate_prob(prob)

  p <- ffp_stats_prepare_probabilities(
    p = p,
    n_scenarios = nrow(x)
  )

  new_ffp_stats_single(
    statistics = ffp_stats_compute(
      x = x,
      p = p,
      prob = prob
    ),
    p = p,
    prob = prob,
    n_scenarios = nrow(x),
    n_variables = ncol(x)
  )
}

new_ffp_stats_single <- function(statistics, p, prob, n_scenarios, n_variables) {

  effective_scenarios <- ens(p)

  structure(
    list(
      type = "single",
      statistics = statistics,
      effective_scenarios = effective_scenarios,
      scenario_share = effective_scenarios / n_scenarios,
      n_scenarios = n_scenarios,
      n_variables = n_variables,
      prob = prob
    ),
    class = "ffp_stats"
  )
}

new_ffp_stats_comparison <- function(prior, posterior, prior_p, posterior_p, prob, n_scenarios, n_variables) {

  prior_ens     <- ens(prior_p)
  posterior_ens <- ens(posterior_p)

  change <- ffp_stats_change(
    prior     = prior,
    posterior = posterior
  )

  effective_scenarios <- tibble::tibble(
    distribution   = c("prior", "posterior"),
    ens            = c(prior_ens, posterior_ens),
    scenario_share = c(prior_ens / n_scenarios, posterior_ens / n_scenarios)
  )

  structure(
    list(
      type = "comparison",
      prior = prior,
      posterior = posterior,
      change = change,
      effective_scenarios = effective_scenarios,
      ens_retained = posterior_ens / prior_ens,
      n_scenarios = n_scenarios,
      n_variables = n_variables,
      prob = prob
    ),
    class = "ffp_stats"
  )
}

ffp_stats_compare <- function(x, prior, posterior, prob = 0.01) {

  x    <- ffp_stats_prepare_data(x)
  prob <- ffp_stats_validate_prob(prob)

  n_scenarios <- nrow(x)
  n_variables <- ncol(x)

  prior     <- ffp_stats_prepare_probabilities(p = prior, n_scenarios = n_scenarios)
  posterior <- ffp_stats_prepare_probabilities(p = posterior, n_scenarios = n_scenarios)

  prior_stats     <- ffp_stats_compute(x = x, p = prior, prob = prob)
  posterior_stats <- ffp_stats_compute(x = x, p = posterior, prob = prob)

  new_ffp_stats_comparison(
    prior = prior_stats,
    posterior = posterior_stats,
    prior_p = prior,
    posterior_p = posterior,
    prob = prob,
    n_scenarios = n_scenarios,
    n_variables = n_variables
  )
}

ffp_stats_change <- function(prior, posterior) {
  statistic_names <- setdiff(names(prior), "variable")

  change <- posterior
  change[statistic_names] <- posterior[statistic_names] - prior[statistic_names]
  change
}

#' @export
print.ffp_stats <- function(x, ...) {
  if (identical(x$type, "opinion_pool")) {
    return(ffp_stats_print_opinion_pool(x))
  }

  if (identical(x$type, "comparison")) {
    return(ffp_stats_print_comparison(x))
  }

  ffp_stats_print_single(x)
}

ffp_stats_print_opinion_pool <- function(x) {
  effective <- x$effective_scenarios

  prior <- effective[effective$distribution == "prior", , drop = FALSE]
  full_confidence <- effective[effective$distribution == "full_confidence", , drop = FALSE]
  posterior <- effective[effective$distribution == "posterior", , drop = FALSE]

  cli::cli_text("<{.cls ffp_stats}>")
  cli::cli_text(
    "Prior -> Full Confidence -> Posterior Empirical Distribution"
  )
  cli::cli_text("")

  cli::cli_dl(
    c(
      "Scenarios" = format(
        x$n_scenarios,
        big.mark = ",",
        scientific = FALSE
      ),
      "Variables" = format(
        x$n_variables,
        big.mark = ",",
        scientific = FALSE
      ),
      "Confidence" = sprintf(
        "%.1f%%",
        100 * x$confidence
      ),
      "Tail probability" = sprintf(
        "%.1f%%",
        100 * x$prob
      )
    )
  )

  cli::cli_text("")
  cli::cli_text("{.strong Effective scenarios}")

  cli::cli_dl(
    c(
      "Prior ENS" = sprintf(
        "%.1f (%.1f%%)",
        prior$ens,
        100 * prior$scenario_share
      ),
      "Full-confidence ENS" = sprintf(
        "%.1f (%.1f%%)",
        full_confidence$ens,
        100 * full_confidence$scenario_share
      ),
      "Posterior ENS" = sprintf(
        "%.1f (%.1f%%)",
        posterior$ens,
        100 * posterior$scenario_share
      ),
      "ENS retained" = sprintf(
        "%.1f%%",
        100 * x$ens_retained
      )
    )
  )

  invisible(x)
}

ffp_stats_print_single <- function(x) {
  cli::cli_text("<{.cls ffp_stats}>")
  cli::cli_text("Flexible Empirical Distribution")
  cli::cli_text("")

  cli::cli_dl(c(
    "Scenarios" = format(
      x$n_scenarios,
      big.mark = ",",
      scientific = FALSE
    ),
    "Variables" = format(
      x$n_variables,
      big.mark = ",",
      scientific = FALSE
    ),
    "Tail probability" = sprintf(
      "%.1f%%",
      100 * x$prob
    )
  ))

  cli::cli_text("")
  cli::cli_text("{.strong Effective scenarios}")

  cli::cli_dl(c(
    "ENS" = format(
      round(x$effective_scenarios, 1),
      nsmall = 1,
      big.mark = ",",
      scientific = FALSE
    ),
    "Scenario share" = sprintf(
      "%.1f%%",
      100 * x$scenario_share
    )
  ))

  invisible(x)
}

ffp_stats_print_comparison <- function(x) {
  prior <- x$effective_scenarios[
    x$effective_scenarios$distribution == "prior",
    ,
    drop = FALSE
  ]

  posterior <- x$effective_scenarios[
    x$effective_scenarios$distribution == "posterior",
    ,
    drop = FALSE
  ]

  cli::cli_text("<{.cls ffp_stats}>")
  cli::cli_text("Prior -> Posterior Full Confidence Distribution")
  cli::cli_text("")

  cli::cli_dl(c(
    "Scenarios" = format(
      x$n_scenarios,
      big.mark = ",",
      scientific = FALSE
    ),
    "Variables" = format(
      x$n_variables,
      big.mark = ",",
      scientific = FALSE
    ),
    "Tail probability" = sprintf(
      "%.1f%%",
      100 * x$prob
    )
  ))

  cli::cli_text("")
  cli::cli_text("{.strong Effective scenarios}")

  cli::cli_dl(c(
    "Prior ENS" = sprintf(
      "%.1f (%.1f%%)",
      prior$ens,
      100 * prior$scenario_share
    ),
    "Posterior ENS" = sprintf(
      "%.1f (%.1f%%)",
      posterior$ens,
      100 * posterior$scenario_share
    ),
    "ENS retained" = sprintf(
      "%.1f%%",
      100 * x$ens_retained
    )
  ))

  invisible(x)
}

#' @importFrom tibble as_tibble
#' @export
as_tibble.ffp_stats <- function(x, ...) {
  if (identical(x$type, "single")) {
    return(
      tibble::as_tibble(
        x$statistics
      )
    )
  }

  prior <- dplyr::mutate(
    x$prior,
    distribution = "prior",
    .after = "variable"
  )

  posterior <- dplyr::mutate(
    x$posterior,
    distribution = "posterior",
    .after = "variable"
  )

  dplyr::bind_rows(
    prior,
    posterior
  )
}


ffp_stats_prepare_data <- function(x) {

  if (is.data.frame(x)) {
    is_numeric <- vapply(x, is.numeric, logical(1))
    if (!any(is_numeric)) {
      cli::cli_abort("{.arg x} must contain at least one numeric column.")
    }
    x <- as.matrix(x[ , is_numeric, drop = FALSE])
  } else if (is.numeric(x) && is.null(dim(x))) {
    x <- matrix(as.double(x), ncol = 1, dimnames = list(NULL, "x"))
  } else {
    x <- as.matrix(x)
  }

  if (!is.numeric(x)) {
    cli::cli_abort("{.arg x} must contain numeric scenarios.")
  }

  if (nrow(x) == 0L) {
    cli::cli_abort("{.arg x} must contain at least one scenario.")
  }

  if (ncol(x) == 0L) {
    cli::cli_abort("{.arg x} must contain at least one variable.")
  }

  if (any(!is.finite(x))) {
    cli::cli_abort("{.arg x} must contain only finite values.")
  }

  storage.mode(x) <- "double"

  variable_names <- colnames(x)

  if (is.null(variable_names)) {
    variable_names <- if (ncol(x) == 1L) "x" else paste0("variable_", seq_len(ncol(x)))
    colnames(x)    <- variable_names
  }

  if (anyNA(variable_names) || any(!nzchar(variable_names)) || anyDuplicated(variable_names)) {
    cli::cli_abort("Variables in {.arg x} must have unique, non-empty names.")
  }

  x
}


ffp_stats_prepare_probabilities <- function(p, n_scenarios) {
  if (is.null(p)) {
    p <- rep(1 / n_scenarios, n_scenarios)
    return(as_ffp(p))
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


ffp_stats_validate_prob <- function(prob) {
  valid <- is.numeric(prob) && is.null(dim(prob)) && length(prob) == 1L && !is.na(prob) && is.finite(prob)

  if (!valid) {
    cli::cli_abort(
      "{.arg prob} must be a single finite number."
    )
  }

  prob <- as.double(prob)

  if (prob <= 0 || prob >= 1) {
    cli::cli_abort(
      "{.arg prob} must be strictly between 0 and 1."
    )
  }

  prob
}


ffp_stats_compute <- function(x, p, prob) {

  p <- vctrs::vec_data(p)
  mean <- unname(colSums(x * p))
  centered <- sweep(x, MARGIN = 2, STATS = mean, FUN = "-")
  variance <- unname(colSums(centered^2 * p))
  sd <- sqrt(variance)
  third_moment <- unname(colSums(centered^3 * p))
  fourth_moment <- unname(colSums(centered^4 * p))
  skewness <- rep(NA_real_, ncol(x))
  kurtosis <- rep(NA_real_, ncol(x))

  non_degenerate <- sd > 0

  skewness[non_degenerate] <- third_moment[non_degenerate] / sd[non_degenerate]^3
  kurtosis[non_degenerate] <- fourth_moment[non_degenerate] / sd[non_degenerate]^4

  tail_stats <- vapply(
    seq_len(ncol(x)),
    function(column) ffp_stats_lower_tail(x = x[, column], p = p, prob = prob),
    FUN.VALUE = c(quantile = 0, expected_shortfall = 0)
  )

  tibble::tibble(
    variable = colnames(x),
    mean     = mean,
    sd       = sd,
    skewness = skewness,
    kurtosis = kurtosis,
    quantile = unname(tail_stats["quantile", ]),
    expected_shortfall = unname(tail_stats["expected_shortfall", ])
  )
}

ffp_stats_lower_tail <- function(x, p, prob) {

  ordering <- order(x)

  x <- x[ordering]
  p <- p[ordering]

  cumulative_probability <- cumsum(p)

  quantile_index <- which(cumulative_probability >= prob)[1L]
  quantile       <- x[[quantile_index]]

  below_quantile    <- x < quantile
  probability_below <- sum(p[below_quantile])
  remaining_probability <- prob - probability_below

  expected_shortfall <- (sum(x[below_quantile] * p[below_quantile]) + quantile * remaining_probability) / prob

  c(quantile = quantile, expected_shortfall = expected_shortfall)
}

#' Summarize FFP Distribution Statistics
#'
#' Extracts a focused view of an [ffp_stats] object by either variable or
#' statistic.
#'
#' Supply exactly one of `variable` or `statistic`. Selecting a variable shows
#' all available statistics for that variable, while selecting a statistic
#' compares that statistic across all variables.
#'
#' For comparison objects created from an [ffp_fit] or `ffp_opinion_pool`, the
#' corresponding prior and posterior distributions are shown side by side.
#'
#' @param object An [ffp_stats] object.
#' @param variable Optional single variable name to summarize.
#' @param statistic Optional statistic name. Supported values are `"mean"`,
#'   `"sd"`, `"skewness"`, `"kurtosis"`, `"quantile"`, and
#'   `"expected_shortfall"`.
#' @param ... Additional arguments. Currently unused.
#'
#' @return An object of class `summary_ffp_stats`. Use
#'   `tibble::as_tibble()` to extract the underlying table.
#'
#' @seealso [ffp_stats()]
#'
#' @export
#' @examples
#' x <- matrix(
#'   c(
#'     -0.04, 0.02,
#'     -0.01, 0.01,
#'      0.02, 0.00,
#'      0.05, 0.03
#'   ),
#'   ncol = 2,
#'   byrow = TRUE,
#'   dimnames = list(NULL, c("equity", "bonds"))
#' )
#'
#' stats <- ffp_stats(x)
#'
#' summary(stats, variable = "equity")
#'
#' summary(stats, statistic = "sd")
summary.ffp_stats <- function(object, variable = NULL, statistic = NULL, ...) {

  if (!is.null(variable) && !is.null(statistic)) {
    cli::cli_abort(
      "Supply only one of {.arg variable} or {.arg statistic}."
    )
  }

  if (is.null(variable) && is.null(statistic)) {
    cli::cli_abort(c(
      "Supply either {.arg variable} or {.arg statistic}.",
      "i" = "Use {.code summary(x, variable = \"asset_a\")} to inspect one variable.",
      "i" = "Use {.code summary(x, statistic = \"sd\")} to compare one statistic."
    ))
  }

  if (!is.null(variable)) {
    variable <- ffp_stats_validate_summary_variable(object, variable)

    return(
      new_summary_ffp_stats(
        data = ffp_stats_summary_variable(
          object,
          variable
        ),
        view = "variable",
        label = variable,
        prob = object$prob
      )
    )
  }

  statistic <- ffp_stats_validate_summary_statistic(statistic)

  new_summary_ffp_stats(
    data = ffp_stats_summary_statistic(object, statistic),
    view = "statistic",
    label = statistic,
    prob = object$prob
  )
}


new_summary_ffp_stats <- function(data, view, label, prob) {
  structure(
    list(
      data = data,
      view = view,
      label = label,
      prob = prob
    ),
    class = "summary_ffp_stats"
  )
}

ffp_stats_statistic_names <- function() {
  c(
    "mean",
    "sd",
    "skewness",
    "kurtosis",
    "quantile",
    "expected_shortfall"
  )
}

ffp_stats_validate_summary_variable <- function(object, variable) {

  if (!is.character(variable) || length(variable) != 1L || is.na(variable) || !nzchar(variable)) {
    cli::cli_abort(
      "{.arg variable} must be a single variable name."
    )
  }

  variables <- if (identical(object$type, "single")) {
    object$statistics$variable
  } else {
    object$prior$variable
  }

  if (!variable %in% variables) {
    cli::cli_abort(c(
      "Unknown variable {.val {variable}}.",
      "i" = "Available variables are: {.val {variables}}."
    ))
  }

  variable
}


ffp_stats_validate_summary_statistic <- function(statistic) {

  statistics <- ffp_stats_statistic_names()

  if (!is.character(statistic) || length(statistic) != 1L || is.na(statistic) || !nzchar(statistic)) {
    cli::cli_abort(
      "{.arg statistic} must be a single statistic name."
    )
  }

  if (!statistic %in% statistics) {
    cli::cli_abort(c(
      "Unknown statistic {.val {statistic}}.",
      "i" = "Available statistics are: {.val {statistics}}."
    ))
  }

  statistic
}

ffp_stats_summary_variable <- function(object, variable) {

  statistic_names <- ffp_stats_statistic_names()

  if (identical(object$type, "single")) {
    values <- object$statistics[object$statistics$variable == variable, statistic_names, drop = FALSE]
    return(tibble::tibble(statistic = statistic_names, value = unname(as.numeric(values[1, ]))))
  }

  if (identical(object$type, "opinion_pool")) {
    prior            <- object$prior[object$prior$variable == variable, statistic_names, drop = FALSE]
    full_confidence  <- object$full_confidence[object$full_confidence$variable == variable, statistic_names, drop = FALSE]
    posterior        <- object$posterior[object$posterior$variable == variable, statistic_names, drop = FALSE]
    full_confidence_change <- object$full_confidence_change[object$full_confidence_change$variable == variable, statistic_names, drop = FALSE]
    posterior_change <- object$posterior_change[object$posterior_change$variable == variable, statistic_names, drop = FALSE]

    return(
      tibble::tibble(
        statistic = statistic_names,
        prior = unname(as.numeric(prior[1, ])),
        full_confidence = unname(as.numeric(full_confidence[1, ])),
        posterior = unname(as.numeric(posterior[1, ])),
        full_confidence_change = unname(as.numeric(full_confidence_change[1, ])),
        posterior_change = unname(as.numeric(posterior_change[1, ]))
      )
    )
  }

  prior     <- object$prior[object$prior$variable == variable, statistic_names, drop = FALSE]
  posterior <- object$posterior[object$posterior$variable == variable, statistic_names, drop = FALSE]
  change    <- object$change[object$change$variable == variable, statistic_names, drop = FALSE]

  tibble::tibble(
    statistic = statistic_names,
    prior = unname(as.numeric(prior[1, ])),
    posterior = unname(as.numeric(posterior[1, ])),
    change = unname(as.numeric(change[1, ]))
  )
}

ffp_stats_summary_statistic <- function(object, statistic) {
  if (identical(object$type, "single")) {
    return(
      tibble::tibble(
        variable = object$statistics$variable,
        value = object$statistics[[statistic]]
      )
    )
  }

  if (identical(object$type, "opinion_pool")) {
    return(
      tibble::tibble(
        variable = object$prior$variable,
        prior = object$prior[[statistic]],
        full_confidence = object$full_confidence[[statistic]],
        posterior = object$posterior[[statistic]],
        full_confidence_change = object$full_confidence_change[[statistic]],
        posterior_change = object$posterior_change[[statistic]]
      )
    )
  }

  tibble::tibble(
    variable = object$prior$variable,
    prior = object$prior[[statistic]],
    posterior = object$posterior[[statistic]],
    change = object$change[[statistic]]
  )
}

#' @export
print.summary_ffp_stats <- function(
    x,
    ...
) {
  cli::cli_text("{.cls summary_ffp_stats}")

  if (identical(x$view, "variable")) {
    cli::cli_text(
      "Variable: {.val {x$label}}"
    )
  } else {
    label <- ffp_stats_format_statistic(
      statistic = x$label,
      prob = x$prob
    )

    cli::cli_text(
      "Statistic: {label}"
    )
  }

  cli::cli_text("")

  print(
    x$data
  )

  invisible(x)
}

ffp_stats_format_statistic <- function(
    statistic,
    prob
) {
  if (identical(statistic, "quantile")) {
    return(
      sprintf(
        "%.1f%% quantile",
        100 * prob
      )
    )
  }

  if (identical(statistic, "expected_shortfall")) {
    return(
      sprintf(
        "%.1f%% expected shortfall",
        100 * prob
      )
    )
  }

  statistic
}

#' @export
as_tibble.summary_ffp_stats <- function(x, ...) {
  tibble::as_tibble(x$data)
}

#' @rdname ffp_stats
#'
#' @details
#' When `x` is an [ffp_fit], `ffp_stats()` compares the empirical distribution
#' implied by the prior probabilities with the distribution implied by the
#' fitted posterior probabilities.
#'
#' Because both distributions use exactly the same scenario support, every
#' reported difference is caused exclusively by the change in scenario
#' probabilities produced by Entropy Pooling.
#'
#' Changes are reported as posterior minus prior.
#'
#' @export
ffp_stats.ffp_fit <- function(x, prob = 0.01, ...) {
  validate_ffp_fit(x)

  ffp_stats_compare(
    x = x$model$scenarios,
    prior = x$prior,
    posterior = x$posterior,
    prob = prob
  )
}

#' @rdname ffp_stats
#'
#' @details
#' When `x` is an `ffp_opinion_pool`, three probability distributions are
#' compared:
#'
#' - the original prior;
#' - the full-confidence posterior produced by [ffp_fit()];
#' - the confidence-weighted posterior produced by
#'   [ffp_opinion_pooling()].
#'
#' `full_confidence_change` and `posterior_change` are both measured relative
#' to the original prior.
#'
#' @export
ffp_stats.ffp_opinion_pool <- function(x, prob = 0.01, ...) {
  validate_ffp_opinion_pool(x)

  ffp_stats_opinion_pool(
    x = x$fit$model$scenarios,
    prior = x$prior,
    full_confidence = x$full_confidence_posterior,
    posterior = x$posterior,
    confidence = x$confidence,
    prob = prob
  )
}

ffp_stats_opinion_pool <- function(x, prior, full_confidence, posterior, confidence, prob = 0.01) {
  x    <- ffp_stats_prepare_data(x)
  prob <- ffp_stats_validate_prob(prob)

  n_scenarios <- nrow(x)
  n_variables <- ncol(x)

  prior           <- ffp_stats_prepare_probabilities(p = prior, n_scenarios = n_scenarios)
  full_confidence <- ffp_stats_prepare_probabilities(p = full_confidence, n_scenarios = n_scenarios)
  posterior       <- ffp_stats_prepare_probabilities(p = posterior, n_scenarios = n_scenarios)

  prior_stats <- ffp_stats_compute(x = x, p = prior,prob = prob)

  full_confidence_stats <- ffp_stats_compute(x = x, p = full_confidence, prob = prob)
  posterior_stats       <- ffp_stats_compute(x = x, p = posterior, prob = prob)

  new_ffp_stats_opinion_pool(
    prior = prior_stats,
    full_confidence = full_confidence_stats,
    posterior = posterior_stats,
    prior_p = prior,
    full_confidence_p = full_confidence,
    posterior_p = posterior,
    confidence = confidence,
    prob = prob,
    n_scenarios = n_scenarios,
    n_variables = n_variables
  )
}

new_ffp_stats_opinion_pool <- function(prior, full_confidence, posterior, prior_p, full_confidence_p, posterior_p, confidence, prob, n_scenarios, n_variables) {

  prior_ens           <- ens(prior_p)
  full_confidence_ens <- ens(full_confidence_p)
  posterior_ens       <- ens(posterior_p)

  structure(
    list(
      type = "opinion_pool",
      prior = prior,
      full_confidence = full_confidence,
      posterior = posterior,
      full_confidence_change = ffp_stats_change(prior = prior, posterior = full_confidence),
      posterior_change = ffp_stats_change(prior = prior, posterior = posterior),
      effective_scenarios = tibble::tibble(
        distribution = c("prior", "full_confidence", "posterior"),
        ens = c(prior_ens, full_confidence_ens, posterior_ens),
        scenario_share = c(prior_ens, full_confidence_ens, posterior_ens) / n_scenarios),
      full_confidence_ens_retained = full_confidence_ens / prior_ens,
      ens_retained = posterior_ens / prior_ens,
      confidence = confidence,
      n_scenarios = n_scenarios,
      n_variables = n_variables,
      prob = prob
    ),
    class = "ffp_stats"
  )
}

#' @importFrom tibble as_tibble
#' @export
as_tibble.ffp_stats <- function(x, ...) {
  if (identical(x$type, "single")) {
    return(tibble::as_tibble(x$statistics))
  }

  if (identical(x$type, "opinion_pool")) {
    prior <- dplyr::mutate(x$prior, distribution = "prior", .after = "variable")
    full_confidence <- dplyr::mutate(x$full_confidence, distribution = "full_confidence", .after = "variable")
    posterior <- dplyr::mutate(x$posterior, distribution = "posterior", .after = "variable")

    return(dplyr::bind_rows(prior, full_confidence, posterior))
  }

  prior     <- dplyr::mutate(x$prior, distribution = "prior", .after = "variable")
  posterior <- dplyr::mutate(x$posterior, distribution = "posterior", .after = "variable")

  dplyr::bind_rows(prior, posterior)
}

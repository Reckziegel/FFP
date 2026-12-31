#' Summary Statistics for Empirical Distributions
#'
#' Compute probability-weighted descriptive statistics and lower-tail
#' risk measures for each scenario variable.
#'
#' @param x A numeric vector, matrix, time series or data frame containing
#'   scenario observations.
#' @param p An object of class `ffp` containing one probability per
#'   scenario.
#' @param level A single number strictly between zero and one specifying
#'   the lower-tail probability. Equivalent to `tail_prob` in
#'   [ffp_risk()]. Defaults to `0.01`.
#'
#' @details
#' Descriptive statistics follow the same mathematical definitions
#' as [ffp_stats()]. Excess kurtosis is zero for a normal distribution.
#' For a distribution concentrated at a single value, skewness and
#' excess kurtosis are undefined and reported as `NA_real_`.
#'
#' Value at Risk and Expected Shortfall follow the loss convention
#' of [ffp_risk()]. Expected Shortfall uses exactly the requested
#' tail probability, including fractional probability mass at the
#' quantile boundary when necessary.
#'
#' @section Lifecycle:
#'
#' `r lifecycle::badge("superseded")`
#'
#' This function is retained for backward compatibility.
#' For new applications, use [ffp_stats()] to compute descriptive
#' statistics and [ffp_risk()] to evaluate lower-tail risk measures.
#'
#' Both functions can also operate directly on fitted flexible
#' probability models and opinion pools, facilitating comparisons
#' across probability distributions.
#'
#' @return A tibble with one row per variable and seven columns:
#'
#' * `variable`: variable name.
#' * `mean`: probability-weighted mean.
#' * `sd`: probability-weighted standard deviation.
#' * `skewness`: standardized third central moment.
#' * `excess_kurtosis`: standardized fourth central moment minus three.
#' * `value_at_risk`: Value at Risk using the loss convention.
#' * `expected_shortfall`: Expected Shortfall using the loss convention.
#'
#' @seealso
#' [ffp_stats()] for probability-weighted descriptive statistics.
#'
#' [ffp_risk()] for probability-weighted lower-tail risk measures.
#'
#' [ffp_model()] and [ffp_prior()] for associating probabilities with
#' scenario data.
#'
#' [ffp_probabilities()] for extracting scenario probabilities.
#'
#' @export
#'
#' @examples
#' # Consider daily log returns on four European equity indices.
#' returns <- EuStockMarkets |>
#'   log() |>
#'   diff() |>
#'   as.matrix() |>
#'   as.data.frame()
#'
#' # Give greater importance to recent market observations using
#' # a half-life of approximately two trading months.
#'
#' # Legacy API ----------------------------------------------------------
#'
#' p <- exp_decay(x = returns, lambda = log(2) / 42)
#'
#' empirical_stats(returns, p, level = 0.05)
#'
#' # Modern API ----------------------------------------------------------
#'
#' model <- ffp_model(returns) |>
#'   ffp_prior(prior_exp_decay(half_life = 42))
#'
#' probabilities <- ffp_probabilities(model)
#'
#' # Evaluate descriptive statistics.
#'
#' stats <- ffp_stats(
#'   returns,
#'   p = probabilities$prior
#' )
#' stats
#'
#' # Evaluate risk measures for the worst 5% of outcomes.
#' risk <- ffp_risk(
#'   returns,
#'   p = probabilities$prior,
#'   tail_prob = 0.05
#' )
#' risk
#'
#' # Combine both results to reproduce the legacy output.
#' dplyr::left_join(
#'   tibble::as_tibble(stats),
#'   tibble::as_tibble(risk),
#'   by = "variable"
#' )
empirical_stats <- function(x, p, level = 0.01) {
  UseMethod("empirical_stats", x)
}


#' @rdname empirical_stats
#' @export
empirical_stats.default <- function(x, p, level = 0.01) {
  cli::cli_abort(
    c(
      "{.fn empirical_stats} is not implemented for class {.cls {class(x)}}.",
      "i" = paste0(
        "Supported classes: {.cls numeric}, {.cls matrix}, {.cls ts}, ",
        "{.cls xts}, {.cls data.frame}, {.cls tbl_df}."
      )
    )
  )
}


#' @rdname empirical_stats
#' @export
empirical_stats.numeric <- function(x, p, level = 0.01) {
  legacy_empirical_stats(x = x, p = p, level = level)
}


#' @rdname empirical_stats
#' @export
empirical_stats.matrix <- function(x, p, level = 0.01) {
  legacy_empirical_stats(x = x, p = p, level = level)
}


#' @rdname empirical_stats
#' @export
empirical_stats.ts <- function(x, p, level = 0.01) {
  legacy_empirical_stats(x = x, p = p, level = level)
}


#' @rdname empirical_stats
#' @export
empirical_stats.xts <- function(x, p, level = 0.01) {
  legacy_empirical_stats(x = x, p = p, level = level)
}


#' @rdname empirical_stats
#' @export
empirical_stats.data.frame <- function(x, p, level = 0.01) {
  legacy_empirical_stats(x = x, p = p, level = level)
}


#' @rdname empirical_stats
#' @export
empirical_stats.tbl_df <- function(x, p, level = 0.01) {
  legacy_empirical_stats(x = x, p = p, level = level)
}


legacy_empirical_stats <- function(x, p, level) {
  if (!is_ffp(p)) {
    cli::cli_abort("{.arg p} must be an {.cls ffp} object.")
  }

  tail_prob <- ffp_risk_validate_tail_prob(level)
  x <- ffp_stats_prepare_data(x)
  p <- ffp_stats_prepare_probabilities(p, n_scenarios = nrow(x))

  stats <- ffp_stats_compute(x, p)
  risk <- ffp_risk_compute(x, p, tail_prob = tail_prob)

  tibble::tibble(
    variable = stats$variable,
    mean = stats$mean,
    sd = stats$sd,
    skewness = stats$skewness,
    excess_kurtosis = stats$excess_kurtosis,
    value_at_risk = risk$value_at_risk,
    expected_shortfall = risk$expected_shortfall
  )
}

#' Summary Statistics for Empirical Distributions
#'
#' Compute weighted moments and lower-tail risk measures for each variable.
#'
#' @param x A numeric vector, matrix, time series, or data frame of scenarios.
#' @param p An `ffp` object with one probability per scenario.
#' @param level A single number strictly between 0 and 1. This is the
#'   lower-tail probability, equivalent to `tail_prob` in [ffp_risk()].
#'
#' @details
#' As in [ffp_stats()], `excess_kurtosis` is zero for a normal distribution.
#' For a distribution concentrated at a single value, skewness and
#' excess kurtosis are undefined and reported as `NA_real_`.
#'
#' Value at Risk and Expected Shortfall follow the loss convention of
#' [ffp_risk()]. Expected Shortfall uses exactly the requested tail mass.
#'
#' @return A tibble with one row per variable and seven columns:
#'   `variable`, `mean`, `sd`, `skewness`, `excess_kurtosis`, `value_at_risk`,
#'   and `expected_shortfall`.
#'
#' @export
#'
#' @examples
#' ret <- diff(log(EuStockMarkets))
#' p <- exp_decay(ret, lambda = 0.015)
#' empirical_stats(ret, p, level = 0.05)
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

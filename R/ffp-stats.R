#' Compute probability-weighted descriptive statistics
#'
#' @description
#' Computes the mean, standard deviation, skewness, and excess kurtosis
#' of each scenario variable under flexible probabilities.
#'
#' For fitted models and opinion pools, the resulting statistics allow
#' direct comparisons across the available probability distributions.
#'
#' @param x A numeric vector, matrix, data frame, [ffp_fit()] object,
#'   or [ffp_opinion_pooling()] object. Rows represent scenarios and
#'   columns represent variables. Non-numeric data frame columns are
#'   ignored. All numeric observations must be finite.
#'
#' @param p An optional probability vector containing one probability
#'   per scenario. Probabilities must be nonnegative and sum to one.
#'   When `NULL`, scenarios receive equal probabilities. Available
#'   only when `x` contains scenario data. Fitted models and opinion
#'   pools use their internally stored probabilities.
#'
#' @param ... Additional arguments. Currently unused.
#'
#' @details
#' Let \eqn{X_t} denote the realization of a variable in scenario
#' \eqn{t = 1, \ldots, T}, and let \eqn{p_t} denote the corresponding
#' probability under the distribution being evaluated.
#'
#' The probability-weighted mean is:
#'
#' \deqn{
#'   \mu_p =
#'   \sum_{t = 1}^{T} p_t X_t
#' }
#'
#' The probability-weighted standard deviation is:
#'
#' \deqn{
#'   \sigma_p =
#'   \sqrt{
#'     \sum_{t = 1}^{T} p_t (X_t - \mu_p)^2
#'   }
#' }
#'
#' For \eqn{\sigma_p > 0}, skewness is:
#'
#' \deqn{
#'   \gamma_{1,p} =
#'   \sum_{t = 1}^{T} p_t
#'   \left(
#'     \frac{X_t - \mu_p}{\sigma_p}
#'   \right)^3
#' }
#'
#' Excess kurtosis is:
#'
#' \deqn{
#'   \gamma_{2,p} =
#'   \sum_{t = 1}^{T} p_t
#'   \left(
#'     \frac{X_t - \mu_p}{\sigma_p}
#'   \right)^4 - 3
#' }
#'
#' All statistics describe the probability distribution represented
#' by the scenarios. No finite-sample corrections are applied.
#'
#' Scenarios with zero probability do not contribute to the
#' calculation of these statistics.
#'
#' When the standard deviation is zero, skewness and excess kurtosis
#' are undefined and returned as `NA_real_`.
#'
#' @section Interpreting distributional characteristics:
#' The four descriptive statistics summarize different characteristics
#' of a probability distribution.
#'
#' | Statistic | Interpretation |
#' |:----------|:---------------|
#' | `mean` | Expected value of the variable. |
#' | `sd` | Dispersion around the expected value. |
#' | `skewness` | Direction and magnitude of asymmetry. |
#' | `excess_kurtosis` | Standardized fourth central moment minus three. |
#'
#' Positive skewness indicates a greater contribution from positive
#' deviations to the third central moment. Negative skewness indicates
#' a greater contribution from negative deviations.
#'
#' A symmetric distribution with finite moments has zero skewness,
#' although zero skewness does not necessarily imply symmetry.
#'
#' A normal distribution has zero excess kurtosis. Positive excess
#' kurtosis indicates a standardized fourth central moment greater
#' than that of a normal distribution, while negative excess kurtosis
#' indicates a smaller standardized fourth central moment.
#'
#' Excess kurtosis alone does not determine the probability of
#' exceeding a particular threshold. Use [ffp_probability()] to
#' evaluate specific events and [ffp_risk()] to examine tail risk
#' measures.
#'
#' @section Comparing probability distributions:
#' For fitted models and opinion pools, descriptive statistics are
#' calculated separately under each available probability distribution.
#'
#' | Distribution | `ffp_fit` | `ffp_opinion_pool` |
#' |:-------------|:---------:|:------------------:|
#' | `prior` | Available | Available |
#' | `full_confidence` | Available | Available |
#' | `posterior` | `NA` | Available |
#'
#' When opinion pooling is applied with confidence
#' \eqn{c \in [0,1]}, the confidence-weighted posterior probabilities
#' are:
#'
#' \deqn{
#'   p_{c,t} = (1 - c)p_t + c\widetilde{p}_t
#' }
#'
#' where \eqn{p_t} denotes the prior probability and
#' \eqn{\widetilde{p}_t} denotes the full-confidence posterior
#' probability of scenario \eqn{t}.
#'
#' The corresponding posterior mean is linear in the confidence
#' level:
#'
#' \deqn{
#'   \mu_{p_c}
#'   =
#'   (1 - c)\mu_p + c\mu_{\widetilde{p}}
#' }
#'
#' Standard deviation, skewness, and excess kurtosis are generally
#' nonlinear functions of confidence. These statistics are recalculated
#' using the confidence-weighted posterior probabilities.
#'
#' @section Exploring results:
#' The `summary()` method provides two complementary ways to inspect
#' an `ffp_stats` object.
#'
#' - `summary(object, variable = "equity")` displays all four
#'   descriptive statistics for a selected variable.
#' - `summary(object, statistic = "skewness")` displays a selected
#'   statistic across all variables.
#'
#' Exactly one of `variable` or `statistic` must be supplied.
#'
#' Available statistics are `"mean"`, `"sd"`, `"skewness"`, and
#' `"excess_kurtosis"`.
#'
#' For fitted models and opinion pools, the summary also reports
#' changes relative to the prior distribution.
#'
#' For a selected statistic \eqn{S}, the full-confidence change is:
#'
#' \deqn{
#'   \Delta S_{\mathrm{full}}
#'   =
#'   S_{\widetilde{p}} - S_p
#' }
#'
#' The confidence-weighted posterior change is:
#'
#' \deqn{
#'   \Delta S_{\mathrm{posterior}}
#'   =
#'   S_{p_c} - S_p
#' }
#'
#' The results can also be manipulated directly with `dplyr` or
#' converted to a conventional tibble using `tibble::as_tibble()`.
#'
#' @return
#' A tibble of class `ffp_stats` containing the probability-weighted
#' descriptive statistics.
#'
#' For a numeric vector, matrix, or data frame, the result contains
#' one row per variable and five columns:
#'
#' - `variable`: Variable name.
#' - `mean`: Probability-weighted mean.
#' - `sd`: Probability-weighted standard deviation.
#' - `skewness`: Standardized third central moment.
#' - `excess_kurtosis`: Standardized fourth central moment minus three.
#'
#' For fitted models and opinion pools, the result contains three
#' rows per variable and an additional `distribution` column identifying
#' the probabilities used in each calculation:
#'
#' - `prior`: Original prior probabilities.
#' - `full_confidence`: Posterior probabilities obtained from
#'   [ffp_fit()].
#' - `posterior`: Confidence-weighted posterior probabilities obtained
#'   from [ffp_opinion_pooling()].
#'
#' Statistics associated with the `posterior` distribution are
#' `NA_real_` until opinion pooling is performed.
#'
#' The result stores the number of scenarios in the `n_scenarios`
#' attribute and the confidence level in the `confidence` attribute,
#' when applicable.
#'
#' @seealso
#' [ffp_moments()], [ffp_risk()], [ffp_mean()],
#' [ffp_variance()], [ffp_volatility()], and [ffp_probabilities()].
#'
#' @export
#'
#' @examples
#' # Example 1: Same expected return and volatility, opposite skewness
#' # -----------------------------------------------------------------
#' # A portfolio manager is comparing two systematic investment
#' # strategies with different return profiles.
#' #
#' # The trend-following strategy occasionally generates large gains.
#' # The carry strategy generates more frequent moderate gains but
#' # occasionally experiences large losses.
#' #
#' # Monthly returns are expressed in decimal form.
#'
#' strategies <- data.frame(
#'   trend_following = c(rep(0.005, 9), 0.055),
#'   carry = c(rep(0.015, 9), -0.035)
#' )
#'
#' # Compute descriptive statistics under equal probabilities.
#' stats <- ffp_stats(strategies)
#' stats
#'
#' # Both strategies have an expected monthly return of 1%,
#' # a standard deviation of 1.5%, and excess kurtosis of
#' # approximately 5.11.
#'
#' # Compare their return asymmetries.
#' summary(stats, statistic = "skewness")
#'
#' # The trend-following strategy has skewness of approximately 2.67.
#' # The carry strategy has skewness of approximately -2.67.
#' #
#' # Identical expected returns and volatilities can coexist with
#' # substantially different return asymmetries.
#'
#' # Suppose the manager increases the probability of the final
#' # scenario from 10% to 20%.
#'
#' p <- c(rep(0.80 / 9, 9), 0.20)
#'
#' stressed_stats <- ffp_stats(strategies, p = p)
#'
#' stressed_stats
#'
#' # Expected monthly returns increase to 1.5% for trend following
#' # and decline to 0.5% for carry.
#' #
#' # Both strategies now have a standard deviation of 2%.
#' # Their respective skewness values are 1.5 and -1.5.
#'
#' # Examine the change in excess kurtosis.
#' summary(stressed_stats, statistic = "excess_kurtosis")
#'
#' # Excess kurtosis declines from approximately 5.11 to 0.25
#' # for both strategies, even though the probability of the
#' # final scenario has doubled.
#' #
#' # The final outcome is now less extreme relative to the new
#' # mean and standard deviation of each distribution.
#' #
#' # These stylized distributions illustrate the distinction between
#' # standardized moments and the probability of specific outcomes.
#'
#'
#' # Example 2: Agricultural production and parametric insurance
#' # -----------------------------------------------------------------
#' # An agricultural producer is considering a parametric insurance
#' # policy that pays a fixed amount when a regional rainfall index
#' # falls below a specified threshold.
#' #
#' # The producer faces basis risk because local crop losses may
#' # occur even when the regional rainfall index does not trigger
#' # an insurance payment.
#' #
#' # How does the insurance contract affect the distribution of
#' # operating profits?
#'
#' # Consider ten equally likely weather scenarios.
#' # All monetary amounts are expressed in millions of BRL.
#'
#' scenarios <- data.frame(
#'   operating_profit = c(rep(12, 8), -8, -8),
#'   drought = c(rep(0, 8), 1, 1),
#'   insurance_payment = c(rep(0, 9), 16)
#' )
#'
#' # Both drought scenarios generate operating losses, but only
#' # the final scenario triggers an insurance payment.
#'
#' premium <- 3
#'
#' scenarios <- scenarios |>
#'   dplyr::mutate(
#'     insured_profit = operating_profit +
#'       insurance_payment - premium
#'   )
#'
#' # A new weather forecast increases the estimated probability
#' # of drought from 20% to 50%.
#'
#' fit <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform()) |>
#'   ffp_view(
#'     view_probability(
#'       drought == 1,
#'       target = 0.50
#'     )
#'   ) |>
#'   ffp_fit()
#'
#' # Compare the prior and full-confidence distributions.
#' ffp_stats(fit)
#'
#' # Management assigns 50% confidence to the weather forecast.
#' pool <- ffp_opinion_pooling(
#'   fit,
#'   confidence = 0.50
#' )
#'
#' # The confidence-weighted probability of drought is 35%.
#' ffp_probability(pool, drought == 1)
#'
#' # Compute descriptive statistics across all distributions.
#' stats <- ffp_stats(pool)
#'
#' # Inspect operating profits without insurance.
#' summary(stats, variable = "operating_profit")
#'
#' # Inspect operating profits with insurance.
#' summary(stats, variable = "insured_profit")
#'
#' # Compare expected values across all scenario variables.
#' summary(stats, statistic = "mean")
#'
#' # Compare the confidence-weighted distributions of operating
#' # profits with and without insurance.
#' stats |>
#'   dplyr::filter(
#'     distribution == "posterior",
#'     variable %in% c("operating_profit", "insured_profit")
#'   )
#'
#' # Under the confidence-weighted posterior distribution, insurance
#' # reduces expected operating profit from BRL 5 million to
#' # BRL 4.8 million.
#' #
#' # The standard deviation declines from approximately BRL 9.54
#' # million to BRL 7.43 million, a reduction of about 22%.
#' #
#' # However, skewness declines from approximately -0.63 to -1.57,
#' # while excess kurtosis increases from approximately -1.60 to 0.65.
#' #
#' # In the drought scenario that fails to trigger an indemnity,
#' # the insurance premium increases the operating loss from
#' # BRL 8 million to BRL 11 million.
#'
#' # Evaluate how the expected profitability of insurance changes
#' # across the three probability distributions.
#' stats |>
#'   dplyr::filter(
#'     variable %in% c("operating_profit", "insured_profit")
#'   ) |>
#'   dplyr::select(variable, distribution, mean) |>
#'   tidyr::pivot_wider(
#'     names_from = distribution,
#'     values_from = mean
#'   )
#'
#' # Under the prior, insurance reduces expected operating profit
#' # from BRL 8 million to BRL 6.6 million.
#' #
#' # Under full confidence, insurance increases expected operating
#' # profit from BRL 2 million to BRL 3 million.
#' #
#' # Management can use these results to evaluate the cost of
#' # protection, the remaining basis risk, and the suitability
#' # of the rainfall index used in the contract.
#' #
#' # All weather scenarios and insurance terms are hypothetical.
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
  stable_standardized_moments(x = x, p = p)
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

#' Summarize distribution statistics
#'
#' @description
#' Examines the descriptive statistics of a single variable or compares
#' a selected statistic across multiple variables and probability
#' distributions.
#'
#' @param object An object of class `ffp_stats` returned by [ffp_stats()].
#'
#' @param variable A single character string identifying the variable
#'   whose descriptive statistics should be displayed.
#'
#' @param statistic A single character string identifying the statistic
#'   to compare across variables. One of `"mean"`, `"sd"`, `"skewness"`
#'   or `"excess_kurtosis"`.
#'
#' @param ... Reserved for future extensions. Must be empty.
#'
#' @details
#' Supply exactly one of `variable` or `statistic`. Selecting a variable
#' displays its mean, standard deviation, skewness and excess kurtosis.
#' Selecting a statistic allows the same distributional characteristic
#' to be compared across all variables.
#'
#' For fitted models and opinion pools, the summary also reports how
#' the selected statistics change after incorporating the specified
#' views. This makes it possible to examine both the direct implications
#' of a view and its effects on other variables through their dependence
#' structure.
#'
#' @section Interpreting changes:
#'
#' Changes are calculated by subtracting the prior statistic from the
#' corresponding full-confidence or confidence-weighted posterior
#' statistic. These differences retain the original units of the
#' statistic. For example, an increase in volatility from 15% to 20%
#' produces a change of 0.05, corresponding to five percentage points.
#'
#' The confidence-weighted posterior statistics are computed directly
#' from the probabilities obtained through [ffp_opinion_pooling()].
#' Consequently, changes in standard deviation, skewness and excess
#' kurtosis may vary nonlinearly with confidence.
#'
#' @return
#' An object of class `summary_ffp_stats` containing the following
#' components:
#'
#' - `data`: A tibble containing the selected statistics and comparisons.
#' - `view`: Either `"variable"` or `"statistic"`, depending on the
#'   selected argument.
#' - `label`: Name of the selected variable or statistic.
#'
#' The first column of the comparison table is `statistic` when a
#' variable is selected and `variable` when a statistic is selected.
#' For statistics computed directly from a numeric vector, matrix or
#' data frame, the corresponding values are reported in `value`.
#'
#' For fitted models and opinion pools, the comparison table contains
#' the following additional columns:
#'
#' - `prior`: Statistic under the prior distribution.
#' - `full_confidence`: Statistic under the full-confidence posterior
#'   distribution.
#' - `posterior`: Statistic under the confidence-weighted posterior
#'   distribution.
#' - `full_confidence_change`: Difference between `full_confidence`
#'   and `prior`.
#' - `posterior_change`: Difference between `posterior` and `prior`.
#'
#' Before opinion pooling, `posterior` and `posterior_change` are
#' returned as `NA_real_`. Use [tibble::as_tibble()] to extract the
#' comparison table for further analysis.
#'
#' @seealso
#' [ffp_stats()], [ffp_mean()], [ffp_volatility()], [ffp_risk()]
#' and [ffp_opinion_pooling()].
#'
#' @export
#'
#' @examples
#' # Examining descriptive statistics ------------------------------------
#'
#' # Consider five joint return scenarios for equities and bonds.
#'
#' returns <- data.frame(
#'   equities = c(-0.08, -0.02, 0.01, 0.04, 0.06),
#'   bonds = c(0.03, 0.01, 0.00, -0.01, -0.02)
#' )
#'
#' stats <- ffp_stats(returns)
#'
#' # Examine all four descriptive statistics for equities.
#' summary(stats, variable = "equities")
#'
#' # Compare volatility across asset classes.
#' summary(stats, statistic = "sd")
#'
#' # Flight to quality ---------------------------------------------------
#'
#' # A portfolio manager anticipates a deterioration in financial
#' # conditions and raises the probability of negative equity returns
#' # from 40% to 60%.
#'
#' fit <- ffp_model(returns) |>
#'   ffp_prior(prior_uniform()) |>
#'   ffp_view(
#'     view_probability(
#'       equities < 0,
#'       target = 0.60
#'     )
#'   ) |>
#'   ffp_fit()
#'
#' # The manager assigns 50% confidence to this assessment.
#'
#' pooled <- ffp_opinion_pooling(
#'   fit,
#'   confidence = 0.50
#' )
#'
#' stats <- ffp_stats(pooled)
#'
#' # Examine how the view affects the distribution of equity returns.
#' summary(stats, variable = "equities")
#'
#' # Compare expected returns across asset classes and distributions.
#' summary(stats, statistic = "mean")
#'
#' # Under the prior distribution, both asset classes have an expected
#' # return of 0.20%. At full confidence, the expected equity return
#' # declines to approximately -1.53%, while the expected bond return
#' # increases to 0.80%.
#' #
#' # Although the manager expressed a view exclusively on equities,
#' # scenarios with negative equity returns also feature positive
#' # bond returns. Assigning greater probability to these scenarios
#' # therefore increases the expected return on bonds.
#' #
#' # At 50% confidence, the expected returns on equities and bonds
#' # are approximately -0.67% and 0.50%, respectively.
#'
#' # Compare the effects on volatility.
#' summary(stats, statistic = "sd")
#'
#' # Extract the comparison table for further analysis.
#' summary(stats, statistic = "mean") |>
#'   tibble::as_tibble()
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

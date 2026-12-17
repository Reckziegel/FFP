#' Compute Tail Risk Measures
#'
#' Compute Value at Risk (VaR) and Expected Shortfall (ES) under
#' flexible probabilities.
#'
#' @param x A numeric vector, matrix, data frame, [ffp_fit()] object,
#'   or [ffp_opinion_pooling()] object. Rows represent scenarios and
#'   columns represent variables. Non-numeric data frame columns are
#'   ignored.
#' @param p An optional probability vector with one probability per
#'   scenario. Probabilities must be non-negative and sum to one.
#'   When `NULL`, scenarios receive equal probabilities. Available only
#'   when `x` contains scenario data.
#' @param tail_prob A single number strictly between zero and one
#'   specifying the probability mass in the lower tail of the return
#'   distribution. For example, `0.05` corresponds to a 95% VaR
#'   confidence level. Defaults to `0.01`.
#' @param ... Additional arguments. Currently unused.
#'
#' @details
#' Let \eqn{x_j} denote the return in scenario \eqn{j}, with
#' probability \eqn{p_j}. The cumulative distribution function is:
#'
#' \deqn{
#' F(x) = \sum_{j=1}^{J} p_j
#' \mathbf{1}_{\{x_j \leq x\}}
#' }
#'
#' For a lower-tail probability \eqn{\alpha}, define the quantile:
#'
#' \deqn{
#' q_\alpha = \inf\{x : F(x) \geq \alpha\}
#' }
#'
#' Value at Risk is the loss associated with this quantile:
#'
#' \deqn{
#' \mathrm{VaR}_\alpha = -q_\alpha
#' }
#'
#' Expected Shortfall measures the average loss over the worst
#' \eqn{\alpha} probability mass:
#'
#' \deqn{
#' \mathrm{ES}_\alpha =
#' -\frac{1}{\alpha}
#' \int_0^\alpha q_u \, du
#' }
#'
#' When a scenario at the quantile contributes more probability than
#' needed to complete the tail, only the required probability mass
#' enters the Expected Shortfall calculation.
#'
#' Both measures follow a loss convention. Positive values represent
#' losses and negative values represent gains. Neither measure is
#' truncated at zero.
#'
#' @return A tibble of class `ffp_risk` with one row per variable
#'   and probability distribution.
#'
#'   The columns `value_at_risk` and `expected_shortfall` contain
#'   the risk measures in the same units as the input returns.
#'
#'   For fitted models and opinion pools, the `distribution` column
#'   identifies the probabilities used in each calculation:
#'
#'   - `prior`: the original prior probabilities.
#'   - `full_confidence`: the probabilities obtained from [ffp_fit()].
#'   - `posterior`: the probabilities obtained from
#'     [ffp_opinion_pooling()].
#'
#'   The `posterior` risk measures are `NA_real_` until opinion
#'   pooling is performed.
#'
#'   Use `summary()` to inspect a specific variable or risk measure.
#'   The results can also be manipulated directly with `dplyr`.
#'
#' @seealso
#' [ffp_stats()] for descriptive statistics.
#'
#' [ffp_ens()] for the effective number of scenarios.
#'
#' [ffp_probabilities()] for scenario probabilities.
#'
#' @export
#'
#' @examples
#' # Suppose inflationary pressures lead to tighter monetary policy,
#' # while recessionary conditions prompt monetary easing.
#' #
#' # Consider 20 hypothetical scenarios for equities and long-term
#' # government bonds under these two policy regimes.
#' scenarios <- data.frame(
#'   hawkish = rep(c(1, 0), each = 10),
#'   equities = c(
#'     -0.09, -0.05, -0.03, -0.01, 0.00,
#'      0.02,  0.03,  0.04,  0.05, 0.06,
#'     -0.16, -0.10, -0.04,  0.00, 0.02,
#'      0.04,  0.05,  0.07,  0.08, 0.10
#'   ),
#'   bonds = c(
#'     -0.08, -0.06, -0.05, -0.04, -0.02,
#'      0.01, -0.01,  0.03,  0.00,  0.02,
#'      0.08,  0.06,  0.05,  0.04,  0.03,
#'      0.02,  0.01,  0.00, -0.01, -0.03
#'   )
#' )
#'
#' returns <- scenarios[c("equities", "bonds")]
#'
#' # Compare tail risk across all equally likely scenarios
#' ffp_risk(returns, tail_prob = 0.20)
#'
#' # How does tail risk differ across monetary policy regimes?
#' hawkish <- scenarios$hawkish == 1
#' dovish <- scenarios$hawkish == 0
#'
#' p_hawkish <- hawkish / sum(hawkish)
#' p_dovish <- dovish / sum(dovish)
#'
#' dplyr::bind_rows(
#'   hawkish = ffp_risk(returns, p = p_hawkish, tail_prob = 0.20),
#'   dovish = ffp_risk(returns, p = p_dovish, tail_prob = 0.20),
#'   .id = "regime"
#' ) |>
#'   dplyr::arrange(variable, regime)
#'
#' # A portfolio manager believes that persistent inflation makes
#' # a hawkish monetary policy regime more likely.
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Increase the probability of a hawkish regime from 50% to 80%
#' fit <- model |>
#'   ffp_view(
#'     view_probability(hawkish == 1, target = 0.80)
#'   ) |>
#'   ffp_fit()
#'
#' # Compare the prior and full-confidence risk measures
#' ffp_risk(fit, tail_prob = 0.20) |>
#'   dplyr::filter(variable != "hawkish")
#'
#' # Assign 50% confidence to the manager's assessment
#' pooled <- ffp_opinion_pooling(fit, confidence = 0.50)
#'
#' risk <- ffp_risk(pooled, tail_prob = 0.20)
#'
#' # Compare the impact of the view on long-term bonds
#' summary(risk, variable = "bonds")
#'
#' # Compare Expected Shortfall across assets and distributions
#' risk |>
#'   dplyr::filter(variable != "hawkish") |>
#'   dplyr::select(variable, distribution, expected_shortfall) |>
#'   tidyr::pivot_wider(
#'     names_from = distribution,
#'     values_from = expected_shortfall
#'   )
#'
#' # Equity VaR remains unchanged, even though the severity
#' # of losses in the lower tail changes
#' risk |>
#'   dplyr::filter(variable == "equities")
ffp_risk <- function(x, ...) {
  UseMethod("ffp_risk")
}


# Methods -----------------------------------------------------------------

#' @rdname ffp_risk
#' @export
ffp_risk.default <- function(x, p = NULL, tail_prob = 0.01, ...) {
  rlang::check_dots_empty()

  tail_prob <- ffp_risk_validate_tail_prob(tail_prob)

  x <- ffp_stats_prepare_data(x)

  p <- ffp_stats_prepare_probabilities(
    p = p,
    n_scenarios = nrow(x)
  )

  new_ffp_risk(
    data = ffp_risk_compute(
      x = x,
      p = p,
      tail_prob = tail_prob
    ),
    n_scenarios = nrow(x),
    tail_prob = tail_prob
  )
}


#' @rdname ffp_risk
#' @export
ffp_risk.ffp_fit <- function(x, tail_prob = 0.01, ...) {
  rlang::check_dots_empty()

  validate_ffp_fit(x)

  ffp_risk_compare(
    x = x$model$scenarios,
    prior = x$prior,
    full_confidence = x$posterior,
    tail_prob = tail_prob
  )
}


#' @rdname ffp_risk
#' @export
ffp_risk.ffp_opinion_pool <- function(x, tail_prob = 0.01, ...) {
  rlang::check_dots_empty()

  validate_ffp_opinion_pool(x)

  ffp_risk_compare(
    x = x$fit$model$scenarios,
    prior = x$prior,
    full_confidence = x$full_confidence_posterior,
    posterior = x$posterior,
    confidence = x$confidence,
    tail_prob = tail_prob
  )
}


# Constructor -------------------------------------------------------------

new_ffp_risk <- function(
    data,
    n_scenarios,
    tail_prob,
    confidence = NULL
) {
  tibble::new_tibble(
    as.list(data),
    nrow = nrow(data),
    n_scenarios = n_scenarios,
    tail_prob = tail_prob,
    confidence = confidence,
    class = "ffp_risk"
  )
}


# Distribution comparison -------------------------------------------------

ffp_risk_compare <- function(
    x,
    prior,
    full_confidence,
    posterior = NULL,
    confidence = NULL,
    tail_prob = 0.01
) {
  tail_prob <- ffp_risk_validate_tail_prob(tail_prob)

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

  prior_risk <- ffp_risk_compute(
    x = x,
    p = prior,
    tail_prob = tail_prob
  )

  full_confidence_risk <- ffp_risk_compute(
    x = x,
    p = full_confidence,
    tail_prob = tail_prob
  )

  if (is.null(posterior)) {
    posterior_risk <- ffp_risk_empty(prior_risk)
  } else {
    posterior <- ffp_stats_prepare_probabilities(
      p = posterior,
      n_scenarios = n_scenarios
    )

    posterior_risk <- ffp_risk_compute(
      x = x,
      p = posterior,
      tail_prob = tail_prob
    )
  }

  prior_risk <- tibble::add_column(
    prior_risk,
    distribution = "prior",
    .after = "variable"
  )

  full_confidence_risk <- tibble::add_column(
    full_confidence_risk,
    distribution = "full_confidence",
    .after = "variable"
  )

  posterior_risk <- tibble::add_column(
    posterior_risk,
    distribution = "posterior",
    .after = "variable"
  )

  data <- dplyr::bind_rows(
    prior_risk,
    full_confidence_risk,
    posterior_risk
  )

  new_ffp_risk(
    data = data,
    n_scenarios = n_scenarios,
    tail_prob = tail_prob,
    confidence = confidence
  )
}


ffp_risk_empty <- function(risk) {
  risk$value_at_risk <- rep(NA_real_, nrow(risk))
  risk$expected_shortfall <- rep(NA_real_, nrow(risk))

  risk
}


# Validation --------------------------------------------------------------

ffp_risk_validate_tail_prob <- function(tail_prob) {
  valid <- is.numeric(tail_prob) &&
    is.null(dim(tail_prob)) &&
    length(tail_prob) == 1L &&
    is.finite(tail_prob)

  if (!valid) {
    cli::cli_abort(
      "{.arg tail_prob} must be a single finite number."
    )
  }

  tail_prob <- unname(as.double(tail_prob))

  if (tail_prob <= 0 || tail_prob >= 1) {
    cli::cli_abort(
      "{.arg tail_prob} must be strictly between 0 and 1."
    )
  }

  tail_prob
}


# Risk calculations -------------------------------------------------------

ffp_risk_statistic_names <- function() {
  c(
    "value_at_risk",
    "expected_shortfall"
  )
}


ffp_risk_compute <- function(x, p, tail_prob) {
  p <- vctrs::vec_data(p)

  tail_stats <- vapply(
    seq_len(ncol(x)),
    function(column) {
      ffp_stats_lower_tail(
        x = x[, column],
        p = p,
        prob = tail_prob
      )
    },
    FUN.VALUE = c(
      quantile = 0,
      expected_shortfall = 0
    )
  )

  tibble::tibble(
    variable = colnames(x),
    value_at_risk = -unname(tail_stats["quantile", ]),
    expected_shortfall = -unname(
      tail_stats["expected_shortfall", ]
    )
  )
}


# Printing ----------------------------------------------------------------

#' @export
print.ffp_risk <- function(x, ...) {
  print(tibble::as_tibble(x), ...)

  invisible(x)
}


# Tibble integration ------------------------------------------------------

#' @importFrom tibble as_tibble
#' @export
as_tibble.ffp_risk <- function(x, ...) {
  tibble::new_tibble(
    lapply(x, identity),
    nrow = nrow(x)
  )
}


#' @export
`[.ffp_risk` <- function(x, ...) {
  x <- tibble::as_tibble(x)

  NextMethod("[")
}


#' @export
`names<-.ffp_risk` <- function(x, value) {
  x <- tibble::as_tibble(x)

  names(x) <- value

  x
}


#' @importFrom dplyr dplyr_reconstruct
#' @export
dplyr_reconstruct.ffp_risk <- function(data, template) {
  tibble::new_tibble(
    lapply(data, identity),
    nrow = nrow(data)
  )
}


# Summary -----------------------------------------------------------------

#' Inspect Tail Risk Measures
#'
#' Inspect both risk measures for one variable or compare a single
#' risk measure across variables.
#'
#' @param object An object returned by [ffp_risk()].
#' @param variable A single variable name.
#' @param statistic A single risk measure. One of `"value_at_risk"`
#'   or `"expected_shortfall"`.
#' @param ... Additional arguments. Currently unused.
#'
#' @details
#' Supply exactly one of `variable` or `statistic`.
#'
#' For fitted models and opinion pools, changes are measured relative
#' to the prior distribution.
#'
#' Positive changes indicate an increase in the selected risk measure.
#' Negative changes indicate a decrease.
#'
#' @return An object of class `summary_ffp_risk`. Use
#'   [tibble::as_tibble()] to extract the comparison table.
#'
#' @seealso [ffp_risk()]
#'
#' @export
#'
#' @examples
#' returns <- data.frame(
#'   unhedged = c(-0.12, -0.06, -0.02, 0.03, 0.08),
#'   hedged = c(-0.04, -0.03, -0.01, 0.02, 0.05)
#' )
#'
#' risk <- ffp_risk(returns, tail_prob = 0.30)
#'
#' summary(risk, variable = "unhedged")
#' summary(risk, statistic = "expected_shortfall")
summary.ffp_risk <- function(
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

  metrics <- ffp_risk_statistic_names()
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
      result[[key]] <- extract(
        data[data$distribution == key, ]
      )
    }

    result$full_confidence_change <-
      result$full_confidence - result$prior

    result$posterior_change <-
      result$posterior - result$prior
  } else {
    result$value <- extract(data)
  }

  structure(
    list(
      data = result,
      view = if (by_variable) "variable" else "statistic",
      label = label,
      tail_prob = attr(object, "tail_prob")
    ),
    class = "summary_ffp_risk"
  )
}


# Summary printing --------------------------------------------------------

#' @export
print.summary_ffp_risk <- function(x, ...) {
  cli::cli_text("<{.cls summary_ffp_risk}>")

  if (identical(x$view, "variable")) {
    cli::cli_text("Variable:         {x$label}")
  } else {
    labels <- c(
      value_at_risk = "Value at Risk",
      expected_shortfall = "Expected Shortfall"
    )

    label <- unname(labels[[x$label]])

    cli::cli_text("Risk measure:     {label}")
  }

  tail_probability <- format(
    100 * x$tail_prob,
    digits = 6,
    trim = TRUE,
    scientific = FALSE
  )

  cli::cli_text("Tail probability: {tail_probability}%")
  cli::cli_text("")

  print(x$data, ...)

  invisible(x)
}


#' @importFrom tibble as_tibble
#' @export
as_tibble.summary_ffp_risk <- function(x, ...) {
  x$data
}

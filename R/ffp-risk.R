#' Tail Risk Under Flexible Probabilities
#'
#' Computes loss-oriented tail-risk measures under flexible scenario
#' probabilities.
#'
#' `ffp_risk()` can be used directly with scenario data and a probability
#' vector, or with fitted FFP objects. When applied to an [ffp_fit], it compares
#' tail risk under the prior and posterior probability distributions while
#' keeping the scenario support fixed.
#'
#' @param x Scenario data or an object supported by an `ffp_risk()` method,
#'   such as an [ffp_fit] or [ffp_opinion_pooling].
#' @param ... Additional arguments passed to methods.
#' @param p An optional probability vector for scenario data. It may be an
#'   `ffp` object or a numeric vector that can be converted to `ffp`. If
#'   `NULL`, equal probabilities are used.
#' @param confidence A single number strictly between 0 and 1 defining the
#'   confidence level of the tail-risk measures. Defaults to `0.99`.
#'
#' @return An object of class `ffp_risk`.
#'
#' For a single probability distribution, the object contains marginal
#' value-at-risk and expected-shortfall estimates together with
#' effective-number-of-scenarios diagnostics.
#'
#' For an [ffp_fit], it additionally contains tail-risk measures under the
#' prior and posterior distributions, their changes computed as posterior
#' minus prior, and effective-scenario diagnostics for both distributions.
#'
#' For [ffp_opinion_pooling], it compares the prior, full-confidence posterior,
#' and confidence-weighted posterior.
#'
#' Use `tibble::as_tibble()` to extract the risk measures in tabular form.
#'
#' @section Tail definition:
#'
#' `ffp_risk()` assumes that lower scenario values represent worse outcomes,
#' as is customary for returns or profit-and-loss observations.
#'
#' For confidence level `confidence`, the corresponding lower-tail probability
#' is:
#'
#' \deqn{
#' 1 - \mathrm{confidence}
#' }
#'
#' Value at risk is the negative of the corresponding lower-tail quantile:
#'
#' \deqn{
#' VaR_c = -Q_{1-c}(X)
#' }
#'
#' Expected shortfall is the negative of the probability-weighted mean of
#' exactly the lower `1 - confidence` probability mass.
#'
#' Both measures use the discrete scenario distribution directly. Quantiles
#' are not interpolated between scenario values, and expected shortfall
#' includes only the required fraction of the probability mass located at the
#' quantile when necessary.
#'
#' @section Loss-oriented sign convention:
#'
#' `value_at_risk` and `expected_shortfall` are reported using a loss-oriented
#' sign convention. Negative lower-tail returns therefore appear as positive
#' risk values.
#'
#' Risk measures are not truncated at zero. Consequently, a negative
#' `value_at_risk` or `expected_shortfall` means that even the relevant lower
#' tail consists of positive outcomes.
#'
#' @section Effective number of scenarios:
#'
#' The returned object also reports the effective number of scenarios (ENS)
#' implied by the probability distribution. For comparisons, `ens_retained`
#' measures posterior ENS relative to prior ENS.
#'
#' @seealso [ffp_stats()], [ffp_fit()], [ffp_opinion_pooling()], [ens()]
#'
#' @export
#'
#' @examples
#' scenarios <- data.frame(
#'   equity = c(-0.08, -0.03, 0.01, 0.04, 0.06),
#'   bonds = c(0.03, 0.02, 0.01, 0.00, -0.01)
#' )
#'
#' # Tail risk under equal probabilities
#' risk <- ffp_risk(scenarios, confidence = 0.80)
#'
#' risk
#' tibble::as_tibble(risk)
#'
#' # Supply flexible probabilities directly
#' p <- c(0.10, 0.15, 0.20, 0.25, 0.30)
#'
#' weighted_risk <- ffp_risk(scenarios, p = p, confidence = 0.80)
#'
#' weighted_risk
#' tibble::as_tibble(weighted_risk)
#'
#' # Compare prior and posterior tail risk from a fitted model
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
#' fit_risk <- ffp_risk(fit, confidence = 0.80)
#'
#' fit_risk
#'
#' # Extract a `tidy` tibble
#' tibble::as_tibble(fit_risk)
ffp_risk <- function(x, ...) {
  UseMethod("ffp_risk")
}

#' @rdname ffp_risk
#' @export
ffp_risk.default <- function(x, p = NULL, confidence = 0.99, ...) {

  x <- ffp_stats_prepare_data(x)
  confidence <- ffp_risk_validate_confidence(confidence)

  p <- ffp_stats_prepare_probabilities(p = p, n_scenarios = nrow(x))

  new_ffp_risk_single(
    risk = ffp_risk_compute(x = x, p = p, confidence = confidence),
    p = p,
    confidence = confidence,
    n_scenarios = nrow(x),
    n_variables = ncol(x)
  )
}

#' @rdname ffp_risk
#'
#' @details
#' When `x` is an `ffp_opinion_pool`, tail risk is reported for three
#' distributions: the original prior, the full-confidence posterior from
#' [ffp_fit()], and the confidence-weighted posterior from
#' [ffp_opinion_pooling()].
#'
#' The `confidence` argument of `ffp_risk()` controls the tail probability used
#' for VaR and expected shortfall. It is distinct from the opinion confidence
#' stored in the `ffp_opinion_pool` object.
#'
#' Both `full_confidence_change` and `posterior_change` are measured relative
#' to the original prior distribution.
#'
#' @export
ffp_risk.ffp_opinion_pool <- function(x, confidence = 0.99, ...) {
  validate_ffp_opinion_pool(x)

  ffp_risk_opinion_pool(
    x = x$fit$model$scenarios,
    prior = x$prior,
    full_confidence = x$full_confidence_posterior,
    posterior = x$posterior,
    opinion_confidence = x$confidence,
    confidence = confidence
  )
}

ffp_risk_opinion_pool <- function(x, prior, full_confidence, posterior, opinion_confidence, confidence = 0.99) {
  x <- ffp_stats_prepare_data(x)

  confidence <- ffp_risk_validate_confidence(confidence)

  n_scenarios <- nrow(x)
  n_variables <- ncol(x)

  prior           <- ffp_stats_prepare_probabilities(p = prior,n_scenarios = n_scenarios)
  full_confidence <- ffp_stats_prepare_probabilities(p = full_confidence, n_scenarios = n_scenarios)
  posterior       <- ffp_stats_prepare_probabilities(p = posterior, n_scenarios = n_scenarios)

  prior_risk           <- ffp_risk_compute(x = x, p = prior, confidence = confidence)
  full_confidence_risk <- ffp_risk_compute(x = x, p = full_confidence, confidence = confidence)
  posterior_risk       <- ffp_risk_compute(x = x, p = posterior, confidence = confidence)

  new_ffp_risk_opinion_pool(
    prior = prior_risk,
    full_confidence = full_confidence_risk,
    posterior = posterior_risk,
    prior_p = prior,
    full_confidence_p = full_confidence,
    posterior_p = posterior,
    opinion_confidence = opinion_confidence,
    confidence = confidence,
    n_scenarios = n_scenarios,
    n_variables = n_variables
  )
}

new_ffp_risk_opinion_pool <- function(prior, full_confidence, posterior, prior_p, full_confidence_p, posterior_p, opinion_confidence, confidence, n_scenarios, n_variables) {

  prior_ens           <- ens(prior_p)
  full_confidence_ens <- ens(full_confidence_p)
  posterior_ens       <- ens(posterior_p)

  structure(
    list(
      type = "opinion_pool",
      prior = prior,
      full_confidence = full_confidence,
      posterior = posterior,
      full_confidence_change = ffp_risk_change(prior = prior, posterior = full_confidence),
      posterior_change = ffp_risk_change(prior = prior, posterior = posterior),
      effective_scenarios = tibble::tibble(
        distribution = c("prior", "full_confidence", "posterior"),
        ens = c(prior_ens, full_confidence_ens, posterior_ens),
        scenario_share = c(prior_ens, full_confidence_ens, posterior_ens) / n_scenarios),
      full_confidence_ens_retained = full_confidence_ens / prior_ens,
      ens_retained = posterior_ens / prior_ens,
      confidence = confidence,
      opinion_confidence = opinion_confidence,
      tail_probability = 1 - confidence,
      n_scenarios = n_scenarios,
      n_variables = n_variables
    ),
    class = "ffp_risk"
  )
}

ffp_risk_compute <- function(x, p, confidence) {

  p <- vctrs::vec_data(p)

  tail_probability <- 1 - confidence

  tail_stats <- vapply(
    seq_len(ncol(x)),
    function(column) {
      ffp_stats_lower_tail(x = x[, column], p = p, prob = tail_probability)
    },
    FUN.VALUE = c(quantile = 0, expected_shortfall = 0)
  )

  tibble::tibble(
    variable = colnames(x),
    value_at_risk = -unname(tail_stats["quantile", ]),
    expected_shortfall = -unname(tail_stats["expected_shortfall", ])
  )
}

ffp_risk_validate_confidence <- function(confidence) {
  valid <- is.numeric(confidence) && is.null(dim(confidence)) && length(confidence) == 1L && !is.na(confidence) && is.finite(confidence)

  if (!valid) {
    cli::cli_abort(
      "{.arg confidence} must be a single finite number."
    )
  }

  confidence <- as.double(confidence)

  if (confidence <= 0 || confidence >= 1) {
    cli::cli_abort(
      "{.arg confidence} must be strictly between 0 and 1."
    )
  }

  confidence
}

new_ffp_risk_single <- function(risk, p, confidence, n_scenarios, n_variables) {

  effective_scenarios <- ens(p)

  structure(
    list(
      type = "single",
      risk = risk,
      confidence = confidence,
      tail_probability = 1 - confidence,
      effective_scenarios = effective_scenarios,
      scenario_share = effective_scenarios / n_scenarios,
      n_scenarios = n_scenarios,
      n_variables = n_variables
    ),
    class = "ffp_risk"
  )
}

#' @rdname ffp_risk
#'
#' @details
#' When `x` is an [ffp_fit], `ffp_risk()` compares tail risk under the prior
#' and fitted posterior probability distributions.
#'
#' Because the scenario support is identical under both distributions, changes
#' in `value_at_risk` and `expected_shortfall` arise exclusively from the
#' probability update produced by Entropy Pooling.
#'
#' Changes are reported as posterior minus prior. A positive change therefore
#' represents an increase in the corresponding loss-oriented risk measure.
#'
#' @export
ffp_risk.ffp_fit <- function(x, confidence = 0.99, ...) {

  validate_ffp_fit(x)

  ffp_risk_compare(
    x = x$model$scenarios,
    prior = x$prior,
    posterior = x$posterior,
    confidence = confidence
  )
}

ffp_risk_compare <- function(x, prior, posterior, confidence = 0.99) {

  x <- ffp_stats_prepare_data(x)

  confidence <- ffp_risk_validate_confidence(confidence)

  n_scenarios <- nrow(x)
  n_variables <- ncol(x)

  prior <- ffp_stats_prepare_probabilities(p = prior, n_scenarios = n_scenarios)
  posterior <- ffp_stats_prepare_probabilities(p = posterior, n_scenarios = n_scenarios)
  prior_risk <- ffp_risk_compute(x = x, p = prior, confidence = confidence)
  posterior_risk <- ffp_risk_compute(x = x, p = posterior, confidence = confidence)

  new_ffp_risk_comparison(
    prior = prior_risk,
    posterior = posterior_risk,
    prior_p = prior,
    posterior_p = posterior,
    confidence = confidence,
    n_scenarios = n_scenarios,
    n_variables = n_variables
  )
}

ffp_risk_change <- function(prior, posterior) {

  risk_names <- c("value_at_risk", "expected_shortfall")

  change             <- posterior
  change[risk_names] <- posterior[risk_names] - prior[risk_names]
  change

}

new_ffp_risk_comparison <- function(
    prior,
    posterior,
    prior_p,
    posterior_p,
    confidence,
    n_scenarios,
    n_variables
) {
  prior_ens <- ens(prior_p)
  posterior_ens <- ens(posterior_p)

  structure(
    list(
      type = "comparison",
      prior = prior,
      posterior = posterior,
      change = ffp_risk_change(prior = prior, posterior = posterior),
      effective_scenarios = tibble::tibble(
        distribution = c("prior", "posterior"),
        ens = c(prior_ens, posterior_ens),
        scenario_share = c(prior_ens / n_scenarios, posterior_ens / n_scenarios)
      ),
      ens_retained = posterior_ens / prior_ens,
      confidence = confidence,
      tail_probability = 1 - confidence,
      n_scenarios = n_scenarios,
      n_variables = n_variables
    ),
    class = "ffp_risk"
  )
}

#' @export
as_tibble.ffp_risk <- function(x, ...) {
  if (identical(x$type, "single")) {
    return(tibble::as_tibble(x$risk))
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

#' @export
print.ffp_risk <- function(x, ...) {
  if (identical(x$type, "opinion_pool")) {
    return(ffp_risk_print_opinion_pool(x))
  }

  if (identical(x$type, "comparison")) {
    return(ffp_risk_print_comparison(x))
  }

  ffp_risk_print_single(x)
}

ffp_risk_print_single <- function(x) {
  cli::cli_text("{.cls ffp_risk}")
  cli::cli_text("Tail risk at {sprintf('%.1f%%', 100 * x$confidence)} confidence")
  cli::cli_text("")

  print(x$risk)

  cli::cli_text("")
  cli::cli_dl(c(
    "ENS" = sprintf("%.1f", x$effective_scenarios),
    "Scenario share" = sprintf("%.1f%%", 100 * x$scenario_share)
    )
  )

  invisible(x)
}

ffp_risk_print_comparison <- function(x) {
  cli::cli_text("{.cls ffp_risk}")
  cli::cli_text(
    "Prior -> posterior tail risk at {sprintf('%.1f%%', 100 * x$confidence)} confidence"
  )
  cli::cli_text("")

  risk <- dplyr::left_join(x$prior, x$posterior, by = "variable", suffix = c("_prior", "_posterior"))

  print(risk)

  cli::cli_text("")
  cli::cli_dl(c(
    "Prior ENS" = sprintf(
      "%.1f", x$effective_scenarios$ens[x$effective_scenarios$distribution == "prior"]),
    "Posterior ENS" = sprintf("%.1f", x$effective_scenarios$ens[x$effective_scenarios$distribution == "posterior"]),
    "ENS retained" = sprintf("%.1f%%", 100 * x$ens_retained)
  ))

  invisible(x)
}

ffp_risk_print_opinion_pool <- function(x) {
  cli::cli_text("{.cls ffp_risk}")
  cli::cli_text(
    paste0(
      "Prior -> full confidence -> posterior tail risk at ",
      "{sprintf('%.1f%%', 100 * x$confidence)} confidence"
    )
  )
  cli::cli_text(
    "Opinion confidence: {sprintf('%.1f%%', 100 * x$opinion_confidence)}"
  )
  cli::cli_text("")

  print(
    tibble::as_tibble(x)
  )

  cli::cli_text("")
  cli::cli_dl(
    c(
      "Prior ENS" = sprintf(
        "%.1f",
        x$effective_scenarios$ens[
          x$effective_scenarios$distribution == "prior"
        ]
      ),
      "Full-confidence ENS" = sprintf(
        "%.1f",
        x$effective_scenarios$ens[
          x$effective_scenarios$distribution == "full_confidence"
        ]
      ),
      "Posterior ENS" = sprintf(
        "%.1f",
        x$effective_scenarios$ens[
          x$effective_scenarios$distribution == "posterior"
        ]
      ),
      "ENS retained" = sprintf(
        "%.1f%%",
        100 * x$ens_retained
      )
    )
  )

  invisible(x)
}

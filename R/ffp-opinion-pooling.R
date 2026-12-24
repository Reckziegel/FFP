# Opinion-pool objects ----------------------------------------------------

new_ffp_opinion_pool <- function(
    prior,
    full_confidence_posterior,
    posterior,
    confidence,
    fit,
    n_scenarios
) {
  pool <- structure(
    list(
      prior = prior,
      full_confidence_posterior = full_confidence_posterior,
      posterior = posterior,
      confidence = confidence,
      fit = fit,
      n_scenarios = as.integer(n_scenarios)
    ),
    class = "ffp_opinion_pool"
  )

  validate_ffp_opinion_pool(pool)

  pool
}


validate_ffp_opinion_pool <- function(x, call = rlang::caller_env()) {

  if (!inherits(x, "ffp_opinion_pool")) {
    ffp_abort(
      "The object must inherit from {.cls ffp_opinion_pool}.",
      class = "ffp_error_invalid_opinion_pool",
      call = call
    )
  }

  validate_ffp_fit(x$fit, call = call)
  validate_opinion_pool_scenario_count(n_scenarios = x$n_scenarios, call = call)

  if (x$n_scenarios != x$fit$n_scenarios) {
    ffp_abort(
      "`n_scenarios` must match the underlying {.cls ffp_fit}.",
      class = "ffp_error_invalid_opinion_pool",
      call = call
    )
  }

  validate_opinion_pool_confidence(confidence = x$confidence, call = call)
  validate_opinion_pool_probability_vector(x = x$prior, n_scenarios = x$n_scenarios, arg = "prior", call = call)
  validate_opinion_pool_probability_vector(x = x$posterior, n_scenarios = x$n_scenarios, arg = "posterior", call = call)
  validate_opinion_pool_probability_vector(x = x$full_confidence_posterior, n_scenarios = x$n_scenarios, arg = "full_confidence_posterior", call = call)

  if (!identical(x$prior, x$fit$prior)) {
    ffp_abort(
      "`prior` must match the prior stored in the underlying {.cls ffp_fit}.",
      class = "ffp_error_invalid_opinion_pool",
      call = call
    )
  }

  if (!identical(x$full_confidence_posterior, x$fit$posterior)) {
    ffp_abort(
      paste0(
        "`full_confidence_posterior` must match the posterior stored in ",
        "the underlying {.cls ffp_fit}."
      ),
      class = "ffp_error_invalid_opinion_pool",
      call = call
    )
  }

  expected_posterior <- opinion_pool_probabilities(prior = x$prior, full_confidence_posterior = x$full_confidence_posterior, confidence = x$confidence)

  if (!identical(x$posterior, expected_posterior)) {
    ffp_abort(
      paste0(
        "`posterior` is inconsistent with the stored prior, full-confidence ",
        "posterior, and confidence."
      ),
      class = "ffp_error_invalid_opinion_pool",
      call = call
    )
  }

  invisible(x)
}


validate_opinion_pool_confidence <- function(confidence, call = rlang::caller_env()) {

  valid <- is.numeric(confidence) && is.null(dim(confidence)) && length(confidence) == 1L && !is.na(confidence) && is.finite(confidence)

  if (!valid) {
    ffp_abort(
      c(
        "{.arg confidence} must be a single finite number between 0 and 1.",
        "i" = "Use decimal confidence, such as 0.75 for 75 percent."
      ),
      class = c("ffp_error_invalid_confidence", "ffp_error_invalid_opinion_pool"),
      call = call
    )
  }

  if (confidence < 0 || confidence > 1) {
    ffp_abort(
      c(
        "{.arg confidence} must be between 0 and 1.",
        "i" = "Use 0 for no confidence and 1 for full confidence."
      ),
      class = c("ffp_error_invalid_confidence", "ffp_error_invalid_opinion_pool"),
      call = call
    )
  }

  invisible(confidence)
}


validate_opinion_pool_scenario_count <- function(n_scenarios, call = rlang::caller_env()) {
  valid <- is.numeric(n_scenarios) && length(n_scenarios) == 1L && !is.na(n_scenarios) && is.finite(n_scenarios) && n_scenarios >= 1 && n_scenarios == floor(n_scenarios)

  if (!valid) {
    ffp_abort(
      "`n_scenarios` must be a positive whole number.",
      class = "ffp_error_invalid_opinion_pool",
      call = call
    )
  }

  invisible(n_scenarios)
}


validate_opinion_pool_probability_vector <- function(x, n_scenarios, arg, call = rlang::caller_env()) {

  valid <- is.numeric(x) && is.null(dim(x)) && length(x) == n_scenarios && !anyNA(x) && all(is.finite(x)) && all(x >= 0)

  if (!valid) {
    ffp_abort(
      c(
        paste0("`", arg, "` is not a valid probability vector."),
        "x" = paste0("Expected ", n_scenarios, " finite, non-negative probability value(s).")
      ),
      class = "ffp_error_invalid_opinion_pool",
      call = call
    )
  }

  probability_sum <- sum(x)

  if (!is.finite(probability_sum) || abs(probability_sum - 1) > 1e-8) {
    ffp_abort(
      paste0("`", arg, "` must sum to one."),
      class = "ffp_error_invalid_opinion_pool",
      call = call
    )
  }

  invisible(x)
}


opinion_pool_probabilities <- function(prior, full_confidence_posterior, confidence) {
  if (confidence == 0 || identical(prior, full_confidence_posterior)) {
    return(prior)
  }

  if (confidence == 1) {
    return(full_confidence_posterior)
  }

  (1 - confidence) * prior + confidence * full_confidence_posterior
}


# Opinion pooling ---------------------------------------------------------

#' Incorporate partial confidence in views
#'
#' Combines the prior distribution with the full-confidence posterior
#' obtained from [ffp_fit()] according to the confidence assigned to
#' the views.
#'
#' Confidence determines how far the posterior probabilities move from
#' the prior toward the full-confidence posterior. For example, a
#' confidence level of 0.75 incorporates 75% of the
#' change in scenario probabilities implied by the views.
#'
#' The confidence level should not be interpreted as the probability
#' that a particular event will occur.
#'
#' @section Linear opinion pooling:
#'
#' Let \eqn{\mathbf{p}} denote the prior probabilities and
#' \eqn{\widetilde{\mathbf{p}}} the full-confidence posterior probabilities
#' obtained by Entropy Pooling.
#'
#' For a confidence level \eqn{c \in [0, 1]}, linear opinion pooling
#' produces the confidence-weighted posterior:
#'
#' \deqn{
#'   \mathbf{p}_c =
#'   (1-c)\mathbf{p} + c\widetilde{\mathbf{p}}
#' }
#'
#' Each scenario probability moves a fraction \eqn{c} of the distance
#' between its prior and full-confidence values:
#'
#' \deqn{
#'   p_{c,t} - p_t = c(\widetilde{p}_t - p_t)
#' }
#'
#' Confidence applies jointly to the entire collection of views.
#' The same fitted model can therefore be used to explore several
#' confidence levels without solving the Entropy Pooling problem again.
#'
#' Under partial confidence, the resulting distribution is not generally
#' required to satisfy the constraints imposed on the full-confidence
#' posterior.
#'
#' @section Effect on distribution statistics:
#'
#' Expectations and event probabilities vary linearly with confidence.
#' For a variable \eqn{X}, the mean under the confidence-weighted
#' distribution is:
#'
#' \deqn{
#'   \mu_{p_c} =
#'   (1-c)\mu_p + c\mu_{\widetilde{p}}
#' }
#'
#' The variance also depends on the difference between the means of
#' the two distributions:
#'
#' \deqn{
#'   \begin{aligned}
#'   \sigma_{p_c}^2
#'   = (1-c)\sigma_p^2
#'   + c\sigma_{\widetilde{p}}^2
#'   + c(1-c)(\mu_{\widetilde{p}} - \mu_p)^2
#'   \end{aligned}
#' }
#'
#' Consequently, the volatility of the combined distribution can exceed
#' the volatility of both the prior and the full-confidence posterior. Other
#' statistics, including quantiles, Value at Risk, and Expected
#' Shortfall, may also vary nonlinearly with confidence.
#'
#' @param fit An `ffp_fit` object returned by [ffp_fit()].
#' @param confidence A single finite number between 0 and 1 specifying
#'   the confidence assigned jointly to all views in `fit`.
#'   Use `0` to retain the prior, `1` to incorporate the views in full,
#'   or an intermediate value to express partial confidence.
#'
#' @return An object of class `ffp_opinion_pool` containing:
#'
#'   - `prior`: Prior scenario probabilities.
#'   - `full_confidence_posterior`: Posterior probabilities obtained
#'     from [ffp_fit()].
#'   - `posterior`: Confidence-weighted posterior probabilities.
#'   - `confidence`: Confidence assigned to the views.
#'   - `fit`: Original `ffp_fit` object.
#'   - `n_scenarios`: Number of joint scenarios.
#'
#' @seealso [ffp_fit()], [ffp_probabilities()], [ffp_stats()],
#'   [ffp_moments()], [ffp_risk()], [ffp_mean()],
#'   [ffp_probability()], [ffp_volatility()]
#'
#' @references
#' Meucci, A. (2008). Fully Flexible Views: Theory and Practice.
#'
#' @export
#'
#' @examples
#' # Corporate credit stress testing
#' # ----------------------------------------
#'
#' # Consider eight hypothetical macroeconomic scenarios for the next year.
#' # GDP growth and corporate bond returns are expressed in decimal units,
#' # and credit spreads are expressed in basis points.
#' scenarios <- data.frame(
#'   gdp_growth = c(-0.04, -0.02, -0.01, 0.01, 0.02, 0.03, 0.04, 0.05),
#'   credit_spread = c(600, 450, 320, 250, 200, 150, 120, 100),
#'   corporate_bonds = c(-0.15, -0.08, -0.03, 0.01, 0.04, 0.06, 0.08, 0.10)
#' )
#'
#' # Estimated loan portfolio losses in millions of US dollars
#' loan_losses <- c(12, 8, 5, 3, 2, 1.5, 1, 0.5)
#'
#' # Incorporate the assessments of the credit analyst and risk department
#' fit <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform()) |>
#'   ffp_view(
#'     view_probability(gdp_growth < 0, target = 0.30),
#'     view_mean(corporate_bonds, target = 0.02),
#'     view_probability(loan_losses > 5, target = 0.15)
#'   ) |>
#'   ffp_fit()
#'
#' # The risk committee assigns 70% confidence to these assessments
#' pool <- ffp_opinion_pooling(fit, confidence = 0.70)
#'
#' pool
#'
#' # Compare event probabilities across the three distributions
#' ffp_probability(
#'   pool,
#'   contraction = gdp_growth < 0,
#'   large_losses = loan_losses > 5
#' )
#'
#' # How does partial confidence affect expected credit losses,
#' # corporate bond returns, and credit spreads?
#' ffp_mean(
#'   pool,
#'   expected_loss = loan_losses,
#'   corporate_bonds,
#'   credit_spread
#' )
#'
#' # Merger arbitrage
#' # ----------------------------------------
#'
#' # Assume that a merger arbitrage investment has two possible outcomes:
#' #
#' # - The acquisition fails and the investment loses 20%
#' # - The acquisition succeeds and the investment gains 10%
#' scenarios <- data.frame(
#'   investment = c(-0.20, 0.10)
#' )
#'
#' # Initially, the acquisition has an 80% probability of success
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_custom(c(0.20, 0.80)))
#'
#' # Following an adverse regulatory announcement, an analyst
#' # estimates an 80% probability of failure.
#' fit <- model |>
#'   ffp_view(
#'     view_probability(investment < 0, target = 0.80)
#'   ) |>
#'   ffp_fit()
#'
#' # Assign 50% confidence to the analyst's assessment
#' pool <- ffp_opinion_pooling(fit, confidence = 0.50)
#'
#' # Compare scenario probabilities and investment statistics
#' ffp_probabilities(pool)
#' ffp_stats(pool)
#'
#' # Explore how expected return and volatility change with confidence
#' sensitivity <- seq(0, 1, by = 0.25) |>
#'   purrr::map(function(confidence) {
#'     pool <- ffp_opinion_pooling(fit, confidence = confidence)
#'
#'     tibble::tibble(
#'       confidence = confidence,
#'       expected_return = ffp_mean(pool, investment)$posterior,
#'       volatility = ffp_volatility(pool, investment)$posterior
#'     )
#'   }) |>
#'   purrr::list_rbind()
#'
#' sensitivity
#'
#' # Expected return decreases linearly with confidence, while volatility
#' # reaches its maximum when both outcomes are equally likely.
ffp_opinion_pooling <- function(fit, confidence) {

  call <- rlang::caller_env()

  validate_ffp_fit(fit, call = call)

  if (missing(confidence)) {
    ffp_abort(
      c(
        "{.fn ffp_opinion_pooling} requires {.arg confidence}.",
        "i" = "Supply one global confidence level between 0 and 1."
      ),
      class = c("ffp_error_invalid_confidence", "ffp_error_invalid_opinion_pool"),
      call = call
    )
  }

  validate_opinion_pool_confidence(confidence = confidence, call = call)

  confidence <- unname(as.double(confidence))
  posterior  <- opinion_pool_probabilities(prior = fit$prior, full_confidence_posterior = fit$posterior, confidence = confidence)

  new_ffp_opinion_pool(
    prior = fit$prior,
    full_confidence_posterior = fit$posterior,
    posterior = posterior,
    confidence = confidence,
    fit = fit,
    n_scenarios = fit$n_scenarios
  )
}


# Printing ----------------------------------------------------------------

format_opinion_pool_confidence <- function(confidence) {
  paste0(format(100 * confidence, digits = 6, trim = TRUE, scientific = FALSE), "%")
}


#' @export
#' @noRd
print.ffp_opinion_pool <- function(x, ...) {
  validate_ffp_opinion_pool(x)

  cat("<ffp_opinion_pool>\n")
  cat("Scenarios:   ", x$n_scenarios, "\n", sep = "")
  cat("Confidence:  ", format_opinion_pool_confidence(x$confidence), "\n", sep = "")

  invisible(x)
}

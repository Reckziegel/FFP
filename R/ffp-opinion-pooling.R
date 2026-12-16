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
#' Combine the prior distribution with the full-confidence posterior
#' obtained from [ffp_fit()] according to the confidence assigned to
#' the views.
#'
#' @param fit An `ffp_fit` object returned by [ffp_fit()].
#'
#' @param confidence A single finite number between 0 and 1 specifying
#'   the confidence assigned jointly to all views in `fit`.
#'   Use `0` to retain the prior, `1` to incorporate the views in full,
#'   or an intermediate value to express partial confidence.
#'
#' @details
#' Let \eqn{\mathbf{p}} denote the prior probabilities and
#' \eqn{\widetilde{\mathbf{p}}} the full-confidence posterior probabilities
#' obtained by Entropy Pooling.
#'
#' For a confidence level \eqn{c}, linear opinion pooling produces the
#' confidence-weighted posterior:
#'
#' \deqn{
#'   \mathbf{p}_c = (1-c)\mathbf{p} + c\widetilde{\mathbf{p}}
#' }
#'
#' Each scenario probability moves a fraction \eqn{c} of the distance
#' between its prior and full-confidence values:
#'
#' \deqn{
#'   p_{c,j} - p_j = c(\widetilde p_j - p_j)
#' }
#'
#' Confidence applies to the entire collection of views. The same fitted
#' model can therefore be used to explore several confidence levels
#' without solving the Entropy Pooling problem again.
#'
#' Under partial confidence, the resulting distribution generally satisfies
#' the original view targets only partially.
#'
#' @section Effect on distribution statistics:
#'
#' Expectations and event probabilities vary linearly with confidence.
#' For example, the mean of the confidence-weighted distribution is:
#'
#' \deqn{
#'   \mu_{p_c} =
#'   (1-c)\mu_p + c\mu_{\widetilde p}
#' }
#'
#' The variance also depends on the difference between the means of
#' the two distributions:
#'
#' \deqn{
#'   \begin{aligned}
#'   \sigma_{p_c}^2
#'   ={}&
#'   (1-c)\sigma_p^2
#'   + c\sigma_{\widetilde p}^2 + c(1-c)(\mu_{\widetilde p} - \mu_p)^2
#'   \end{aligned}
#' }
#'
#' Consequently, the volatility of the combined distribution can exceed
#' the volatility of both the prior and the full-confidence posterior.
#'
#' Other statistics, including quantiles, value at risk, and expected
#' shortfall, may also vary nonlinearly with confidence.
#'
#' @return
#' An object of class `ffp_opinion_pool` containing:
#'
#' - `prior`: prior scenario probabilities.
#' - `full_confidence_posterior`: posterior probabilities from [ffp_fit()].
#' - `posterior`: confidence-weighted posterior probabilities.
#' - `confidence`: confidence assigned to the views.
#' - `fit`: original `ffp_fit` object.
#' - `n_scenarios`: number of joint scenarios.
#'
#' @references
#' Meucci, A. (2008). Fully Flexible Views: Theory and Practice.
#'
#' @seealso
#' [ffp_fit()], [ffp_probabilities()], [ffp_stats()], [ffp_moments()],
#' [ffp_risk()]
#'
#' @export
#'
#' @examples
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
#' # estimates an 80% probability of failure
#' fit <- model |>
#'   ffp_view(
#'     view_probability(investment < 0, target = 0.80)
#'   ) |>
#'   ffp_fit()
#'
#' # Assign 50% confidence to the analyst's assessment
#' pooled <- ffp_opinion_pooling(fit, confidence = 0.50)
#'
#' # Compare scenario probabilities and investment statistics
#' ffp_probabilities(pooled)
#' ffp_stats(pooled)
#'
#' # Explore how expected return and volatility change with confidence
#' sensitivity <- seq(0, 1, by = 0.25) |>
#'  purrr::map(function(confidence) {
#'
#'    moments <- ffp_opinion_pooling(fit, confidence = confidence) |>
#'      ffp_moments()
#'
#'    tibble::tibble(
#'      confidence = confidence,
#'      expected_return = unname(moments$mu[1]),
#'      volatility = sqrt(moments$sigma[1, 1])
#'    )
#'  }) |>
#'  purrr::list_rbind()
#'
#'sensitivity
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

# Opinion-pool summary ----------------------------------------------------

#' Summarize the impact of opinion pooling
#'
#' Measure how far the full-confidence and confidence-weighted posterior
#' distributions move from the prior.
#'
#' @param object An `ffp_opinion_pool` object returned by
#'   [ffp_opinion_pooling()].
#'
#' @param ... Additional arguments, currently unused.
#'
#' @details
#' The summary reports two complementary measures of the change in
#' scenario probabilities.
#'
#' - **Probability mass reallocated** measures how much probability
#'   is redistributed across scenarios.
#' - **Kullback-Leibler divergence** measures the information gained
#'   relative to the prior distribution.
#'
#' Both measures are zero when the distributions coincide.
#'
#' @section Probability mass reallocated:
#'
#' Let \eqn{\mathbf{p}} denote the prior probabilities and
#' \eqn{\widetilde{\mathbf{p}}} the full-confidence posterior probabilities.
#'
#' The probability mass reallocated by Entropy Pooling is the total
#' variation distance between the two distributions:
#'
#' \deqn{
#'   \operatorname{TV}(\widetilde{\mathbf{p}}, \mathbf{p}) =
#'   \frac{1}{2}
#'   \sum_{j=1}^{J}
#'   \left| \widetilde p_j - p_j \right|
#' }
#'
#' This quantity ranges from zero to one. A value of 0.10 means that
#' 10 percent of the total probability mass has been redistributed
#' across scenarios.
#'
#' The factor of one-half avoids counting the same probability mass
#' twice, once when it leaves a scenario and again when it enters
#' another.
#'
#' @section Kullback-Leibler divergence:
#'
#' The relative entropy of the full-confidence posterior with respect
#' to the prior is:
#'
#' \deqn{
#'   \mathcal{E}(\widetilde{\mathbf{p}}, \mathbf{p}) =
#'   \sum_{j=1}^{J}
#'   \widetilde p_j
#'   \log\left(\frac{\widetilde p_j}{p_j}\right)
#' }
#'
#' Relative entropy accounts for the size of each probability change
#' in relation to the original probability of the scenario.
#'
#' Consequently, two views may redistribute the same amount of probability
#' mass while producing substantially different relative entropies.
#' Increasing the probability of a rare event can be particularly
#' informative relative to the prior.
#'
#' @section Effect of confidence:
#'
#' Under linear opinion pooling, the confidence-weighted posterior is:
#'
#' \deqn{
#'   \mathbf{p}_c = (1-c)\mathbf{p} + c\widetilde{\mathbf{p}}
#' }
#'
#' The probability mass reallocated is directly proportional to the
#' confidence level:
#'
#' \deqn{
#'   \operatorname{TV}(\mathbf{p}_c, \mathbf{p}) =
#'   c \operatorname{TV}(\widetilde{\mathbf{p}}, \mathbf{p})
#' }
#'
#' Relative entropy also decreases as confidence approaches zero,
#' although the relationship is generally nonlinear.
#'
#' To inspect the numerical accuracy of the underlying Entropy Pooling
#' solution, use [ffp_diagnostics()] on the original `ffp_fit` object.
#'
#' @return
#' An object of class `summary_ffp_opinion_pool` containing:
#'
#' - `n_scenarios`: number of joint scenarios.
#' - `n_views`: number of views incorporated into the model.
#' - `confidence`: confidence assigned to the views.
#' - `kl_full_confidence`: relative entropy of the full-confidence
#'   posterior with respect to the prior.
#' - `kl_posterior`: relative entropy of the confidence-weighted
#'   posterior with respect to the prior.
#' - `mass_reallocated_full_confidence`: probability mass redistributed
#'   under full confidence.
#' - `mass_reallocated_posterior`: probability mass redistributed
#'   after opinion pooling.
#'
#' @seealso
#' [ffp_opinion_pooling()], [ffp_probabilities()], [relative_entropy()],
#' [ffp_diagnostics()]
#'
#' @export
#'
#' @examples
#' # Three possible outcomes of the next monetary policy meeting
#' # Interest rate changes are expressed in basis points
#' scenarios <- data.frame(
#'   rate_change = c(-25, 0, 25)
#' )
#'
#' # Market-implied probabilities of a rate cut, no change and a hike
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_custom(c(0.40, 0.55, 0.05)))
#'
#' # A dovish economist raises the probability of a rate cut
#' # from 40% to 50%. He has 50% confidence on this view:
#' dovish <- model |>
#'   ffp_view(
#'     view_probability(rate_change < 0, target = 0.50)
#'   ) |>
#'   ffp_fit() |>
#'   ffp_opinion_pooling(confidence = 0.50)
#'
#' # A hawkish economist raises the probability of a rate hike
#' # from 5% to 15%. He has 50% confidence on this view:
#' hawkish <- model |>
#'   ffp_view(
#'     view_probability(rate_change > 0, target = 0.15)
#'   ) |>
#'   ffp_fit() |>
#'   ffp_opinion_pooling(confidence = 0.50)
#'
#' # Compare the impact of both views
#' summary(dovish)
#' summary(hawkish)
#'
#' # Both views redistribute the same probability mass.
#' # The hawkish view produces a larger KL divergence because
#' # it triples the original probability of a rate hike.
#'
#' # Inspect how individual scenario probabilities have changed
#' ffp_probabilities(dovish)
#' ffp_probabilities(hawkish)
summary.ffp_opinion_pool <- function(object, ...) {

  validate_ffp_opinion_pool(object)

  structure(
    list(
      n_scenarios = object$n_scenarios,
      n_views     = object$fit$n_views,
      confidence  = object$confidence,
      kl_full_confidence = entropy_kl_divergence(object$full_confidence_posterior, object$prior),
      kl_posterior       = entropy_kl_divergence(object$posterior, object$prior),
      mass_reallocated_full_confidence = opinion_pool_mass_reallocated(object$full_confidence_posterior, object$prior),
      mass_reallocated_posterior       = opinion_pool_mass_reallocated(object$posterior, object$prior)
    ),
    class = "summary_ffp_opinion_pool"
  )
}


#' @export
#' @noRd
print.summary_ffp_opinion_pool <- function(x, ...) {
  cat("<ffp_opinion_pool summary>\n\n")

  cat(
    sprintf("%-16s%s\n", "Scenarios:", format(x$n_scenarios, trim = TRUE))
  )

  cat(
    sprintf("%-16s%s\n", "Views:", format(x$n_views, trim = TRUE))
  )

  cat(
    sprintf("%-16s%s\n", "Confidence:", format_opinion_pool_confidence(x$confidence))
  )

  cat("\nKL divergence:\n")

  cat(
    sprintf("  %-18s%s\n", "Full confidence:", format_opinion_pool_number(x$kl_full_confidence))
  )

  cat(
    sprintf("  %-18s%s\n", "Posterior:", format_opinion_pool_number(x$kl_posterior))
  )

  cat("\nProbability mass reallocated:\n")

  cat(
    sprintf("  %-18s%s\n", "Full confidence:", format_opinion_pool_percentage(x$mass_reallocated_full_confidence))
  )

  cat(
    sprintf("  %-18s%s\n", "Posterior:", format_opinion_pool_percentage(x$mass_reallocated_posterior))
  )

  invisible(x)
}


# Internal helpers --------------------------------------------------------

opinion_pool_mass_reallocated <- function(probabilities, prior) {
  0.5 * sum(abs(probabilities - prior))
}


format_opinion_pool_number <- function(x) {
  if (is.infinite(x)) {
    return("Inf")
  }
  format(x, digits = 4, trim = TRUE, scientific = FALSE)
}


format_opinion_pool_percentage <- function(x) {
  paste0(format(100 * x, digits = 4, trim = TRUE, scientific = FALSE), "%")
}

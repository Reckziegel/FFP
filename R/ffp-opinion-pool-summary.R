# Opinion-pool summary ----------------------------------------------------

#' Summarize the impact of opinion pooling
#'
#' @description
#' Summarizes how incorporating views and assigning partial confidence
#' affect the distribution of scenario probabilities relative to the prior.
#'
#' @param object An object of class `ffp_opinion_pool` returned by
#'   [ffp_opinion_pooling()].
#'
#' @param ... Additional arguments, currently unused.
#'
#' @details
#' The summary reports two complementary measures of the change in
#' scenario probabilities. The probability mass reallocated measures
#' how much probability is redistributed across scenarios, while the
#' Kullback-Leibler divergence measures the magnitude of the adjustment
#' relative to the prior distribution. Both measures are zero when
#' the distributions coincide.
#'
#' @section Probability mass reallocated:
#'
#' Let \eqn{\mathbf{p}} denote the prior probability vector and
#' \eqn{\mathbf{q}} either the full-confidence posterior or the
#' confidence-weighted posterior probability vector. The probability
#' mass reallocated is the total variation distance between the
#' two distributions:
#'
#' \deqn{
#'   \operatorname{TV}(\mathbf{q}, \mathbf{p}) =
#'   \frac{1}{2}
#'   \sum_{t=1}^{T} |q_t - p_t|
#' }
#'
#' This quantity ranges from zero to one. A value of 0.10 indicates
#' that 10% of the total probability mass has been redistributed
#' across scenarios. The factor of one-half prevents the same probability
#' mass from being counted twice, once when it leaves a scenario and
#' again when it enters another.
#'
#' @section Kullback-Leibler divergence:
#'
#' The Kullback-Leibler divergence measures the departure of a posterior
#' distribution from the prior distribution. It accounts for the size
#' of each probability change relative to the original probability
#' assigned to the scenario.
#'
#' Consequently, two views may redistribute the same amount of
#' probability mass while producing substantially different relative
#' entropies. Increasing the probability of a rare event can result
#' in a particularly large departure from the prior.
#'
#' See [ffp_fit()] for the mathematical formulation of relative entropy
#' in the Entropy Pooling framework.
#'
#' @section Effect of confidence:
#'
#' Under linear opinion pooling, the probability mass reallocated is
#' directly proportional to the confidence assigned to the views.
#' Let \eqn{\widetilde{\mathbf{p}}} denote the full-confidence posterior
#' probability vector and \eqn{\mathbf{p}_c} the posterior probability
#' vector obtained with confidence \eqn{c \in [0, 1]}. The following
#' relationship holds:
#'
#' \deqn{
#'   \operatorname{TV}(\mathbf{p}_c, \mathbf{p}) =
#'   c \operatorname{TV}(\widetilde{\mathbf{p}}, \mathbf{p})
#' }
#'
#' For example, if a collection of views redistributes 30% of the
#' probability mass at full confidence, assigning 50% confidence to
#' those views reduces the amount redistributed to 15%. Relative
#' entropy also decreases as confidence approaches zero, although
#' the relationship is generally nonlinear.
#'
#' Use [ffp_probabilities()] to inspect changes in individual scenario
#' probabilities and [ffp_ens()] to assess changes in probability
#' concentration. The numerical accuracy of the underlying Entropy
#' Pooling solution can be examined by applying [ffp_diagnostics()]
#' to the original `ffp_fit` object.
#'
#' @return
#' An object of class `summary_ffp_opinion_pool` containing the following
#' components:
#'
#' - `n_scenarios`: Number of joint scenarios.
#' - `n_views`: Number of views incorporated into the model.
#' - `confidence`: Confidence assigned to the collection of views.
#' - `kl_full_confidence`: Kullback-Leibler divergence of the
#'   full-confidence posterior distribution with respect to the prior.
#' - `kl_posterior`: Kullback-Leibler divergence of the
#'   confidence-weighted posterior distribution with respect to the prior.
#' - `mass_reallocated_full_confidence`: Proportion of the total
#'   probability mass redistributed at full confidence.
#' - `mass_reallocated_posterior`: Proportion of the total probability
#'   mass redistributed after opinion pooling.
#'
#' @seealso
#' [ffp_opinion_pooling()], [ffp_probabilities()], [ffp_ens()],
#' [ffp_diagnostics()] and [relative_entropy()].
#'
#' @export
#'
#' @examples
#' # Monetary policy expectations ---------------------------------------
#'
#' # Consider three possible outcomes of the next monetary policy
#' # meeting. Interest rate changes are expressed in basis points.
#'
#' scenarios <- data.frame(
#'   rate_change = c(-25, 0, 25)
#' )
#'
#' # Market-implied probabilities of a rate cut, no change and
#' # a rate hike are 40%, 55% and 5%, respectively.
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(
#'     prior_custom(c(0.40, 0.55, 0.05))
#'   )
#'
#' # A dovish economist raises the probability of a rate cut
#' # from 40% to 50% and assigns 50% confidence to this assessment.
#'
#' dovish <- model |>
#'   ffp_view(
#'     view_probability(
#'       rate_change < 0,
#'       target = 0.50
#'     )
#'   ) |>
#'   ffp_fit() |>
#'   ffp_opinion_pooling(confidence = 0.50)
#'
#' # A hawkish economist raises the probability of a rate hike
#' # from 5% to 15% and assigns the same confidence to this assessment.
#'
#' hawkish <- model |>
#'   ffp_view(
#'     view_probability(
#'       rate_change > 0,
#'       target = 0.15
#'     )
#'   ) |>
#'   ffp_fit() |>
#'   ffp_opinion_pooling(confidence = 0.50)
#'
#' # Compare the impact of the two views.
#' summary(dovish)
#' summary(hawkish)
#'
#' # Both views redistribute 10% of the total probability mass
#' # at full confidence and 5% after opinion pooling.
#' #
#' # The hawkish view produces a larger KL divergence because
#' # increasing the probability of a rate hike from 5% to 15%
#' # triples its original probability. By comparison, increasing
#' # the probability of a rate cut from 40% to 50% represents
#' # a relative increase of only 25%.
#'
#' # Inspect how individual scenario probabilities have changed.
#' ffp_probabilities(dovish)
#' ffp_probabilities(hawkish)
#'
#' # At 50% confidence, the posterior probability of a rate cut
#' # under the dovish assessment is 45%, while the posterior
#' # probability of a rate hike under the hawkish assessment is 10%.
#' #
#' # Halving confidence halves the probability mass reallocated,
#' # while the reduction in relative entropy is nonlinear.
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

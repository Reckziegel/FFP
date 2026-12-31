#' Relative Entropy
#'
#' Computes the Kullback-Leibler divergence of a posterior probability
#' distribution relative to a prior probability distribution.
#'
#' @param prior,posterior Numeric probability vectors or `ffp` objects
#'   containing non-negative probabilities that sum to one. Both vectors
#'   must refer to the same scenarios in the same order.
#'
#' @details
#' Given prior probabilities \eqn{p_i} and posterior probabilities
#' \eqn{\tilde p_i} associated with \eqn{N} scenarios, relative entropy
#' is defined as:
#'
#' \deqn{
#'   D_{\mathrm{KL}}(\tilde{\mathbf{p}} \parallel \mathbf{p})
#'   =
#'   \sum_{i=1}^{N}
#'   \tilde p_i
#'   \log\left(\frac{\tilde p_i}{p_i}\right)
#' }
#'
#' Relative entropy is non-negative and equals zero when both
#' distributions are identical. It is generally asymmetric.
#'
#' Scenarios with zero posterior probability make no contribution
#' to the divergence. If a scenario receives positive posterior
#' probability but has zero prior probability, the divergence is
#' infinite.
#'
#' @return A non-negative numeric scalar containing the relative entropy.
#'   Returns `Inf` when the posterior assigns positive probability to
#'   a scenario with zero prior probability.
#'
#' @seealso [entropy_pooling()], [ffp_fit()]
#'
#' @export
#'
#' @examples
#' prior <- c(0.20, 0.30, 0.50)
#' posterior <- c(0.10, 0.20, 0.70)
#'
#' # Relative entropy of the posterior with respect to the prior.
#' relative_entropy(prior, posterior)
#'
#' # Relative entropy is generally asymmetric.
#' relative_entropy(posterior, prior)
#'
#' # Identical distributions have zero relative entropy.
#' relative_entropy(prior, prior)
#'
#' # Positive posterior probability outside the prior support.
#' relative_entropy(
#'   prior = c(0.50, 0.50, 0),
#'   posterior = c(0.40, 0.40, 0.20)
#' )
relative_entropy <- function(prior, posterior) {

  if (vctrs::vec_size(prior) != vctrs::vec_size(posterior)) {
    cli::cli_abort(
      c("x" = "The {.arg prior} and {.arg posterior} must have the same length.",
        "i" = "Provided lengths: prior = {vctrs::vec_size(prior)}, posterior = {vctrs::vec_size(posterior)}")
    )
  }

  prior     <- as.double(as_ffp(prior))
  posterior <- as.double(as_ffp(posterior))

  entropy_kl_divergence(posterior = posterior,prior = prior)

}

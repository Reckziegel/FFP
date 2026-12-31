#' Effective Number of Scenarios
#'
#' Computes the effective number of scenarios implied by a flexible probability
#' distribution.
#'
#' The effective number of scenarios is defined as the exponential of the
#' Shannon entropy:
#'
#' \deqn{
#' ENS = \exp\left(-\sum_t p_t \log p_t\right)
#' }
#'
#' Probabilities equal to zero make no contribution to the entropy, following
#' the convention \eqn{0 \log(0) = 0}.
#'
#' @param p An object of class `ffp`.
#'
#' @return A single `double`.
#'
#' @section Lifecycle:
#'
#' `r lifecycle::badge("superseded")`
#'
#' This function is retained for backward compatibility.
#' For new applications, use [ffp_ens()] to evaluate the effective
#' number of scenarios directly from a flexible probability model,
#' fitted result or opinion pool.
#'
#' @export
#'
#' @examples
#' # Legacy API
#' p <- as_ffp(c(0.2, 0.3, 0.5))
#'
#' ens(p)
#'
#' # Modern API
#' scenarios <- data.frame(
#'   equity = c(-0.05, 0.00, 0.04)
#' )
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_custom(c(0.2, 0.3, 0.5)))
#'
#' ffp_ens(model)
ens <- function(p) {
  if (!is_ffp(p)) {
    cli::cli_abort("{.arg p} must be an {.cls ffp} object.")
  }
  p <- vctrs::vec_data(p)
  positive_probability <- p > 0
  exp(-sum(p[positive_probability] * log(p[positive_probability])))
}

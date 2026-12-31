# kernel_entropy ----------------------------------------------------------

#' Partial Information by Entropy-Based Moment Matching
#'
#' Compute scenario probabilities that minimize relative entropy with
#' respect to a uniform prior while satisfying specified constraints on
#' the mean and, optionally, the covariance matrix.
#'
#' @param x A numeric vector, matrix, time series or data frame containing
#'   scenario observations.
#' @param mean A numeric scalar specifying the target posterior mean
#'   for univariate data or a numeric vector containing one target
#'   mean per variable for multivariate data.
#' @param sigma A non-negative numeric scalar specifying the target
#'   posterior variance for univariate data or a covariance matrix
#'   for multivariate data. When `NULL`, only the mean is constrained.
#'
#' @details
#' Entropy-based moment matching assigns probabilities to the original
#' scenarios while introducing the minimum distortion relative to a
#' uniform prior.
#'
#' For a univariate variable with realizations
#' \eqn{x_1, \ldots, x_N}, the target mean \eqn{\mu} is imposed through:
#'
#' \deqn{
#'   \sum_{i=1}^{N} \tilde{p}_i x_i = \mu
#' }
#'
#' When a target variance \eqn{v} is supplied through `sigma`, an
#' additional constraint is imposed on the second raw moment:
#'
#' \deqn{
#'   \sum_{i=1}^{N} \tilde{p}_i x_i^2 = v + \mu^2
#' }
#'
#' For multivariate data, these constraints are generalized to the
#' target mean vector and covariance matrix.
#'
#' The specified moments must be jointly feasible given the
#' available scenarios.
#'
#' Unlike [kernel_normal()], which assigns probabilities according
#' to the proximity of scenarios to a kernel center,
#' `kernel_entropy()` imposes the supplied moments as explicit
#' constraints on the posterior distribution.
#'
#' @section Lifecycle:
#'
#' `r lifecycle::badge("superseded")`
#'
#' This function is retained for backward compatibility.
#' For new applications, use [ffp_model()] and [ffp_prior()] to
#' specify a reference distribution, [ffp_view()] to incorporate
#' moment constraints and [ffp_fit()] to compute the resulting
#' probabilities.
#'
#' See [view_mean()], [view_variance()] and [view_covariance()]
#' for the corresponding moment specifications and their
#' mathematical definitions.
#'
#' @return An object of class `ffp` containing the scenario probabilities.
#'
#' @seealso
#' [ffp_model()], [ffp_prior()], [ffp_view()] and [ffp_fit()] for the
#' model-based workflow.
#'
#' [view_mean()], [view_variance()] and [view_covariance()] for
#' specifying moment constraints.
#'
#' [kernel_normal()] for Gaussian kernel conditioning.
#'
#' [double_decay()] for moment matching using different exponential
#' decay rates.
#'
#' @export
#'
#' @examples
#' library(ggplot2)
#'
#' # Consider daily log returns on the German equity market.
#' returns <- as.numeric(diff(log(EuStockMarkets[, "DAX"])))
#'
#' # A risk manager expects negative equity returns and elevated
#' # volatility under adverse market conditions.
#' target_mean <- -0.01
#' target_variance <- 0.015^2
#'
#' # Constrain both the mean and variance of the distribution.
#' p <- kernel_entropy(
#'   x = returns,
#'   mean = target_mean,
#'   sigma = target_variance
#' )
#'
#' autoplot(p) +
#'   labs(
#'     title = "Entropy-based moment matching",
#'     subtitle = "Target mean of -1% and volatility of 1.5%"
#'   ) +
#'   theme_ffp() +
#'   scale_colour_ffp_gradient()
#'
#' # Verify the realized mean and volatility.
#' empirical_stats(returns, p)
#'
#' # Alternatively, constrain only the mean and leave the
#' # remaining moments unspecified.
#' p_mean <- kernel_entropy(
#'   x = returns,
#'   mean = target_mean
#' )
#'
#' empirical_stats(returns, p_mean)
kernel_entropy <- function(x, mean, sigma = NULL) {
  UseMethod("kernel_entropy", x)
}

#' @rdname kernel_entropy
#' @export
kernel_entropy.default <- function(x, mean, sigma = NULL) {
  cli::cli_abort("Method not implemented for class {.cls {class(x)}} yet.")
}

#' @rdname kernel_entropy
#' @export
kernel_entropy.numeric <- function(x, mean, sigma = NULL) {
  x <- as.matrix(x)
  kernel_entropy.matrix(x, mean, sigma)
}

#' @rdname kernel_entropy
#' @export
kernel_entropy.matrix <- function(x, mean, sigma = NULL) {
  if (NCOL(x) == 1) {
    vctrs::vec_assert(mean, double(), 1)
    if (!is.null(sigma)) {
      vctrs::vec_assert(sigma, double(), 1)
    }
  } else {
    assertthat::are_equal(NCOL(x), vctrs::vec_size(mean))
    if (!is.null(sigma)) {
      assertthat::are_equal(NCOL(x), vctrs::vec_size(sigma))
    }
    if (is.vector(mean)) mean <- as.matrix(mean)
    if (is.vector(sigma)) sigma <- as.matrix(sigma)
  }

  p <- make_kernel_entropy(x, mean, sigma)

  ffp(p, fn = "kernel_entropy", user_call = match.call())
}

#' @rdname kernel_entropy
#' @export
kernel_entropy.ts <- function(x, mean, sigma = NULL) {
  x <- as.matrix(x)
  kernel_entropy.matrix(x, mean, sigma)
}

#' @rdname kernel_entropy
#' @export
kernel_entropy.xts <- function(x, mean, sigma = NULL) {
  x <- as.matrix(x)
  kernel_entropy.matrix(x, mean, sigma)
}

#' @rdname kernel_entropy
#' @export
kernel_entropy.tbl_df <- function(x, mean, sigma = NULL) {
  x <- as.matrix(x[purrr::map_lgl(x, is.numeric)])
  kernel_entropy.matrix(x, mean, sigma)
}

#' @rdname kernel_entropy
#' @export
kernel_entropy.data.frame <- function(x, mean, sigma = NULL) {
  x <- as.matrix(x[purrr::map_lgl(x, is.numeric)])
  kernel_entropy.matrix(x, mean, sigma)
}



# Double Decay ------------------------------------------------------------

#' Partial Information by Double Exponential Decay
#'
#' Compute scenario probabilities consistent with a covariance matrix
#' estimated using different exponential decay rates for correlations
#' and volatilities.
#'
#' @param x A numeric vector, matrix, time series or data frame containing
#'   scenario observations ordered from oldest to newest.
#' @param slow A positive numeric scalar specifying the exponential
#'   decay rate used to estimate the correlation matrix.
#' @param fast A positive numeric scalar specifying the exponential
#'   decay rate used to estimate individual volatilities.
#'
#' @details
#' Double exponential decay allows correlations and volatilities to
#' be estimated using different weighting horizons.
#'
#' The methodology typically uses a longer half-life for correlations
#' and a shorter half-life for volatilities. This allows volatility
#' estimates to respond more rapidly to changing market conditions
#' while maintaining a more stable correlation structure.
#'
#' The arguments `slow` and `fast` represent exponential decay rates.
#' Their corresponding half-lives are:
#'
#' \deqn{
#'   h_{\mathrm{slow}} = \frac{\log 2}{\lambda_{\mathrm{slow}}}
#' }
#'
#' \deqn{
#'   h_{\mathrm{fast}} = \frac{\log 2}{\lambda_{\mathrm{fast}}}
#' }
#'
#' Correlations and volatilities are estimated from exponentially
#' weighted second raw moments under a zero-mean assumption.
#'
#' Let \eqn{\boldsymbol{R}_{\mathrm{slow}}} denote the correlation
#' matrix estimated using the slow decay rate and
#' \eqn{\boldsymbol{D}_{\mathrm{fast}}} the diagonal matrix of
#' volatilities estimated using the fast decay rate. The target
#' covariance matrix is:
#'
#' \deqn{
#'   \boldsymbol{\Sigma}
#'   =
#'   \boldsymbol{D}_{\mathrm{fast}}
#'   \boldsymbol{R}_{\mathrm{slow}}
#'   \boldsymbol{D}_{\mathrm{fast}}
#' }
#'
#' Entropy Pooling then computes the scenario probabilities that
#' minimize relative entropy with respect to a uniform prior,
#' subject to zero-mean constraints and the target covariance matrix. The
#' resulting moment constraints must be jointly feasible given
#' the available scenarios.
#'
#' @section Lifecycle:
#'
#' `r lifecycle::badge("superseded")`
#'
#' This function is retained for backward compatibility.
#' For new applications, consider the model-based workflow using
#' [ffp_model()], [ffp_prior()], [ffp_view()] and [ffp_fit()].
#'
#' Use [prior_exp_decay()] to construct exponentially weighted
#' probability distributions and [view_mean()], [view_variance()]
#' and [view_covariance()] to specify moment constraints.
#'
#' @return An object of class `ffp` containing the scenario probabilities.
#'
#' @seealso
#' [prior_exp_decay()] for exponential decay prior specifications.
#'
#' [half_life()] for working with exponential decay parameters.
#'
#' [view_mean()], [view_variance()] and [view_covariance()] for
#' specifying moment constraints.
#'
#' [kernel_entropy()] for entropy-based moment matching.
#'
#' @references
#' De Santis, G., Litterman, R., Vesval, A. and Winkelmann, K. (2003).
#' Covariance matrix estimation.
#' In *Modern Investment Management: An Equilibrium Approach*.
#' Wiley.
#'
#' @export
#'
#' @examples
#' library(ggplot2)
#'
#' # Consider daily log returns on the French and British
#' # equity markets.
#' returns <- diff(log(EuStockMarkets[, c("CAC", "FTSE")]))
#'
#' # Use a six-month half-life for correlations and a
#' # two-month half-life for individual volatilities.
#' slow <- log(2) / 126
#' fast <- log(2) / 42
#'
#' p <- double_decay(
#'   x = returns,
#'   slow = slow,
#'   fast = fast
#' )
#'
#' autoplot(p) +
#'   labs(
#'     title = "Double exponential decay",
#'     subtitle = "Correlation and volatility half-lives of 126 and 42 days"
#'   ) +
#'   theme_ffp() +
#'   scale_colour_ffp_gradient()
#'
#' empirical_stats(returns, p)
double_decay <- function(x, slow, fast) {
  UseMethod("double_decay", x)
}

#' @rdname double_decay
#' @export
double_decay.default <- function(x, slow, fast) {
  cli::cli_abort("Method not implemented for class {.cls {class(x)}} yet.")
}

#' @rdname double_decay
#' @export
double_decay.numeric <- function(x, slow, fast) {
  vctrs::vec_assert(slow, double(), 1)
  vctrs::vec_assert(fast, double(), 1)

  x  <- as.matrix(x)
  p <- make_double_decay(x, slow, fast)

  ffp(p, fn = "double_decay", user_call = match.call())

}

#' @rdname double_decay
#' @export
double_decay.matrix <- function(x, slow, fast) {
  vctrs::vec_assert(slow, double(), 1)
  vctrs::vec_assert(fast, double(), 1)

  p <- make_double_decay(x, slow, fast)

  ffp(p, fn = "double_decay", user_call = match.call())

}

#' @rdname double_decay
#' @export
double_decay.ts <- function(x, slow, fast) {
  vctrs::vec_assert(slow, double(), 1)
  vctrs::vec_assert(fast, double(), 1)
  if (is.null(dim(x))) {
    x <- matrix(x, ncol = 1)
  } else {
    x <- as.matrix(x)
  }

  p <- make_double_decay(x, slow, fast)

  ffp(p, fn = "double_decay", user_call = match.call())

}

#' @rdname double_decay
#' @export
double_decay.xts <- function(x, slow, fast) {
  vctrs::vec_assert(slow, double(), 1)
  vctrs::vec_assert(fast, double(), 1)

  x <- as.matrix(x)
  p <- make_double_decay(x, slow, fast)

  ffp(p, fn = "double_decay", user_call = match.call())

}

#' @rdname double_decay
#' @export
double_decay.tbl <- function(x, slow, fast) {
  vctrs::vec_assert(slow, double(), 1)
  vctrs::vec_assert(fast, double(), 1)

  x <- as.matrix(x[purrr::map_lgl(x, is.numeric)])
  p <- make_double_decay(x, slow, fast)

  ffp(p, fn = "double_decay", user_call = match.call())

}

#' @rdname double_decay
#' @export
double_decay.data.frame <- function(x, slow, fast) {
  vctrs::vec_assert(slow, double(), 1)
  vctrs::vec_assert(fast, double(), 1)

  x <- as.matrix(x[purrr::map_lgl(x, is.numeric)])
  p <- make_double_decay(x, slow, fast)

  ffp(p, fn = "double_decay", user_call = match.call())

}




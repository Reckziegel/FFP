# Crisp Conditioning ------------------------------------------------------

#' Full Information by Crisp Conditioning
#'
#' Assign equal probabilities to scenarios satisfying a logical condition
#' and zero probability to all remaining scenarios.
#'
#' @param x A numeric vector, matrix, time series or data frame containing
#'   scenario observations.
#' @param lgl A logical vector with one element per scenario. Scenarios
#'   associated with `TRUE` receive equal positive probabilities, while
#'   those associated with `FALSE` receive zero probability.
#'
#' @details
#' Crisp conditioning restricts the probability distribution to a subset
#' of scenarios satisfying a specified condition.
#'
#' Let \eqn{A} denote the set of selected scenarios. The probability
#' assigned to scenario \eqn{i} is:
#'
#' \deqn{
#'   p_i =
#'   \frac{\mathbf{1}_{\{i \in A\}}}{|A|}
#' }
#'
#' where \eqn{|A|} is the number of scenarios satisfying the condition.
#'
#' The conditioning vector must contain no missing values and at least
#' one scenario must satisfy the condition.
#'
#' @section Lifecycle:
#'
#' `r lifecycle::badge("superseded")`
#'
#' This function is retained for backward compatibility.
#' For new applications, use [prior_crisp()] together with [ffp_model()]
#' and [ffp_prior()] to specify conditioning rules directly in terms
#' of the scenario variables.
#'
#' @return An object of class `ffp` containing the scenario probabilities.
#'
#' @seealso
#' [prior_crisp()] for the corresponding prior specification.
#'
#' [exp_decay()] and [kernel_normal()] for alternative probability
#' specifications.
#'
#' [ffp_probabilities()] for extracting individual scenario probabilities.
#'
#' @export
#'
#' @examples
#' library(ggplot2)
#'
#' # Consider daily log returns on four European equity indices.
#'
#' scenarios <- EuStockMarkets |>
#'   log() |>
#'   diff() |>
#'   as.matrix() |>
#'   as.data.frame()
#'
#' # Focus on scenarios in which the French equity market
#' # experienced a daily log return above 2%.
#'
#' # Legacy API ----------------------------------------------------------
#'
#' market_condition <- crisp(
#'   x = scenarios,
#'   lgl = scenarios$CAC > 0.02
#' )
#'
#' market_condition
#'
#' # Each selected scenario receives the same probability.
#' # All remaining scenarios receive zero probability.
#'
#' autoplot(market_condition) +
#'   theme_ffp() +
#'   scale_colour_ffp_gradient()
#'
#' # Modern API ----------------------------------------------------------
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_crisp(CAC > 0.02))
#'
#' ffp_probabilities(model)
#'
#' ffp_plot_probabilities(model) +
#'   theme_ffp()
#'
#' # The conditioning rule selects 68 out of 1,859 scenarios.
#' # Each selected scenario receives approximately 1.47% probability.
#' ffp_ens(model)
crisp <- function(x, lgl) {
  UseMethod("crisp", x)
}

#' @rdname crisp
#' @export
crisp.default <- function(x, lgl) {
  cli::cli_abort("Method not implemented for class {.cls {class(x)}} yet.")
}

#' @rdname crisp
#' @export
crisp.numeric <- function(x, lgl) {
  assert_is_equal_size(x, lgl)
  vctrs::vec_assert(lgl, logical())

  p <- make_crisp(x, lgl)

  ffp(p, fn = "crisp", user_call = match.call())

}

#' @rdname crisp
#' @export
crisp.matrix <- function(x, lgl) {
  assert_is_equal_size(x, lgl)
  vctrs::vec_assert(lgl, logical())

  p <- make_crisp(x, lgl)

  ffp(p, fn = "crisp", user_call = match.call())

}

#' @rdname crisp
#' @export
crisp.ts <- function(x, lgl) {
  assert_is_equal_size(x, lgl)
  vctrs::vec_assert(lgl, logical())

  p <- make_crisp(x, lgl)

  ffp(p, fn = "crisp", user_call = match.call())

}

#' @rdname crisp
#' @export
crisp.xts <- function(x, lgl) {
  assert_is_equal_size(x, lgl)
  vctrs::vec_assert(lgl, logical())

  p <- make_crisp(x, lgl)

  ffp(p, fn = "crisp", user_call = match.call())

}

#' @rdname crisp
#' @export
crisp.data.frame <- function(x, lgl) {
  assert_is_equal_size(x, lgl)
  vctrs::vec_assert(lgl, logical())

  p <- make_crisp(x, lgl)

  ffp(p, fn = "crisp", user_call = match.call())

}

#' @rdname crisp
#' @export
crisp.tbl_df <- function(x, lgl) {
  assert_is_equal_size(x, lgl)
  vctrs::vec_assert(lgl, logical())

  p <- make_crisp(x, lgl)

  ffp(p, fn = "crisp", user_call = match.call())

}


# Exponential Decay ---------------------------------------------------

#' Full Information by Exponential Decay
#'
#' Assign exponentially decreasing probabilities to historical scenarios,
#' giving greater importance to recent observations.
#'
#' @param x A numeric vector, matrix, time series or data frame containing
#'   scenario observations ordered from oldest to newest.
#' @param lambda A positive numeric scalar controlling the rate of
#'   exponential decay. Larger values assign relatively greater
#'   probability to recent observations.
#'
#' @details
#' Consider \eqn{N} scenarios ordered from oldest to newest. The
#' probability assigned to scenario \eqn{i} is:
#'
#' \deqn{
#'   p_i =
#'   \frac{
#'     \exp\left[-\lambda(N-i)\right]
#'   }{
#'     \sum_{j=1}^{N}
#'     \exp\left[-\lambda(N-j)\right]
#'   }
#' }
#'
#' The decay parameter \eqn{\lambda} determines how quickly the
#' importance of historical observations decreases with age.
#'
#' The half-life \eqn{h} represents the number of observations required
#' for the relative weight of a scenario to decrease by half:
#'
#' \deqn{
#'   h = \frac{\log 2}{\lambda}
#' }
#'
#' Equivalently, a desired half-life can be converted into a decay
#' parameter using:
#'
#' \deqn{
#'   \lambda = \frac{\log 2}{h}
#' }
#'
#' For example, with daily financial observations, a half-life of
#' 42 observations corresponds to approximately two trading months,
#' while a half-life of 252 observations corresponds to approximately
#' one trading year.
#'
#' Shorter half-lives concentrate probability on recent scenarios.
#' Longer half-lives distribute probability more evenly across the
#' available history.
#'
#' @section Lifecycle:
#'
#' `r lifecycle::badge("superseded")`
#'
#' This function is retained for backward compatibility.
#' For new applications, use [prior_exp_decay()] together with
#' [ffp_model()] and [ffp_prior()].
#'
#' The modern API accepts the half-life directly, eliminating the
#' need to convert the desired weighting horizon into a decay parameter.
#'
#' @return An object of class `ffp` containing the scenario probabilities.
#'
#' @seealso
#' [prior_exp_decay()] for the corresponding prior specification.
#'
#' [half_life()] for working with exponential decay parameters.
#'
#' [crisp()] and [kernel_normal()] for alternative probability
#' specifications.
#'
#' [ffp_ens()] for assessing the concentration of scenario probabilities.
#'
#' @export
#'
#' @examples
#' library(ggplot2)
#'
#' # Consider daily log returns on four European equity indices,
#' # ordered from oldest to newest.
#'
#' scenarios <- EuStockMarkets |>
#'   log() |>
#'   diff() |>
#'   as.matrix() |>
#'   as.data.frame()
#'
#' # Compare two weighting horizons commonly used in financial
#' # applications: two trading months and one trading year.
#'
#' # Legacy API ----------------------------------------------------------
#'
#' # A short half-life emphasizes recent market conditions.
#' short_decay <- exp_decay(
#'   x = scenarios,
#'   lambda = log(2) / 42
#' )
#'
#' autoplot(short_decay) +
#'   labs(
#'     title = "Exponential decay",
#'     subtitle = "Half-life of 42 trading days"
#'   ) +
#'   theme_ffp() +
#'   scale_colour_ffp_gradient()
#'
#' # A longer half-life preserves more information from older scenarios.
#' long_decay <- exp_decay(
#'   x = scenarios,
#'   lambda = log(2) / 252
#' )
#'
#' autoplot(long_decay) +
#'   labs(
#'     title = "Exponential decay",
#'     subtitle = "Half-life of 252 trading days"
#'   ) +
#'   theme_ffp() +
#'   scale_colour_ffp_gradient()
#'
#' # Modern API ----------------------------------------------------------
#'
#' model <- ffp_model(scenarios)
#'
#' # Specify the weighting horizons directly in observations.
#' short_model <- model |>
#'   ffp_prior(prior_exp_decay(half_life = 42))
#'
#' long_model <- model |>
#'   ffp_prior(prior_exp_decay(half_life = 252))
#'
#' ffp_probabilities(short_model)
#'
#' ffp_plot_probabilities(short_model) +
#'   theme_ffp()
#'
#' ffp_probabilities(long_model)
#'
#' ffp_plot_probabilities(long_model) +
#'   theme_ffp()
#'
#' # Examine how the weighting horizon affects the effective
#' # number of scenarios.
#' ffp_ens(short_model)
#' ffp_ens(long_model)
exp_decay <- function(x, lambda) {
  UseMethod("exp_decay", x)
}


#' @rdname exp_decay
#' @export
exp_decay.default <- function(x, lambda) {
  cli::cli_abort("Method not implemented for class {.cls {class(x)}} yet.")
}

#' @rdname exp_decay
#' @export
exp_decay.numeric <- function(x, lambda) {
  vctrs::vec_assert(lambda, double(), 1)
  p <- make_decay(x, lambda)

  ffp(p, fn = "exp_decay", user_call = match.call())

}

#' @rdname exp_decay
#' @export
exp_decay.matrix <- function(x, lambda) {
  vctrs::vec_assert(lambda, double(), 1)
  p <- make_decay(x, lambda)

  ffp(p, fn = "exp_decay", user_call = match.call())

}

#' @rdname exp_decay
#' @export
exp_decay.ts <- function(x, lambda) {
  vctrs::vec_assert(lambda, double(), 1)
  p <- make_decay(x, lambda)

  ffp(p, fn = "exp_decay", user_call = match.call())

}

#' @rdname exp_decay
#' @export
exp_decay.xts <- function(x, lambda) {
  vctrs::vec_assert(lambda, double(), 1)
  p <- make_decay(x, lambda)

  ffp(p, fn = "exp_decay", user_call = match.call())

}

#' @rdname exp_decay
#' @export
exp_decay.data.frame <- function(x, lambda) {
  vctrs::vec_assert(lambda, double(), 1)
  p <- make_decay(x, lambda)

  ffp(p, fn = "exp_decay", user_call = match.call())

}

#' @rdname exp_decay
#' @export
exp_decay.tbl <- function(x, lambda) {
  vctrs::vec_assert(lambda, double(), 1)
  p <- make_decay(x, lambda)

  ffp(p, fn = "exp_decay", user_call = match.call())

}


# Normal Kernel -----------------------------------------------------------

#' Full Information by Gaussian Kernel Conditioning
#'
#' Assign scenario probabilities using a Gaussian kernel centered on
#' a specified target. Scenarios closer to the target receive greater
#' probability.
#'
#' @param x A numeric vector, matrix, time series or data frame containing
#'   scenario observations.
#' @param mean A numeric scalar specifying the center of the Gaussian
#'   kernel for univariate data or a numeric vector containing one
#'   target per variable for multivariate data.
#' @param sigma A positive numeric scalar specifying the kernel variance
#'   for univariate data or a positive-definite covariance matrix for
#'   multivariate data.
#'
#' @details
#' Gaussian kernel conditioning assigns probabilities according to the
#' proximity of each scenario to a specified target.
#'
#' For a univariate variable with realizations
#' \eqn{x_1, \ldots, x_N}, kernel center \eqn{\mu} and kernel variance
#' \eqn{v}, the probability assigned to scenario \eqn{i} is:
#'
#' \deqn{
#'   p_i =
#'   \frac{
#'     \exp\left(
#'       -\frac{(x_i-\mu)^2}{2v}
#'     \right)
#'   }{
#'     \sum_{j=1}^{N}
#'     \exp\left(
#'       -\frac{(x_j-\mu)^2}{2v}
#'     \right)
#'   }
#' }
#'
#' The corresponding kernel bandwidth is the square root of the
#' variance supplied through `sigma`:
#'
#' \deqn{
#'   h = \sqrt{v}
#' }
#'
#' A smaller bandwidth concentrates probability on scenarios close
#' to the target. A larger bandwidth increases the relative importance
#' of more distant scenarios.
#'
#' The kernel center determines which scenarios receive greater
#' probability. The resulting weighted mean is not necessarily equal
#' to the kernel center.
#'
#' For multivariate data, probabilities are proportional to the
#' multivariate Gaussian density evaluated at each scenario, using
#' the supplied mean vector and covariance matrix.
#'
#' @section Lifecycle:
#'
#' `r lifecycle::badge("superseded")`
#'
#' This function is retained for backward compatibility.
#' For new applications involving a single conditioning variable,
#' use [prior_kernel()] together with [ffp_model()] and [ffp_prior()].
#'
#' The modern API uses `target` for the kernel center and `bandwidth`
#' for the kernel standard deviation. To reproduce a univariate
#' specification from `kernel_normal()`, supply `target = mean` and
#' `bandwidth = sqrt(sigma)`.
#'
#' @return An object of class `ffp` containing the scenario probabilities.
#'
#' @seealso
#' [prior_kernel()] for the corresponding univariate prior specification.
#'
#' [crisp()] and [exp_decay()] for alternative probability specifications.
#'
#' [view_mean()] for specifying a target posterior mean.
#'
#' [ffp_ens()] for assessing the concentration of scenario probabilities.
#'
#' @export
#'
#' @examples
#' library(ggplot2)
#'
#' # Consider daily log returns on four European equity indices.
#' scenarios <- EuStockMarkets |>
#'   log() |>
#'   diff() |>
#'   as.matrix() |>
#'   as.data.frame()
#'
#' # A risk manager wants to emphasize historical scenarios in which
#' # the German equity market experienced a daily log return close
#' # to -1%.
#' target_return <- -0.01
#'
#' # Legacy API ----------------------------------------------------------
#'
#' # A narrow kernel concentrates probability around the target return.
#' # The kernel variance is the square of the desired bandwidth.
#' narrow_kernel <- kernel_normal(
#'   x = scenarios$DAX,
#'   mean = target_return,
#'   sigma = 0.005^2
#' )
#'
#' autoplot(narrow_kernel) +
#'   labs(
#'     title = "Gaussian kernel conditioning",
#'     subtitle = "Target return of -1% and bandwidth of 0.5%"
#'   ) +
#'   theme_ffp() +
#'   scale_colour_ffp_gradient()
#'
#' # A wider kernel gives greater importance to scenarios farther
#' # from the target return.
#' wide_kernel <- kernel_normal(
#'   x = scenarios$DAX,
#'   mean = target_return,
#'   sigma = 0.010^2
#' )
#'
#' autoplot(wide_kernel) +
#'   labs(
#'     title = "Gaussian kernel conditioning",
#'     subtitle = "Target return of -1% and bandwidth of 1.0%"
#'   ) +
#'   theme_ffp() +
#'   scale_colour_ffp_gradient()
#'
#' # Modern API ----------------------------------------------------------
#'
#' model <- ffp_model(scenarios)
#'
#' # Specify the kernel bandwidth directly.
#' narrow_model <- model |>
#'   ffp_prior(
#'     prior_kernel(
#'       DAX,
#'       target = target_return,
#'       bandwidth = 0.005
#'     )
#'   )
#'
#' ffp_plot_probabilities(narrow_model) +
#'   theme_ffp()
#'
#' wide_model <- model |>
#'   ffp_prior(
#'     prior_kernel(
#'       DAX,
#'       target = target_return,
#'       bandwidth = 0.010
#'     )
#'   )
#'
#' ffp_plot_probabilities(wide_model) +
#'   theme_ffp()
#'
#' ffp_probabilities(narrow_model)
#' ffp_probabilities(wide_model)
#'
#' # Examine how the bandwidth affects probability concentration.
#' ffp_ens(narrow_model)
#' ffp_ens(wide_model)
kernel_normal <- function(x, mean, sigma) {
  UseMethod("kernel_normal", x)
}

#' @rdname kernel_normal
#' @export
kernel_normal.default <- function(x, mean, sigma) {
  cli::cli_abort("Method not implemented for class {.cls {class(x)}} yet.")
}

#' @rdname kernel_normal
#' @export
kernel_normal.numeric <- function(x, mean, sigma) {
  vctrs::vec_assert(mean, double(), 1)
  vctrs::vec_assert(sigma, double(), 1)

  p <- make_kernel_normal(x = x, mean, sigma)

  ffp(p, fn = "kernel_normal", user_call = match.call())

}

#' @rdname kernel_normal
#' @export
kernel_normal.matrix <- function(x, mean, sigma) {
  if (NCOL(x) == 1) {
    vctrs::vec_assert(mean, double(), 1)
    vctrs::vec_assert(sigma, double(), 1)
  } else {
    assertthat::are_equal(NCOL(x), vctrs::vec_size(mean))
    assert_is_equal_size(mean, sigma)
  }

  p <- make_kernel_normal(x = x, mean, sigma)

  ffp(p, fn = "kernel_normal", user_call = match.call())

}

#' @rdname kernel_normal
#' @export
kernel_normal.ts <- function(x, mean, sigma) {
  if (NCOL(x) == 1) {
    vctrs::vec_assert(mean, double(), 1)
    vctrs::vec_assert(sigma, double(), 1)
  } else {
    assertthat::are_equal(NCOL(x), vctrs::vec_size(mean))
    assert_is_equal_size(mean, sigma)
  }

  p <- make_kernel_normal(x = x, mean, sigma)

  ffp(p, fn = "kernel_normal", user_call = match.call())

}

#' @rdname kernel_normal
#' @export
kernel_normal.xts <- function(x, mean, sigma) {
  if (NCOL(x) == 1) {
    vctrs::vec_assert(mean, double(), 1)
    vctrs::vec_assert(sigma, double(), 1)
  } else {
    assertthat::are_equal(NCOL(x), vctrs::vec_size(mean))
    assert_is_equal_size(mean, sigma)
  }

  p <- make_kernel_normal(x = x, mean, sigma)

  ffp(p, fn = "kernel_normal", user_call = match.call())

}

#' @rdname kernel_normal
#' @export
kernel_normal.tbl_df <- function(x, mean, sigma) {
  if (NCOL(x) == 1) {
    vctrs::vec_assert(mean, double(), 1)
    vctrs::vec_assert(sigma, double(), 1)
  } else {
    assertthat::are_equal(NCOL(x), vctrs::vec_size(mean))
    assert_is_equal_size(mean, sigma)
  }
  x <- dplyr::select(x, where(is.numeric) & where(is.double))
  x <- as.matrix(x[purrr::map_lgl(x, is.numeric)])

  p <- make_kernel_normal(x = x, mean, sigma)

  ffp(p, fn = "kernel_normal", user_call = match.call())

}

#' @rdname kernel_normal
#' @export
kernel_normal.data.frame <- function(x, mean, sigma) {
  if (NCOL(x) == 1) {
    vctrs::vec_assert(mean, double(), 1)
    vctrs::vec_assert(sigma, double(), 1)
  } else {
    assertthat::are_equal(NCOL(x), vctrs::vec_size(mean))
    assert_is_equal_size(mean, sigma)
  }
  x <- dplyr::select(x, where(is.numeric) & where(is.double))
  x <- as.matrix(x[purrr::map_lgl(x, is.numeric)])

  p <- make_kernel_normal(x = x, mean, sigma)

  ffp(p, fn = "kernel_normal", user_call = match.call())

}




# Fully Flexible Moments --------------------------------------------------

#' Moments Under Flexible Probabilities
#'
#' Computes the probability-weighted mean vector and covariance matrix of a
#' scenario distribution.
#'
#' `ffp_moments()` can be used directly with scenario data and flexible
#' probabilities, or with fitted FFP objects. When an [ffp_fit] is supplied,
#' the fitted posterior probabilities are used automatically. For
#' [ffp_opinion_pooling] the confidence-weighted posterior is used.
#'
#' @param x Scenario data, an [ffp_fit] or [ffp_opinion_pooling]. Supported
#'   scenario inputs include numeric vectors, matrices, data frames, tibbles,
#'   ts, mts, and xts objects.
#' @param p An optional probability vector. It may be an `ffp` object or a
#'   numeric vector that can be converted to `ffp`. If `NULL`, equal
#'   probabilities are used for scenario data. Do not supply `p` when `x` is
#'   an [ffp_fit] or [ffp_opinion_pooling].
#'
#' @return A list with two elements:
#'
#' - `mu`: the probability-weighted mean vector;
#' - `sigma`: the probability-weighted covariance matrix.
#'
#' Variable names are preserved in `mu` and `sigma` when available.
#'
#' @details
#' Let \eqn{x_t} denote the vector of variables in scenario \eqn{t} and
#' \eqn{p_t} its probability. The weighted mean is:
#'
#' \deqn{
#' \mu = \sum_t p_t x_t
#' }
#'
#' The covariance matrix is:
#'
#' \deqn{
#' \Sigma =
#' \sum_t
#' p_t
#' (x_t - \mu)
#' (x_t - \mu)^\top
#' }
#'
#' This is the covariance matrix of the probability distribution itself. No
#' degrees-of-freedom correction is applied, so the calculation corresponds to
#' the maximum-likelihood convention used by `stats::cov.wt(method = "ML")`
#' rather than the usual unbiased sample covariance estimator.
#'
#' For data frames and tibbles only numeric columns are included.
#'
#' @section Fitted FFP objects:
#'
#' For an [ffp_fit], `ffp_moments()` evaluates the moments using the
#' full-confidence posterior probabilities produced by [ffp_fit()].
#'
#' For [ffp_opinion_pooling], it instead uses the confidence-weighted posterior
#' produced by [ffp_opinion_pooling()].
#'
#' In both cases the scenario support is taken directly from the underlying
#' fitted model, so an external probability vector must not be supplied.
#'
#' @seealso [ffp_stats()], [ffp_fit()], [ffp_opinion_pooling()]
#'
#' @export
#'
#' @examples
#' scenarios <- data.frame(
#'   equity = c(-0.08, -0.03, 0.01, 0.04, 0.06),
#'   bonds = c(0.03, 0.02, 0.01, 0.00, -0.01)
#' )
#'
#' # Equal-probability moments
#' ffp_moments(scenarios)
#'
#' # Flexible-probability moments
#' p <- c(0.10, 0.15, 0.20, 0.25, 0.30)
#'
#' ffp_moments(scenarios, p = p)
#'
#' # Posterior moments from a fitted model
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
#' ffp_moments(fit)
ffp_moments <- function(x, p = NULL) {
  UseMethod("ffp_moments", x)
}

#' @rdname ffp_moments
#' @export
ffp_moments.default <- function(x, p = NULL) {
  cli::cli_abort(
    c(
      "x" = "{.fn ffp_moments} doesn't know how to deal with class {.cls {class(x)[[1L]]}}.",
      "i" = paste0(
        "Supported scenario inputs include numeric vectors, matrices, ",
        "data frames, tibbles, {.cls ts}, {.cls mts}, and {.cls xts} objects."
      )
    )
  )
}

#' @rdname ffp_moments
#' @export
ffp_moments.numeric <- function(x, p = NULL) {
  ffp_moments_(x = x, p = p)
}

#' @rdname ffp_moments
#' @export
ffp_moments.matrix <- function(x, p = NULL) {
  ffp_moments_(x = x, p = p)
}

#' @rdname ffp_moments
#' @export
ffp_moments.ts <- function(x, p = NULL) {
  ffp_moments_(x = as.matrix(x), p = p)
}

#' @rdname ffp_moments
#' @export
ffp_moments.xts <- function(x, p = NULL) {
  ffp_moments_(x = as.matrix(x), p = p)
}

#' @rdname ffp_moments
#' @export
ffp_moments.data.frame <- function(x, p = NULL) {
  x <- dplyr::select(x, where(is.numeric))

  assertthat::assert_that(
    !is_empty(x),
    msg = "`x` argument must contain at least one numeric column."
  )

  ffp_moments_(x = as.matrix(x), p = p)
}

#' @rdname ffp_moments
#' @export
ffp_moments.tbl_df <- function(x, p = NULL) {
  x <- dplyr::select(x, where(is.numeric))

  assertthat::assert_that(
    !is_empty(x),
    msg = "`x` argument must contain at least one numeric column."
  )

  ffp_moments_(x = as.matrix(x), p = p)
}

#' @export
#' @noRd
ffp_moments.ffp_fit <- function(x, p = NULL) {

  validate_ffp_fit(x)

  if (!is.null(p)) {
    cli::cli_abort(
      c(
        "{.arg p} must not be supplied for an {.cls ffp_fit} object.",
        "i" = paste0(
          "The posterior probabilities are obtained directly ",
          "from the fitted object."
        )
      )
    )
  }
  ffp_moments(x = x$model$scenarios, p = x$posterior)
}

#' @export
#' @noRd
ffp_moments.ffp_opinion_pool <- function(x, p = NULL) {
  validate_ffp_opinion_pool(x)

  if (!is.null(p)) {
    cli::cli_abort(
      c(
        "{.arg p} must not be supplied for an {.cls ffp_opinion_pool} object.",
        "i" = paste0(
          "The confidence-weighted posterior probabilities are obtained ",
          "directly from the opinion-pool object."
        )
      )
    )
  }

  ffp_moments(x = x$fit$model$scenarios, p = x$posterior)
}

#' @keywords internal
weighted_moments <- function(x, p, call = rlang::caller_env()) {

  x <- as.matrix(x)
  probabilities <- as.double(p)

  validate_reference_prior(prior = probabilities,n_scenarios = nrow(x), call = call)

  probabilities <- probabilities / sum(probabilities)
  mu <- reference_feature_means(feature_values = x, prior = probabilities, call = call)

  centered <- sweep(x, MARGIN = 2, STATS = mu, FUN = "-")
  weighted_centered <- sweep(centered, MARGIN = 1, STATS = probabilities, FUN = "*")

  sigma <- crossprod(centered, weighted_centered)
  sigma <- (sigma + t(sigma)) / 2

  variable_names <- colnames(x)

  if (!is.null(variable_names)) {
    names(mu) <- variable_names
    dimnames(sigma) <- list(variable_names, variable_names)
  }

  list(mu = mu, sigma = sigma)
}

#' @keywords internal
ffp_moments_ <- function(x, p = NULL) {
  x <- as.matrix(x)
  if (is.null(p)) {
    p <- rep(1 / nrow(x), nrow(x))
  }
  weighted_moments(x = x, p = as_ffp(p))
}





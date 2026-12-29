
# Fully Flexible Moments --------------------------------------------------

#' Compute probability-weighted moments
#'
#' @description
#' Computes the mean vector and covariance matrix of a joint scenario
#' distribution under flexible probabilities. The resulting moments can
#' be used in multivariate statistical
#' analysis, risk measurement, and portfolio construction.
#'
#' @param x Scenario data, an `ffp_fit` object, or an `ffp_opinion_pool`
#'   object. Supported scenario inputs include numeric vectors, matrices,
#'   data frames, tibbles, `ts`, `mts`, and `xts` objects.
#'   Rows represent scenarios and columns represent variables.
#'   For data frames and tibbles, only numeric columns are included.
#'
#' @param p An optional vector of scenario probabilities. Supply an
#'   `ffp` object or a numeric vector of nonnegative probabilities
#'   that sum to one, with one probability per scenario.
#'   When `NULL`, scenario data receive equal probabilities.
#'   Fitted models and opinion pools use their internally stored
#'   probabilities, and `p` must be omitted.
#'
#' @param cols <[tidy-select][dplyr::select]> Numeric scenario variables
#'   to include in the calculation. Defaults to `everything()`, which
#'   includes all numeric scenario variables. Supports selection by
#'   name, position, ranges, and tidy selection helpers. The order of
#'   the selected variables is preserved. Column positions refer to
#'   numeric variables only.
#'
#' @importFrom dplyr everything
#'
#' @details
#' Let \eqn{\mathbf{X}_t} denote the joint realization of \eqn{K}
#' variables in scenario \eqn{t = 1, \ldots, T}, and let \eqn{p_t}
#' denote the corresponding probability under the distribution
#' being evaluated.
#'
#' The probability-weighted mean vector is:
#'
#' \deqn{
#'   \boldsymbol{\mu}_p =
#'   \sum_{t = 1}^{T}
#'   p_t \mathbf{X}_t
#' }
#'
#' The corresponding probability-weighted covariance matrix is:
#'
#' \deqn{
#'   \boldsymbol{\Sigma}_p =
#'   \sum_{t = 1}^{T}
#'   p_t
#'   (\mathbf{X}_t - \boldsymbol{\mu}_p)
#'   (\mathbf{X}_t - \boldsymbol{\mu}_p)^\top
#' }
#'
#' These expressions describe the moments of the probability
#' distribution represented by the scenarios. No degrees-of-freedom
#' correction is applied.
#'
#' Under equal probabilities, the covariance matrix uses \eqn{T}
#' as its denominator. This convention corresponds to
#' [stats::cov.wt()] with `method = "ML"`.
#'
#' @section Probability distributions:
#' The probability distribution used to compute the moments depends
#' on the supplied object.
#'
#' | Input | Probability distribution |
#' |:------|:-------------------------|
#' | Scenario data with `p = NULL` | Uniform probabilities |
#' | Scenario data with `p` | User-supplied probabilities |
#' | `ffp_fit` | Full-confidence posterior |
#' | `ffp_opinion_pool` | Confidence-weighted posterior |
#'
#' Each call to `ffp_moments()` returns the mean vector and covariance
#' matrix associated with a single probability distribution.
#'
#' Because probabilities are assigned to joint scenarios, a view on
#' one variable can affect the expected values, variances, and
#' covariances of other variables.
#'
#' @section Selecting scenario variables:
#' A scenario distribution may contain variables used to construct
#' prior probabilities or express views that are subsequently excluded
#' from the calculation of the moments.
#'
#' The `cols` argument selects the variables of interest while
#' retaining the probability distribution associated with the
#' complete scenario model.
#'
#' Selection takes place before the calculation of the moments and
#' preserves the original ordering of the scenarios.
#'
#' At least one numeric variable must be selected.
#'
#' @return
#' A list containing two elements:
#'
#' - `mu`: A numeric vector of length \eqn{K} containing the
#'   probability-weighted means.
#' - `sigma`: A \eqn{K \times K} numeric matrix containing the
#'   probability-weighted covariances.
#'
#' The diagonal elements of `sigma` contain the individual variances.
#' The off-diagonal elements contain the pairwise covariances.
#'
#' Variable names and the order specified through `cols` are preserved
#' in both elements when names are available.
#'
#' @seealso
#' [ffp_stats()], [ffp_mean()], [ffp_covariance()],
#' [ffp_volatility()], [ffp_fit()], [ffp_opinion_pooling()],
#' and [stats::cov.wt()].
#'
#' @export
#'
#' @examples
#' # Inflation expectations and bond returns
#' # -----------------------------------------------------------------
#' # A portfolio manager considers eight hypothetical annual scenarios
#' # for nominal bond returns, inflation-linked bond returns, and
#' # inflation.
#'
#' scenarios <- data.frame(
#'   nominal = c(11, 9, 7, 6, 5, 4, -1, -5),
#'   linked = c(2, 4, 1, 6, -2, 3, 5, 9),
#'   inflation = c(1.5, 2, 2.5, 3, 3.5, 4, 5.5, 7)
#' ) / 100
#'
#' # Compute the mean vector and covariance matrix under equal
#' # scenario probabilities.
#' ffp_moments(scenarios)
#'
#' # Alternatively, supply scenario probabilities directly.
#' p <- c(0.05, 0.10, 0.10, 0.15, 0.15, 0.15, 0.15, 0.15)
#'
#' ffp_moments(scenarios, p = p)
#'
#' # Select only the investable assets.
#' ffp_moments(
#'   scenarios,
#'   cols = c(nominal, linked)
#' )
#'
#' # Under equal probabilities, expected returns are 4.5% for
#' # nominal bonds and 3.5% for inflation-linked bonds.
#'
#' # The manager believes that the probability of inflation exceeding
#' # 5% should increase from 25% to 50%.
#'
#' fit <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform()) |>
#'   ffp_view(
#'     view_probability(
#'       inflation > 0.05,
#'       target = 0.50
#'     )
#'   ) |>
#'   ffp_fit()
#'
#' # Compute the asset moments under full confidence.
#' ffp_moments(
#'   fit,
#'   cols = c(nominal, linked)
#' )
#'
#' # The expected return on nominal bonds declines to 2%, while
#' # the expected return on inflation-linked bonds increases to
#' # approximately 4.67%.
#'
#' # Assign 50% confidence to the inflation view.
#' pool <- ffp_opinion_pooling(
#'   fit,
#'   confidence = 0.50
#' )
#'
#' # Compute the asset moments under partial confidence.
#' ffp_moments(
#'   pool,
#'   cols = c(nominal, linked)
#' )
#'
#' # Expected returns are now 3.25% for nominal bonds and
#' # approximately 4.08% for inflation-linked bonds.
#' #
#' # The inflation view reverses the ranking of expected bond
#' # returns and changes their covariance matrix, even though
#' # neither asset received a direct view.
ffp_moments <- function(x, p = NULL, cols = everything()) {
  UseMethod("ffp_moments", x)
}


# Default -----------------------------------------------------------------

#' @rdname ffp_moments
#' @export
ffp_moments.default <- function(x, p = NULL, cols = everything()) {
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


# Numeric -----------------------------------------------------------------

#' @rdname ffp_moments
#' @export
ffp_moments.numeric <- function(x, p = NULL, cols = everything()) {
  selection <- if (!missing(cols)) rlang::enquo(cols)

  selected_moments(x, p, selection)
}


# Matrix ------------------------------------------------------------------

#' @rdname ffp_moments
#' @export
ffp_moments.matrix <- function(x, p = NULL, cols = everything()) {
  selection <- if (!missing(cols)) rlang::enquo(cols)

  selected_moments(x, p, selection)
}


# Time series -------------------------------------------------------------

#' @rdname ffp_moments
#' @export
ffp_moments.ts <- function(x, p = NULL, cols = everything()) {
  selection <- if (!missing(cols)) rlang::enquo(cols)

  selected_moments(x, p, selection)
}


# xts ---------------------------------------------------------------------

#' @rdname ffp_moments
#' @export
ffp_moments.xts <- function(x, p = NULL, cols = everything()) {
  selection <- if (!missing(cols)) rlang::enquo(cols)

  selected_moments(x, p, selection)
}


# Data frame --------------------------------------------------------------

#' @rdname ffp_moments
#' @export
ffp_moments.data.frame <- function(x, p = NULL, cols = everything()) {
  selection <- if (!missing(cols)) rlang::enquo(cols)

  selected_moments(x, p, selection)
}


# Tibble ------------------------------------------------------------------

#' @rdname ffp_moments
#' @export
ffp_moments.tbl_df <- function(x, p = NULL, cols = everything()) {
  selection <- if (!missing(cols)) rlang::enquo(cols)

  selected_moments(x, p, selection)
}


# Fitted model ------------------------------------------------------------

#' @rdname ffp_moments
#' @export
ffp_moments.ffp_fit <- function(x, p = NULL, cols = everything()) {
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

  selection <- if (!missing(cols)) rlang::enquo(cols)

  selected_moments(
    x = x$model$scenarios,
    p = x$posterior,
    selection = selection
  )
}


# Opinion pooling ---------------------------------------------------------

#' @rdname ffp_moments
#' @export
ffp_moments.ffp_opinion_pool <- function(x, p = NULL, cols = everything()) {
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

  selection <- if (!missing(cols)) rlang::enquo(cols)

  selected_moments(
    x = x$fit$model$scenarios,
    p = x$posterior,
    selection = selection
  )
}


# Scenario selection ------------------------------------------------------

#' @noRd
selected_moments <- function(x, p, selection) {
  if (is.data.frame(x)) {
    x <- dplyr::select(
      dplyr::ungroup(x),
      where(is.numeric)
    )

    if (ncol(x) == 0L) {
      cli::cli_abort(
        "{.arg x} must contain at least one numeric column."
      )
    }
  } else {
    x <- as.matrix(x)
  }

  if (!is.null(selection)) {
    unnamed <- is.null(colnames(x))

    if (!is.data.frame(x)) {
      x <- as.data.frame(x, optional = TRUE)

      if (unnamed) {
        names(x) <- paste0("V", seq_len(ncol(x)))
      }
    }

    original_names <- names(x)

    x <- dplyr::select(x, !!selection)

    if (ncol(x) == 0L) {
      cli::cli_abort(
        "{.arg cols} must select at least one numeric variable.",
        class = "ffp_error_empty_moment_selection"
      )
    }

    x <- as.matrix(x)

    if (unnamed && all(colnames(x) %in% original_names)) {
      colnames(x) <- NULL
    }
  }

  ffp_moments_(x = x, p = p)
}


# Weighted moments --------------------------------------------------------

#' @keywords internal
weighted_moments <- function(x, p, call = rlang::caller_env()) {
  x <- as.matrix(x)
  probabilities <- as.double(p)

  validate_reference_prior(
    prior = probabilities,
    n_scenarios = nrow(x),
    call = call
  )

  probabilities <- probabilities / sum(probabilities)

  mu <- reference_feature_means(
    feature_values = x,
    prior = probabilities,
    call = call
  )

  centered <- sweep(
    x,
    MARGIN = 2,
    STATS = mu,
    FUN = "-"
  )

  weighted_centered <- sweep(
    centered,
    MARGIN = 1,
    STATS = probabilities,
    FUN = "*"
  )

  sigma <- crossprod(centered, weighted_centered)
  sigma <- (sigma + t(sigma)) / 2

  variable_names <- colnames(x)

  if (!is.null(variable_names)) {
    names(mu) <- variable_names
    dimnames(sigma) <- list(variable_names, variable_names)
  }

  list(
    mu = mu,
    sigma = sigma
  )
}


# Moment calculation ------------------------------------------------------

#' @keywords internal
ffp_moments_ <- function(x, p = NULL) {
  x <- as.matrix(x)

  if (is.null(p)) {
    p <- rep(1 / nrow(x), nrow(x))
  }

  weighted_moments(
    x = x,
    p = as_ffp(p)
  )
}

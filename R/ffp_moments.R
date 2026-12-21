
# Fully Flexible Moments --------------------------------------------------

#' Compute probability-weighted moments
#'
#' Estimate the expected values and covariance matrix of a joint
#' scenario distribution under flexible probabilities.
#'
#' @param x Scenario data, an `ffp_fit` object, or an `ffp_opinion_pool`
#'   object. Supported scenario inputs include numeric vectors, matrices,
#'   data frames, tibbles, `ts`, `mts`, and `xts` objects.
#'   For data frames and tibbles, only numeric columns are included.
#'
#' @param p An optional vector of scenario probabilities. Supply an
#'   `ffp` object or a numeric vector of non-negative probabilities
#'   that sum to one, with one probability per scenario.
#'   If `NULL`, scenario data receive equal probabilities.
#'   When `x` is an `ffp_fit` or `ffp_opinion_pool` object, probabilities
#'   are obtained directly from the object and `p` must be omitted.
#'
#' @param cols <[tidy-select][dplyr::select]> Numeric scenario variables
#'   to include in the calculation. Defaults to `everything()`, which
#'   includes all numeric scenario variables. Supports selection by name,
#'   position, ranges, and tidy selection helpers. The order of the
#'   selected variables is preserved. Column positions refer to numeric
#'   variables only. Selecting variables does not change the scenario
#'   probabilities associated with the supplied object.
#'
#' @importFrom dplyr everything
#'
#' @details
#' Let \eqn{\mathbf{x}_j} denote the joint realization of \eqn{N}
#' variables in scenario \eqn{j}, and let \eqn{p_j} denote its
#' associated probability.
#'
#' The probability-weighted mean vector is:
#'
#' \deqn{
#'   \boldsymbol{\mu}_p =
#'   \sum_{j=1}^{J}
#'   p_j \mathbf{x}_j.
#' }
#'
#' The corresponding covariance matrix is:
#'
#' \deqn{
#'   \boldsymbol{\Sigma}_p =
#'   \sum_{j=1}^{J}
#'   p_j
#'   (\mathbf{x}_j - \boldsymbol{\mu}_p)
#'   (\mathbf{x}_j - \boldsymbol{\mu}_p)^\top
#' }
#'
#' These expressions describe the moments of the scenario distribution
#' itself. No degrees-of-freedom correction is applied.
#'
#' Under equal probabilities, the covariance matrix therefore uses
#' \eqn{J} as its denominator. This convention corresponds to
#' [stats::cov.wt()] with `method = "ML"`.
#'
#' @section Fitted models:
#'
#' The probability distribution used to compute the moments depends
#' on the supplied object.
#'
#' - Scenario data use the probabilities supplied through `p`, or equal
#'   probabilities when `p` is omitted.
#' - An `ffp_fit` object uses the full-confidence posterior probabilities
#'   \eqn{\widetilde{\mathbf{p}}}.
#' - An `ffp_opinion_pool` object uses the confidence-weighted posterior
#'   probabilities \eqn{\mathbf{p}_c}.
#'
#' Because probabilities are assigned to joint scenarios, a view on
#' one variable can affect the expected values, variances, and
#' covariances of other variables.
#'
#'
#' @section Selecting scenario variables:
#'
#' A scenario distribution may contain both investable assets and
#' economic variables used to express investment views or construct
#' prior probabilities.
#'
#' The `cols` argument allows the user to calculate moments for a
#' subset of these variables while retaining the probability distribution
#' associated with the complete scenario model.
#'
#' For example, an investor may express a view on inflation and
#' subsequently calculate the expected returns and covariance matrix
#' of stocks and bonds using `cols = c(stocks, bonds)`.
#'
#' Selection takes place before the calculation of the moments and
#' preserves the original ordering of the scenarios.
#'
#' At least one numeric variable must be selected.
#'
#'
#' @section Portfolio construction:
#'
#' When scenario variables represent asset returns, their probability-
#' weighted moments can be used directly in portfolio optimization.
#'
#' For a portfolio with weights \eqn{\mathbf{w}}, the expected return
#' and variance are
#'
#' \deqn{
#'   \mathbb{E}_p[R_{\mathrm{portfolio}}] =
#'   \mathbf{w}^\top \boldsymbol{\mu}_p
#' }
#'
#' and
#'
#' \deqn{
#'   \operatorname{Var}_p(R_{\mathrm{portfolio}}) =
#'   \mathbf{w}^\top
#'   \boldsymbol{\Sigma}_p
#'   \mathbf{w}.
#' }
#'
#' The efficient frontier consists of portfolios offering the highest
#' expected return for a given level of risk.
#'
#' An investor with mean-variance preferences and risk aversion
#' \eqn{\gamma > 0} may select a portfolio by maximizing
#'
#' \deqn{
#'   \mathbf{w}^\top \boldsymbol{\mu}_p
#'   -
#'   \frac{\gamma}{2}
#'   \mathbf{w}^\top
#'   \boldsymbol{\Sigma}_p
#'   \mathbf{w}.
#' }
#'
#' Changing scenario probabilities can affect both expected returns
#' and covariances. Consequently, incorporating a view may shift the
#' entire efficient frontier, even when the view concerns a variable
#' outside the investment universe.
#'
#' @return
#' A list containing two elements:
#'
#' - `mu`: a numeric vector of probability-weighted means.
#' - `sigma`: a numeric matrix of probability-weighted covariances.
#'
#' Variable names are preserved in both elements when available.
#'
#' @seealso
#' [ffp_stats()], [ffp_risk()], [ffp_fit()], [ffp_opinion_pooling()],
#' [stats::cov.wt()]
#'
#' @export
#'
#' @examples
#' # Inflation expectations and bond allocation
#' #
#' # Suppose a portfolio manager considers eight possible annual
#' # return scenarios for nominal and inflation-linked bonds.
#'
#' scenario <- data.frame(
#'   nominal   = c(11, 9, 7, 6, 5, 4, -1, -5),
#'   linked    = c(2, 4, 1, 6, -2, 3, 5, 9),
#'   inflation = c(1.5, 2, 2.5, 3, 3.5, 4, 5.5, 7)
#'   ) / 100
#'
#' # 1. Prior moments ---------------------------------------------------
#'
#' # Compute moments under equal probabilities
#' prior <- ffp_moments(scenario, cols = c(nominal, linked))
#' prior$mu
#' prior$sigma
#'
#' # Alternatively, supply scenario probabilities directly
#' p <- c(0.05, 0.10, 0.10, 0.15, 0.15, 0.15, 0.15, 0.15)
#'
#' ffp_moments(scenario, p = p)
#'
#' # 2. Incorporate inflation expectations -----------------------------
#'
#' # Under equal probabilities, inflation exceeds 5% in two
#' # of the eight scenarios
#' model <- ffp_model(scenario) |>
#'   ffp_prior(prior_uniform())
#'
#' # Suppose the manager assigns a 50% probability to this event
#' fit <- model |>
#'   ffp_view(
#'     view_probability(inflation > 0.05, target = 0.50)
#'   ) |>
#'   ffp_fit()
#'
#' # Consider a confidence level of 50% in the inflation view
#' pooled <- ffp_opinion_pooling(fit, confidence = 0.50)
#'
#' # Extract moments for the investable assets only
#' full_confidence <- ffp_moments(
#'   fit,
#'   cols = c(nominal, linked)
#' )
#' full_confidence
#'
#' confidence_weighted <- ffp_moments(
#'   pooled,
#'   cols = c(nominal, linked)
#' )
#' confidence_weighted
#'
#' # 3. Compare distribution moments -----------------------------------
#'
#' cbind(
#'   prior = prior$mu,
#'   confidence_weighted = confidence_weighted$mu,
#'   full_confidence = full_confidence$mu
#' )
#'
#' prior$sigma
#' confidence_weighted$sigma
#' full_confidence$sigma
#'
#' # 4. Construct the portfolio opportunity sets -----------------------
#'
#' # Consider a fully invested, long-only portfolio of the two bonds.
#' # Evaluate allocations in increments of one percentage point and
#' # include the minimum-variance portfolio explicitly.
#' portfolio_set <- function(moments, risk_aversion = 8) {
#'   mu <- moments$mu
#'   sigma <- moments$sigma
#'   # Minimum-variance weight of inflation-linked bonds
#'   spread_variance <- sigma[1, 1] + sigma[2, 2] - 2 * sigma[1, 2]
#'   min_variance_weight <- (sigma[1, 1] - sigma[1, 2]) / spread_variance
#'   min_variance_weight <- max(0, min(1, min_variance_weight))
#'   linked <- sort(unique(c(seq(0, 1, by = 0.01), min_variance_weight)))
#'   weights <- cbind(nominal = 1 - linked, linked = linked)
#'   # Portfolio moments
#'   expected_return <- drop(weights %*% mu)
#'   variance <- rowSums((weights %*% sigma) * weights)
#'   # Mean-variance preferences
#'   utility <- expected_return - risk_aversion * variance / 2
#'   # The efficient frontier extends from the minimum-variance
#'   # portfolio toward the asset with the higher expected return
#'   efficient <- (linked - min_variance_weight) * (mu[2] - mu[1]) >= 0
#'   data.frame(
#'     nominal = 1 - linked,
#'     linked = linked,
#'     expected_return = expected_return,
#'     volatility = sqrt(variance),
#'     efficient = efficient,
#'     optimal = seq_along(linked) == which.max(utility)
#'   )
#' }
#'
#' # Construct the opportunity set under each probability distribution
#' portfolios <- dplyr::bind_rows(
#'   "Prior" = portfolio_set(prior),
#'   "Confidence-weighted posterior" = portfolio_set(confidence_weighted),
#'   "Full-confidence posterior" = portfolio_set(full_confidence),
#'   .id = "distribution"
#' )
#'
#' portfolios$distribution <- factor(
#'   portfolios$distribution,
#'   levels = c("Prior", "Confidence-weighted posterior", "Full-confidence posterior")
#' )
#'
#' # 5. Compare optimal allocations ------------------------------------
#'
#' optimal <- portfolios[portfolios$optimal, ]
#' optimal[c("distribution", "nominal", "linked", "expected_return", "volatility")]
#'
#' # 6. Visualize the efficient frontiers ------------------------------
#'
#' library(ggplot2)
#'
#' ggplot(
#'   portfolios,
#'   aes(x = volatility, y = expected_return, colour = distribution)
#' ) +
#'   geom_path(alpha = 0.20) +
#'   geom_path(data = portfolios[portfolios$efficient, ], linewidth = 1.1) +
#'   geom_point(data = optimal, size = 3.5) +
#'   scale_colour_manual(
#'     values = c(
#'       "Prior" = "#3366A6",
#'       "Confidence-weighted posterior" = "#D98C10",
#'       "Full-confidence posterior" = "#16856B"
#'     )
#'   ) +
#'   scale_x_continuous(labels = scales::label_percent(accuracy = 0.1)) +
#'   scale_y_continuous(labels = scales::label_percent(accuracy = 0.1)) +
#'   labs(
#'     title    = "Inflation expectations and the efficient frontier",
#'     subtitle = "Nominal and inflation-linked bonds",
#'     x = "Annual volatility",
#'     y = "Expected annual return",
#'     colour = NULL,
#'     caption = paste(
#'       "Solid curves represent efficient portfolios.",
#'       "Points indicate maximum-utility allocations."
#'     )
#'   ) +
#'   theme_minimal() +
#'   theme(
#'     legend.position = "bottom",
#'     panel.grid.minor = element_blank(),
#'     plot.title = element_text(face = "bold")
#'   )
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

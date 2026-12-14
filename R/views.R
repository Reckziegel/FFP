
# PARTIAL INFORMATION -----------------------------------------------------

# Views on Means ----------------------------------------------------------

#' Mean View (Superseded)
#'
#' Constructs legacy equality constraints on posterior means.
#'
#' `view_on_mean()` operates directly on a scenario matrix. Each column is
#' treated as one feature and `mean` supplies exactly one target posterior mean
#' for each feature.
#'
#' The resulting constraints are:
#'
#' \deqn{
#' \sum_t p_t X_{t,k} = m_k
#' }
#'
#' for each feature `k`.
#'
#' @section Lifecycle:
#'
#' `r lifecycle::badge("superseded")` This function is retained for backward compatibility.
#' New code should use [view_mean()] and attach the resulting view
#' specification to an [ffp_model] with [ffp_view()].
#'
#' The modern API separates the economic specification of the view from its
#' mathematical compilation. [view_mean()] describes the desired posterior
#' mean, while [ffp_view()] resolves the scenario features and [ffp_fit()]
#' constructs and solves the Entropy Pooling problem.
#'
#' @section Modern replacement:
#'
#' Legacy code constructs the constraint matrices directly:
#'
#' `view_on_mean(x = x, mean = target)`
#'
#' The corresponding modern specification is:
#'
#' `view_mean(x = x, target = target)`
#'
#' and is normally used inside the model workflow with [ffp_view()].
#'
#' The modern function additionally supports scenario-variable expressions and
#' performs stricter validation of feature and target dimensions.
#'
#' @param x Numeric scenario data with scenarios in rows and features in
#'   columns.
#' @param mean A double vector containing exactly one target posterior mean for
#'   each feature in `x`.
#'
#' @return An object of class `ffp_views` containing legacy equality
#'   constraints `Aeq` and `beq`.
#'
#' @references
#' Meucci, A. (2008). Fully Flexible Views: Theory and Practice.
#'
#' @seealso [view_mean()], [ffp_view()], [ffp_fit()]
#'
#' @export
#'
#' @examples
#' returns <- diff(log(EuStockMarkets))
#' target <- rep(0.02, NCOL(returns))
#'
#' # Legacy API
#' legacy_view <- view_on_mean(x = returns, mean = target)
#' legacy_view
#'
#' # Modern API
#' model <- ffp_model(returns) |>
#'   ffp_prior(
#'     prior_uniform()
#'   ) |>
#'   ffp_view(
#'     view_mean(x = returns, target = target)
#'   )
#' model
view_on_mean <- function(x, mean) {
  UseMethod("view_on_mean", x)
}

#' @rdname view_on_mean
#' @export
view_on_mean.default <- function(x, mean) {
  cli::cli_abort(
    c("x" = "Method not implemented for class {.cls {class(x)}}.",
      "i" = "Supported classes: {.cls matrix}, {.cls xts}, {.cls ts}, {.cls mts}, {.cls tbl_df}")
  )
}

#' @rdname view_on_mean
#' @export
view_on_mean.matrix <- function(x, mean) {
  construct_view_on_mean(x, mean)
}

#' @rdname view_on_mean
#' @export
view_on_mean.xts <- function(x, mean) {
  construct_view_on_mean(as.matrix(x), mean)
}

#' @rdname view_on_mean
#' @export
view_on_mean.ts <- function(x, mean) {
  construct_view_on_mean(as.matrix(x), mean)
}

#' @rdname view_on_mean
#' @export
view_on_mean.mts <- function(x, mean) {
  construct_view_on_mean(as.matrix(x), mean)
}

#' @rdname view_on_mean
#' @export
view_on_mean.tbl_df <- function(x, mean) {
  construct_view_on_mean(tbl_to_mtx(x), mean)
}

#' @keywords internal
construct_view_on_mean <- function(x, mean) {

  assertthat::assert_that(assertthat::are_equal(NCOL(x), vctrs::vec_size(mean)))
  vctrs::vec_assert(mean, double())

  # ...constrain the first moments...
  Aeq <- t(x)
  beq <- matrix(mean, ncol = 1)

  vctrs::new_list_of(
    x      = list(Aeq = Aeq, beq = beq),
    .ptype = double(),
    class  = "ffp_views",
    type   = "view_on_mean")

}


# Views on Covariance Matrix ---------------------------------------------------

#' Covariance View
#'
#' Constructs equality constraints for a covariance view using a linear
#' second-moment representation.
#'
#' For features `k` and `l`, `view_on_covariance()` imposes:
#'
#' \deqn{
#' \sum_t \tilde p_t X_{t,k} X_{t,l}
#' =
#' m_k m_l + \Sigma_{k,l}
#' }
#'
#' where \eqn{\tilde p} denotes the posterior scenario probabilities,
#' \eqn{m} is the vector supplied in `mean`, and \eqn{\Sigma} is the matrix
#' supplied in `sigma`.
#'
#' The `mean` argument is a reference moment used to translate the covariance
#' target into a raw second-moment constraint. It does not itself impose a
#' posterior mean view.
#'
#' Consequently, `sigma` should not be interpreted as an unconditional promise
#' that the covariance matrix recomputed from the fitted posterior will equal
#' `sigma`. Since:
#'
#' \deqn{
#' Cov_{\tilde p}(X_k, X_l)
#' =
#' E_{\tilde p}[X_k X_l]
#' -
#' E_{\tilde p}[X_k] E_{\tilde p}[X_l],
#' }
#'
#' the conventional posterior covariance coincides with `sigma` when the
#' posterior means coincide with the reference means supplied in `mean`.
#'
#' @section Lifecycle:
#'
#' `r lifecycle::badge("superseded")`. This function is retained for backward compatibility.
#' New code should use [view_covariance()] together with [ffp_view()].
#'
#' Legacy code supplies both a reference mean and a covariance target:
#'
#' `view_on_covariance(x = x, mean = reference_mean, sigma = target)`
#'
#' The modern covariance view is:
#'
#' `view_covariance(x = x, target = target)`
#'
#' [view_covariance()] does not require a separate `mean` argument. Its
#' reference means are obtained directly from the prior distribution stored in
#' the [ffp_model].
#'
#' If the modern model uses [prior_uniform()] and the legacy `mean` is
#' `colMeans(x)`, both interfaces compile to the same second-moment
#' constraints.
#'
#' If the legacy `mean` differs from the mean implied by the modern model
#' prior, there is no one-to-one replacement with [view_covariance()]: the two
#' functions intentionally use different reference moments. Code that must
#' preserve such a legacy raw-second-moment constraint exactly can instead
#' express the corresponding products explicitly through [view_mean()].
#'
#' For a single feature, modern code should normally use [view_variance()]
#' rather than [view_covariance()].
#'
#' @param x Numeric scenario data with scenarios in rows and features in
#'   columns.
#' @param mean A double vector containing one reference mean for each feature
#'   in `x`. These values are used only to construct the raw second-moment
#'   targets and are not themselves posterior mean constraints.
#' @param sigma A numeric square matrix containing the target covariance
#'   structure.
#'
#' @return An object of class `ffp_views` containing the legacy equality
#'   constraints `Aeq` and `beq`.
#'
#' @references
#' Meucci, A. (2008). Fully Flexible Views: Theory and Practice.
#'
#' @seealso [view_covariance()], [view_variance()], [view_mean()],
#'   [ffp_view()], [ffp_fit()]
#'
#' @export
#'
#' @examples
#' returns <- diff(log(EuStockMarkets))
#'
#' reference_mean <- colMeans(returns)
#'
#' target_covariance <- matrix(
#'   c(
#'     0.0004, 0.0001, 0.0000, 0.0001,
#'     0.0001, 0.0003, 0.0001, 0.0000,
#'     0.0000, 0.0001, 0.0005, 0.0002,
#'     0.0001, 0.0000, 0.0002, 0.0004
#'   ),
#'   nrow = 4,
#'   byrow = TRUE
#' )
#'
#' # Legacy API
#' legacy_view <- view_on_covariance(
#'   x = returns,
#'   mean = reference_mean,
#'   sigma = target_covariance
#' )
#'
#' # Modern API
#' model <- ffp_model(returns) |>
#'   ffp_prior(
#'     prior_uniform()
#'   ) |>
#'   ffp_view(
#'     view_covariance(x = returns, target = target_covariance)
#'   )
view_on_covariance <- function(x, mean, sigma) {
  UseMethod("view_on_covariance", x)
}

#' @keywords internal
#' @rdname view_on_covariance
#' @exportS3Method
view_on_covariance.default <- function(x, mean, sigma) {
  cli::cli_abort(
    c("x" = "Method not implemented for class {.cls {class(x)}}.",
      "i" = "Supported classes: {.cls matrix}, {.cls xts}, {.cls ts}, {.cls mts}, {.cls tbl_df}")
  )
}

#' @rdname view_on_covariance
#' @export
view_on_covariance.matrix <- function(x, mean, sigma) {
  construct_view_on_covariance(x, mean, sigma)
}

#' @rdname view_on_covariance
#' @export
view_on_covariance.xts <- function(x, mean, sigma) {
  construct_view_on_covariance(as.matrix(x), mean, sigma)
}

#' @rdname view_on_covariance
#' @export
view_on_covariance.ts <- function(x, mean, sigma) {
  construct_view_on_covariance(as.matrix(x), mean, sigma)
}

#' @rdname view_on_covariance
#' @export
view_on_covariance.mts <- function(x, mean, sigma) {
  construct_view_on_covariance(as.matrix(x), mean, sigma)
}

#' @rdname view_on_covariance
#' @export
view_on_covariance.tbl_df <- function(x, mean, sigma) {
  construct_view_on_covariance(tbl_to_mtx(x), mean, sigma)
}

#' @keywords internal
construct_view_on_covariance <- function(x, mean, sigma) {

  assertthat::assert_that(assertthat::are_equal(NCOL(x), vctrs::vec_size(mean)))
  assertthat::assert_that(assertthat::are_equal(NCOL(sigma), NROW(sigma)))
  vctrs::vec_assert(mean, double())

  pairs <- matrix_constraint_pairs(NCOL(x))
  second_moment <- (sigma + tcrossprod(mean))

  Aeq <- second_moment_constraint_matrix(feature_values = x, pairs = pairs)
  beq <- matrix(matrix_target_entries(target = second_moment, pairs = pairs), ncol = 1)

  vctrs::new_list_of(
    x      = list(Aeq = Aeq, beq = beq),
    .ptype = double(),
    class  = "ffp_views",
    type   = "view_on_covariance"
  )
}


# Views on Correlation ----------------------------------------------------

#' Correlation View (Superseded)
#'
#' Constructs legacy equality constraints for a correlation view using a
#' linear second-moment representation.
#'
#' For features `k` and `l`, `view_on_correlation()` imposes
#'
#' \deqn{
#' \sum_t \tilde p_t X_{t,k} X_{t,l}
#' =
#' \bar m_k \bar m_l
#' +
#' \bar s_k \bar s_l C_{k,l},
#' }
#'
#' where \eqn{\tilde p} denotes the posterior scenario probabilities,
#' \eqn{\bar m_k} and \eqn{\bar s_k} are reference means and standard
#' deviations computed from `x` under equal scenario probabilities, and
#' \eqn{C} is the target matrix supplied in `cor`.
#'
#' The diagonal constraints preserve the corresponding reference second
#' moments, while the off-diagonal constraints determine target raw
#' cross-moments.
#'
#' This linear formulation should not be interpreted as directly constraining
#' the conventional correlation matrix recomputed from the posterior. Posterior
#' correlations depend on posterior means and posterior standard deviations,
#' which may differ from the fixed reference moments used when the constraints
#' are constructed.
#'
#' The conventional posterior correlation matrix coincides with the supplied
#' target when the corresponding posterior first and second marginal moments
#' remain consistent with those reference moments.
#'
#' @section Lifecycle:
#'
#' `r lifecycle::badge("superseded")`. This function is retained for backward compatibility.
#' New code should use [view_correlation()] together with [ffp_view()].
#'
#' Legacy code constructs the second-moment constraints directly:
#'
#' `view_on_correlation(x = x, cor = target)`
#'
#' The modern specification is:
#'
#' `view_correlation(x = x, target = target)`
#'
#' The legacy function always computes its reference means and standard
#' deviations under equal scenario probabilities. [view_correlation()] instead
#' derives those reference moments from the prior stored in the [ffp_model].
#'
#' Therefore, with [prior_uniform()], the modern function compiles to the same
#' correlation constraints as `view_on_correlation()`. With a non-uniform
#' prior, the modern formulation intentionally reflects the probability
#' distribution actually chosen as the model prior.
#'
#' The modern implementation also validates the target correlation matrix and
#' requires positive reference dispersion for every feature.
#'
#' @param x Numeric scenario data with scenarios in rows and features in
#'   columns.
#' @param cor A numeric square matrix containing the target correlation
#'   structure.
#'
#' @return An object of class `ffp_views` containing the legacy equality
#'   constraints `Aeq` and `beq`.
#'
#' @references
#' Meucci, A. (2008). Fully Flexible Views: Theory and Practice.
#'
#' @seealso [view_correlation()], [view_covariance()], [view_volatility()],
#'   [ffp_view()], [ffp_fit()]
#'
#' @export
#'
#' @examples
#' returns <- diff(log(EuStockMarkets))
#'
#' target_correlation <- matrix(
#'   0.70,
#'   nrow = 4,
#'   ncol = 4
#' )
#' diag(target_correlation) <- 1
#'
#' # Legacy API
#' legacy_view <- view_on_correlation(x = returns, cor = target_correlation)
#'
#' # Modern API
#' model <- ffp_model(returns) |>
#'   ffp_prior(
#'     prior_uniform()
#'   ) |>
#'   ffp_view(
#'     view_correlation(x = returns, target = target_correlation)
#'   )
view_on_correlation <- function(x, cor) {
  UseMethod("view_on_correlation", x)
}

#' @rdname view_on_correlation
#' @export
view_on_correlation.default <- function(x, cor) {
  cli::cli_abort(
    c("x" = "Method not implemented for class {.cls {class(x)}}.",
      "i" = "Supported classes: {.cls matrix}, {.cls xts}, {.cls ts}, {.cls mts}, {.cls tbl_df}")
  )
}

#' @rdname view_on_correlation
#' @export
view_on_correlation.matrix <- function(x, cor) {
  construct_view_on_correlation(x, cor)
}

#' @rdname view_on_correlation
#' @export
view_on_correlation.xts <- function(x, cor) {
  construct_view_on_correlation(as.matrix(x), cor)
}

#' @rdname view_on_correlation
#' @export
view_on_correlation.ts <- function(x, cor) {
  construct_view_on_correlation(as.matrix(x), cor)
}

#' @rdname view_on_correlation
#' @export
view_on_correlation.mts <- function(x, cor) {
  construct_view_on_correlation(as.matrix(x), cor)
}

#' @rdname view_on_correlation
#' @export
view_on_correlation.tbl_df <- function(x, cor) {
  construct_view_on_correlation(tbl_to_mtx(x), cor)
}

#' @keywords internal
construct_view_on_correlation <- function(x, cor) {
  assertthat::assert_that(assertthat::are_equal(NCOL(x), NROW(cor)))
  assertthat::assert_that(assertthat::are_equal(NCOL(cor), NROW(cor)))

  n_scenarios <- NROW(x)
  n_features  <- NCOL(x)

  prior <- rep(1 / n_scenarios, n_scenarios)
  reference_means <- reference_feature_means(feature_values = x, prior = prior)
  reference_sds   <- reference_feature_sds(feature_values = x, prior = prior)

  pairs   <- matrix_constraint_pairs(n_features)
  Aeq     <- second_moment_constraint_matrix(feature_values = x, pairs = pairs)
  targets <- matrix_target_entries(target = cor, pairs = pairs)

  row_indices <- pairs[, "row"]
  col_indices <- pairs[, "col"]

  beq <- (reference_means[row_indices] * reference_means[col_indices] + reference_sds[row_indices] * reference_sds[col_indices] * targets)
  beq <- matrix(beq, ncol = 1)

  vctrs::new_list_of(
    x = list(Aeq = Aeq, beq = beq),
    .ptype = double(),
    class = "ffp_views",
    type = "view_on_correlation"
  )
}


# Views on the Volatility -------------------------------------------------

#' Volatility View
#'
#' Constructs equality constraints for a volatility view using a linear
#' second-moment representation.
#'
#' For each feature `k`, `view_on_volatility()` imposes
#'
#' \deqn{
#' \sum_t \tilde p_t X_{t,k}^2
#' =
#' \bar X_k^2 + v_k^2,
#' }
#'
#' where \eqn{\tilde p} denotes the posterior scenario probabilities,
#' \eqn{\bar X_k} is the equal-weight mean of feature `k` in `x`, and
#' \eqn{v_k} is the volatility supplied in `vol`.
#'
#' This formulation keeps the constraint linear in the posterior
#' probabilities. It should not, however, be interpreted as directly imposing
#' a conventional posterior standard deviation equal to `vol`. Since
#'
#' \deqn{
#' Var_{\tilde p}(X_k)
#' =
#' E_{\tilde p}[X_k^2]
#' -
#' E_{\tilde p}[X_k]^2,
#' }
#'
#' the conventional posterior volatility equals the supplied target exactly
#' only when the posterior mean coincides with the reference mean used in the
#' second-moment constraint.
#'
#' @section Lifecycle:
#'
#' `r lifecycle::badge("superseded")`. This function is retained for backward compatibility.
#' New code should use [view_volatility()] together with [ffp_view()].
#'
#' Legacy code constructs the equality constraints directly:
#'
#' `view_on_volatility(x = x, vol = target)`
#'
#' The modern view specification is:
#'
#' `view_volatility(x = x, target = target)`
#'
#' The legacy function always uses equal-weight feature means as its reference
#' moments. [view_volatility()] instead uses the means implied by the prior
#' stored in the [ffp_model].
#'
#' Therefore, when the modern model uses [prior_uniform()], the compiled
#' volatility constraints are equivalent to those produced by
#' `view_on_volatility()`. With a non-uniform prior, the modern formulation
#' intentionally uses prior-weighted reference means.
#'
#' @param x Numeric scenario data with scenarios in rows and features in
#'   columns.
#' @param vol A double vector containing exactly one non-negative volatility
#'   target for each feature in `x`.
#'
#' @return An object of class `ffp_views` containing the legacy equality
#'   constraints `Aeq` and `beq`.
#'
#' @references
#' Meucci, A. (2008). Fully Flexible Views: Theory and Practice.
#'
#' @seealso [view_volatility()], [view_variance()], [ffp_view()], [ffp_fit()]
#'
#' @export
#'
#' @examples
#' returns <- diff(log(EuStockMarkets))
#' target <- apply(returns, 2, stats::sd) * 1.30
#'
#' # Legacy API
#' legacy_view <- view_on_volatility(x = returns, vol = target)
#'
#' # Modern API
#' model <- ffp_model(returns) |>
#'   ffp_prior(
#'     prior_uniform()
#'   ) |>
#'   ffp_view(
#'     view_volatility(x = returns, target = target)
#'   )
view_on_volatility <- function(x, vol) {
  UseMethod("view_on_volatility", x)
}

#' @rdname view_on_volatility
#' @export
view_on_volatility.default <- function(x, vol) {
  cli::cli_abort(
    c("x" = "Method not implemented for class {.cls {class(x)}}.",
      "i" = "Supported classes: {.cls matrix}, {.cls xts}, {.cls ts}, {.cls mts}, {.cls tbl_df}")
  )
}

#' @rdname view_on_volatility
#' @export
view_on_volatility.matrix <- function(x, vol) {
  construct_view_on_volatility(x, vol)
}

#' @rdname view_on_volatility
#' @export
view_on_volatility.xts <- function(x, vol) {
  construct_view_on_volatility(as.matrix(x), vol)
}

#' @rdname view_on_volatility
#' @export
view_on_volatility.ts <- function(x, vol) {
  construct_view_on_volatility(as.matrix(x), vol)
}

#' @rdname view_on_volatility
#' @export
view_on_volatility.mts <- function(x, vol) {
  construct_view_on_volatility(as.matrix(x), vol)
}

#' @rdname view_on_volatility
#' @export
view_on_volatility.tbl_df <- function(x, vol) {
  construct_view_on_volatility(tbl_to_mtx(x), vol)
}

#' @keywords internal
construct_view_on_volatility <- function(x, vol) {

  assertthat::assert_that(assertthat::are_equal(NCOL(x), vctrs::vec_size(vol)))
  vctrs::vec_assert(vol, double())

  Aeq <- t(x) ^ 2
  beq <- matrix(colMeans(x) ^ 2 + vol ^ 2, ncol = 1)

  vctrs::new_list_of(
    x      = list(Aeq = Aeq, beq = beq),
    .ptype = double(),
    class  = "ffp_views",
    type   = "view_on_volatility")

}


# Views on Ranking --------------------------------------------------------

#' Ranking View
#'
#' Constructs inequality constraints that order posterior means.
#'
#' If `rank = c(i, j, k)`, the function imposes
#'
#' \deqn{
#' E_p[X_i] \ge E_p[X_j] \ge E_p[X_k].
#' }
#'
#' The ordering is represented through adjacent weak inequalities, so `K`
#' ranked features generate `K - 1` constraints. Ties are allowed.
#'
#' @section Lifecycle:
#'
#' `r lifecycle::badge("superseded")` This function is retained for backward compatibility.
#' New code should use [view_rank()] together with [ffp_view()].
#'
#' Legacy code specifies the ranking through numeric column positions:
#'
#' `view_on_rank(x = x, rank = c(1, 3, 2))`
#'
#' The modern equivalent is:
#'
#' `view_rank(x = x, order = c(1, 3, 2))`
#'
#' [view_rank()] also supports feature names, validates that at least two
#' distinct features participate, and integrates directly with the modern
#' model workflow.
#'
#' @param x Numeric scenario data with scenarios in rows and features in
#'   columns.
#' @param rank A numeric vector of one-based column positions, ordered from
#'   highest to lowest desired posterior mean.
#'
#' @return An object of class `ffp_views` containing legacy inequality
#'   constraints `A` and `b`.
#'
#' @references
#' Meucci, A. (2008). Fully Flexible Views: Theory and Practice.
#'
#' @seealso [view_rank()], [ffp_view()], [ffp_fit()]
#'
#' @export
#'
#' @examples
#' returns <- diff(log(EuStockMarkets))
#'
#' # Legacy API
#' legacy_view <- view_on_rank(x = returns, rank = c(1, 3, 2))
#' legacy_view
#'
#' # Modern API
#' model <- ffp_model(returns) |>
#'   ffp_prior(
#'     prior_uniform()
#'   ) |>
#'   ffp_view(
#'     view_rank(x = returns, order = c(1, 3, 2))
#'   )
#' model
view_on_rank <- function(x, rank) {
  UseMethod("view_on_rank", x)
}

#' @rdname view_on_rank
#' @export
view_on_rank.default <- function(x, rank) {
  cli::cli_abort(
    c("x" = "Method not implemented for class {.cls {class(x)}}.",
      "i" = "Supported classes: {.cls matrix}, {.cls xts}, {.cls ts}, {.cls mts}, {.cls tbl_df}")
  )
}

#' @rdname view_on_rank
#' @export
view_on_rank.matrix <- function(x, rank) {
  construct_view_on_rank(x = x, rank = rank)
}

#' @rdname view_on_rank
#' @export
view_on_rank.xts <- function(x, rank) {
  construct_view_on_rank(x = as.matrix(x), rank = rank)
}

#' @rdname view_on_rank
#' @export
view_on_rank.ts <- function(x, rank) {
  construct_view_on_rank(x = as.matrix(x), rank = rank)
}

#' @rdname view_on_rank
#' @export
view_on_rank.mts <- function(x, rank) {
  construct_view_on_rank(x = as.matrix(x), rank = rank)
}

#' @rdname view_on_rank
#' @export
view_on_rank.tbl_df <- function(x, rank) {
  construct_view_on_rank(x = tbl_to_mtx(x), rank = rank)
}

#' @keywords internal
construct_view_on_rank <- function(x, rank) {
  assertthat::assert_that(is.numeric(rank), msg = "`.rank` must be a numeric vector.")

  rank_size <- vctrs::vec_size(rank)
  ordered_values <- x[, rank, drop = FALSE]

  A <- vapply(
    seq_len(rank_size - 1L),
    function(i) ordered_values[, i + 1L] - ordered_values[, i],
    numeric(nrow(x))
  )
  A <- t(A)
  storage.mode(A) <- "double"
  dimnames(A) <- NULL

  b <- matrix(rep(0, nrow(A)), ncol = 1)

  vctrs::new_list_of(
    x = list(A = A, b = b),
    .ptype = double(),
    class = "ffp_views",
    type = "view_on_rank"
  )
}

# Views on tail codependence ----------------------------------------------

# Views on Tail Dependence
#
# Helper to construct views on tail dependence.
#
# @param x A multivariate copula.
# @param tail A \code{double} with tail index of each asset.
#
# @return A \code{list} of the `view` class.
# @export
#
# @examples
# library(ggplot2)
# set.seed(1)
#
# # Invariants
# x <- diff(log(EuStockMarkets))
# u <- apply(x, 2, stats::pnorm) # normal copula (assumption, it could be anything)
# n <- nrow(x)
# tail <- c(0.49, 0.5, 0.5002, 0.5) # tail index
#
# # Prior Probabilities
# prior <- rep(1 / n, n)
#
# # Views
# views <- view_on_tail_dependence(x = u, tail = tail)
# views
#
# # Optimization
# ep <- entropy_pooling(p = prior, Aeq = views$Aeq, beq = views$beq, solver = "nlminb")
# autoplot(ep)
# view_on_tail_dependence <- function(x, tail) {
#   UseMethod("view_on_tail_dependence", x)
# }

# @rdname view_on_tail_dependence
# @export
# view_on_tail_dependence.default <- function(x, tail) {
#   stop("Method not implemented for class `", class(x), "` yet.", call. = FALSE)
# }

# @rdname view_on_tail_dependence
# @export
# view_on_tail_dependence.matrix <- function(x, tail) {
#   construct_view_on_tail_dependence(x = x, tail = tail)
# }

# @rdname view_on_tail_dependence
# @export
#view_on_tail_dependence.xts <- function(x, tail) {
#  construct_view_on_tail_dependence(x = as.matrix(x), tail = tail)
#}

# @rdname view_on_tail_dependence
# @export
#view_on_tail_dependence.tbl_df <- function(x, tail) {
#  construct_view_on_tail_dependence(x = tbl_to_mtx(x), tail = tail)
#}

# @keywords internal
# construct_view_on_tail_dependence <- function(x, tail) {
#
#   assertthat::assert_that(assertthat::are_equal(NCOL(x), vctrs::vec_size(tail)))
#   vctrs::vec_assert(tail, double())
#
#   cop <- matrix(NA_real_, nrow = nrow(x), ncol = ncol(x))
#   for (i in 1:NCOL(x)) {
#     cop[ , i] <- as.double(x[ , i] <= tail[[i]])
#   }
#   Aeq <- t(cop)
#   beq <- tail
#
#   vctrs::new_list_of(
#     x      = list(Aeq = Aeq, beq = beq),
#     .ptype = double(),
#     class  = "ffp_views",
#     type   = "view_on_tail_depedence"
#   )
#
# }

# FULL INFORMATION --------------------------------------------------------

# Views on copula

#' Copula View
#'
#' Constructs moment constraints intended to approximate a target copula.
#'
#' The function operates on copula-scale features. For every marginal feature
#' `k`, it first imposes
#'
#' \deqn{
#' E_{\tilde p}[U_k] = \frac{1}{2}.
#' }
#'
#' It then matches all unique raw second moments to probability-weighted
#' moments of the target sample `simul`:
#'
#' \deqn{
#' E_{\tilde p}[U_k U_l]
#' =
#' \sum_j w_j S_{j,k} S_{j,l}.
#' }
#'
#' When more than two copula features are supplied, the legacy implementation
#' additionally matches all unique raw moments of total degree three using the
#' same weighted target sample.
#'
#' When exactly two features are supplied, third-order moments are not added.
#'
#' The argument `p` weights the rows of `simul`. It is not the Entropy Pooling
#' prior associated with the scenarios in `x`.
#'
#' Despite its name, `view_on_copula()` does not impose an entire copula
#' distribution. It approximates dependence through a finite collection of raw
#' moments.
#'
#' The function was designed for copula observations, but the legacy
#' implementation does not validate that `x` and `simul` lie in `[0, 1]`.
#'
#' @section Lifecycle:
#'
#' `r lifecycle::badge("superseded")`. This function is retained for backward compatibility.
#' New code should use [view_copula()] together with [ffp_view()].
#'
#' The closest modern specification is [view_copula()], with the desired
#' moment order stated explicitly:
#'
#' `view_copula(x = x, target = target, order = 2L)`
#'
#' or, when third-order dependence information is desired,
#'
#' `view_copula(x = x, target = target, order = 3L)`.
#'
#' The modern implementation is not a drop-in mathematical replacement for the
#' legacy function.
#'
#' First, [view_copula()] treats target observations as equally likely, whereas
#' the legacy function allows `p` to assign arbitrary probabilities to the
#' target observations.
#'
#' Second, the modern implementation uses the theoretical marginal moments of a
#' Uniform(0, 1) variable,
#'
#' \deqn{
#' E[U^d] = \frac{1}{d + 1},
#' }
#'
#' for pure marginal moments. Mixed moments are estimated from the empirical
#' target copula. By contrast, the legacy implementation fixes only the first
#' marginal moment at `1 / 2`; its second- and, when present, third-order pure
#' marginal moments are taken from the weighted target sample.
#'
#' Third, the modern `order` argument behaves consistently for any supported
#' number of features and supports orders `2L`, `3L`, and `4L`. The legacy
#' implementation adds third-order moments only when more than two features
#' are present.
#'
#' The modern function also validates that both the model features and the
#' target observations lie in `[0, 1]`.
#'
#' @param x Numeric scenario data representing copula-scale features in
#'   columns. The legacy implementation does not enforce the `[0, 1]` range.
#' @param simul Numeric target sample representing the desired dependence
#'   structure, with one column for each feature in `x`.
#' @param p A numeric probability vector, or an `ffp` object, assigning
#'   probabilities to the rows of `simul`.
#'
#' @return An object of class `ffp_views` containing the legacy equality
#'   constraints `Aeq` and `beq`.
#'
#' @references
#' Meucci, A. (2008). Fully Flexible Views: Theory and Practice.
#'
#' @seealso [view_copula()], [view_joint_distribution()],
#'   [ffp_view()], [ffp_fit()]
#'
#' @export
#'
#' @examples
#' returns <- diff(log(EuStockMarkets))
#'
#' # Construct pseudo-observations on the copula scale
#' u <- apply(returns, 2, \(x) rank(x) / (length(x) + 1))
#'
#' target <- u[seq(1, NROW(u), by = 2), , drop = FALSE]
#' target_probabilities <- rep(1 / NROW(target), NROW(target))
#'
#' # Legacy API
#' legacy_view <- view_on_copula(
#'   x = u,
#'   simul = target,
#'   p = target_probabilities
#' )
#'
#' # Modern API
#' model <- ffp_model(u) |>
#'   ffp_prior(
#'     prior_uniform()
#'   ) |>
#'   ffp_view(
#'     view_copula(
#'       x = u,
#'       target = target,
#'       order = 2L
#'     )
#'   )
view_on_copula <- function(x, simul, p) {
  UseMethod("view_on_copula", x)
}

#' @rdname view_on_copula
#' @export
view_on_copula.default <- function(x, simul, p) {
  cli::cli_abort(
    c("x" = "Method not implemented for class {.cls {class(x)}}.",
      "i" = "Supported classes: {.cls matrix}, {.cls xts}, {.cls ts}, {.cls mts}, {.cls tbl_df}")
  )
}

#' @rdname view_on_copula
#' @export
view_on_copula.matrix <- function(x, simul, p) {
  construct_view_on_copula(x = x, simul = check_input(simul), p = as_ffp(p))
}

#' @rdname view_on_copula
#' @export
view_on_copula.xts <- function(x, simul, p) {
  construct_view_on_copula(x = as.matrix(x), simul = check_input(simul), p = as_ffp(p))
}

#' @rdname view_on_copula
#' @export
view_on_copula.ts <- function(x, simul, p) {
  construct_view_on_copula(x = as.matrix(x), simul = check_input(simul), p = as_ffp(p))
}

#' @rdname view_on_copula
#' @export
view_on_copula.mts <- function(x, simul, p) {
  construct_view_on_copula(x = as.matrix(x), simul = check_input(simul), p = as_ffp(p))
}

#' @rdname view_on_copula
#' @export
view_on_copula.tbl_df <- function(x, simul, p) {
  construct_view_on_copula(x = tbl_to_mtx(x), simul = check_input(simul), p = as_ffp(p))
}

#' @keywords internal
construct_view_on_copula <- function(x, simul, p) {

  assertthat::assert_that(assertthat::are_equal(NCOL(x), NCOL(simul)))
  assertthat::assert_that(assertthat::are_equal(NROW(simul), NROW(p)))

  probabilities <- as.double(p)
  n_features <- NCOL(x)

  # Copula marginals are uniform on [0, 1].
  first_moment_constraints <- t(x)
  first_moment_targets <- rep(1 / 2, n_features)

  pairs <- matrix_constraint_pairs(n_features)
  second_moment_constraints <- second_moment_constraint_matrix(feature_values = x, pairs = pairs)
  simulated_second_moments  <- second_moment_constraint_matrix(feature_values = simul, pairs = pairs)
  second_moment_targets <- drop(simulated_second_moments %*% probabilities)

  Aeq <- rbind(first_moment_constraints, second_moment_constraints)
  beq <- c(first_moment_targets, second_moment_targets)

  if (n_features > 2L) {
    triples <- third_moment_constraint_indices(n_features)
    third_moment_constraints <- third_moment_constraint_matrix(feature_values = x, indices = triples)
    simulated_third_moments  <- third_moment_constraint_matrix(feature_values = simul,indices = triples)
    third_moment_targets <- drop(simulated_third_moments %*% probabilities)

    Aeq <- rbind(Aeq, third_moment_constraints)
    beq <- c(beq, third_moment_targets)
  }

  beq <- matrix(beq, ncol = 1)

  vctrs::new_list_of(
    x = list(Aeq = Aeq, beq = beq),
    .ptype = double(),
    class = "ffp_views",
    type = "view_on_copula"
  )
}

third_moment_constraint_indices <- function(n_features) {
  indices <- list()
  position <- 1L

  for (k in seq_len(n_features)) {
    for (l in seq.int(k, n_features)) {
      for (i in seq.int(l, k)) {
        indices[[position]] <- c(k, l, i)
        position <- position + 1L
      }
    }
  }

  indices <- matrix(unlist(indices), ncol = 3, byrow = TRUE)
  colnames(indices) <- c("first", "second", "third")
  indices
}


third_moment_constraint_matrix <- function(feature_values, indices) {
  n_scenarios <- nrow(feature_values)

  constraints <- vapply(
    seq_len(nrow(indices)),
    function(i) {
      feature_values[, indices[i, "first"]] * feature_values[, indices[i, "second"]] * feature_values[, indices[i, "third"]]
    },
    numeric(n_scenarios)
  )
  constraints <- t(constraints)

  storage.mode(constraints) <- "double"
  dimnames(constraints) <- NULL

  constraints
}

# Views on Marginal Distributions -----------------------------------------

#' Marginal Distribution View
#'
#' Constructs equality constraints that approximate target marginal
#' distributions by matching their first two raw moments.
#'
#' For each feature `k`, `view_on_marginal_distribution()` imposes
#'
#' \deqn{
#' \sum_t \tilde p_t X_{t,k}
#' =
#' \sum_j w_j S_{j,k}
#' }
#'
#' and
#'
#' \deqn{
#' \sum_t \tilde p_t X_{t,k}^2
#' =
#' \sum_j w_j S_{j,k}^2,
#' }
#'
#' where \eqn{\tilde p} denotes the posterior probabilities assigned to the
#' scenarios in `x`, \eqn{S} is the target sample supplied in `simul`, and
#' \eqn{w} is the probability vector supplied in `p`.
#'
#' The function therefore matches marginal means and second raw moments. It
#' does **not** impose complete marginal distributions.
#'
#' The argument `p` weights the observations in the target sample `simul`.
#' It is not the Entropy Pooling prior associated with the scenarios in `x`.
#' The latter is supplied separately when the resulting constraints are passed
#' to `entropy_pooling()`.
#'
#' @section Lifecycle:
#'
#' `r lifecycle::badge("superseded")`. This function is retained for backward compatibility.
#' New code should use [view_marginal_distribution()] together with
#' [ffp_view()].
#'
#' Legacy code uses
#'
#' `view_on_marginal_distribution(x = x, simul = target, p = weights)`
#'
#' while the modern interface uses
#'
#' `view_marginal_distribution(x = x, target = target, order = 2L)`.
#'
#' With uniform `p`, `order = 2L` represents the same first- and second-order
#' marginal moment targets as the legacy function.
#'
#' The modern function treats target observations as equally likely rather than
#' accepting a separate target-probability vector. It also supports
#' `order = 3L` and `order = 4L`, allowing third and fourth raw marginal
#' moments to be included explicitly.
#'
#' Consequently, a legacy call with non-uniform `p` does not have a direct
#' one-to-one replacement through [view_marginal_distribution()]. When exact
#' preservation of such weighted target moments is required, the corresponding
#' weighted targets can be computed explicitly and represented with
#' [view_mean()] applied to the appropriate powers of the scenario features.
#'
#' @param x Numeric scenario data with scenarios in rows and features in
#'   columns.
#' @param simul Numeric target sample with one column for each feature in `x`.
#'   The number of target observations may differ from the number of scenarios
#'   in `x`.
#' @param p A numeric probability vector, or an `ffp` object, assigning
#'   probabilities to the rows of `simul`.
#'
#' @return An object of class `ffp_views` containing the legacy equality
#'   constraints `Aeq` and `beq`.
#'
#' @references
#' Meucci, A. (2008). Fully Flexible Views: Theory and Practice.
#'
#' @seealso [view_marginal_distribution()], [view_mean()],
#'   [view_joint_distribution()], [ffp_view()], [ffp_fit()]
#'
#' @export
#'
#' @examples
#' returns <- diff(log(EuStockMarkets))
#'
#' target <- returns[
#'   seq(1, NROW(returns), by = 2),
#'   ,
#'   drop = FALSE
#' ]
#'
#' target_probabilities <- rep(1 / NROW(target), NROW(target))
#'
#' # Legacy API
#' legacy_view <- view_on_marginal_distribution(
#'   x = returns,
#'   simul = target,
#'   p = target_probabilities
#' )
#'
#' # Modern API
#' model <- ffp_model(returns) |>
#'   ffp_prior(
#'     prior_uniform()
#'   ) |>
#'   ffp_view(
#'     view_marginal_distribution(
#'       x = returns,
#'       target = target,
#'       order = 2L
#'     )
#'   )
view_on_marginal_distribution <- function(x, simul, p) {
  UseMethod("view_on_marginal_distribution", x)
}

#' @rdname view_on_marginal_distribution
#' @export
view_on_marginal_distribution.default <- function(x, simul, p) {
  cli::cli_abort(
    c("x" = "Method not implemented for class {.cls {class(x)}}.",
      "i" = "Supported classes: {.cls matrix}, {.cls xts}, {.cls ts}, {.cls mts}, {.cls tbl_df}")
  )
}

#' @rdname view_on_marginal_distribution
#' @export
view_on_marginal_distribution.matrix <- function(x, simul, p) {
  construct_view_on_marginal_distribution(x = x, simul = check_input(simul), p = as_ffp(p))
}

#' @rdname view_on_marginal_distribution
#' @export
view_on_marginal_distribution.xts <- function(x, simul, p) {
  construct_view_on_marginal_distribution(x = as.matrix(x), simul = check_input(simul), p = as_ffp(p))
}

#' @rdname view_on_marginal_distribution
#' @export
view_on_marginal_distribution.ts <- function(x, simul, p) {
  construct_view_on_marginal_distribution(x = as.matrix(x), simul = check_input(simul), p = as_ffp(p))
}

#' @rdname view_on_marginal_distribution
#' @export
view_on_marginal_distribution.mts <- function(x, simul, p) {
  construct_view_on_marginal_distribution(x = as.matrix(x), simul = check_input(simul), p = as_ffp(p))
}

#' @rdname view_on_marginal_distribution
#' @export
view_on_marginal_distribution.tbl_df <- function(x, simul, p) {
  construct_view_on_marginal_distribution(x = tbl_to_mtx(x), simul = check_input(simul), p = as_ffp(p))
}

#' @keywords internal
construct_view_on_marginal_distribution <- function(x, simul, p) {
  assertthat::assert_that(assertthat::are_equal(NCOL(x), NCOL(simul)))

  probabilities <- as.double(p)
  n_features    <- NCOL(x)

  target_means <- reference_feature_means(feature_values = simul, prior = probabilities)
  target_second_moments <- vapply(
    seq_len(n_features),
    function(i) {
      reference_second_moment(x = simul[, i], prior = probabilities)
    },
    numeric(1)
  )

  Aeq <- rbind(t(x), t(x)^2)
  beq <- matrix(c(target_means, target_second_moments), ncol = 1)

  vctrs::new_list_of(
    x = list(Aeq = Aeq, beq = beq),
    .ptype = double(),
    class = "ffp_views",
    type = "view_on_marginal_distribution"
  )
}



# Views on Joint Distribution ---------------------------------------------

#' Joint Distribution View
#'
#' Constructs equality constraints that approximate a target joint
#' distribution by matching first moments and second raw cross-moments.
#'
#' For each feature `k`, the function matches
#'
#' \deqn{
#' \sum_t \tilde p_t X_{t,k}
#' =
#' \sum_j w_j S_{j,k}.
#' }
#'
#' For every unique pair of features `k` and `l`, including `k = l`, it also
#' matches
#'
#' \deqn{
#' \sum_t \tilde p_t X_{t,k} X_{t,l}
#' =
#' \sum_j w_j S_{j,k} S_{j,l}.
#' }
#'
#' Here \eqn{\tilde p} denotes the posterior probabilities assigned to the
#' scenarios in `x`, \eqn{S} is the target sample supplied in `simul`, and
#' \eqn{w} is the probability vector supplied in `p`.
#'
#' Despite its historical name, the function does **not** constrain the entire
#' joint distribution. It matches only all raw moments through total degree
#' two: marginal means, marginal second moments, and pairwise cross-moments.
#'
#' The argument `p` weights the observations in `simul`. It is not the Entropy
#' Pooling prior associated with `x`.
#'
#' @section Lifecycle:
#'
#' `r lifecycle::badge("superseded")`. This function is retained for backward compatibility.
#' New code should use [view_joint_distribution()] together with [ffp_view()].
#'
#' Legacy code uses
#'
#' `view_on_joint_distribution(x = x, simul = target, p = weights)`
#'
#' while the modern interface uses
#'
#' `view_joint_distribution(x = x, target = target, order = 2L)`.
#'
#' With uniform `p`, the modern view with `order = 2L` represents the same set
#' of first and second raw joint moments as the legacy function.
#'
#' [view_joint_distribution()] treats target observations as equally likely
#' and can additionally match all unique raw cross-moments through total degree
#' three or four with `order = 3L` or `order = 4L`.
#'
#' A legacy call using non-uniform `p` therefore has no direct one-to-one
#' replacement through [view_joint_distribution()]. Exact weighted targets can
#' instead be represented explicitly with [view_mean()] applied to the relevant
#' feature products.
#'
#' @param x Numeric multivariate scenario data with scenarios in rows and
#'   features in columns.
#' @param simul Numeric target sample with one column for each feature in `x`.
#'   Rows represent joint target observations.
#' @param p A numeric probability vector, or an `ffp` object, assigning
#'   probabilities to the rows of `simul`.
#'
#' @return An object of class `ffp_views` containing the legacy equality
#'   constraints `Aeq` and `beq`.
#'
#' @references
#' Meucci, A. (2008). Fully Flexible Views: Theory and Practice.
#'
#' @seealso [view_joint_distribution()], [view_marginal_distribution()],
#'   [view_mean()], [ffp_view()], [ffp_fit()]
#'
#' @export
#'
#' @examples
#' returns <- diff(log(EuStockMarkets))
#'
#' target <- returns[seq(1, NROW(returns), by = 2), , drop = FALSE]
#' target_probabilities <- rep(1 / NROW(target), NROW(target))
#'
#' # Legacy API
#' legacy_view <- view_on_joint_distribution(
#'   x = returns,
#'   simul = target,
#'   p = target_probabilities
#' )
#'
#' # Modern API
#' model <- ffp_model(returns) |>
#'   ffp_prior(
#'     prior_uniform()
#'   ) |>
#'   ffp_view(
#'     view_joint_distribution(
#'       x = returns,
#'       target = target,
#'       order = 2L
#'     )
#'   )
view_on_joint_distribution <- function(x, simul, p) {
  UseMethod("view_on_joint_distribution", x)
}

#' @rdname view_on_joint_distribution
#' @export
view_on_joint_distribution.default <- function(x, simul, p) {
  cli::cli_abort(
    c("x" = "Method not implemented for class {.cls {class(x)}}.",
      "i" = "Supported classes: {.cls matrix}, {.cls xts}, {.cls ts}, {.cls mts}, {.cls tbl_df}")
  )
}

#' @rdname view_on_joint_distribution
#' @export
view_on_joint_distribution.matrix <- function(x, simul, p) {
  construct_view_on_joint_distribution(x = x, simul = check_input(simul), p = as_ffp(p))
}

#' @rdname view_on_joint_distribution
#' @export
view_on_joint_distribution.xts <- function(x, simul, p) {
  construct_view_on_joint_distribution(x = as.matrix(x), simul = check_input(simul), p = as_ffp(p))
}

#' @rdname view_on_joint_distribution
#' @export
view_on_joint_distribution.ts <- function(x, simul, p) {
  construct_view_on_joint_distribution(x = as.matrix(x), simul = check_input(simul), p = as_ffp(p))
}

#' @rdname view_on_joint_distribution
#' @export
view_on_joint_distribution.mts <- function(x, simul, p) {
  construct_view_on_joint_distribution(x = as.matrix(x), simul = check_input(simul), p = as_ffp(p))
}

#' @rdname view_on_joint_distribution
#' @export
view_on_joint_distribution.tbl_df <- function(x, simul, p) {
  construct_view_on_joint_distribution(x = tbl_to_mtx(x), simul = check_input(simul), p = as_ffp(p))
}

#' @keywords internal
construct_view_on_joint_distribution <- function(x, simul, p) {
  assertthat::assert_that(assertthat::are_equal(NCOL(x), NCOL(simul)))

  probabilities <- as.double(p)
  n_features    <- NCOL(x)

  target_means <- reference_feature_means(feature_values = simul, prior = probabilities)
  pairs <- matrix_constraint_pairs(n_features)

  scenario_second_moments  <- second_moment_constraint_matrix(feature_values = x, pairs = pairs)
  simulated_second_moments <- second_moment_constraint_matrix(feature_values = simul, pairs = pairs)
  target_second_moments    <- drop(simulated_second_moments %*% probabilities)

  Aeq <- rbind(t(x), scenario_second_moments)
  beq <- matrix(c(target_means, target_second_moments), ncol = 1)

  vctrs::new_list_of(
    x = list(Aeq = Aeq, beq = beq),
    .ptype = double(),
    class = "ffp_views",
    type = "view_on_joint_distribution"
  )
}



# Bind Views --------------------------------------------------------------

#' Bind View Constraints
#'
#' Combines multiple `ffp_views` objects into a single set of equality
#' and inequality constraints for direct use with `entropy_pooling()`.
#'
#' Each input may contain equality constraints (`Aeq`, `beq`), inequality
#' constraints (`A`, `b`), or both. `bind_views()` stacks the corresponding
#' constraint blocks while preserving a common scenario support.
#'
#' @section Lifecycle:
#'
#' `r lifecycle::badge("superseded")`. This function is retained for backward
#' compatibility with the original constraint-based view API.
#'
#' New code should attach modern view specifications directly to an
#' [ffp_model] with [ffp_view()]. Multiple views can be supplied in the same
#' call:
#'
#' `ffp_view(model, view_mean(...), view_volatility(...))`
#'
#' Views can also be added in successive calls because [ffp_view()] accumulates
#' views already stored in the model.
#'
#' The legacy workflow explicitly constructs and combines constraint matrices:
#'
#' ```
#' mean_view <- view_on_mean(x, mean = target_mean)
#' vol_view <- view_on_volatility(x, vol = target_vol)
#'
#' views <- bind_views(
#'   mean_view,
#'   vol_view
#' )
#'
#' entropy_pooling(
#'   p = prior,
#'   Aeq = views$Aeq,
#'   beq = views$beq,
#'   A = views$A,
#'   b = views$b
#' )
#' ```
#'
#' The modern workflow keeps semantic views separate from their mathematical
#' representation:
#'
#' ```
#' fit <- ffp_model(x) |>
#'   ffp_prior(
#'     prior_uniform()
#'   ) |>
#'   ffp_view(
#'     view_mean(
#'       x = x,
#'       target = target_mean
#'     ),
#'     view_volatility(
#'       x = x,
#'       target = target_vol
#'     )
#'   ) |>
#'   ffp_fit()
#' ```
#'
#' The constraint matrices are compiled internally by [ffp_fit()]. When the
#' mathematical representation itself needs to be inspected,
#' [ffp_diagnostics()] exposes both view-level and constraint-level
#' diagnostics.
#'
#' @param ... Objects of class `ffp_views` created by the legacy
#'   `view_on_*()` functions.
#'
#' @return An object of class `ffp_views` containing the combined legacy
#'   constraint matrices:
#'
#' - `Aeq` and `beq` for equality constraints;
#' - `A` and `b` for inequality constraints.
#'
#' Components with no corresponding constraints are returned as `NULL`.
#'
#' @seealso [ffp_view()], [ffp_fit()], [ffp_diagnostics()],
#'   [entropy_pooling()]
#'
#' @export
#'
#' @examples
#' returns <- diff(log(EuStockMarkets))
#'
#' # Legacy API
#' mean_view <- view_on_mean(
#'   returns,
#'   mean = rep(0, NCOL(returns))
#' )
#'
#' volatility_view <- view_on_volatility(
#'   returns,
#'   vol = apply(returns, 2, stats::sd) * 1.10
#' )
#'
#' bind_views(mean_view, volatility_view)
#'
#' # Modern API
#' model <- ffp_model(returns) |>
#'   ffp_prior(
#'     prior_uniform()
#'   ) |>
#'   ffp_view(
#'     view_mean(
#'       x = returns,
#'       target = rep(0, NCOL(returns))
#'     ),
#'     view_volatility(
#'       x = returns,
#'       target = apply(returns, 2, stats::sd) * 1.10
#'     )
#'   )
bind_views <- function(...) {

  call <- rlang::caller_env()

  views <- rlang::list2(...) |>
    purrr::keep(inherits, "ffp_views")

  if (length(views) == 0L) {
    ffp_abort(
      "`bind_views()` requires at least one {.cls ffp_views} object.",
      class = "ffp_error_invalid_constraints",
      call = call
    )
  }

  constraints <- lapply(
    seq_along(views),
    function(i) {
      constraint <- legacy_view_to_constraints(view = views[[i]], call = call)
      set_constraint_view_index(constraints = constraint, view_index = i, call = call)
    }
  )

  combined <- bind_ffp_constraints(constraints = constraints,call = call)

  Aeq <- if (nrow(combined$a_eq) == 0L) NULL else combined$a_eq
  beq <- if (length(combined$b_eq) == 0L) NULL else matrix(combined$b_eq, ncol = 1)
  A   <- if (nrow(combined$a_ineq) == 0L) NULL else combined$a_ineq
  b   <- if (length(combined$b_ineq) == 0L) NULL else matrix(combined$b_ineq, ncol = 1)

  vctrs::new_list_of(
    x = list(Aeq = Aeq, beq = beq, A = A, b = b),
    .ptype = double(),
    class = "ffp_views",
    type = "multiple_views"
  )
}

legacy_view_component <- function(view, name) {
  if (!name %in% names(view)) {
    return(NULL)
  }
  view[[name]]
}

legacy_view_scenario_count <- function(view, call = rlang::caller_env()) {

  a_eq   <- legacy_view_component(view, "Aeq")
  a_ineq <- legacy_view_component(view, "A")

  candidates <- c(
    if (!is.null(a_eq)) {
      ncol(a_eq)
    },
    if (!is.null(a_ineq)) {
      ncol(a_ineq)
    }
  )

  if (length(candidates) == 0L) {
    ffp_abort(
      "A legacy view must contain equality or inequality constraints.",
      class = "ffp_error_invalid_constraints",
      call = call
    )
  }

  if (length(unique(candidates)) != 1L) {
    ffp_abort(
      "Equality and inequality constraints must share the same scenario support.",
      class = "ffp_error_invalid_constraints",
      call = call
    )
  }

  as.integer(candidates[[1]])
}


legacy_view_to_constraints <- function(view, call = rlang::caller_env()) {

  if (!inherits(view, "ffp_views")) {
    ffp_abort(
      "`view` must inherit from {.cls ffp_views}.",
      class = "ffp_error_invalid_constraints",
      call = call
    )
  }

  n_scenarios <- legacy_view_scenario_count(view = view, call = call)

  a_eq <- normalize_legacy_entropy_matrix(
    x = legacy_view_component(view, "Aeq"),
    n_scenarios = n_scenarios,
    arg = "Aeq",
    call = call
  )

  b_eq <- normalize_legacy_entropy_rhs(
    x = legacy_view_component(view, "beq"),
    n_constraints = nrow(a_eq),
    arg = "beq",
    call = call
  )

  a_ineq <- normalize_legacy_entropy_matrix(
    x = legacy_view_component(view, "A"),
    n_scenarios = n_scenarios,
    arg = "A",
    call = call
  )

  b_ineq <- normalize_legacy_entropy_rhs(
    x = legacy_view_component(view, "b"),
    n_constraints = nrow(a_ineq),
    arg = "b",
    call = call
  )

  metadata <- legacy_entropy_constraint_metadata(n_equalities = nrow(a_eq), n_inequalities = nrow(a_ineq))

  new_ffp_constraints(
    n_scenarios = n_scenarios,
    a_eq = a_eq,
    b_eq = b_eq,
    a_ineq = a_ineq,
    b_ineq = b_ineq,
    metadata = metadata
  )
}


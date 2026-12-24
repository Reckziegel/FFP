# Fit objects -------------------------------------------------------------

new_ffp_fit <- function(posterior, prior, constraints, solver, model, n_scenarios, n_views) {

  fit <- structure(
    list(
      posterior = posterior,
      prior = prior,
      constraints = constraints,
      solver = solver,
      model = model,
      n_scenarios = as.integer(n_scenarios),
      n_views = as.integer(n_views)
    ),
    class = "ffp_fit"
  )
  validate_ffp_fit(fit)
  fit
}


validate_ffp_fit <- function(x, call = rlang::caller_env()) {

  if (!inherits(x, "ffp_fit")) {
    ffp_abort(
      "The object must inherit from {.cls ffp_fit}.",
      class = "ffp_error_invalid_fit",
      call = call
    )
  }

  if (!inherits(x$model, "ffp_model")) {
    ffp_abort(
      "`model` must inherit from {.cls ffp_model}.",
      class = "ffp_error_invalid_fit",
      call = call
    )
  }

  validate_ffp_model(model = x$model, call = call)
  validate_fit_scenario_count(n_scenarios = x$n_scenarios, call = call)
  validate_fit_view_count(n_views = x$n_views, call = call)

  if (scenario_count(x$model$scenarios) != x$n_scenarios) {
    ffp_abort(
      "`model` is incompatible with the fitted scenario support.",
      class = "ffp_error_invalid_fit",
      call = call
    )
  }

  if (length(x$model$views) != x$n_views) {
    ffp_abort(
      "`model` is incompatible with the fitted view count.",
      class = "ffp_error_invalid_fit",
      call = call
    )
  }

  validate_fit_probability_vector(x = x$prior, n_scenarios = x$n_scenarios, arg = "prior", call = call)
  validate_fit_probability_vector(x = x$posterior, n_scenarios = x$n_scenarios, arg = "posterior", call = call)

  if (!identical(x$prior, x$model$prior)) {
    ffp_abort(
      "`prior` must match the prior stored in `model`.",
      class = "ffp_error_invalid_fit",
      call = call
    )
  }

  if (!inherits(x$constraints, "ffp_constraints")) {
    ffp_abort(
      "`constraints` must inherit from {.cls ffp_constraints}.",
      class = "ffp_error_invalid_fit",
      call = call
    )
  }

  validate_ffp_constraints(x$constraints, call = call)

  if (x$constraints$n_scenarios != x$n_scenarios) {
    ffp_abort(
      "`constraints` are incompatible with the fitted scenario support.",
      class = "ffp_error_invalid_fit",
      call = call
    )
  }

  if (!inherits(x$solver, "ffp_solver_result")) {
    ffp_abort(
      "`solver` must inherit from {.cls ffp_solver_result}.",
      class = "ffp_error_invalid_fit",
      call = call
    )
  }

  validate_ffp_solver_result(x$solver, call = call)

  if (!identical(x$posterior, x$solver$posterior)) {
    ffp_abort(
      "`posterior` must match the posterior returned by the solver.",
      class = "ffp_error_invalid_fit",
      call = call
    )
  }

  invisible(x)
}


validate_fit_scenario_count <- function(n_scenarios, call = rlang::caller_env()) {

  valid <- is.numeric(n_scenarios) &&
    length(n_scenarios) == 1L &&
    !is.na(n_scenarios) &&
    is.finite(n_scenarios) &&
    n_scenarios >= 1 &&
    n_scenarios == floor(n_scenarios)

  if (!valid) {
    ffp_abort(
      "`n_scenarios` must be a positive whole number.",
      class = "ffp_error_invalid_fit",
      call = call
    )
  }

  invisible(n_scenarios)
}


validate_fit_view_count <- function(n_views, call = rlang::caller_env()) {

  valid <- is.numeric(n_views) &&
    length(n_views) == 1L &&
    !is.na(n_views) &&
    is.finite(n_views) &&
    n_views >= 0 &&
    n_views == floor(n_views)

  if (!valid) {
    ffp_abort(
      "`n_views` must be a non-negative whole number.",
      class = "ffp_error_invalid_fit",
      call = call
    )
  }

  invisible(n_views)
}


validate_fit_probability_vector <- function(x, n_scenarios, arg, call = rlang::caller_env()) {

  valid <- is.numeric(x) &&
    is.null(dim(x)) &&
    length(x) == n_scenarios &&
    !anyNA(x) &&
    all(is.finite(x)) &&
    all(x >= 0)

  if (!valid) {
    ffp_abort(
      c(
        paste0("`", arg, "` is not a valid probability vector."),
        "x" = paste0(
          "Expected ",
          n_scenarios,
          " finite, non-negative probability value(s)."
        )
      ),
      class = "ffp_error_invalid_fit",
      call = call
    )
  }

  probability_sum <- sum(x)

  if (!is.finite(probability_sum) || abs(probability_sum - 1) > 1e-8) {
    ffp_abort(
      paste0("`", arg, "` must sum to one."),
      class = "ffp_error_invalid_fit",
      call = call
    )
  }

  invisible(x)
}


# Fitting -----------------------------------------------------------------

#' Fit a Fully Flexible Probabilities model
#'
#' Computes posterior scenario probabilities that incorporate the prior
#' distribution and all views attached to an [ffp_model] using
#' full-confidence Entropy Pooling.
#'
#' Fully Flexible Probabilities represent a distribution through a fixed
#' set of joint scenarios and a probability associated with each scenario.
#' `ffp_fit()` keeps the scenarios unchanged and adjusts their probabilities
#' to incorporate the specified views. Among all probability distributions satisfying the specified views,
#' Entropy Pooling selects the one with the smallest relative entropy
#' with respect to the prior.
#'
#' This preserves as much of the information contained in the prior as
#' possible while incorporating the additional information supplied by
#' the views.
#'
#' @section Entropy Pooling:
#'
#' Let \eqn{T} denote the number of scenarios, \eqn{\mathbf{p}} the prior
#' probability vector, and \eqn{\widetilde{\mathbf{p}}} the full-confidence
#' posterior probability vector.
#'
#' The Entropy Pooling problem minimizes the relative entropy of the
#' posterior distribution with respect to the prior:
#'
#' \deqn{
#'   \min_{\widetilde{\mathbf{p}}}
#'   \sum_{t=1}^{T}
#'   \widetilde{p}_t
#'   \log\left(\frac{\widetilde{p}_t}{p_t}\right)
#' }
#'
#' The optimization is subject to the equality and inequality constraints
#' implied by the views, together with the probability normalization and
#' nonnegativity conditions:
#'
#' \deqn{
#'   \sum_{t=1}^{T}\widetilde{p}_t = 1
#'   \qquad \text{and} \qquad
#'   \widetilde{p}_t \geq 0
#'   \quad \text{for all } t
#' }
#'
#' Scenarios with zero prior probability must also have zero posterior
#' probability for the relative entropy to remain finite:
#'
#' \deqn{
#'   p_t = 0 \implies \widetilde{p}_t = 0
#' }
#'
#' Terms with zero posterior probability contribute zero to the relative
#' entropy. Consequently, scenarios excluded by a prior such as [prior_crisp()] or
#' [prior_rolling_window()] cannot receive positive posterior probability
#' through Entropy Pooling.
#'
#' `ffp_fit()` automatically translates the specified views into
#' mathematical constraints, solves the optimization problem, and
#' validates the resulting posterior probabilities.
#'
#' If the prior already satisfies all constraints within the specified
#' numerical tolerance, it is returned unchanged as the posterior.
#' The same applies when no views have been specified.
#'
#' @section Full confidence and opinion pooling:
#'
#' `ffp_fit()` incorporates all views with full confidence.
#' To express partial confidence in the collection of views, apply
#' [ffp_opinion_pooling()] to the fitted model.
#'
#' @section Numerical controls:
#'
#' Numerical tolerances and iteration limits can be customized with
#' [entropy_solver_control()]. Numerical tolerances govern convergence and the verification of
#' mathematical constraints. They do not represent confidence levels
#' or modify the specified view targets.
#'
#' @section Inspecting the fitted model:
#'
#' Use [ffp_diagnostics()] to assess how closely the posterior
#' probabilities satisfy the mathematical constraints implied by
#' the views.
#'
#' For some views, the realized posterior statistic may differ from
#' the specified target even when all mathematical constraints are
#' satisfied. See the corresponding view constructor for details.
#'
#' Use [ffp_stats()], [ffp_risk()], [ffp_moments()], or individual
#' statistical utilities such as [ffp_mean()] and [ffp_probability()]
#' to examine the resulting distribution.
#'
#' The probabilities stored in `fit$posterior` correspond to the
#' `full_confidence` distribution reported by the statistical utilities.
#' The `posterior` column is reserved for the confidence-weighted
#' distribution obtained from [ffp_opinion_pooling()].
#'
#' @param model An [ffp_model] containing scenario data, a prior
#'   probability distribution, and optionally one or more views.
#' @param control Numerical solver controls created by
#'   [entropy_solver_control()]. Defaults to the standard solver
#'   configuration.
#'
#' @return An object of class `ffp_fit` containing:
#'
#'   - `posterior`: Full-confidence posterior scenario probabilities.
#'   - `prior`: Prior scenario probabilities.
#'   - `constraints`: Mathematical constraints compiled from the views.
#'   - `solver`: Numerical solver results, diagnostics, and controls
#'     used for fitting.
#'   - `model`: The fitted [ffp_model], including scenarios, prior
#'     specification, views, and scenario metadata.
#'   - `n_scenarios`: Number of joint scenarios.
#'   - `n_views`: Number of views included in the model.
#'
#' @seealso [ffp_model()], [ffp_prior()], [ffp_view()],
#'   [ffp_opinion_pooling()], [ffp_diagnostics()], [ffp_probabilities()],
#'   [entropy_solver_control()], [relative_entropy()]
#'
#' @references
#' Meucci, A. (2008). Fully Flexible Views: Theory and Practice.
#'
#' @export
#'
#' @examples
#' # Without views, the posterior distribution equals the prior
#' model <- ffp_model(market_scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' fit <- ffp_fit(model)
#'
#' identical(fit$prior, fit$posterior)
#'
#' # Consider eight hypothetical macroeconomic scenarios for the next year.
#' # GDP growth and corporate bond returns are expressed in decimal units,
#' # and credit spreads are expressed in basis points.
#' scenarios <- data.frame(
#'   gdp_growth = c(-0.04, -0.02, -0.01, 0.01, 0.02, 0.03, 0.04, 0.05),
#'   credit_spread = c(600, 450, 320, 250, 200, 150, 120, 100),
#'   corporate_bonds = c(-0.15, -0.08, -0.03, 0.01, 0.04, 0.06, 0.08, 0.10)
#' )
#'
#' # Estimated loan portfolio losses under the same macroeconomic
#' # scenarios, expressed in millions of US dollars
#' loan_losses <- c(12, 8, 5, 3, 2, 1.5, 1, 0.5)
#'
#' # A credit analyst assigns a 30% probability to an economic contraction
#' # and expects corporate bonds to return 2% over the next year.
#' # The risk department assigns a 15% probability to annual loan losses
#' # exceeding USD 5 million.
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform()) |>
#'   ffp_view(
#'     view_probability(gdp_growth < 0, target = 0.30),
#'     view_mean(corporate_bonds, target = 0.02),
#'     view_probability(loan_losses > 5, target = 0.15)
#'   )
#'
#' # Incorporate all three views jointly
#' fit <- ffp_fit(model)
#' fit
#'
#' # Inspect how closely the mathematical constraints are satisfied
#' ffp_diagnostics(fit)
#'
#' # Verify the event probabilities and expected corporate bond return
#' ffp_probability(
#'   fit,
#'   contraction = gdp_growth < 0,
#'   large_losses = loan_losses > 5
#' )
#'
#' ffp_mean(fit, corporate_bonds)
#'
#' # How do these views affect expected loan losses and credit spreads?
#' # Neither expectation was explicitly constrained.
#' ffp_mean(
#'   fit,
#'   expected_loss = loan_losses,
#'   credit_spread
#' )
ffp_fit <- function(model, control = entropy_solver_control()) {
  call <- rlang::caller_env()

  validate_ffp_model(model = model, call = call)

  if (is.null(model$prior)) {
    ffp_abort(
      c(
        "An FFP model must have a prior before it can be fitted.",
        "i" = "Specify the prior with {.fn ffp_prior} before calling {.fn ffp_fit}."
      ),
      class = "ffp_error_missing_prior",
      call = call
    )
  }

  validate_entropy_solver_control(control = control, call = call)

  constraints <- compile_views(model = model, call = call)
  problem <- build_entropy_problem(model = model, constraints = constraints, call = call)
  solver  <- solve_entropy_problem(problem = problem, control = control, call = call)

  new_ffp_fit(
    posterior = solver$posterior,
    prior = model$prior,
    constraints = constraints,
    solver = solver,
    model = model,
    n_scenarios = problem$n_scenarios,
    n_views = length(model$views)
  )
}

# Printing ----------------------------------------------------------------

#' @export
#' @noRd
print.ffp_fit <- function(x, ...) {

  validate_ffp_fit(x)

  max_residual <- fit_max_residual(x)

  cat("<ffp_fit>\n")
  cat("Scenarios:      ", x$n_scenarios, "\n", sep = "")
  cat("Views:          ", x$n_views, "\n", sep = "")
  cat("Status:         ", x$solver$status, "\n", sep = "")

  cat(
    "KL divergence:  ",
    format(x$solver$objective, digits = 6),
    "\n",
    sep = ""
  )

  cat(
    "Max residual:   ",
    format(max_residual, digits = 3, scientific = TRUE),
    "\n",
    sep = ""
  )

  invisible(x)
}

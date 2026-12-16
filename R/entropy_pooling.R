#' Entropy Pooling with linear constraints
#'
#' Update scenario probabilities by minimizing relative entropy subject
#' to linear equality and inequality constraints.
#'
#' @param p A numeric vector of non-negative prior probabilities that
#'   sum to one.
#'
#' @param A An optional numeric matrix of inequality constraints, with
#'   one row per constraint and one column per scenario. A numeric vector
#'   may be supplied for a single constraint.
#'
#' @param b A numeric vector containing one upper bound for each row
#'   of `A`.
#'
#' @param Aeq An optional numeric matrix of equality constraints, with
#'   one row per constraint and one column per scenario. A numeric vector
#'   may be supplied for a single constraint.
#'
#' @param beq A numeric vector containing one target for each row of
#'   `Aeq`.
#'
#' @param solver A solver identifier retained for backward compatibility.
#'   One of `"nlminb"`, `"solnl"`, or `"nloptr"`. All three values use
#'   the same internal Entropy Pooling solver.
#'
#' @param ... Additional arguments retained for backward compatibility.
#'
#' @details
#' Entropy Pooling incorporates information about a distribution by
#' adjusting the probabilities assigned to a fixed set of scenarios.
#'
#' Let \eqn{\mathbf{p}} denote the prior probabilities associated with
#' \eqn{J} scenarios. The posterior probabilities are obtained by solving
#' the following optimization problem:
#'
#' \deqn{
#'   \begin{aligned}
#'   \widetilde{\mathbf{p}}
#'   &=
#'   \underset{\mathbf{f}}{\operatorname{argmin}}
#'   \quad
#'   \sum_{j=1}^{J}
#'   f_j \log\left(\frac{f_j}{p_j}\right)
#'   \\[6pt]
#'   \text{subject to}\quad
#'   & \mathbf{A}_{\mathrm{eq}}\mathbf{f}
#'   = \mathbf{b}_{\mathrm{eq}}
#'   \\
#'   & \mathbf{A}\mathbf{f} \leq \mathbf{b}
#'   \\
#'   & \sum_{j=1}^{J} f_j = 1
#'   \\
#'   & f_j \geq 0
#'   \end{aligned}
#' }
#'
#' Among all distributions satisfying the constraints, Entropy Pooling
#' selects the one with the smallest relative entropy with respect to
#' the prior.
#'
#' Probability normalization and non-negativity are handled internally.
#'
#' @section Constructing constraints:
#'
#' Each row of a constraint matrix contains the values of a feature
#' evaluated across the original scenarios.
#'
#' For example, a view on the expected value of a random variable
#' \eqn{X} can be expressed as:
#'
#' \deqn{
#'   \sum_{j=1}^{J} \widetilde p_j x_j = \mu^\star
#' }
#'
#' A view on the probability of exceeding or reaching a threshold
#' \eqn{a} can be expressed as:
#'
#' \deqn{
#'   \sum_{j=1}^{J}
#'   \widetilde p_j \mathbb{1}_{\{x_j \geq a\}}
#'   = \pi^\star
#' }
#'
#' Both views can be represented by a single system of linear equations:
#'
#' \deqn{
#'   \mathbf{A}_{\mathrm{eq}} =
#'   \begin{pmatrix}
#'   x_1 & \cdots & x_J \\
#'   \mathbb{1}_{\{x_1 \geq a\}} & \cdots &
#'   \mathbb{1}_{\{x_J \geq a\}}
#'   \end{pmatrix},
#'   \qquad
#'   \mathbf{b}_{\mathrm{eq}} =
#'   \begin{pmatrix}
#'   \mu^\star \\
#'   \pi^\star
#'   \end{pmatrix}
#' }
#'
#' Inequality constraints are expressed as upper bounds. A lower bound
#' can be supplied by multiplying both sides of the inequality by
#' negative one.
#'
#' @section Model-based interface:
#'
#' `entropy_pooling()` provides direct access to the matrix formulation
#' of the optimization problem.
#'
#' For most applications, [ffp_model()], [ffp_prior()], [ffp_view()],
#' and [ffp_fit()] provide a convenient way to express economic views
#' and construct the corresponding constraints automatically.
#'
#' Both interfaces use the same internal Entropy Pooling solver.
#'
#' @section Alternative interfaces:
#'
#' The same Entropy Pooling problem can be specified through three
#' interfaces.
#'
#' - **Matrix interface**: construct the constraint matrices explicitly
#'   and supply them directly to `entropy_pooling()`.
#' - **Legacy interface**: construct individual constraints using the
#'   `view_on_*()` functions and combine them with [bind_views()].
#' - **Model-based interface**: specify economic views using [ffp_view()]
#'   and solve the resulting model with [ffp_fit()].
#'
#' All three interfaces use the same internal Entropy Pooling solver
#' and produce equivalent posterior probabilities when supplied with
#' the same prior and mathematical constraints.
#'
#' The legacy interface is retained for backward compatibility.
#' The model-based interface is recommended for new applications.
#'
#' @return
#' An `ffp` vector containing the posterior probabilities in the
#' original scenario order.
#'
#' @references
#' Meucci, A. (2008). Fully Flexible Views: Theory and Practice.
#'
#' @seealso
#' [ffp_fit()], [ffp_view()], [view_mean()], [view_probability()],
#' [view_on_mean()], [bind_views()], [relative_entropy()],
#' [entropy_solver_control()]
#'
#' @export
#'
#' @examples
#' # Suppose an analyst considers six possible USD/BRL exchange rates
#' scenarios <- data.frame(
#'   exchange_rate = c(4.80, 5.00, 5.20, 5.40, 5.60, 5.80)
#' )
#'
#' # Initially, all scenarios are equally likely
#' n <- nrow(scenarios)
#' prior <- rep(1 / n, n)
#'
#' # The analyst expects an exchange rate of 5.45 and assigns
#' # a 50% probability to an exchange rate of 5.60 or higher
#'
#' # 1. Matrix interface ------------------------------------------------
#'
#' # Each row represents a constraint and each column a scenario
#' a_eq <- rbind(
#'   scenarios$exchange_rate,
#'   as.numeric(scenarios$exchange_rate >= 5.60)
#' )
#'
#' b_eq <- c(5.45, 0.50)
#'
#' # Inspect the constraint matrix and its corresponding targets
#' a_eq
#' b_eq
#'
#' # Solve the Entropy Pooling problem
#' posterior_matrix <- entropy_pooling(
#'   p = prior,
#'   Aeq = a_eq,
#'   beq = b_eq
#' )
#'
#' # Verify the expected exchange rate and event probability
#' drop(a_eq %*% as.numeric(posterior_matrix))
#'
#' # 2. Legacy interface ------------------------------------------------
#'
#' # Construct the expected exchange rate constraint
#' mean_view <- view_on_mean(
#'   x = as.matrix(scenarios),
#'   mean = 5.45
#' )
#'
#' # An event probability is the expected value of its indicator
#' depreciation <- as.numeric(scenarios$exchange_rate >= 5.60)
#'
#' probability_view <- view_on_mean(
#'   x = as.matrix(depreciation),
#'   mean = 0.50
#' )
#'
#' # Combine the two views into a single system of constraints
#' views <- bind_views(mean_view, probability_view)
#'
#' # Inspect the automatically constructed matrices
#' views$Aeq
#' views$beq
#'
#' # Compare them with the manually constructed constraints
#' all.equal(unname(views$Aeq), unname(a_eq))
#' all.equal(as.numeric(views$beq), b_eq)
#'
#' posterior_legacy <- entropy_pooling(
#'   p = prior,
#'   Aeq = views$Aeq,
#'   beq = views$beq
#' )
#'
#' # 3. Model-based interface -------------------------------------------
#'
#' # Express both economic views directly
#' fit <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform()) |>
#'   ffp_view(
#'     view_mean(exchange_rate, target = 5.45),
#'     view_probability(exchange_rate >= 5.60, target = 0.50)
#'   ) |>
#'   ffp_fit()
#'
#' posterior_model <- ffp_probabilities(fit)$full_confidence
#'
#' # 4. Compare the three interfaces ------------------------------------
#'
#' data.frame(
#'   exchange_rate = scenarios$exchange_rate,
#'   prior = prior,
#'   matrix = as.numeric(posterior_matrix),
#'   legacy = as.numeric(posterior_legacy),
#'   model = as.numeric(posterior_model)
#' ) |>
#'   round(6)
#'
#' # Equivalent constraints produce equivalent posterior probabilities
#' all.equal(
#'   as.numeric(posterior_matrix),
#'   as.numeric(posterior_legacy),
#'   tolerance = 1e-7
#' )
#'
#' all.equal(
#'   as.numeric(posterior_matrix),
#'   as.numeric(posterior_model),
#'   tolerance = 1e-7
#' )
entropy_pooling <- function(p, A = NULL, b = NULL, Aeq = NULL, beq = NULL, solver = "nlminb", ...) {

  call <- rlang::caller_env()
  rlang::arg_match(solver, c("nlminb", "solnl", "nloptr"))

  problem  <- build_legacy_entropy_problem(p = p, A = A, b = b, Aeq = Aeq, beq = beq, call = call)
  solution <- solve_entropy_problem(problem = problem, call = call)

  new_ffp(solution$posterior)
}

normalize_legacy_entropy_matrix <- function(x, n_scenarios, arg, call = rlang::caller_env()) {

  if (is.null(x)) {
    return(empty_constraint_matrix(n_scenarios))
  }

  if (is.numeric(x) && is.null(dim(x))) {
    x <- matrix(x, nrow = 1L)
  }

  if (!is.matrix(x) || !is.numeric(x)) {
    ffp_abort(
      paste0("`", arg, "` must be a numeric matrix or vector."),
      class = "ffp_error_invalid_entropy_problem",
      call = call
    )
  }

  if (ncol(x) != n_scenarios) {
    ffp_abort(
      c(
        paste0("`", arg, "` has an invalid scenario dimension."),
        "x" = paste0("Expected ", n_scenarios, " column(s), but found ", ncol(x), ".")
      ),
      class = "ffp_error_invalid_entropy_problem",
      call = call
    )
  }

  if (anyNA(x) || any(!is.finite(x))) {
    ffp_abort(
      paste0("`", arg, "` must contain only finite values."),
      class = "ffp_error_invalid_entropy_problem",
      call = call
    )
  }

  storage.mode(x) <- "double"
  dimnames(x)     <- NULL

  x
}


normalize_legacy_entropy_rhs <- function(x, n_constraints, arg, call = rlang::caller_env()) {

  if (is.null(x)) {
    x <- numeric()
  }

  if (!is.numeric(x)) {
    ffp_abort(
      paste0("`", arg, "` must be numeric."),
      class = "ffp_error_invalid_entropy_problem",
      call = call
    )
  }

  x <- as.double(x)

  if (length(x) != n_constraints) {
    ffp_abort(
      c(
        paste0("`", arg, "` has an invalid length."),
        "x" = paste0("Expected ", n_constraints, " value(s), but found ", length(x), ".")
      ),
      class = "ffp_error_invalid_entropy_problem",
      call = call
    )
  }

  if (anyNA(x) || any(!is.finite(x))) {
    ffp_abort(
      paste0("`", arg, "` must contain only finite values."),
      class = "ffp_error_invalid_entropy_problem",
      call = call
    )
  }

  x
}

legacy_entropy_constraint_metadata <- function(n_equalities, n_inequalities) {

  make_legacy_metadata <- function(type, n_constraints) {
    if (n_constraints == 0L) {
      return(empty_constraint_metadata())
    }
    new_constraint_metadata(
      type = type,
      method = "legacy",
      feature_1 = rep(NA_character_, n_constraints),
      label = paste0("Legacy ", type, " ", seq_len(n_constraints))
    )
  }

  equality_metadata   <- make_legacy_metadata(type = "equality", n_constraints = n_equalities)
  inequality_metadata <- make_legacy_metadata(type = "inequality", n_constraints = n_inequalities)

  metadata <- rbind(equality_metadata, inequality_metadata)
  reindex_constraint_metadata(metadata)
}

build_legacy_entropy_problem <- function(p, A = NULL, b = NULL, Aeq = NULL, beq = NULL, call = rlang::caller_env()) {

  if (!is.numeric(p)) {
    ffp_abort(
      "`p` must contain numeric prior probabilities.",
      class = "ffp_error_invalid_entropy_problem",
      call = call
    )
  }

  prior <- as.double(p)
  n_scenarios <- length(prior)

  validate_entropy_scenario_count(n_scenarios = n_scenarios, call = call)
  validate_entropy_prior(prior = prior, n_scenarios = n_scenarios, call = call)

  a_eq <- normalize_legacy_entropy_matrix(x = Aeq, n_scenarios = n_scenarios, arg = "Aeq", call = call)
  b_eq <- normalize_legacy_entropy_rhs(x = beq, n_constraints = nrow(a_eq), arg = "beq", call = call)
  a_ineq <- normalize_legacy_entropy_matrix(x = A, n_scenarios = n_scenarios, arg = "A", call = call)
  b_ineq <- normalize_legacy_entropy_rhs(x = b, n_constraints = nrow(a_ineq), arg = "b", call = call)

  metadata <- legacy_entropy_constraint_metadata(n_equalities = nrow(a_eq), n_inequalities = nrow(a_ineq))

  constraints <- new_ffp_constraints(
    n_scenarios = n_scenarios,
    a_eq = a_eq,
    b_eq = b_eq,
    a_ineq = a_ineq,
    b_ineq = b_ineq,
    metadata = metadata
  )

  build_entropy_problem_from_constraints(prior = prior, constraints = constraints, call = call)
}

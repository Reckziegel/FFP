# View specifications -----------------------------------------------------

new_view_spec <- function(method, x, target, parameters = list(), class) {

  structure(
    list(
      method = method,
      x = x,
      target = target,
      parameters = parameters
    ),
    class = c(class, "ffp_view_spec")
  )
}


#' Mean view
#'
#' Creates a view specification that constrains the expected value of
#' one or more variables under the full-confidence posterior distribution.
#'
#' Mean views can be applied directly to scenario variables or to
#' numerical transformations of those variables.
#'
#' @section Mathematical definition:
#'
#' Let \eqn{X_t} denote the realization of a variable in scenario
#' \eqn{t}, \eqn{\widetilde{p}_t} the corresponding full-confidence
#' posterior probability, and \eqn{m} the target mean.
#'
#' Given \eqn{T} scenarios, the mean view imposes the following
#' equality constraint:
#'
#' \deqn{
#'   \sum_{t=1}^{T} \widetilde{p}_t X_t = m
#' }
#'
#' When multiple variables are supplied, each variable generates a
#' separate equality constraint:
#'
#' \deqn{
#'   \sum_{t=1}^{T} \widetilde{p}_t X_{t,k} = m_k
#'   \qquad k = 1, \ldots, K
#' }
#'
#' Here, \eqn{K} denotes the number of variables and \eqn{m_k} the
#' target mean of variable \eqn{k}.
#'
#' @section Nonlinear transformations:
#'
#' The variable of interest may be a nonlinear transformation of the
#' scenario data. For a numerical function \eqn{g} of the scenario
#' variables \eqn{\mathbf{X}_t}, the corresponding constraint is:
#'
#' \deqn{
#'   \sum_{t=1}^{T}
#'   \widetilde{p}_t g(\mathbf{X}_t) = m
#' }
#'
#' Since the transformed values are fixed across scenarios, the
#' constraint remains linear in the posterior probabilities, even
#' when the transformation itself is nonlinear.
#'
#' @section Target feasibility:
#'
#' The target mean must lie within the range of feature values
#' associated with positive prior probabilities.
#'
#' Let \eqn{\mathcal{S} = \{t : p_t > 0\}} denote the support of the
#' prior distribution. A necessary condition for feasibility is:
#'
#' \deqn{
#'   \min_{t \in \mathcal{S}} X_t
#'   \leq m \leq
#'   \max_{t \in \mathcal{S}} X_t
#' }
#'
#' When multiple constraints are imposed, their targets must also
#' be jointly feasible. Individual feasibility does not guarantee
#' that all constraints can be satisfied simultaneously.
#'
#' @section Evaluation of features:
#'
#' `x` can be a scenario variable, an expression evaluated from the
#' scenario data, an external vector, or a rectangular panel.
#'
#' External features are matched to model scenarios strictly by position.
#' The package does not reorder, join, recycle, or otherwise align
#' observations automatically.
#'
#' If `x` resolves to multiple features, `target` must contain exactly
#' one value per feature. Targets are matched to features by position
#' and are never recycled automatically.
#'
#' Targets must be expressed in the same units and at the same frequency
#' as their corresponding features.
#'
#' @param x <[`data-masking`][rlang::args_data_masking]> A numeric
#'   scenario variable or expression. It must resolve to a numeric vector
#'   or a rectangular panel of finite numeric values with one row per
#'   scenario.
#' @param target A finite numeric vector containing exactly one posterior
#'   mean target per feature in `x`.
#'
#' @return An object of class `ffp_view_mean_spec` and `ffp_view_spec`.
#'
#' @seealso [ffp_view()], [ffp_mean()], [view_probability()],
#'   [view_median()], [view_variance()]
#'
#' @references
#' Meucci, A. (2008). Fully Flexible Views: Theory and Practice.
#'
#' @export
#'
#' @examples
#' # Expected return differential
#' # ----------------------------------------
#'
#' # A portfolio manager expects stocks to outperform government bonds
#' # by 30 basis points per month.
#' model <- ffp_model(market_scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' fit <- model |>
#'   ffp_view(
#'     view_mean(stocks - bonds, target = 0.003)
#'   ) |>
#'   ffp_fit()
#'
#' # Examine how the view affects individual expected returns and
#' # the expected return differential
#' ffp_mean(
#'   fit,
#'   stocks,
#'   bonds,
#'   excess_return = stocks - bonds
#' )
#'
#' # Insurance and reinsurance risk
#' # ----------------------------------------
#'
#' # An insurance company evaluates its exposure to annual aggregate
#' # losses arising from extreme weather events.
#' # Losses are expressed in millions of US dollars.
#' scenarios <- data.frame(
#'   gross_loss = c(0, 1, 2, 3, 5, 8, 13, 20)
#' )
#'
#' # Under an aggregate excess-of-loss reinsurance contract,
#' # the insurer retains the first USD 5 million of annual losses.
#' # The reinsurer covers all losses above this threshold.
#' retention <- 5
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Estimate expected gross, retained, and ceded losses
#' ffp_mean(
#'   model,
#'   gross_loss,
#'   retained_loss = pmin(gross_loss, retention),
#'   ceded_loss = pmax(gross_loss - retention, 0)
#' )
#'
#' # The actuarial department expects gross losses to remain at
#' # USD 6.5 million but revises expected ceded losses upward
#' # to USD 4 million.
#' fit <- model |>
#'   ffp_view(
#'     view_mean(
#'       x = cbind(
#'         gross_loss = gross_loss,
#'         ceded_loss = pmax(gross_loss - retention, 0)
#'       ),
#'       target = c(6.5, 4)
#'     )
#'   ) |>
#'   ffp_fit()
#' fit
#'
#' # How does the revised assessment affect the allocation of
#' # expected losses between the insurer and the reinsurer?
#' ffp_mean(
#'   fit,
#'   gross_loss,
#'   retained_loss = pmin(gross_loss, retention),
#'   ceded_loss = pmax(gross_loss - retention, 0)
#' )
#'
#' # Examine the implications for the probability of annual losses
#' # exceeding USD 15 million
#' ffp_probability(
#'   fit,
#'   catastrophic_loss = gross_loss > 15
#' )
view_mean <- function(x, target) {

  call <- rlang::caller_env()

  if (missing(target)) {
    ffp_abort(
      c(
        "{.fn view_mean} requires {.arg target}.",
        "i" = "Supply exactly one posterior mean target per feature in {.arg x}."
      ),
      class = "ffp_error_invalid_view",
      call = call
    )
  }

  x <- rlang::enquo(x)
  validate_view_x_spec(x = x, constructor = "view_mean",call = call)
  target <- validate_mean_target(target = target, call = call)

  new_view_spec(
    method = "mean",
    x = x,
    target = target,
    parameters = list(),
    class = "ffp_view_mean_spec"
  )
}


#' Probability view
#'
#' Creates a view specification that constrains the probability of one
#' or more events under the full-confidence posterior distribution.
#'
#' Events can be defined using logical expressions involving scenario
#' variables, transformations, or external indicators. Both unconditional
#' and conditional probabilities are supported.
#'
#' @section Unconditional probability:
#'
#' Let \eqn{A} denote an event, \eqn{\alpha \in [0, 1]} its target
#' probability and \eqn{\widetilde{p}_t} the full-confidence posterior
#' probability of scenario \eqn{t}.
#'
#' An unconditional probability view specifies:
#'
#' \deqn{
#'   P_{\widetilde{p}}(A) = \alpha
#' }
#'
#' Since the probability of an event is the expected value of its
#' indicator function, the corresponding equality constraint is:
#'
#' \deqn{
#'   \sum_{t=1}^{T}
#'   \widetilde{p}_t \mathbf{1}_{\{X_t \in A\}}
#'   = \alpha
#' }
#'
#' Here, \eqn{T} denotes the number of scenarios and \eqn{X_t} the
#' realization of the scenario variables in scenario \eqn{t}.
#'
#' @section Conditional probability:
#'
#' When `given` is supplied, the view specifies the probability of
#' event \eqn{A} conditional on another event \eqn{B}:
#'
#' \deqn{
#'   P_{\widetilde{p}}(A \mid B) = \alpha
#' }
#'
#' Provided that \eqn{P_{\widetilde{p}}(B) > 0}, the conditional
#' probability can be expressed as:
#'
#' \deqn{
#'   \frac{P_{\widetilde{p}}(A \cap B)}
#'   {P_{\widetilde{p}}(B)}
#'   = \alpha
#' }
#'
#' Rearranging the expression yields:
#'
#' \deqn{
#'   P_{\widetilde{p}}(A \cap B)
#'   - \alpha P_{\widetilde{p}}(B) = 0
#' }
#'
#' The corresponding equality constraint is therefore linear in
#' the posterior probabilities:
#'
#' \deqn{
#'   \sum_{t=1}^{T}
#'   \widetilde{p}_t
#'   \left[
#'     \mathbf{1}_{\{X_t \in A \cap B\}}
#'     - \alpha \mathbf{1}_{\{X_t \in B\}}
#'   \right]
#'   = 0
#' }
#'
#' A conditional probability view does not fix the probability of the
#' conditioning event itself. To constrain both probabilities, specify
#' a separate unconditional view on the conditioning event.
#'
#' @section Defining events:
#'
#' Events are defined using ordinary R logical expressions. Logical
#' operators can be combined to describe intersections, unions,
#' complements and intervals.
#'
#' The following specifications illustrate the distinction between
#' marginal, joint, and conditional probabilities for two logical
#' scenario variables, `A` and `B`:
#'
#' | Specification | Probability constraint |
#' |:--------------|:-----------------------|
#' | `view_probability(A, 0.20)` | \eqn{P(A) = 0.20} |
#' | `view_probability(A & B, 0.20)` | \eqn{P(A \cap B) = 0.20} |
#' | `view_probability(A, 0.20, given = B)` | \eqn{P(A \mid B) = 0.20} |
#'
#' Other logical expressions include `A | B` for a union, `!A` for a
#' complement, `x >= a & x <= b` for a closed interval, and
#' `x %in% values` for membership in a set.
#'
#' @section Multiple events:
#'
#' Each logical feature in `x` defines a separate event and generates
#' one equality constraint. When multiple events are supplied, `target`
#' must contain exactly one probability per event.
#'
#' Targets are matched to events by position and are never recycled
#' automatically.
#'
#' When `given` is supplied, it must define exactly one conditioning
#' event. The same conditioning event applies to every event in `x`.
#'
#' Events may overlap, but their probability targets must be jointly
#' consistent. For example, if event \eqn{A} is a subset of event
#' \eqn{B}, its probability cannot exceed that of \eqn{B}.
#'
#' External event features are matched to model scenarios strictly
#' by position. The package does not reorder, join, recycle, or otherwise
#' align observations automatically.
#'
#' @section Target feasibility:
#'
#' Probability targets must lie between zero and one, inclusive.
#' Their feasibility depends on the scenarios receiving positive
#' probability under the prior.
#'
#' For a conditional probability view, the conditioning event must
#' have positive prior probability:
#'
#' \deqn{
#'   P_p(B) > 0
#' }
#'
#' A target strictly between zero and one requires positive prior
#' probability for both the occurrence and the nonoccurrence of
#' \eqn{A} within the conditioning event:
#'
#' \deqn{
#'   P_p(A \cap B) > 0
#'   \qquad \text{and} \qquad
#'   P_p(A^c \cap B) > 0
#' }
#'
#' A target of zero requires positive prior probability for
#' \eqn{A^c \cap B}, whereas a target of one requires positive
#' prior probability for \eqn{A \cap B}.
#'
#' These requirements do not guarantee joint feasibility when
#' additional views are imposed. The conditioning event must also
#' retain positive posterior probability for the conditional
#' probability to be defined.
#'
#' @param x <[`data-masking`][rlang::args_data_masking]> A logical
#'   scenario variable or expression defining one or more events.
#'   It must resolve to a logical vector or a rectangular logical
#'   panel with one row per scenario and no missing values.
#' @param target A numeric vector of probabilities in `[0, 1]`
#'   containing exactly one posterior probability target per event
#'   in `x`.
#' @param given <[`data-masking`][rlang::args_data_masking]> An optional
#'   logical scenario variable or expression defining exactly one
#'   conditioning event with one nonmissing value per scenario.
#'   If `NULL`, the probability view is unconditional.
#'
#' @return An object of class `ffp_view_probability_spec` and
#'   `ffp_view_spec`.
#'
#' @seealso [ffp_view()], [ffp_probability()], [view_mean()],
#'   [view_quantile()], [prior_crisp()]
#'
#' @references
#' Meucci, A. (2012). Stress-Testing with Fully Flexible Causal Inputs.
#'
#' @export
#'
#' @examples
#' # Liquidity risk in an open-end investment fund
#' # ----------------------------------------
#'
#' # A credit fund manager wants to assess the likelihood of substantial
#' # investor redemptions during periods of credit market stress.
#' #
#' # Consider ten hypothetical monthly scenarios. Credit spreads are
#' # expressed in basis points and redemptions as a proportion of
#' # the fund's net asset value at the beginning of the month.
#' scenarios <- data.frame(
#'   credit_spread = c(
#'     120, 150, 180, 210, 250,
#'     280, 320, 380, 450, 600
#'   ),
#'   redemptions = c(
#'     0.01, 0.02, 0.03, 0.02, 0.06,
#'     0.04, 0.03, 0.06, 0.09, 0.18
#'   )
#' )
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # The risk committee defines market stress as a credit spread
#' # exceeding 300 basis points and assigns a 30% probability
#' # to this event.
#' #
#' # Conditional on market stress, the committee assigns:
#' # - An 80% probability to redemptions exceeding 5% of net asset value
#' # - A 40% probability to redemptions exceeding 10% of net asset value
#' fit <- model |>
#'   ffp_view(
#'     view_probability(
#'       credit_spread > 300,
#'       target = 0.30
#'     ),
#'     view_probability(
#'       x = cbind(
#'         large_redemptions = redemptions > 0.05,
#'         severe_redemptions = redemptions > 0.10
#'       ),
#'       target = c(0.80, 0.40),
#'       given = credit_spread > 300
#'     )
#'   ) |>
#'   ffp_fit()
#' fit
#'
#' # Inspect the three mathematical constraints
#' ffp_diagnostics(fit, level = "constraint")
#'
#' # Compare marginal and joint event probabilities
#' probabilities <- ffp_probability(
#'   fit,
#'   stress = credit_spread > 300,
#'   large_and_stress = redemptions > 0.05 & credit_spread > 300,
#'   severe_and_stress = redemptions > 0.10 & credit_spread > 300
#' )
#'
#' probabilities
#'
#' # Recover the conditional probabilities by dividing each joint
#' # probability by the probability of market stress
#' p <- probabilities$full_confidence
#'
#' p[2] / p[1]
#' p[3] / p[1]
#'
#' # The fund maintains a liquidity reserve equal to 10% of its
#' # net asset value. What is the probability that monthly
#' # redemptions exceed this reserve?
#' ffp_probability(
#'   fit,
#'   liquidity_shortfall = redemptions > 0.10
#' )
#'
#' # Estimate the expected additional liquidity requirement as a
#' # proportion of the fund's initial net asset value
#' ffp_mean(
#'   fit,
#'   additional_liquidity = pmax(redemptions - 0.10, 0)
#' )
view_probability <- function(x, target, given = NULL) {

  call <- rlang::caller_env()

  if (missing(target)) {
    ffp_abort(
      c(
        "{.fn view_probability} requires {.arg target}.",
        "i" = "Supply exactly one probability target per event in {.arg x}."
      ),
      class = "ffp_error_invalid_view",
      call = call
    )
  }

  x     <- rlang::enquo(x)
  given <- rlang::enquo(given)

  validate_view_x_spec(x = x, constructor = "view_probability", call = call)
  target <- validate_probability_target(target = target, call = call)

  if (rlang::quo_is_null(given) || rlang::quo_is_missing(given)) {
    given <- NULL
  }

  new_view_spec(
    method = "probability",
    x = x,
    target = target,
    parameters = list(given = given),
    class = "ffp_view_probability_spec"
  )
}


#' Median view
#'
#' @description
#' Specifies a view on one or more medians of a probability
#' distribution.
#'
#' A median view restricts the probability mass on either side of a
#' specified target, allowing for probability mass at the target itself.
#'
#' @param x <[`data-masking`][rlang::args_data_masking]> A numeric
#'   vector, matrix, data frame, or expression that evaluates to one of
#'   these objects. Each row represents a scenario and each column
#'   represents a feature. All values must be finite.
#'
#' @param target A finite numeric vector specifying the target median
#'   for each feature. Its length must match the number of features in
#'   `x`. Targets are matched to features by position and are never
#'   recycled automatically.
#'
#' @details
#' Let \eqn{X_t} denote the realization of a feature in scenario
#' \eqn{t = 1, \ldots, T}, and let \eqn{\widetilde{p}_t} denote the
#' corresponding full-confidence posterior probability.
#'
#' A value \eqn{m} is an admissible median if:
#'
#' \deqn{
#'   \mathbb{P}_{\widetilde{p}}(X < m) \leq 0.5
#' }
#'
#' and:
#'
#' \deqn{
#'   \mathbb{P}_{\widetilde{p}}(X > m) \leq 0.5
#' }
#'
#' Equivalently, in terms of the cumulative distribution function:
#'
#' \deqn{
#'   F_{\widetilde{p}}(m^-) \leq 0.5
#'   \leq F_{\widetilde{p}}(m)
#' }
#'
#' where \eqn{F_{\widetilde{p}}(m^-)} denotes the probability of
#' observing a value strictly below \eqn{m}, and
#' \eqn{F_{\widetilde{p}}(m)} denotes the probability of observing
#' a value less than or equal to \eqn{m}.
#'
#' A median view is mathematically equivalent to a quantile view
#' specified with `level = 0.50`.
#'
#' @section Constraint formulation:
#' Each median view is translated into two linear inequality
#' constraints on the posterior probabilities:
#'
#' \deqn{
#'   \sum_{t = 1}^{T}
#'   \widetilde{p}_t \mathbf{1}_{\{X_t < m\}}
#'   \leq 0.5
#' }
#'
#' \deqn{
#'   \sum_{t = 1}^{T}
#'   \widetilde{p}_t \mathbf{1}_{\{X_t > m\}}
#'   \leq 0.5
#' }
#'
#' where \eqn{\mathbf{1}_{\{\cdot\}}} denotes the indicator function.
#'
#' Scenarios for which \eqn{X_t = m} contribute to neither inequality.
#' Their probability mass allows both inequalities to hold without
#' necessarily being binding.
#'
#' When no probability mass is assigned to the target, exactly half
#' of the probability mass must lie on either side of the median.
#'
#' For \eqn{K} features, `view_median()` generates \eqn{2K} linear
#' inequality constraints.
#'
#' @section Median views and mean views:
#' The median and the mean describe different aspects of the location
#' of a probability distribution.
#'
#' A mean view with an equality constraint specifies the expected
#' value of a feature:
#'
#' \deqn{
#'   \sum_{t = 1}^{T} \widetilde{p}_t X_t = \mu
#' }
#'
#' Each realization contributes to this constraint according to its
#' magnitude and probability.
#'
#' A median view depends on the position of each realization relative
#' to the target. Changing the magnitude of a realization while
#' keeping it on the same side of the target leaves the corresponding
#' median constraints unchanged.
#'
#' This distinction is particularly relevant for asymmetric
#' distributions, where the mean and the median may differ
#' substantially.
#'
#' A view on the median does not uniquely determine the expected
#' value of a feature.
#'
#' @section Median views and median estimates:
#' In a discrete distribution, multiple values may satisfy the
#' definition of a median. The target does not need to coincide with
#' an observed realization.
#'
#' The median estimator used by [ffp_median()] selects the lower
#' endpoint of the set of admissible medians through the generalized
#' inverse of the cumulative distribution function:
#'
#' \deqn{
#'   Q_{\widetilde{p}}(0.5) =
#'   \inf \left\{
#'     x : F_{\widetilde{p}}(x) \geq 0.5
#'   \right\}
#' }
#'
#' Consequently, the estimated median may differ from the specified
#' target even when both inequality constraints are satisfied.
#' No interpolation between scenario values is performed.
#'
#' Use [ffp_diagnostics()] with `level = "constraint"` to verify
#' whether the underlying inequalities are satisfied.
#'
#' @section Feasibility:
#' Feasibility depends on the available scenarios, the support of the
#' prior distribution, and the other views imposed on the model.
#'
#' A median target outside the range of realizations with positive
#' prior probability is infeasible.
#'
#' When multiple features are supplied, the median constraints are
#' imposed simultaneously on the same posterior probability vector.
#' Individually feasible median views may therefore be jointly
#' infeasible.
#'
#' @return
#' An object of class `ffp_view_median_spec` and `ffp_view_spec`
#' containing the median view specification.
#'
#' @references
#' Meucci, A. (2008). Fully Flexible Views: Theory and Practice.
#' *Risk*, 21(10), 97-102.
#'
#' @seealso
#' [ffp_view()], [view_quantile()], [view_mean()],
#' [ffp_median()], [ffp_probability()], and [ffp_diagnostics()].
#'
#' @export
#'
#' @examples
#' # Example 1: Probability mass at the median
#' # -----------------------------------------------------------------
#' # Consider eight equally likely macroeconomic scenarios for the
#' # next monetary policy meeting.
#' #
#' # An economist believes that the median change in the policy
#' # rate will be zero basis points.
#'
#' scenarios <- data.frame(
#'   rate_change = c(-50, -25, 0, 0, 0, 0, 25, 50)
#' )
#'
#' fit <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform()) |>
#'   ffp_view(
#'     view_median(
#'       rate_change,
#'       target = 0
#'     )
#'   ) |>
#'   ffp_fit()
#'
#' # Evaluate the probabilities of the three policy outcomes.
#' ffp_probability(
#'   fit,
#'   rate_cut = rate_change < 0,
#'   unchanged = rate_change == 0,
#'   rate_hike = rate_change > 0
#' )
#'
#' # Estimate the median change in the policy rate.
#' ffp_median(fit, rate_change)
#'
#' # Inspect the two underlying inequality constraints.
#' ffp_diagnostics(fit, level = "constraint")
#'
#' # The prior assigns a 25% probability to a rate cut, a 50%
#' # probability to an unchanged policy rate, and a 25% probability
#' # to a rate hike.
#' #
#' # Both inequality constraints are satisfied without being binding.
#' # The prior probabilities therefore remain unchanged.
#' #
#' # A median of zero does not require a 50% probability of a rate
#' # cut and a 50% probability of a rate hike.
#'
#'
#' # Example 2: Distressed debt and recovery rates
#' # -----------------------------------------------------------------
#' # A distressed debt fund is considering the purchase of bonds
#' # issued by a company undergoing financial restructuring.
#' #
#' # The bonds currently trade at 45 cents per dollar of face value.
#' #
#' # After reviewing the company's assets, capital structure, and
#' # legal proceedings, the investment team estimates a median
#' # recovery of 60 cents per dollar of face value.
#' #
#' # Does the expected recovery justify the purchase price?
#'
#' scenarios <- data.frame(
#'   recovery = c(0, 5, 10, 20, 30, 60, 65, 70)
#' )
#'
#' purchase_price <- 45
#'
#' fit <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform()) |>
#'   ffp_view(
#'     view_median(
#'       recovery,
#'       target = 60
#'     )
#'   ) |>
#'   ffp_fit()
#'
#' # Examine the probability mass around the recovery target.
#' ffp_probability(
#'   fit,
#'   below_target = recovery < 60,
#'   at_target = recovery == 60,
#'   above_target = recovery > 60
#' )
#'
#' # Under the full-confidence posterior distribution, 50% of the
#' # probability mass lies below the target, approximately 16.67%
#' # lies at the target, and approximately 33.33% lies above it.
#'
#' # Compare expected recoveries.
#' ffp_mean(fit, recovery)
#'
#' # Evaluate the probability of a capital loss.
#' ffp_probability(
#'   fit,
#'   capital_loss = recovery < purchase_price
#' )
#'
#' # Calculate the investment return if the target recovery occurs.
#' 60 / purchase_price - 1
#'
#' # Compare expected investment returns across distributions.
#' ffp_mean(
#'   fit,
#'   investment_return = recovery / purchase_price - 1
#' )
#'
#' # Expected recovery increases from 32.5 to 39 cents per dollar
#' # of face value.
#' #
#' # The probability of a capital loss declines from 62.5% to 50%.
#' #
#' # A recovery of 60 cents would generate a return of 33.33%.
#' # However, the expected investment return remains negative,
#' # increasing from approximately -27.78% to -13.33%.
#' #
#' # The severity of the downside scenarios keeps the expected
#' # recovery below the purchase price despite the favorable
#' # median recovery view.
#'
#' # Verify that the median constraints are satisfied.
#' ffp_diagnostics(fit, level = "constraint")
#'
#' # Every value between 30 and 60 cents is an admissible median
#' # under the theoretical full-confidence posterior distribution.
#' #
#' # This example assumes a single recovery payment and ignores
#' # the time value of money, legal expenses, and transaction costs.
#' # All scenarios and investment assumptions are hypothetical.
view_quantile <- function(x, target, level) {

  call <- rlang::caller_env()

  if (missing(target)) {
    ffp_abort(
      c(
        "{.fn view_quantile} requires {.arg target}.",
        "i" = "Supply exactly one quantile target per feature in {.arg x}."
      ),
      class = "ffp_error_invalid_view",
      call = call
    )
  }

  if (missing(level)) {
    ffp_abort(
      c(
        "{.fn view_quantile} requires {.arg level}.",
        "i" = "Supply a quantile level strictly between 0 and 1."
      ),
      class = c(
        "ffp_error_invalid_view_level",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  x <- rlang::enquo(x)
  validate_view_x_spec(x = x, constructor = "view_quantile", call = call)

  target <- validate_quantile_target(target = target, call = call)
  level  <- resolve_quantile_level(level = level, n_targets = length(target), call = call)

  new_view_spec(
    method = "quantile",
    x = x,
    target = target,
    parameters = list(level = level),
    class = "ffp_view_quantile_spec"
  )
}


#' Median view
#'
#' Creates a view specification on posterior medians.
#'
#' `view_median()` is the median-specific counterpart of [view_quantile()].
#' It uses the discrete quantile definition directly, with quantile level 0.5.
#' No interpolation between scenario values is performed.
#'
#' If `x` resolves to multiple features, `target` must contain exactly one
#' median target per feature. Targets are matched to features by position and
#' are never recycled automatically.
#'
#' @section Discrete median definition:
#'
#' For posterior probabilities \eqn{\tilde p} and median target \eqn{m}, the
#' view requires
#'
#' \deqn{
#'   P_{\tilde p}(X < m) \le 0.5
#'   \quad\text{and}\quad
#'   P_{\tilde p}(X > m) \le 0.5.
#' }
#'
#' Equivalently, \eqn{m} belongs to the set of posterior medians. Because the
#' scenario distribution is discrete, one median target generates two
#' mathematical constraints.
#'
#' @param x <[`data-masking`][rlang::args_data_masking]> A numeric scenario
#'   feature or expression. It may resolve to a vector or a rectangular panel
#'   with one row per scenario.
#' @param target A finite numeric vector containing exactly one median target
#'   per feature in `x`.
#'
#' @return An object of class `ffp_view_median_spec` and `ffp_view_spec`.
#'
#' @references
#' Meucci, A. (2008). Fully Flexible Views: Theory and Practice.
#'
#' @seealso [ffp_view()], [view_quantile()], [view_mean()]
#'
#' @export
#'
#' @examples
#' scenarios <- data.frame(
#'   equity = c(-0.08, -0.03, 0.01, 0.04, 0.06),
#'   inflation = c(0.02, 0.03, 0.035, 0.045, 0.05)
#' )
#'
#' # A median view on one scenario variable
#' view_median(
#'   x = equity,
#'   target = 0.01
#' )
#'
#' # Views can act on arbitrary numeric transformations
#' view_median(
#'   x = equity - inflation,
#'   target = -0.02
#' )
#'
#' # Multiple features require one explicit target per feature
#' view_median(
#'   x = scenarios,
#'   target = c(0.01, 0.035)
#' )
view_median <- function(x, target) {

  call <- rlang::caller_env()

  if (missing(target)) {
    ffp_abort(
      c(
        "{.fn view_median} requires {.arg target}.",
        "i" = "Supply exactly one median target per feature in {.arg x}."
      ),
      class = "ffp_error_invalid_view",
      call = call
    )
  }

  x <- rlang::enquo(x)
  validate_view_x_spec(x = x, constructor = "view_median", call = call)
  target <- validate_median_target(target = target, call = call)

  new_view_spec(
    method = "median",
    x = x,
    target = target,
    parameters = list(),
    class = "ffp_view_median_spec"
  )
}


#' Ranking view
#'
#' Creates a view specification that constrains the relative ordering
#' of expected values under the full-confidence posterior distribution.
#'
#' Ranking views are useful when an analyst has expectations about
#' the relative performance of several variables but does not wish
#' to specify their individual expected values.
#'
#' @section Mathematical definition:
#'
#' Let \eqn{X_1, \ldots, X_K} denote the selected variables in the
#' requested ranking order and \eqn{\widetilde{\mathbf{p}}} the
#' full-confidence posterior probability vector.
#'
#' The ranking view imposes the following ordering:
#'
#' \deqn{
#'   \mathbb{E}_{\widetilde{p}}[X_1]
#'   \geq \mathbb{E}_{\widetilde{p}}[X_2]
#'   \geq \cdots \geq
#'   \mathbb{E}_{\widetilde{p}}[X_K]
#' }
#'
#' Let \eqn{X_{t,k}} denote the realization of variable \eqn{k} in
#' scenario \eqn{t}. The ranking is implemented through differences
#' between adjacent variables:
#'
#' \deqn{
#'   \sum_{t=1}^{T}
#'   \widetilde{p}_t
#'   \left(X_{t,k} - X_{t,k+1}\right)
#'   \geq 0
#'   \qquad k = 1, \ldots, K-1
#' }
#'
#' Consequently, a ranking of \eqn{K} variables generates
#' \eqn{K-1} linear inequality constraints.
#'
#' @section Interpreting the ranking:
#'
#' The ranking applies to expected values. It does not require the
#' specified ordering to hold in every scenario or with any particular
#' probability.
#'
#' To express a view on the probability that one variable exceeds
#' another, see [view_probability()].
#'
#' The inequalities are weak, allowing two or more variables to have
#' identical posterior means. No minimum difference between adjacent
#' expected values is imposed.
#'
#' When the prior violates a ranking constraint, the minimum relative
#' entropy solution may place the corresponding expected values on
#' the constraint boundary. Consequently, two variables may have
#' identical posterior means even
#' when one is ranked above the other.
#'
#' If the prior already satisfies all specified constraints, its
#' probabilities remain unchanged.
#'
#' @section Choosing the ranking order:
#'
#' `order` explicitly determines which variables participate in the
#' ranking, from the highest to the lowest expected value.
#'
#' A character vector selects and orders variables by name. This requires
#' named features and may select a subset of the available variables.
#'
#' A numeric vector selects and orders variables by one-based column
#' position. Positions must be finite positive whole numbers.
#'
#' At least two distinct variables must participate in the ranking.
#' Each variable may appear only once.
#'
#' Variables omitted from `order` are not directly constrained.
#' Their posterior means may nevertheless change as scenario
#' probabilities are adjusted.
#'
#' @param x <[`data-masking`][rlang::args_data_masking]> A scenario
#'   variable or expression resolving to a rectangular panel with at
#'   least two features. Selected features must contain finite numeric
#'   values with one observation per scenario.
#' @param order A character vector of feature names or a numeric vector
#'   of one-based column positions, supplied in descending order of
#'   expected values.
#'
#' @return An object of class `ffp_view_rank_spec` and `ffp_view_spec`.
#'
#' @seealso [ffp_view()], [view_mean()], [view_probability()],
#'   [ffp_mean()]
#'
#' @references
#' Meucci, A. (2008). Fully Flexible Views: Theory and Practice.
#'
#' @export
#'
#' @examples
#' # Defensive versus cyclical sectors
#' # ----------------------------------------
#'
#' # An equity portfolio manager expects defensive sectors to perform
#' # at least as well as cyclical sectors as economic conditions weaken.
#' #
#' # Consider six hypothetical monthly return scenarios.
#' returns <- data.frame(
#'   defensive = c(-0.01, -0.02, 0.01, 0.02, 0.03, 0.03),
#'   cyclical = c(-0.07, -0.08, 0.05, 0.06, 0.07, 0.07)
#' )
#'
#' model <- ffp_model(returns) |>
#'   ffp_prior(prior_uniform())
#'
#' # Specify a relative ranking without imposing individual
#' # expected return targets
#' fit <- model |>
#'   ffp_view(
#'     view_rank(
#'       x = returns,
#'       order = c("defensive", "cyclical")
#'     )
#'   ) |>
#'   ffp_fit()
#' fit
#'
#' # Compare expected sector returns and their differential
#' ffp_mean(
#'   fit,
#'   defensive,
#'   cyclical,
#'   relative_return = defensive - cyclical
#' )
#'
#' # What is the probability that defensive sectors outperform
#' # cyclical sectors?
#' ffp_probability(
#'   fit,
#'   defensive_outperformance = defensive > cyclical
#' )
#'
#' # The ranking constraint is satisfied with equal posterior means,
#' # even though defensive sectors outperform cyclical sectors in
#' # less than half of the posterior probability mass.
#'
#'
#' # Implied volatility skew
#' # ----------------------------------------
#'
#' # An options trading desk expects increased demand for downside
#' # protection to produce a downward-sloping implied volatility skew.
#' #
#' # Consider six hypothetical scenarios for future annualized implied
#' # volatilities of 25-delta puts, at-the-money options, and 25-delta
#' # calls on the same equity index, all with the same time to maturity.
#' volatility <- data.frame(
#'   put_25d = c(0.32, 0.28, 0.24, 0.18, 0.15, 0.14),
#'   atm = c(0.26, 0.24, 0.22, 0.21, 0.20, 0.18),
#'   call_25d = c(0.22, 0.21, 0.20, 0.24, 0.26, 0.25)
#' )
#'
#' # Rank expected implied volatilities by column position
#' fit <- ffp_model(volatility) |>
#'   ffp_prior(prior_uniform()) |>
#'   ffp_view(
#'     view_rank(
#'       x = volatility,
#'       order = c(1, 2, 3)
#'     )
#'   ) |>
#'   ffp_fit()
#' fit
#'
#' # Inspect the two inequality constraints
#' ffp_diagnostics(fit, level = "constraint")
#'
#' # Examine expected implied volatilities and their spreads
#' # relative to at-the-money implied volatility
#' ffp_mean(
#'   fit,
#'   put_25d,
#'   atm,
#'   call_25d,
#'   downside_skew = put_25d - atm,
#'   upside_skew = call_25d - atm
#' )
#'
#' # Compute the expected 25-delta risk reversal, defined as
#' # call implied volatility minus put implied volatility
#' ffp_mean(
#'   fit,
#'   risk_reversal = call_25d - put_25d
#' )
view_rank <- function(x, order) {

  call <- rlang::caller_env()

  if (missing(order)) {
    ffp_abort(
      c(
        "{.fn view_rank} requires {.arg order}.",
        "i" = paste0(
          "Explicitly supply at least two feature names or one-based ",
          "feature positions in the expected ranking order."
        )
      ),
      class = c(
        "ffp_error_invalid_view_order",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  x <- rlang::enquo(x)
  validate_view_x_spec(x = x, constructor = "view_rank", call = call)
  order <- validate_rank_order_spec(order = order, call = call)

  new_view_spec(
    method = "rank",
    x = x,
    target = NULL,
    parameters = list(order = order),
    class = "ffp_view_rank_spec"
  )
}


#' Volatility view
#'
#' Creates a view specification on the volatility of one or more scenario
#' variables using the prior mean as a reference.
#'
#' Volatility is measured as the probability-weighted standard deviation
#' of the underlying variable.
#'
#' @section Mathematical definition:
#'
#' Let \eqn{X_t} denote the realization of a variable in scenario
#' \eqn{t}, \eqn{p_t} its prior probability, and
#' \eqn{\widetilde{p}_t} its full-confidence posterior probability.
#'
#' Given \eqn{T} scenarios, the prior mean is:
#'
#' \deqn{
#'   \mu_{\mathrm{prior}} =
#'   \sum_{t=1}^{T} p_t X_t
#' }
#'
#' Following Meucci (2008), a volatility target \eqn{s} is expressed
#' as a constraint on the second raw moment:
#'
#' \deqn{
#'   \sum_{t=1}^{T} \widetilde{p}_t X_t^2 =
#'   \mu_{\mathrm{prior}}^2 + s^2
#' }
#'
#' Using the prior mean as a reference preserves the linearity of the
#' constraint in the posterior probabilities.
#'
#' When multiple variables are supplied, each variable generates a
#' separate equality constraint using its own prior mean and volatility
#' target.
#'
#' @section Realized posterior volatility:
#'
#' The posterior mean remains free to change unless explicitly
#' constrained with [view_mean()].
#'
#' Let \eqn{\mu_{\mathrm{full}}} denote the mean under the
#' full-confidence posterior distribution:
#'
#' \deqn{
#'   \mu_{\mathrm{full}} =
#'   \sum_{t=1}^{T} \widetilde{p}_t X_t
#' }
#'
#' The realized posterior volatility is:
#'
#' \deqn{
#'   \sigma_{\mathrm{full}} =
#'   \sqrt{
#'     \sum_{t=1}^{T} \widetilde{p}_t X_t^2
#'     - \mu_{\mathrm{full}}^2
#'   }
#' }
#'
#' When the second raw moment constraint is satisfied, substituting
#' the targeted second moment gives:
#'
#' \deqn{
#'   \sigma_{\mathrm{full}} =
#'   \sqrt{
#'     s^2 + \mu_{\mathrm{prior}}^2 - \mu_{\mathrm{full}}^2
#'   }
#' }
#'
#' Consequently, the realized posterior volatility may differ from
#' the specified target whenever the squared mean changes after
#' Entropy Pooling.
#'
#' To preserve the prior mean and obtain the specified posterior
#' volatility, an additional [view_mean()] constraint can be imposed
#' using the prior mean as its target, provided that both constraints
#' are jointly feasible.
#'
#' [ffp_diagnostics()] evaluates the second raw moment constraint.
#' Use [ffp_volatility()] to inspect the realized posterior volatility
#' and [ffp_mean()] to examine changes in the mean.
#'
#' @section Units and frequency:
#'
#' Volatility targets must be expressed in the same units and at the
#' same frequency as the underlying scenario variables.
#'
#' No automatic annualization or frequency conversion is performed.
#' When returns are expressed in decimal units, a volatility of 5%
#' is specified as `target = 0.05`.
#'
#' A volatility view with target \eqn{s} is equivalent to a variance
#' view with target \eqn{s^2}.
#'
#' @section Derived exposures:
#'
#' Volatility views can be applied to numerical transformations of
#' scenario variables, including portfolio returns, return spreads,
#' and other derived financial exposures.
#'
#' A view on the volatility of a derived exposure does not require
#' separate volatility targets for its underlying variables. Conversely,
#' imposing volatility targets on individual variables
#' does not directly determine the volatility of their combinations,
#' which also depends on the relationships between those variables.
#'
#' @section Target feasibility:
#'
#' Volatility targets must be finite and nonnegative. The implied second
#' raw moment must lie within the range of squared feature values
#' associated with positive prior probabilities.
#'
#' When multiple constraints are imposed, their targets must also
#' be jointly feasible.
#'
#' @param x <[`data-masking`][rlang::args_data_masking]> A numeric
#'   scenario variable or expression. It must resolve to a numeric vector
#'   or a rectangular panel of finite numeric values with one row per
#'   scenario. External observations must follow the same order as the
#'   model scenarios.
#' @param target A finite, nonnegative numeric vector containing exactly
#'   one volatility target per feature in `x`. Targets are matched by
#'   position and are never recycled.
#'
#' @return An object of class `ffp_view_volatility_spec` and
#'   `ffp_view_spec`.
#'
#' @seealso [ffp_view()], [view_mean()], [view_variance()],
#'   [view_covariance()], [view_correlation()], [ffp_volatility()],
#'   [ffp_diagnostics()]
#'
#' @references
#' Meucci, A. (2008). Fully Flexible Views: Theory and Practice.
#'
#' @export
#'
#' @examples
#' # Multi-asset portfolio stress testing
#' # ----------------------------------------
#'
#' # A portfolio manager holds a balanced portfolio invested
#' # 60% in stocks and 40% in government bonds.
#' #
#' # Consider six hypothetical monthly return scenarios.
#' scenarios <- data.frame(
#'   stocks = c(-0.02, 0.02, -0.06, 0.06, -0.08, 0.08),
#'   bonds = c(0.01, -0.01, 0.02, -0.02, -0.05, 0.05)
#' )
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # The risk department expects monthly volatility to increase
#' # to 6.5% for stocks and 4% for government bonds.
#' fit <- model |>
#'   ffp_view(
#'     view_volatility(
#'       x = cbind(stocks, bonds),
#'       target = c(0.065, 0.04)
#'     )
#'   ) |>
#'   ffp_fit()
#' fit
#'
#' # How does the simultaneous increase in individual asset
#' # volatilities affect the volatility of the balanced portfolio?
#' ffp_volatility(
#'   fit,
#'   stocks,
#'   bonds,
#'   balanced = 0.60 * stocks + 0.40 * bonds
#' )
#'
#' # Examine the implications for stock-bond correlation,
#' # which was not explicitly constrained
#' ffp_correlation(fit, stocks, bonds)
#'
#' # Inspect the two underlying second raw moment constraints
#' ffp_diagnostics(fit, level = "constraint")
#'
#' # Tracking error and active management
#' # ----------------------------------------
#'
#' # An active portfolio manager wants to assess the implications
#' # of a reduction in monthly tracking error.
#' #
#' # Tracking error is the standard deviation of portfolio returns
#' # in excess of benchmark returns.
#' scenarios <- data.frame(
#'   portfolio = c(-0.08, -0.04, -0.02, 0.02, 0.04, 0.08),
#'   benchmark = c(-0.05, -0.03, -0.015, 0.015, 0.03, 0.05)
#' )
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Specify a monthly tracking error target of 1%
#' fit <- model |>
#'   ffp_view(
#'     view_volatility(
#'       portfolio - benchmark,
#'       target = 0.01
#'     )
#'   ) |>
#'   ffp_fit()
#'
#' # Compare absolute and relative risk across distributions
#' ffp_volatility(
#'   fit,
#'   portfolio,
#'   benchmark,
#'   tracking_error = portfolio - benchmark
#' )
#'
#' # What is the probability of underperforming the benchmark
#' # by more than 2 percentage points in a month?
#' ffp_probability(
#'   fit,
#'   material_underperformance = portfolio - benchmark < -0.02
#' )
#'
#' # The view changes the probabilities assigned to the existing
#' # return scenarios while leaving portfolio holdings unchanged.
view_volatility <- function(x, target) {

  call <- rlang::caller_env()

  if (missing(target)) {
    ffp_abort(
      c(
        "{.fn view_volatility} requires {.arg target}.",
        "i" = paste0("Supply exactly one volatility target per feature in {.arg x}.")
      ),
      class = "ffp_error_invalid_view",
      call = call
    )
  }

  x <- rlang::enquo(x)
  validate_view_x_spec(x = x, constructor = "view_volatility", call = call)
  target <- validate_volatility_target(target = target, call = call)

  new_view_spec(
    method = "volatility",
    x = x,
    target = target,
    parameters = list(),
    class = "ffp_view_volatility_spec"
  )
}


# Attach views ------------------------------------------------------------

#' Add views to an FFP model
#'
#' Adds one or more views to an [ffp_model], expressing expectations
#' about scenario variables, events or their dependence structure.
#'
#' Views can describe expected returns, event probabilities, volatility,
#' correlations, quantiles, or more general distributional characteristics.
#' They can also be expressed in terms of transformations of scenario
#' variables, such as portfolio returns or derivative payoffs.
#'
#' A prior must be specified with [ffp_prior()] before views are added.
#'
#' Adding views does not change the prior probabilities. The views are
#' incorporated into a posterior distribution when [ffp_fit()] solves
#' the Entropy Pooling problem.
#'
#' Views are cumulative. Adding a new view preserves all views previously
#' attached to the model.
#'
#' @section Evaluation of views:
#'
#' View expressions are evaluated against the model scenario variables
#' and the environment in which each view was created.
#'
#' External variables must be aligned with the model scenarios by
#' position. No matching by names or dates is performed.
#'
#' Once a view is attached, the evaluated feature values are stored in
#' the model. Subsequent changes to objects in the calling environment
#' do not affect previously attached views.
#'
#' @param model An [ffp_model] with prior probabilities already specified
#'   by [ffp_prior()].
#' @param ... One or more `ffp_view_spec` objects created by functions
#'   such as [view_mean()], [view_probability()], [view_quantile()],
#'   [view_median()], [view_rank()], [view_volatility()],
#'   [view_variance()], [view_covariance()], [view_correlation()],
#'   [view_marginal_distribution()], [view_joint_distribution()] or
#'   [view_copula()].
#'
#' @return The updated [ffp_model] containing the newly attached views
#'   and any previously specified views.
#'
#' @seealso [ffp_model()], [ffp_prior()], [ffp_fit()],
#'   [ffp_opinion_pooling()]
#'
#' @export
#'
#' @examples
#' # Consider eight hypothetical macroeconomic scenarios for the next year.
#' # GDP growth and corporate bond returns are expressed in decimal units,
#' # and credit spreads are expressed in basis points.
#' scenarios <- data.frame(
#'   gdp_growth = c(-0.04, -0.02, -0.01, 0.01, 0.02, 0.03, 0.04, 0.05),
#'   credit_spread = c(600, 450, 320, 250, 200, 150, 120, 100),
#'   corporate_bonds = c(-0.15, -0.08, -0.03, 0.01, 0.04, 0.06, 0.08, 0.10)
#' )
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # A credit analyst assigns a 30% probability to an economic contraction
#' # and expects corporate bonds to return 2% over the next year.
#' model <- model |>
#'   ffp_view(
#'     view_probability(gdp_growth < 0, target = 0.30),
#'     view_mean(corporate_bonds, target = 0.02)
#'   )
#' model
#'
#' # The risk department uses a proprietary credit risk model to estimate
#' # loan portfolio losses under the same macroeconomic scenarios.
#' # Losses are expressed in millions of US dollars.
#' loan_losses <- c(12, 8, 5, 3, 2, 1.5, 1, 0.5)
#'
#' # The risk department assigns a 15% probability to annual losses
#' # exceeding USD 5 million.
#' model <- model |>
#'   ffp_view(
#'     view_probability(loan_losses > 5, target = 0.15)
#'   )
#'
#' # All three views are now attached to the model
#' model
#'
#' # The probabilities remain unchanged until fitting
#' model$prior
ffp_view <- function(model, ...) {

  call <- rlang::caller_env()

  validate_ffp_model(model = model, call = call)
  validate_model_prior_for_views(model = model, call = call)

  views <- unname(rlang::list2(...))
  validate_view_collection(views = views, call = call)

  for (view in views) {
    bound_view <- bind_view(view = view, model = model, call = call)
    model$views[[length(model$views) + 1L]] <- bound_view
  }

  model

}


# Bound-view constructors -------------------------------------------------

new_bound_view <- function(method, features, target, parameters = list(), metadata = list(), class) {

  structure(
    list(
      method     = method,
      features   = features,
      target     = target,
      parameters = parameters,
      metadata   = metadata
    ),
    class = c(class, "ffp_view")
  )
}


# View binding ------------------------------------------------------------

#' @noRd
bind_view <- function(view, model, call = rlang::caller_env()) {
  UseMethod("bind_view")
}


#' @exportS3Method
#' @noRd
bind_view.ffp_view_mean_spec <- function(view, model, call = rlang::caller_env()) {

  features <- resolve_view_features(expression = view$x, model = model, arg = "x", call = call)

  validate_mean_features(features = features, call = call)
  validate_target_feature_compatibility(target = view$target, features = features, call = call)

  new_bound_view(
    method = "mean",
    features = features,
    target = view$target,
    parameters = list(),
    metadata = list(expression = compact_view_label(view$x)),
    class = "ffp_view_mean"
  )
}


#' @exportS3Method
#' @noRd
bind_view.ffp_view_probability_spec <- function(view, model, call = rlang::caller_env()) {

  features <- resolve_view_features(expression = view$x, model = model, arg = "x", call = call)

  validate_probability_features(features = features, arg = "x", call = call)
  validate_target_feature_compatibility(target = view$target, features = features, call = call)

  given            <- NULL
  given_expression <- NULL

  if (!is.null(view$parameters$given)) {

    given <- resolve_view_features(expression = view$parameters$given, model = model, arg = "given", call = call)

    validate_probability_features(features = given, arg = "given", call = call)
    validate_single_conditioning_event(features = given, call = call)
    validate_positive_conditioning_probability(features = given, model = model, call = call)
    validate_conditional_probability_support(features = features, given = given, target = view$target, prior = model$prior, call = call)

    given_expression <- compact_view_label(view$parameters$given)

  }

  new_bound_view(
    method = "probability",
    features = features,
    target = view$target,
    parameters = list(
      given = given
    ),
    metadata = list(expression = compact_view_label(view$x), given_expression = given_expression),
    class = "ffp_view_probability"
  )
}


#' @exportS3Method
#' @noRd
bind_view.ffp_view_quantile_spec <- function(view, model, call = rlang::caller_env()) {

  features <- resolve_view_features(expression = view$x, model = model, arg = "x", call = call)

  validate_quantile_features(features = features, call = call)
  validate_target_feature_compatibility(target = view$target, features = features, call = call)

  new_bound_view(
    method = "quantile",
    features = features,
    target = view$target,
    parameters = list(
      level = view$parameters$level
    ),
    metadata = list(expression = compact_view_label(view$x)),
    class = "ffp_view_quantile"
  )
}

#' @exportS3Method
#' @noRd
bind_view.ffp_view_median_spec <- function(view, model, call = rlang::caller_env()) {

  features <- resolve_view_features(expression = view$x, model = model, arg = "x", call = call)

  validate_median_features(features = features, call = call)
  validate_target_feature_compatibility(target = view$target, features = features, call = call)

  new_bound_view(
    method = "median",
    features = features,
    target = view$target,
    parameters = list(),
    metadata = list(expression = compact_view_label(view$x)),
    class = "ffp_view_median"
  )
}


#' @exportS3Method
#' @noRd
bind_view.ffp_view_rank_spec <- function(view, model, call = rlang::caller_env()) {

  features <- resolve_view_features(expression = view$x, model = model, arg = "x", call = call)
  indices  <- resolve_rank_order(order = view$parameters$order, features = features, call = call)
  features <- subset_rank_features(features = features, indices = indices)

  validate_rank_features(features = features, call = call)

  new_bound_view(
    method = "rank",
    features = features,
    target = NULL,
    parameters = list(),
    metadata = list(expression = compact_view_label(view$x)),
    class = "ffp_view_rank"
  )
}


#' @exportS3Method
#' @noRd
bind_view.ffp_view_volatility_spec <- function(view, model, call = rlang::caller_env()) {

  features <- resolve_view_features(expression = view$x, model = model, arg = "x", call = call)

  validate_volatility_features(features = features, call = call)
  validate_target_feature_compatibility(target = view$target, features = features, call = call)

  new_bound_view(
    method = "volatility",
    features = features,
    target = view$target,
    parameters = list(),
    metadata = list(expression = compact_view_label(view$x)),
    class = "ffp_view_volatility"
  )
}



#' @exportS3Method
#' @noRd
bind_view.ffp_view_spec <- function(view, model, call = rlang::caller_env()) {

  ffp_abort(
    c(
      "Unsupported view specification.",
      "x" = paste0("No binding method is available for class `", class(view)[[1]], "`.")
    ),
    class = "ffp_error_invalid_view",
    call = call
  )
}


#' @exportS3Method
#' @noRd
bind_view.default <- function(view, model, call = rlang::caller_env()) {
  ffp_abort(
    c(
      "Unsupported view specification.",
      "x" = "{.arg view} must inherit from {.cls ffp_view_spec}."
    ),
    class = "ffp_error_invalid_view",
    call = call
  )
}


# Feature resolution ------------------------------------------------------

resolve_view_features <- function(expression, model, arg, call = rlang::caller_env()) {

  data  <- scenario_data_mask(model$scenarios)
  label <- compact_view_label(expression)

  values <- tryCatch(
    rlang::eval_tidy(expression, data = data),
    error = function(error) {
      ffp_abort(
        c(
          paste0("Failed to evaluate {.arg ", arg, "} for the view."),
          "x" = paste0("Could not evaluate: ", label),
          "i" = paste0(
            "View expressions are evaluated against the scenario variables ",
            "and the environment in which the view was created."
          )
        ),
        class = c(
          "ffp_error_invalid_view_expression",
          "ffp_error_invalid_view"
        ),
        parent = error,
        call = call
      )
    }
  )

  as_scenario_features(
    x = values,
    n_scenarios = scenario_count(model$scenarios),
    arg = arg,
    expression_label = label,
    call = call
  )
}

normalize_distribution_features <- function(features, arg = "x", call = rlang::caller_env()) {

  values <- strip_distribution_temporal_column(x = features$values, arg = arg, call = call)

  if (identical(values, features$values)) {
    return(features)
  }

  new_ffp_feature_set(values = values, feature_names = names(values), source_class = features$source_class)
}



# Scenario-feature interface ---------------------------------------------

new_ffp_feature_set <- function(values, feature_names = NULL, source_class = NULL) {
  structure(
    list(values = values, names = feature_names, source_class = source_class),
    class = "ffp_feature_set"
  )
}


#' @noRd
as_scenario_features <- function(x, n_scenarios, arg = "x", expression_label = NULL, call = rlang::caller_env()) {
  UseMethod("as_scenario_features")
}


#' @exportS3Method
#' @noRd
as_scenario_features.matrix <- function(x, n_scenarios, arg = "x", expression_label = NULL, call = rlang::caller_env()) {

  features <- new_ffp_feature_set(values = x, feature_names = colnames(x), source_class = first_class(x))
  validate_feature_set(features = features, n_scenarios = n_scenarios, arg = arg, expression_label = expression_label, call = call)

  features
}


#' @exportS3Method
#' @noRd
as_scenario_features.array <- function(x, n_scenarios, arg = "x", expression_label = NULL, call = rlang::caller_env()) {

  if (length(dim(x)) > 2L) {
    ffp_abort(
      c(
        paste0("{.arg ", arg, "} must have at most two dimensions."),
        "x" = "Arrays with more than two dimensions are not supported.",
        "i" = "Rows must correspond to model scenarios."
      ),
      class = c(
        "ffp_error_invalid_view_features",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  as_scenario_features.matrix(
    x = as.matrix(x),
    n_scenarios = n_scenarios,
    arg = arg,
    expression_label = expression_label,
    call = call
  )

}


#' @exportS3Method
#' @noRd
as_scenario_features.data.frame <- function(x, n_scenarios, arg = "x", expression_label = NULL, call = rlang::caller_env()) {

  list_columns <- vapply(x, is.list,logical(1))

  if (any(list_columns)) {
    column_names <- names(x)[list_columns]
    column_names <- paste0("`", column_names, "`", collapse = ", ")

    ffp_abort(
      c(
        paste0("{.arg ", arg, "} must not contain list-columns."),
        "x" = paste0("Found list-column(s): ", column_names, "."),
        "i" = "Each feature must be stored in an atomic column."
      ),
      class = c(
        "ffp_error_invalid_view_features",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  features <- new_ffp_feature_set(values = x, feature_names = names(x), source_class = first_class(x))
  validate_feature_set(features = features, n_scenarios = n_scenarios, arg = arg, expression_label = expression_label, call = call)

  features
}


#' @exportS3Method
#' @noRd
as_scenario_features.xts <- function(x, n_scenarios, arg = "x", expression_label = NULL, call = rlang::caller_env()) {

  values   <- as.matrix(x)
  features <- new_ffp_feature_set(values = values, feature_names = colnames(values), source_class = first_class(x))

  validate_feature_set(features = features, n_scenarios = n_scenarios, arg = arg, expression_label = expression_label, call = call)

  features
}


#' @exportS3Method
#' @noRd
as_scenario_features.ts <- function(x, n_scenarios, arg = "x", expression_label = NULL, call = rlang::caller_env()) {

  values        <- if (is.null(dim(x))) as.vector(x) else as.matrix(x)
  feature_names <- if (is.null(dim(values))) NULL else colnames(values)

  features <- new_ffp_feature_set(values = values, feature_names = feature_names, source_class = first_class(x))

  validate_feature_set(features = features, n_scenarios = n_scenarios, arg = arg, expression_label = expression_label, call = call)

  features

}


#' @exportS3Method
#' @noRd
as_scenario_features.default <- function(x, n_scenarios, arg = "x", expression_label = NULL, call = rlang::caller_env()) {

  if (is.atomic(x) && is.null(dim(x))) {
    features <- new_ffp_feature_set(values = x, feature_names = NULL, source_class = first_class(x))
    validate_feature_set(features = features, n_scenarios = n_scenarios, arg = arg, expression_label = expression_label, call = call)
    return(features)
  }

  ffp_abort(
    c(
      paste0("Unsupported feature input in {.arg ", arg, "}."),
      "x" = paste0(
        "Received an object of class `",
        first_class(x),
        "`."
      ),
      "i" = paste0(
        "Use an atomic vector, matrix, data frame, tibble, {.cls ts}, ",
        "{.cls mts}, or {.cls xts} object with one row per scenario."
      )
    ),
    class = c(
      "ffp_error_invalid_view_features",
      "ffp_error_invalid_view"
    ),
    call = call
  )

}


feature_count <- function(x) {
  values <- x$values
  if (is.atomic(values) && is.null(dim(values))) return(1L)
  NCOL(values)
}

feature_observation_count <- function(x) NROW(x$values)

feature_column <- function(x, i = 1L) {

  values <- x$values

  if (is.atomic(values) && is.null(dim(values))) {
    return(unname(values))
  }

  if (inherits(values, "data.frame")) {
    return(unname(values[[i]]))
  }

  unname(values[, i])
}

distribution_target_count <- function(target) {
  if (is.null(dim(target))) {
    return(1L)
  }
  as.integer(NCOL(target))
}

distribution_target_observation_count <- function(target) {
  as.integer(NROW(target))
}

# View validation ---------------------------------------------------------

validate_view_x_spec <- function(x, constructor, call = rlang::caller_env()) {

  if (rlang::quo_is_missing(x)) {
    ffp_abort(
      c(
        paste0("{.fn ", constructor, "} requires {.arg x}."),
        "i" = "Supply a scenario feature or expression defining the view."
      ),
      class = "ffp_error_invalid_view",
      call = call
    )
  }

  invisible(x)
}


validate_mean_target <- function(target, call = rlang::caller_env()) {
  validate_numeric_view_target(target = target, call = call)
  target
}

validate_quantile_target <- function(target, call = rlang::caller_env()) {
  validate_numeric_view_target(target = target, call = call)
  target
}

resolve_quantile_level <- function(level, n_targets, call = rlang::caller_env()) {

  if (!is.numeric(level) || !is.null(dim(level))) {
    ffp_abort(
      c(
        "{.arg level} must be a numeric vector.",
        "i" = "Supply one common level or exactly one level per target."
      ),
      class = c(
        "ffp_error_invalid_view_level",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (length(level) == 0L) {
    ffp_abort(
      "{.arg level} must contain at least one value.",
      class = c(
        "ffp_error_invalid_view_level",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (anyNA(level)) {
    ffp_abort(
      c(
        "{.arg level} must not contain missing values.",
        "x" = "Found at least one {.val NA} or {.val NaN} value."
      ),
      class = c(
        "ffp_error_invalid_view_level",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (any(!is.finite(level))) {
    ffp_abort(
      c(
        "{.arg level} must contain only finite values.",
        "x" = "Found at least one {.val Inf} or {.val -Inf} value."
      ),
      class = c(
        "ffp_error_invalid_view_level",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (any(level <= 0 | level >= 1)) {
    ffp_abort(
      c(
        "{.arg level} must be strictly between 0 and 1.",
        "i" = "Values 0 and 1 correspond to support extremes, not interior quantiles."
      ),
      class = c(
        "ffp_error_invalid_view_level",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (!(length(level) %in% c(1L, n_targets))) {
    ffp_abort(
      c(
        "{.arg level} must contain one common level or one value per target.",
        "x" = paste0(
          "Received ",
          length(level),
          " level value(s) for ",
          n_targets,
          " target value(s)."
        ),
        "i" = paste0(
          "A scalar {.arg level} applies the same quantile level to every ",
          "target; otherwise the sizes must match exactly."
        )
      ),
      class = c(
        "ffp_error_invalid_view_level",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (length(level) == 1L) {
    level <- rep(level, n_targets)
  }

  unname(as.double(level))
}


validate_median_target <- function(target, call = rlang::caller_env()) {
  validate_numeric_view_target(target = target, call = call)
  target
}

validate_rank_order_spec <- function(order, call = rlang::caller_env()) {

  if (is.character(order)) {
    if (length(order) < 2L) {
      ffp_abort(
        c(
          "{.arg order} must identify at least two features.",
          "i" = "Supply at least two distinct feature names."
        ),
        class = c(
          "ffp_error_invalid_view_order",
          "ffp_error_invalid_view"
        ),
        call = call
      )
    }

    if (anyNA(order) || any(!nzchar(order))) {
      ffp_abort(
        c(
          "Character {.arg order} values must be complete feature names.",
          "x" = "Missing or empty names are not supported."
        ),
        class = c(
          "ffp_error_invalid_view_order",
          "ffp_error_invalid_view"
        ),
        call = call
      )
    }

    if (anyDuplicated(order)) {
      ffp_abort(
        c(
          "{.arg order} must not contain duplicated features.",
          "i" = "Each feature may appear only once in a ranking."
        ),
        class = c(
          "ffp_error_invalid_view_order",
          "ffp_error_invalid_view"
        ),
        call = call
      )
    }

    return(unname(order))
  }

  if (is.numeric(order) && is.null(dim(order))) {
    if (length(order) < 2L) {
      ffp_abort(
        c(
          "{.arg order} must identify at least two features.",
          "i" = "Supply at least two distinct feature positions."
        ),
        class = c(
          "ffp_error_invalid_view_order",
          "ffp_error_invalid_view"
        ),
        call = call
      )
    }

    if (anyNA(order) || any(!is.finite(order))) {
      ffp_abort(
        "Numeric {.arg order} values must be finite and non-missing.",
        class = c(
          "ffp_error_invalid_view_order",
          "ffp_error_invalid_view"
        ),
        call = call
      )
    }

    if (any(order < 1 | order != floor(order))) {
      ffp_abort(
        c(
          "Numeric {.arg order} values must be positive whole numbers.",
          "i" = "Feature positions use one-based indexing."
        ),
        class = c(
          "ffp_error_invalid_view_order",
          "ffp_error_invalid_view"
        ),
        call = call
      )
    }

    if (anyDuplicated(order)) {
      ffp_abort(
        c(
          "{.arg order} must not contain duplicated features.",
          "i" = "Each feature may appear only once in a ranking."
        ),
        class = c(
          "ffp_error_invalid_view_order",
          "ffp_error_invalid_view"
        ),
        call = call
      )
    }

    return(as.integer(order))
  }

  ffp_abort(
    c(
      "{.arg order} must be a character vector or a numeric vector.",
      "i" = "Use feature names or one-based feature positions."
    ),
    class = c(
      "ffp_error_invalid_view_order",
      "ffp_error_invalid_view"
    ),
    call = call
  )
}


validate_probability_target <- function(target, call = rlang::caller_env()) {
  validate_numeric_view_target(target = target, call = call)
  if (any(target < 0 | target > 1)) {
    ffp_abort(
      c(
        "{.arg target} must contain probabilities between 0 and 1.",
        "i" = "Use decimal probabilities, such as 0.25 for 25 percent."
      ),
      class = c(
        "ffp_error_invalid_view_target",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }
  target
}

validate_conditional_probability_support <- function(features, given, target, prior, call = rlang::caller_env()) {

  conditioning_event <- feature_column(given, i = 1L)

  positive_prior       <- prior > 0
  conditioning_support <- conditioning_event & positive_prior

  n_features <- feature_count(features)

  for (i in seq_len(n_features)) {

    event <- feature_column(features, i = i)
    target_i <- target[[i]]
    has_event_support      <- any(conditioning_support & event)
    has_complement_support <- any(conditioning_support & !event)

    valid <- if (target_i == 0) {
      has_complement_support
    } else if (target_i == 1) {
      has_event_support
    } else {
      has_event_support && has_complement_support
    }

    if (!valid) {

      feature_names <- features$names
      feature_label <- if (!is.null(feature_names) && length(feature_names) >= i && !is.na(feature_names[[i]]) && nzchar(feature_names[[i]])) {
        paste0("`", feature_names[[i]], "`")
      } else {
        paste0("event ", i)
      }

      ffp_abort(
        c(
          "The conditional probability target is incompatible with the current prior support.",
          "x" = paste0(
            "Target ",
            format(target_i),
            " for ",
            feature_label,
            " can only be satisfied by assigning zero posterior ",
            "probability to the conditioning event."
          ),
          "i" = paste0(
            "Revise the target, conditioning event, or prior support."
          )
        ),
        class = c(
          "ffp_error_incompatible_conditional_probability",
          "ffp_error_incompatible_view"
        ),
        call = call
      )
    }
  }

  invisible(TRUE)
}


validate_numeric_view_target <- function(target, call = rlang::caller_env()) {

  if (!is.numeric(target) || !is.null(dim(target))) {
    ffp_abort(
      c(
        "{.arg target} must be a numeric vector.",
        "x" = "Matrices, arrays, and non-numeric objects are not supported."
      ),
      class = c(
        "ffp_error_invalid_view_target",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (length(target) == 0L) {
    ffp_abort(
      "{.arg target} must contain at least one value.",
      class = c(
        "ffp_error_invalid_view_target",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (anyNA(target)) {
    ffp_abort(
      c(
        "{.arg target} must not contain missing values.",
        "x" = "Found at least one {.val NA} or {.val NaN} value."
      ),
      class = c(
        "ffp_error_invalid_view_target",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (any(!is.finite(target))) {
    ffp_abort(
      c(
        "{.arg target} must contain only finite values.",
        "x" = "Found at least one {.val Inf} or {.val -Inf} value."
      ),
      class = c(
        "ffp_error_invalid_view_target",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  invisible(target)
}


validate_view_collection <- function(views, call = rlang::caller_env()) {

  if (length(views) == 0L) {
    ffp_abort(
      c(
        "{.fn ffp_view} requires at least one view specification.",
        "i" = paste0(
          "Create views with constructors such as {.fn view_mean}, ",
          "{.fn view_probability}, {.fn view_quantile}, {.fn view_median}, ",
          "{.fn view_rank}, {.fn view_volatility}, {.fn view_variance}, ",
          "{.fn view_covariance}, or {.fn view_correlation}."
        )
      ),
      class = "ffp_error_invalid_view",
      call = call
    )
  }

  valid <- vapply(views, inherits, logical(1), what = "ffp_view_spec")

  if (!all(valid)) {
    invalid <- which(!valid)[[1]]
    ffp_abort(
      c(
        "All inputs to {.fn ffp_view} must be view specifications.",
        "x" = paste0("Input ", invalid, " has class `", first_class(views[[invalid]]), "`."),
        "i" = paste0(
          "Create views with constructors such as {.fn view_mean}, ",
          "{.fn view_probability}, {.fn view_quantile}, {.fn view_median}, ",
          "{.fn view_rank}, or {.fn view_volatility}."
        )
      ),
      class = "ffp_error_invalid_view",
      call = call
    )
  }

  invisible(views)
}


validate_model_prior_for_views <- function(model, call = rlang::caller_env()) {

  if (is.null(model$prior)) {
    ffp_abort(
      c(
        "An FFP model must have a prior before views can be attached.",
        "i" = "Specify the prior with {.fn ffp_prior} before calling {.fn ffp_view}."
      ),
      class = c(
        "ffp_error_missing_prior",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }
  invisible(model)
}


validate_feature_set <- function(features, n_scenarios, arg, expression_label = NULL, call = rlang::caller_env()) {

  n_observations <- feature_observation_count(features)
  n_features     <- feature_count(features)

  if (n_observations != n_scenarios) {
    detail <- if (is.null(expression_label)) {
      paste0("{.arg ", arg, "}")
    } else {
      paste0("`", expression_label, "`")
    }

    ffp_abort(
      c(
        paste0("{.arg ", arg, "} is incompatible with the scenario support."),
        "x" = paste0(
          detail,
          " contains ",
          n_observations,
          " observation(s), but the model contains ",
          n_scenarios,
          " scenario(s)."
        ),
        "i" = paste0(
          "External features are matched to model scenarios strictly by ",
          "position."
        )
      ),
      class = c(
        "ffp_error_incompatible_view",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (n_features == 0L) {
    ffp_abort(
      c(
        paste0("{.arg ", arg, "} must contain at least one feature."),
        "i" = "Each feature defines one quantity or event for the view."
      ),
      class = c(
        "ffp_error_invalid_view_features",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  validate_feature_names(feature_names = features$names, arg = arg, call = call)

  invisible(features)
}


validate_feature_names <- function(feature_names, arg, call = rlang::caller_env()) {

  if (is.null(feature_names)) {
    return(invisible(feature_names))
  }

  unnamed <- is.na(feature_names) | !nzchar(feature_names)

  if (all(unnamed)) {
    return(invisible(feature_names))
  }

  if (any(unnamed)) {
    ffp_abort(
      c(
        paste0("Feature names in {.arg ", arg, "} must be complete."),
        "x" = "Some features are named while others are unnamed.",
        "i" = "Either name every feature or leave all features unnamed."
      ),
      class = c(
        "ffp_error_invalid_view_features",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  duplicated_names <- unique(feature_names[duplicated(feature_names)])

  if (length(duplicated_names) > 0L) {
    duplicated_names <- paste0("`", duplicated_names, "`", collapse = ", ")

    ffp_abort(
      c(
        paste0("Feature names in {.arg ", arg, "} must be unique."),
        "x" = paste0("Duplicated name(s): ", duplicated_names, ".")
      ),
      class = c("ffp_error_invalid_view_features", "ffp_error_invalid_view"),
      call = call
    )
  }

  invisible(feature_names)
}


validate_mean_features <- function(features, call = rlang::caller_env()) {

  values <- features$values

  numeric_features <- if (inherits(values, "data.frame")) {
    vapply(values, is.numeric, logical(1))
  } else {
    is.numeric(values)
  }

  if (!all(numeric_features)) {
    ffp_abort(
      c(
        "{.fn view_mean} requires numeric features.",
        "x" = "At least one feature in {.arg x} is not numeric.",
        "i" = "Use a quantitative scenario feature for a posterior mean view."
      ),
      class = c(
        "ffp_error_invalid_view_features",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (anyNA(values)) {
    ffp_abort(
      c(
        "Mean-view features must not contain missing values.",
        "x" = "Found at least one {.val NA} or {.val NaN} value."
      ),
      class = c(
        "ffp_error_invalid_view_features",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (has_non_finite_feature_values(values)) {
    ffp_abort(
      c(
        "Mean-view features must contain only finite values.",
        "x" = "Found at least one {.val Inf} or {.val -Inf} value."
      ),
      class = c(
        "ffp_error_invalid_view_features",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  invisible(features)
}


validate_quantile_features <- function(features, call = rlang::caller_env()) {

  values <- features$values

  numeric_features <- if (inherits(values, "data.frame")) {
    vapply(values, is.numeric, logical(1))
  } else {
    is.numeric(values)
  }

  if (!all(numeric_features)) {
    ffp_abort(
      c(
        "{.fn view_quantile} requires numeric features.",
        "x" = "At least one feature in {.arg x} is not numeric.",
        "i" = "Use a quantitative scenario feature for a posterior quantile view."
      ),
      class = c(
        "ffp_error_invalid_view_features",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (anyNA(values)) {
    ffp_abort(
      c(
        "Quantile-view features must not contain missing values.",
        "x" = "Found at least one {.val NA} or {.val NaN} value."
      ),
      class = c(
        "ffp_error_invalid_view_features",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (has_non_finite_feature_values(values)) {
    ffp_abort(
      c(
        "Quantile-view features must contain only finite values.",
        "x" = "Found at least one {.val Inf} or {.val -Inf} value."
      ),
      class = c(
        "ffp_error_invalid_view_features",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  invisible(features)
}


validate_median_features <- function(features, call = rlang::caller_env()) {

  values <- features$values

  numeric_features <- if (inherits(values, "data.frame")) {
    vapply(values, is.numeric, logical(1))
  } else {
    is.numeric(values)
  }

  if (!all(numeric_features)) {
    ffp_abort(
      c(
        "{.fn view_median} requires numeric features.",
        "x" = "At least one feature in {.arg x} is not numeric.",
        "i" = "Use a quantitative scenario feature for a posterior median view."
      ),
      class = c(
        "ffp_error_invalid_view_features",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (anyNA(values)) {
    ffp_abort(
      c(
        "Median-view features must not contain missing values.",
        "x" = "Found at least one {.val NA} or {.val NaN} value."
      ),
      class = c(
        "ffp_error_invalid_view_features",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (has_non_finite_feature_values(values)) {
    ffp_abort(
      c(
        "Median-view features must contain only finite values.",
        "x" = "Found at least one {.val Inf} or {.val -Inf} value."
      ),
      class = c(
        "ffp_error_invalid_view_features",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  invisible(features)
}


validate_rank_features <- function(features, call = rlang::caller_env()) {

  values <- features$values

  numeric_features <- if (inherits(values, "data.frame")) {
    vapply(values, is.numeric, logical(1))
  } else {
    is.numeric(values)
  }

  if (!all(numeric_features)) {
    ffp_abort(
      c(
        "{.fn view_rank} requires numeric features.",
        "x" = "At least one feature in {.arg x} is not numeric.",
        "i" = "Ranking views compare posterior means of quantitative features."
      ),
      class = c(
        "ffp_error_invalid_view_features",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (anyNA(values)) {
    ffp_abort(
      c(
        "Rank-view features must not contain missing values.",
        "x" = "Found at least one {.val NA} or {.val NaN} value."
      ),
      class = c(
        "ffp_error_invalid_view_features",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (has_non_finite_feature_values(values)) {
    ffp_abort(
      c(
        "Rank-view features must contain only finite values.",
        "x" = "Found at least one {.val Inf} or {.val -Inf} value."
      ),
      class = c(
        "ffp_error_invalid_view_features",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (feature_count(features) < 2L) {
    ffp_abort(
      c(
        "{.fn view_rank} requires at least two features.",
        "i" = "Supply a panel containing two or more quantities to rank."
      ),
      class = c("ffp_error_invalid_view_features", "ffp_error_invalid_view"),
      call = call
    )
  }

  invisible(features)
}


resolve_rank_order <- function(order, features, call = rlang::caller_env()) {

  n_features <- feature_count(features)

  if (is.character(order)) {
    feature_names <- features$names
    unnamed <- is.null(feature_names) || all(is.na(feature_names) | !nzchar(feature_names))

    if (unnamed) {
      ffp_abort(
        c(
          "Character {.arg order} requires named features.",
          "i" = "Name the features or select them by numeric position."
        ),
        class = c("ffp_error_invalid_view_order", "ffp_error_invalid_view"),
        call = call
      )
    }

    indices <- match(order, feature_names)

    if (anyNA(indices)) {
      unknown <- unique(order[is.na(indices)])
      unknown <- paste0("`", unknown, "`", collapse = ", ")

      ffp_abort(
        c(
          "Unknown feature name in {.arg order}.",
          "x" = paste0("Unknown name(s): ", unknown, "."),
          "i" = "Use names present in the resolved scenario features."
        ),
        class = c("ffp_error_invalid_view_order", "ffp_error_invalid_view"),
        call = call
      )
    }

    return(indices)
  }

  if (any(order > n_features)) {
    ffp_abort(
      c(
        "A position in {.arg order} exceeds the number of available features.",
        "x" = paste0(
          "The largest requested position is ",
          max(order),
          ", but {.arg x} contains ",
          n_features,
          " feature(s)."
        )
      ),
      class = c(
        "ffp_error_invalid_view_order",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  order
}


subset_rank_features <- function(features, indices) {

  values <- features$values

  selected_values <- if (inherits(values, "data.frame")) {
    values[ , indices, drop = FALSE]
  } else {
    values[ , indices, drop = FALSE]
  }

  selected_names <- if (is.null(features$names)) {
    NULL
  } else {
    features$names[indices]
  }

  new_ffp_feature_set(values = selected_values, feature_names = selected_names, source_class = features$source_class)

}


validate_probability_features <- function(features, arg, call = rlang::caller_env()) {

  values <- features$values

  logical_features <- if (inherits(values, "data.frame")) {
    vapply(values, is.logical, logical(1))
  } else {
    is.logical(values)
  }

  if (!all(logical_features)) {
    ffp_abort(
      c(
        paste0("{.arg ", arg, "} must define logical event features."),
        "x" = paste0(
          "At least one feature in {.arg ",
          arg,
          "} is not logical."
        ),
        "i" = paste0(
          "Use logical expressions such as `x > 0`, `regime == \"crisis\"`, ",
          "or combinations with `&` and `|`."
        )
      ),
      class = c("ffp_error_invalid_view_features", "ffp_error_invalid_view"),
      call = call
    )
  }

  if (anyNA(values)) {
    ffp_abort(
      c(
        paste0("{.arg ", arg, "} must not contain missing event values."),
        "x" = "Found at least one {.val NA} result.",
        "i" = "Every scenario must resolve unambiguously to TRUE or FALSE."
      ),
      class = c("ffp_error_invalid_view_features", "ffp_error_invalid_view"),
      call = call
    )
  }

  invisible(features)
}


validate_target_feature_compatibility <- function(target, features, call = rlang::caller_env()) {

  n_targets  <- length(target)
  n_features <- feature_count(features)

  if (n_targets != n_features) {
    ffp_abort(
      c(
        "{.arg target} must contain one value for each feature in {.arg x}.",
        "x" = paste0(
          "{.arg x} contains ",
          n_features,
          " feature(s), but {.arg target} contains ",
          n_targets,
          " value(s)."
        ),
        "i" = "Targets are matched to features by position and are never recycled."
      ),
      class = c("ffp_error_incompatible_view", "ffp_error_invalid_view"),
      call = call
    )
  }

  invisible(target)
}


validate_single_conditioning_event <- function(features, call = rlang::caller_env()) {

  n_features <- feature_count(features)

  if (n_features != 1L) {
    ffp_abort(
      c(
        "{.arg given} must define exactly one conditioning event.",
        "x" = paste0(
          "{.arg given} currently defines ",
          n_features,
          " event(s)."
        ),
        "i" = paste0(
          "Use separate {.fn view_probability} specifications when different ",
          "events require different conditioning information."
        )
      ),
      class = c("ffp_error_invalid_view_features", "ffp_error_invalid_view"),
      call = call
    )
  }

  invisible(features)
}


validate_positive_conditioning_probability <- function(features, model, call = rlang::caller_env()) {

  conditioning_event <- feature_column(features, i = 1L)
  probability <- sum(model$prior[conditioning_event])

  if (!is.finite(probability) || probability <= 0) {
    ffp_abort(
      c(
        "The conditioning event in {.arg given} has zero prior probability.",
        "x" = "A conditional probability is undefined when `P(given) = 0`.",
        "i" = paste0(
          "Choose a conditioning event with positive support under the model ",
          "prior or revise the prior specification."
        )
      ),
      class = c(
        "ffp_error_zero_conditioning_probability",
        "ffp_error_incompatible_view"
      ),
      call = call
    )
  }

  invisible(probability)
}

validate_volatility_target <- function(target, call = rlang::caller_env()) {

  validate_numeric_view_target(target = target, call = call)

  if (any(target < 0)) {
    ffp_abort(
      c(
        "{.arg target} must contain non-negative volatility values.",
        "i" = "Use zero or a positive value for each volatility target."
      ),
      class = c("ffp_error_invalid_view_target", "ffp_error_invalid_view"),
      call = call
    )
  }

  target
}


validate_volatility_features <- function(features, call = rlang::caller_env()) {

  values <- features$values

  numeric_features <- if (inherits(values, "data.frame")) {
    vapply(values, is.numeric, logical(1))
  } else {
    is.numeric(values)
  }

  if (!all(numeric_features)) {
    ffp_abort(
      c(
        "{.fn view_volatility} requires numeric features.",
        "x" = "At least one feature in {.arg x} is not numeric.",
        "i" = paste0(
          "Use a quantitative scenario feature for a posterior volatility view."
        )
      ),
      class = c("ffp_error_invalid_view_features", "ffp_error_invalid_view"),
      call = call
    )
  }

  if (anyNA(values)) {
    ffp_abort(
      c(
        "Volatility-view features must not contain missing values.",
        "x" = "Found at least one {.val NA} or {.val NaN} value."
      ),
      class = c("ffp_error_invalid_view_features", "ffp_error_invalid_view"),
      call = call
    )
  }

  if (has_non_finite_feature_values(values)) {
    ffp_abort(
      c(
        "Volatility-view features must contain only finite values.",
        "x" = "Found at least one {.val Inf} or {.val -Inf} value."
      ),
      class = c("ffp_error_invalid_view_features", "ffp_error_invalid_view"),
      call = call
    )
  }

  invisible(features)
}


has_non_finite_feature_values <- function(values) {

  if (inherits(values, "data.frame")) {
    return(
      any(
        vapply(
          values,
          function(column) any(!is.finite(column)),
          logical(1)
        )
      )
    )
  }

  any(!is.finite(values))
}


first_class <- function(x) {

  input_class <- class(x)

  if (length(input_class) == 0L) {
    return(typeof(x))
  }

  input_class[[1]]
}



# Printing ----------------------------------------------------------------

#' @export
#' @noRd
print.ffp_view_spec <- function(x, ...) {

  distribution_view <- x$method %in% c(
    "marginal_distribution",
    "joint_distribution",
    "copula"
  )

  cat("<ffp_view_spec>\n")

  cat(
    "Method:      ",
    format_view_method(x$method),
    "\n",
    sep = ""
  )

  if (!identical(x$method, "rank")) {

    n_targets <- if (distribution_view) {
      if (is.null(dim(x$target))) {
        1L
      } else {
        as.integer(NCOL(x$target))
      }
    } else {
      length(x$target)
    }

    cat(
      "Targets:     ",
      n_targets,
      "\n",
      sep = ""
    )
  }

  cat(
    "Expression:  ",
    compact_view_label(x$x),
    "\n",
    sep = ""
  )

  if (distribution_view) {
    cat(
      "Moment order: ",
      x$parameters$order,
      "\n",
      sep = ""
    )

    cat(
      "Target obs.:  ",
      as.integer(NROW(x$target)),
      "\n",
      sep = ""
    )
  }

  if (identical(x$method, "probability")) {
    conditional <- !is.null(x$parameters$given)

    cat(
      "Conditional: ",
      if (conditional) "yes" else "no",
      "\n",
      sep = ""
    )
  }

  if (identical(x$method, "quantile")) {
    cat(
      "Level:       ",
      format_view_level(x$parameters$level),
      "\n",
      sep = ""
    )
  }

  if (identical(x$method, "rank")) {
    cat(
      "Order:       ",
      format_rank_spec_order(x$parameters$order),
      "\n",
      sep = ""
    )
  }

  invisible(x)
}


#' @export
#' @noRd
print.ffp_view <- function(x, ...) {

  distribution_view <- x$method %in% c(
    "marginal_distribution",
    "joint_distribution",
    "copula"
  )

  cat(
    "<ffp_view_",
    x$method,
    ">\n",
    sep = ""
  )

  cat(
    "Features:    ",
    feature_count(x$features),
    "\n",
    sep = ""
  )

  cat(
    "Constraints: ",
    view_constraint_count(x),
    "\n",
    sep = ""
  )

  cat(
    "Expression:  ",
    x$metadata$expression,
    "\n",
    sep = ""
  )

  if (distribution_view) {
    cat(
      "Moment order: ",
      x$parameters$order,
      "\n",
      sep = ""
    )

    cat(
      "Target obs.:  ",
      feature_observation_count(x$target),
      "\n",
      sep = ""
    )
  }

  if (identical(x$method, "probability")) {
    conditional <- !is.null(x$parameters$given)

    cat(
      "Conditional: ",
      if (conditional) "yes" else "no",
      "\n",
      sep = ""
    )
  }

  if (identical(x$method, "quantile")) {
    cat(
      "Level:       ",
      format_view_level(x$parameters$level),
      "\n",
      sep = ""
    )
  }

  if (identical(x$method, "rank")) {
    cat(
      "Order:       ",
      format_bound_rank_order(x$features),
      "\n",
      sep = ""
    )
  }

  invisible(x)
}


format_view_method <- function(method) {
  switch(
    method,
    mean = "mean",
    probability = "probability",
    quantile = "quantile",
    median = "median",
    rank = "rank",
    volatility = "volatility",
    variance = "variance",
    covariance = "covariance",
    correlation = "correlation",
    marginal_distribution = "marginal distribution",
    joint_distribution = "joint distribution",
    copula = "copula",
    method
  )
}


format_view_level <- function(level) {
  if (length(level) == 0L) {
    return("not specified")
  }

  if (all(level == level[[1]])) {
    return(
      format(level[[1]], digits = 15, scientific = FALSE, trim = TRUE)
    )
  }
  "mixed"
}


format_rank_spec_order <- function(order) {
  compact_rank_order(order)
}


format_bound_rank_order <- function(features) {
  feature_names <- features$names
  use_names <- !is.null(feature_names) &&
    all(!is.na(feature_names) & nzchar(feature_names))

  labels <- if (use_names) {
    feature_names
  } else {
    seq_len(feature_count(features))
  }

  compact_rank_order(labels)
}


compact_rank_order <- function(x, width = 60L) {
  label <- paste(x, collapse = " >= ")

  if (nchar(label, type = "width") <= width) {
    return(label)
  }

  paste0(
    substr(label, 1L, width - 3L),
    "..."
  )
}


compact_view_label <- function(x, width = 60L) {
  label <- rlang::as_label(x)
  label <- gsub("[[:space:]]+", " ", label)
  if (nchar(label, type = "width") <= width) {
    return(label)
  }
  paste0(substr(label, 1L, width - 3L), "...")
}

# Correlation view --------------------------------------------------------

#' Correlation view
#'
#' Creates a view specification on the correlation matrix of two or more
#' scenario variables using their prior means and standard deviations
#' as references.
#'
#' Correlation views allow expectations about the dependence structure
#' of a set of variables to be incorporated without specifying new
#' individual volatility targets.
#'
#' @section Mathematical definition:
#'
#' Let \eqn{\mathbf{X}_t} denote the vector of realizations of \eqn{K}
#' variables in scenario \eqn{t}, \eqn{p_t} its prior probability, and
#' \eqn{\widetilde{p}_t} its full-confidence posterior probability.
#'
#' Given \eqn{T} scenarios, the vector of prior means is:
#'
#' \deqn{
#'   \boldsymbol{\mu}_{\mathrm{prior}} =
#'   \sum_{t=1}^{T} p_t \mathbf{X}_t
#' }
#'
#' Let \eqn{\mathbf{D}_{\mathrm{prior}}} denote the diagonal matrix
#' containing the prior standard deviations:
#'
#' \deqn{
#'   \mathbf{D}_{\mathrm{prior}} =
#'   \operatorname{diag}\left(
#'     \sigma_{\mathrm{prior},1},
#'     \ldots,
#'     \sigma_{\mathrm{prior},K}
#'   \right)
#' }
#'
#' For a target correlation matrix \eqn{\mathbf{R}^*}, the corresponding
#' reference covariance matrix is:
#'
#' \deqn{
#'   \boldsymbol{\Sigma}^* =
#'   \mathbf{D}_{\mathrm{prior}}
#'   \mathbf{R}^*
#'   \mathbf{D}_{\mathrm{prior}}
#' }
#'
#' Following Meucci (2008), the correlation view is expressed as a set
#' of constraints on the second raw moments:
#'
#' \deqn{
#'   \sum_{t=1}^{T}
#'   \widetilde{p}_t \mathbf{X}_t \mathbf{X}_t^\top
#'   =
#'   \boldsymbol{\Sigma}^*
#'   + \boldsymbol{\mu}_{\mathrm{prior}}
#'   \boldsymbol{\mu}_{\mathrm{prior}}^\top
#' }
#'
#' For each pair of variables \eqn{i} and \eqn{j}, the corresponding
#' equality constraint is:
#'
#' \deqn{
#'   \begin{aligned}
#'   \sum_{t=1}^{T}
#'   \widetilde{p}_t X_{t,i} X_{t,j}
#'   =
#'   \mu_{\mathrm{prior},i}
#'   \mu_{\mathrm{prior},j}
#'   +
#'   R_{ij}^*
#'   \sigma_{\mathrm{prior},i}
#'   \sigma_{\mathrm{prior},j}
#'   \end{aligned}
#' }
#'
#' Using the prior means and standard deviations as references preserves
#' the linearity of the constraints in the posterior probabilities.
#'
#' @section Individual second moments:
#'
#' Since the diagonal entries of a correlation matrix equal one,
#' the individual second raw moments are preserved:
#'
#' \deqn{
#'   \sum_{t=1}^{T}
#'   \widetilde{p}_t X_{t,i}^2
#'   =
#'   \mu_{\mathrm{prior},i}^2
#'   + \sigma_{\mathrm{prior},i}^2
#' }
#'
#' The posterior means remain free to change unless explicitly
#' constrained with [view_mean()].
#'
#' Consequently, preserving the individual second raw moments does
#' not necessarily preserve the individual variances:
#'
#' \deqn{
#'   \sigma_{\mathrm{full},i}^2 =
#'   \sigma_{\mathrm{prior},i}^2
#'   + \mu_{\mathrm{prior},i}^2
#'   - \mu_{\mathrm{full},i}^2
#' }
#'
#' @section Realized posterior correlation:
#'
#' The realized correlation between variables \eqn{i} and \eqn{j}
#' under the full-confidence posterior distribution is:
#'
#' \deqn{
#'   \rho_{\mathrm{full},ij} =
#'   \frac{
#'     \mathbb{E}_{\mathrm{full}}[X_i X_j]
#'     - \mu_{\mathrm{full},i}\mu_{\mathrm{full},j}
#'   }{
#'     \sigma_{\mathrm{full},i}\sigma_{\mathrm{full},j}
#'   }
#' }
#'
#' Both posterior standard deviations must be positive for the
#' correlation to be defined.
#'
#' Changes in the means and standard deviations may cause the realized
#' posterior correlation to differ from the specified target even when
#' all mathematical constraints are satisfied.
#'
#' To obtain the specified correlation matrix, additional [view_mean()]
#' constraints can be imposed to preserve the prior means, provided
#' that all constraints are jointly feasible.
#'
#' Preserving the prior means also preserves the individual variances
#' through the diagonal constraints. Other marginal characteristics,
#' including skewness, kurtosis, and quantiles, may still change.
#'
#' [ffp_diagnostics()] evaluates the constraints on the second raw
#' moments. Use [ffp_correlation()] to inspect realized correlations
#' and [ffp_moments()] to examine the resulting covariance matrix.
#'
#' @section Number of constraints:
#'
#' A single correlation view involving \eqn{K} variables generates
#' \eqn{K} constraints on individual second moments and
#' \eqn{K(K-1)/2} constraints on cross moments.
#'
#' The total number of distinct equality constraints is:
#'
#' \deqn{
#'   K + \frac{K(K-1)}{2} = \frac{K(K+1)}{2}
#' }
#'
#' | Variables | Individual second moments | Cross moments | Total constraints |
#' |----------:|--------------------------:|--------------:|------------------:|
#' | 2 | 2 | 1 | 3 |
#' | 3 | 3 | 3 | 6 |
#' | 5 | 5 | 10 | 15 |
#' | 10 | 10 | 45 | 55 |
#' | 20 | 20 | 190 | 210 |
#' | 50 | 50 | 1,225 | 1,275 |
#' | 100 | 100 | 4,950 | 5,050 |
#'
#' The number of constraints grows quadratically with the number of
#' variables. Large correlation views may therefore substantially
#' increase the computational cost of fitting the model.
#'
#' The constraints need not be linearly independent. Their dependence
#' structure also depends on the available scenario data.
#'
#' @section Target correlation matrix:
#'
#' The target must be a finite, symmetric, positive semidefinite
#' correlation matrix with unit diagonal and entries between -1 and 1.
#'
#' Each variable must have a strictly positive standard deviation
#' under the prior distribution.
#'
#' Singular correlation matrices and perfect correlations are permitted.
#' However, a mathematically valid correlation matrix may still be
#' incompatible with the available scenarios or other imposed constraints.
#'
#' Correlations are dimensionless. To specify both individual variances
#' and pairwise covariances directly, see [view_covariance()].
#'
#' @param x <[`data-masking`][rlang::args_data_masking]> A numeric
#'   scenario panel or expression resolving to at least two features,
#'   with one row per scenario. Each feature must have a positive
#'   standard deviation under the prior distribution. External
#'   observations must follow the same order as the model scenarios.
#' @param target A finite, symmetric, positive semidefinite correlation
#'   matrix with unit diagonal and entries between -1 and 1. Features
#'   are matched by position. When both inputs are named, their names
#'   and order must match. No automatic reordering is performed.
#'
#' @return An object of class `ffp_view_correlation_spec` and
#'   `ffp_view_spec`.
#'
#' @seealso [ffp_view()], [view_mean()], [view_covariance()],
#'   [view_copula()], [ffp_correlation()], [ffp_moments()],
#'   [ffp_diagnostics()]
#'
#' @references
#' Meucci, A. (2008). Fully Flexible Views: Theory and Practice.
#'
#' @export
#'
#' @examples
#' # Diversification and correlation stress testing
#' # -----------------------------------------------
#'
#' # A portfolio manager wants to assess the impact of a breakdown
#' # in diversification between equities and government bonds.
#' #
#' # Consider a symmetric distribution of hypothetical monthly returns.
#' scenarios <- expand.grid(
#'   equity = c(-0.06, -0.04, -0.02, 0.02, 0.04, 0.06),
#'   bonds = c(-0.03, -0.02, -0.01, 0.01, 0.02, 0.03)
#' )
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Equities have twice the volatility of government bonds.
#' # Allocate one-third of the portfolio to equities and two-thirds
#' # to bonds to equalize their individual weighted volatilities.
#' ffp_volatility(
#'   model,
#'   equity,
#'   bonds,
#'   portfolio = (1 / 3) * equity + (2 / 3) * bonds
#' )
#'
#' # Consider a favorable diversification regime in which government
#' # bonds tend to appreciate during equity market declines.
#' diversified_cor <- matrix(
#'   c(
#'      1.00, -0.80,
#'     -0.80,  1.00
#'   ),
#'   nrow = 2,
#'   byrow = TRUE
#' )
#'
#' diversified_fit <- model |>
#'   ffp_view(
#'     view_correlation(
#'       x = scenarios,
#'       target = diversified_cor
#'     )
#'   ) |>
#'   ffp_fit()
#'
#' # Consider a stress scenario in which both asset classes
#' # become highly positively correlated.
#' stress_cor <- matrix(
#'   c(
#'     1.00, 0.90,
#'     0.90, 1.00
#'   ),
#'   nrow = 2,
#'   byrow = TRUE
#' )
#'
#' stress_fit <- model |>
#'   ffp_view(
#'     view_correlation(
#'       x = scenarios,
#'       target = stress_cor
#'     )
#'   ) |>
#'   ffp_fit()
#'
#' # Inspect the realized correlations under both regimes
#' ffp_correlation(diversified_fit, equity, bonds)
#' ffp_correlation(stress_fit, equity, bonds)
#'
#' # How sensitive is portfolio volatility to the correlation assumption?
#' ffp_volatility(
#'   diversified_fit,
#'   equity,
#'   bonds,
#'   portfolio = (1 / 3) * equity + (2 / 3) * bonds
#' )
#'
#' ffp_volatility(
#'   stress_fit,
#'   equity,
#'   bonds,
#'   portfolio = (1 / 3) * equity + (2 / 3) * bonds
#' )
#'
#' # Portfolio volatility more than triples as diversification
#' # deteriorates, even though individual asset volatilities
#' # remain unchanged in this example.
#'
#'
#' # Counterparty credit risk and wrong-way risk
#' # --------------------------------------------
#'
#' # A bank wants to assess the risk that its exposure to a derivatives
#' # counterparty increases as the counterparty's creditworthiness
#' # deteriorates.
#' #
#' # Consider hypothetical scenarios for counterparty exposure,
#' # measured in millions of US dollars, and credit spreads,
#' # measured in percentage points.
#' scenarios <- expand.grid(
#'   exposure = c(0, 1, 2),
#'   credit_spread = c(1, 2, 3)
#' )
#' scenarios
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Exposure and credit spreads are independent under the prior
#' ffp_correlation(model, exposure, credit_spread)
#'
#' # The risk department considers a positive correlation of 0.80
#' # between counterparty exposure and credit spreads.
#' target_cor <- matrix(
#'   c(
#'     1.00, 0.80,
#'     0.80, 1.00
#'   ),
#'   nrow = 2,
#'   byrow = TRUE
#' )
#'
#' # Allow the posterior means to change
#' fit <- model |>
#'   ffp_view(
#'     view_correlation(
#'       x = scenarios,
#'       target = target_cor
#'     )
#'   ) |>
#'   ffp_fit()
#'
#' # Verify that the second raw moment constraints are satisfied
#' ffp_diagnostics(fit, level = "constraint")
#'
#' # Inspect changes in the means, standard deviations, and correlation
#' ffp_mean(fit, exposure, credit_spread)
#' ffp_volatility(fit, exposure, credit_spread)
#' ffp_correlation(fit, exposure, credit_spread)
#'
#' # The realized correlation differs from the target because
#' # the posterior means and standard deviations have changed.
#'
#' # Alternatively, preserve the prior means while imposing the
#' # same correlation target
#' prior_means <- ffp_mean(
#'   model,
#'   exposure,
#'   credit_spread
#' )$prior
#'
#' fixed_mean_fit <- model |>
#'   ffp_view(
#'     view_mean(
#'       x = scenarios,
#'       target = prior_means
#'     ),
#'     view_correlation(
#'       x = scenarios,
#'       target = target_cor
#'     )
#'   ) |>
#'   ffp_fit()
#'
#' # The realized correlation now matches the specified target
#' ffp_correlation(fixed_mean_fit, exposure, credit_spread)
#'
#' # How does stronger dependence affect the probability of
#' # simultaneously observing high exposure and elevated credit spreads?
#' ffp_probability(
#'   fixed_mean_fit,
#'   joint_stress = exposure > 1.5 & credit_spread > 2.5
#' )
view_correlation <- function(x, target) {

  call <- rlang::caller_env()

  if (missing(target)) {
    ffp_abort(
      c(
        "{.fn view_correlation} requires {.arg target}.",
        "i" = "Supply the complete target correlation matrix."
      ),
      class = "ffp_error_invalid_view",
      call = call
    )
  }

  x <- rlang::enquo(x)
  validate_view_x_spec(x = x, constructor = "view_correlation", call = call)
  target <- validate_correlation_target(target = target, call = call)

  new_view_spec(
    method = "correlation",
    x = x,
    target = target,
    parameters = list(),
    class = "ffp_view_correlation_spec"
  )
}


#' @exportS3Method
#' @noRd
bind_view.ffp_view_correlation_spec <- function(view, model, call = rlang::caller_env()) {

  features <- resolve_view_features(expression = view$x, model = model, arg = "x", call = call)

  validate_correlation_features(features = features,call = call)
  validate_correlation_compatibility(target = view$target, features = features, call = call)
  validate_correlation_reference_dispersion(features = features, model = model, call = call)

  new_bound_view(
    method = "correlation",
    features = features,
    target = view$target,
    parameters = list(),
    metadata = list(
      expression = compact_view_label(view$x)
    ),
    class = "ffp_view_correlation"
  )
}


validate_correlation_target <- function(target, call = rlang::caller_env()) {

  tolerance <- sqrt(.Machine$double.eps)

  if (!is.matrix(target) || !is.numeric(target)) {
    ffp_abort(
      c(
        "{.arg target} must be a numeric matrix.",
        "i" = "Supply the complete target correlation matrix."
      ),
      class = c("ffp_error_invalid_view_target", "ffp_error_invalid_view"),
      call = call
    )
  }

  if (nrow(target) != ncol(target) || nrow(target) < 2L) {
    ffp_abort(
      c(
        "{.arg target} must be a square matrix with at least two features.",
        "x" = paste0(
          "Received a ",
          nrow(target),
          " by ",
          ncol(target),
          " matrix."
        )
      ),
      class = c("ffp_error_invalid_view_target", "ffp_error_invalid_view"),
      call = call
    )
  }

  if (anyNA(target)) {
    ffp_abort(
      c(
        "{.arg target} must not contain missing values.",
        "x" = "Found at least one {.val NA} or {.val NaN} value."
      ),
      class = c("ffp_error_invalid_view_target", "ffp_error_invalid_view"),
      call = call
    )
  }

  if (any(!is.finite(target))) {
    ffp_abort(
      c(
        "{.arg target} must contain only finite values.",
        "x" = "Found at least one {.val Inf} or {.val -Inf} value."
      ),
      class = c("ffp_error_invalid_view_target", "ffp_error_invalid_view"),
      call = call
    )
  }

  if (any(target < -1 - tolerance | target > 1 + tolerance)) {
    ffp_abort(
      c(
        "Entries in {.arg target} must be between -1 and 1.",
        "i" = "Supply a valid correlation matrix."
      ),
      class = c("ffp_error_invalid_view_target", "ffp_error_invalid_view"),
      call = call
    )
  }

  if (max(abs(target - t(target))) > tolerance) {
    ffp_abort(
      c(
        "{.arg target} must be symmetric.",
        "i" = "A correlation matrix must equal its transpose."
      ),
      class = c("ffp_error_invalid_view_target", "ffp_error_invalid_view"),
      call = call
    )
  }

  if (any(abs(diag(target) - 1) > tolerance)) {
    ffp_abort(
      c(
        "{.arg target} must have ones on its diagonal.",
        "i" = "Each feature must have correlation one with itself."
      ),
      class = c("ffp_error_invalid_view_target", "ffp_error_invalid_view"),
      call = call
    )
  }

  eigenvalues <- eigen(target, symmetric = TRUE, only.values = TRUE)$values

  if (min(eigenvalues) < -tolerance) {
    ffp_abort(
      c(
        "{.arg target} must be positive semidefinite.",
        "i" = "Supply a valid correlation matrix."
      ),
      class = c("ffp_error_invalid_view_target", "ffp_error_invalid_view"),
      call = call
    )
  }

  validate_correlation_target_names(target = target, call = call)
  target

}


validate_correlation_target_names <- function(target, call = rlang::caller_env()) {

  row_names <- rownames(target)
  col_names <- colnames(target)

  if (is.null(row_names) && is.null(col_names)) {
    return(invisible(target))
  }

  if (is.null(row_names) || is.null(col_names)) {
    ffp_abort(
      c(
        "Dimnames in {.arg target} must be complete.",
        "x" = "Supply both row names and column names, or neither."
      ),
      class = c("ffp_error_invalid_view_target", "ffp_error_invalid_view"),
      call = call
    )
  }

  invalid_names <- is.na(row_names) | !nzchar(row_names) | is.na(col_names) | !nzchar(col_names)

  if (any(invalid_names)) {
    ffp_abort(
      "{.arg target} must not contain missing or empty dimension names.",
      class = c("ffp_error_invalid_view_target", "ffp_error_invalid_view"),
      call = call
    )
  }

  if (anyDuplicated(row_names) || anyDuplicated(col_names)) {
    ffp_abort(
      "{.arg target} dimension names must be unique.",
      class = c("ffp_error_invalid_view_target", "ffp_error_invalid_view"),
      call = call
    )
  }

  if (!identical(row_names, col_names)) {
    ffp_abort(
      c(
        "Row and column names in {.arg target} must be identical.",
        "i" = "Use the same feature order on both dimensions."
      ),
      class = c("ffp_error_invalid_view_target", "ffp_error_invalid_view"),
      call = call
    )
  }

  invisible(target)
}


validate_correlation_features <- function(features, call = rlang::caller_env()) {

  if (feature_count(features) < 2L) {
    ffp_abort(
      c(
        "{.fn view_correlation} requires at least two features.",
        "i" = "Supply a scenario panel containing the variables to correlate."
      ),
      class = c("ffp_error_invalid_view_features", "ffp_error_invalid_view"),
      call = call
    )
  }

  values <- features$values

  numeric_features <- if (inherits(values, "data.frame")) {
    vapply(values, is.numeric, logical(1))
  } else {
    is.numeric(values)
  }

  if (!all(numeric_features)) {
    ffp_abort(
      c(
        "{.fn view_correlation} requires numeric features.",
        "x" = "At least one feature in {.arg x} is not numeric."
      ),
      class = c("ffp_error_invalid_view_features", "ffp_error_invalid_view"),
      call = call
    )
  }

  if (anyNA(values)) {
    ffp_abort(
      c(
        "Correlation-view features must not contain missing values.",
        "x" = "Found at least one {.val NA} or {.val NaN} value."
      ),
      class = c("ffp_error_invalid_view_features", "ffp_error_invalid_view"),
      call = call
    )
  }

  if (has_non_finite_feature_values(values)) {
    ffp_abort(
      c(
        "Correlation-view features must contain only finite values.",
        "x" = "Found at least one {.val Inf} or {.val -Inf} value."
      ),
      class = c("ffp_error_invalid_view_features", "ffp_error_invalid_view"),
      call = call
    )
  }

  invisible(features)
}


validate_correlation_compatibility <- function(target, features, call = rlang::caller_env()) {

  n_features <- feature_count(features)

  if (nrow(target) != n_features) {
    ffp_abort(
      c(
        "{.arg target} must match the features in {.arg x}.",
        "x" = paste0(
          "{.arg x} contains ",
          n_features,
          " feature(s), but {.arg target} is a ",
          nrow(target),
          " by ",
          ncol(target),
          " matrix."
        )
      ),
      class = c("ffp_error_incompatible_view", "ffp_error_invalid_view"),
      call = call
    )
  }

  target_names <- rownames(target)
  feature_names <- features$names

  if (!is.null(target_names) && !is.null(feature_names)) {
    if (!identical(target_names, feature_names)) {
      ffp_abort(
        c(
          "Names in {.arg target} must match the feature order in {.arg x}.",
          "i" = "The package never reorders correlation targets automatically."
        ),
        class = c(
          "ffp_error_incompatible_view",
          "ffp_error_invalid_view"
        ),
        call = call
      )
    }
  }

  invisible(target)
}


validate_correlation_reference_dispersion <- function(features, model, call = rlang::caller_env()) {

  for (i in seq_len(feature_count(features))) {

    values             <- feature_column(features, i = i)
    reference_mean     <- sum(model$prior * values)
    reference_variance <- sum(model$prior * (values - reference_mean)^2)

    if (!is.finite(reference_variance) || reference_variance <= 0) {
      feature <- if (is.null(features$names)) {
        paste0("feature ", i)
      } else {
        paste0("`", features$names[[i]], "`")
      }

      ffp_abort(
        c(
          "Correlation requires positive reference dispersion.",
          "x" = paste0(
            feature,
            " has zero variance under the model prior."
          )
        ),
        class = c("ffp_error_undefined_correlation", "ffp_error_incompatible_view"),
        call = call
      )
    }
  }

  invisible(features)
}


# Variance view -----------------------------------------------------------

#' Variance view
#'
#' Creates a view specification on the variance of one or more scenario
#' variables using the prior mean as a reference.
#'
#' Variance targets are expressed in squared units of the underlying
#' variables and correspond to the original frequency of the data.
#'
#' @section Mathematical definition:
#'
#' Let \eqn{X_t} denote the realization of a variable in scenario
#' \eqn{t}, \eqn{p_t} its prior probability, and
#' \eqn{\widetilde{p}_t} its full-confidence posterior probability.
#'
#' Given \eqn{T} scenarios, the prior mean is:
#'
#' \deqn{
#'   \mu_{\mathrm{prior}} =
#'   \sum_{t=1}^{T} p_t X_t
#' }
#'
#' Following Meucci (2008), a variance target \eqn{v} is expressed
#' as a constraint on the second raw moment:
#'
#' \deqn{
#'   \sum_{t=1}^{T} \widetilde{p}_t X_t^2 =
#'   \mu_{\mathrm{prior}}^2 + v
#' }
#'
#' Using the prior mean as a reference preserves the linearity of the
#' constraint in the posterior probabilities.
#'
#' When multiple variables are supplied, each variable generates a
#' separate equality constraint using its own prior mean and variance
#' target.
#'
#' @section Realized posterior variance:
#'
#' The posterior mean remains free to change unless explicitly
#' constrained with [view_mean()].
#'
#' Let \eqn{\mu_{\mathrm{full}}} denote the mean under the
#' full-confidence posterior distribution:
#'
#' \deqn{
#'   \mu_{\mathrm{full}} =
#'   \sum_{t=1}^{T} \widetilde{p}_t X_t
#' }
#'
#' The realized posterior variance is:
#'
#' \deqn{
#'   \sigma_{\mathrm{full}}^2 =
#'   \sum_{t=1}^{T} \widetilde{p}_t X_t^2
#'   - \mu_{\mathrm{full}}^2
#' }
#'
#' When the second raw moment constraint is satisfied, substituting
#' the targeted second moment gives:
#'
#' \deqn{
#'   \sigma_{\mathrm{full}}^2 =
#'   v + \mu_{\mathrm{prior}}^2 - \mu_{\mathrm{full}}^2
#' }
#'
#' Consequently, the realized posterior variance may differ from the
#' specified target whenever the squared mean changes after Entropy
#' Pooling.
#'
#' To preserve the prior mean and obtain the specified posterior
#' variance, an additional [view_mean()] constraint can be imposed
#' using the prior mean as its target, provided that both constraints
#' are jointly feasible.
#'
#' [ffp_diagnostics()] evaluates the second raw moment constraint.
#' Use [ffp_variance()] to inspect the realized posterior variance
#' and [ffp_mean()] to examine changes in the mean.
#'
#' @section Variance and volatility:
#'
#' A variance view with target \eqn{v} is equivalent to a volatility
#' view with target \eqn{\sqrt{v}}.
#'
#' For example, a monthly volatility of 3% corresponds to a monthly
#' variance of \eqn{0.03^2 = 0.0009}.
#'
#' @section Target feasibility:
#'
#' Variance targets must be finite and nonnegative. The implied second
#' raw moment must lie within the range of squared feature values
#' associated with positive prior probabilities.
#'
#' When multiple constraints are imposed, their targets must also
#' be jointly feasible.
#'
#' @param x <[`data-masking`][rlang::args_data_masking]> A numeric
#'   scenario variable or expression. It must resolve to a numeric vector
#'   or a rectangular panel of finite numeric values with one row per
#'   scenario. External observations must follow the same order as the
#'   model scenarios.
#' @param target A finite, nonnegative numeric vector containing exactly
#'   one variance target per feature in `x`. Targets are matched by
#'   position and are never recycled.
#'
#' @return An object of class `ffp_view_variance_spec` and
#'   `ffp_view_spec`.
#'
#' @seealso [ffp_view()], [view_mean()], [view_volatility()],
#'   [view_covariance()], [ffp_variance()], [ffp_diagnostics()]
#'
#' @references
#' Meucci, A. (2008). Fully Flexible Views: Theory and Practice.
#'
#' @export
#'
#' @examples
#' # Equivalence between variance and volatility views
#' # ------------------------------------------------
#'
#' # Consider a symmetric distribution of monthly equity and bond returns
#' scenarios <- expand.grid(
#'   equity = c(-0.06, -0.04, -0.02, 0.02, 0.04, 0.06),
#'   bonds = c(-0.03, -0.02, -0.01, 0.01, 0.02, 0.03)
#' )
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Specify an equity variance consistent with 3% monthly volatility
#' variance_fit <- model |>
#'   ffp_view(
#'     view_variance(equity, target = 0.03^2)
#'   ) |>
#'   ffp_fit()
#'
#' # Express the equivalent view in volatility units
#' volatility_fit <- model |>
#'   ffp_view(
#'     view_volatility(equity, target = 0.03)
#'   ) |>
#'   ffp_fit()
#'
#' # Both specifications produce the same posterior probabilities
#' all.equal(
#'   variance_fit$posterior,
#'   volatility_fit$posterior
#' )
#'
#' # Inspect the realized equity variance and volatility
#' ffp_variance(variance_fit, equity)
#' ffp_volatility(variance_fit, equity)
#'
#'
#' # Uncertainty in corporate cash flows
#' # ----------------------------------------
#'
#' # A corporate treasury department wants to assess how greater
#' # uncertainty about monthly cash outflows affects liquidity needs.
#' # Cash outflows are expressed in millions of US dollars.
#' scenarios <- data.frame(
#'   cash_outflows = c(0, 1, 2, 3, 4)
#' )
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Inspect the prior mean and variance
#' ffp_mean(model, cash_outflows)
#' ffp_variance(model, cash_outflows)
#'
#' # Target a 50% increase in the variance of monthly cash outflows
#' prior_variance <- ffp_variance(model, cash_outflows)$prior
#' target_variance <- 1.5 * prior_variance
#'
#' # Allow the posterior mean to change
#' fit <- model |>
#'   ffp_view(
#'     view_variance(cash_outflows, target = target_variance)
#'   ) |>
#'   ffp_fit()
#'
#' # Verify that the second raw moment constraint is satisfied
#' ffp_diagnostics(fit)
#'
#' # Inspect the mean, second raw moment, and realized variance
#' ffp_mean(
#'   fit,
#'   cash_outflows,
#'   second_moment = cash_outflows^2
#' )
#'
#' ffp_variance(fit, cash_outflows)
#'
#' # The realized variance differs from the target because the
#' # posterior mean has increased.
#'
#' # Alternatively, preserve the prior mean while imposing the
#' # same variance target
#' prior_mean <- ffp_mean(model, cash_outflows)$prior
#'
#' fixed_mean_fit <- model |>
#'   ffp_view(
#'     view_mean(cash_outflows, target = prior_mean),
#'     view_variance(cash_outflows, target = target_variance)
#'   ) |>
#'   ffp_fit()
#'
#' # The realized posterior variance now matches the specified target
#' ffp_mean(fixed_mean_fit, cash_outflows)
#' ffp_variance(fixed_mean_fit, cash_outflows)
#'
#' # The company maintains a liquidity reserve of USD 3 million.
#' # How does each specification affect the probability that monthly
#' # cash outflows exceed this reserve?
#' ffp_probability(
#'   fit,
#'   liquidity_shortfall = cash_outflows > 3
#' )
#'
#' ffp_probability(
#'   fixed_mean_fit,
#'   liquidity_shortfall = cash_outflows > 3
#' )
view_variance <- function(x, target) {

  call <- rlang::caller_env()

  if (missing(target)) {
    ffp_abort(
      c(
        "{.fn view_variance} requires {.arg target}.",
        "i" = "Supply exactly one variance target per feature in {.arg x}."
      ),
      class = "ffp_error_invalid_view",
      call = call
    )
  }

  x <- rlang::enquo(x)
  validate_view_x_spec(x = x, constructor = "view_variance", call = call)
  target <- validate_variance_target(target = target, call = call)

  new_view_spec(
    method = "variance",
    x = x,
    target = target,
    parameters = list(),
    class = "ffp_view_variance_spec"
  )
}


#' @exportS3Method
#' @noRd
bind_view.ffp_view_variance_spec <- function(view, model, call = rlang::caller_env()) {

  features <- resolve_view_features(expression = view$x, model = model, arg = "x", call = call)

  validate_variance_features(features = features, call = call)
  validate_target_feature_compatibility(target = view$target, features = features, call = call)

  new_bound_view(
    method = "variance",
    features = features,
    target = view$target,
    parameters = list(),
    metadata = list(expression = compact_view_label(view$x)),
    class = "ffp_view_variance"
  )
}


validate_variance_target <- function(target, call = rlang::caller_env()) {

  validate_numeric_view_target(target = target,call = call)

  if (any(target < 0)) {
    ffp_abort(
      c(
        "{.arg target} must contain non-negative variance values.",
        "i" = "Use zero or a positive value for each variance target."
      ),
      class = c("ffp_error_invalid_view_target", "ffp_error_invalid_view"),
      call = call
    )
  }

  target
}


validate_variance_features <- function(features, call = rlang::caller_env()) {

  values <- features$values

  numeric_features <- if (inherits(values, "data.frame")) {
    vapply(values, is.numeric, logical(1))
  } else {
    is.numeric(values)
  }

  if (!all(numeric_features)) {
    ffp_abort(
      c(
        "{.fn view_variance} requires numeric features.",
        "x" = "At least one feature in {.arg x} is not numeric.",
        "i" = "Use a quantitative scenario feature for a variance view."
      ),
      class = c(
        "ffp_error_invalid_view_features",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (anyNA(values)) {
    ffp_abort(
      c(
        "Variance-view features must not contain missing values.",
        "x" = "Found at least one {.val NA} or {.val NaN} value."
      ),
      class = c(
        "ffp_error_invalid_view_features",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (has_non_finite_feature_values(values)) {
    ffp_abort(
      c(
        "Variance-view features must contain only finite values.",
        "x" = "Found at least one {.val Inf} or {.val -Inf} value."
      ),
      class = c(
        "ffp_error_invalid_view_features",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  invisible(features)
}

# Covariance view ---------------------------------------------------------

#' Covariance view
#'
#' Creates a view specification on the covariance matrix of two or more
#' scenario variables using the prior means as references.
#'
#' The diagonal entries of the target matrix specify individual variances,
#' while the off-diagonal entries specify pairwise covariances.
#'
#' @section Mathematical definition:
#'
#' Let \eqn{\mathbf{X}_t} denote the vector of realizations of \eqn{K}
#' variables in scenario \eqn{t}, \eqn{p_t} its prior probability, and
#' \eqn{\widetilde{p}_t} its full-confidence posterior probability.
#'
#' Given \eqn{T} scenarios, the vector of prior means is:
#'
#' \deqn{
#'   \boldsymbol{\mu}_{\mathrm{prior}} =
#'   \sum_{t=1}^{T} p_t \mathbf{X}_t
#' }
#'
#' Following Meucci (2008), a target covariance matrix
#' \eqn{\boldsymbol{\Sigma}^*} is expressed as a set of constraints
#' on the second raw moments:
#'
#' \deqn{
#'   \sum_{t=1}^{T}
#'   \widetilde{p}_t \mathbf{X}_t \mathbf{X}_t^\top
#'   =
#'   \boldsymbol{\Sigma}^*
#'   + \boldsymbol{\mu}_{\mathrm{prior}}
#'   \boldsymbol{\mu}_{\mathrm{prior}}^\top
#' }
#'
#' For each pair of variables \eqn{i} and \eqn{j}, the corresponding
#' equality constraint is:
#'
#' \deqn{
#'   \sum_{t=1}^{T}
#'   \widetilde{p}_t X_{t,i} X_{t,j}
#'   =
#'   \Sigma_{ij}^*
#'   + \mu_{\mathrm{prior},i} \mu_{\mathrm{prior},j}
#' }
#'
#' Using the prior means as references preserves the linearity of the
#' constraints in the posterior probabilities.
#'
#' @section Realized posterior covariance matrix:
#'
#' The posterior means remain free to change unless explicitly
#' constrained with [view_mean()].
#'
#' Let \eqn{\boldsymbol{\mu}_{\mathrm{full}}} denote the vector of
#' means under the full-confidence posterior distribution:
#'
#' \deqn{
#'   \boldsymbol{\mu}_{\mathrm{full}} =
#'   \sum_{t=1}^{T} \widetilde{p}_t \mathbf{X}_t
#' }
#'
#' The realized posterior covariance matrix is:
#'
#' \deqn{
#'   \boldsymbol{\Sigma}_{\mathrm{full}} =
#'   \sum_{t=1}^{T}
#'   \widetilde{p}_t \mathbf{X}_t \mathbf{X}_t^\top
#'   - \boldsymbol{\mu}_{\mathrm{full}}
#'   \boldsymbol{\mu}_{\mathrm{full}}^\top
#' }
#'
#' When the second raw moment constraints are satisfied, substituting
#' the targeted second moments gives:
#'
#' \deqn{
#'   \begin{aligned}
#'   \boldsymbol{\Sigma}_{\mathrm{full}}
#'   =
#'   \boldsymbol{\Sigma}^*
#'   + \boldsymbol{\mu}_{\mathrm{prior}}
#'   \boldsymbol{\mu}_{\mathrm{prior}}^\top - \boldsymbol{\mu}_{\mathrm{full}}
#'   \boldsymbol{\mu}_{\mathrm{full}}^\top
#'   \end{aligned}
#' }
#'
#' Consequently, the realized posterior covariance matrix may differ
#' from the specified target when the outer product of the mean vector
#' changes after Entropy Pooling.
#'
#' To preserve the prior means and obtain the specified posterior
#' covariance matrix, additional [view_mean()] constraints can be
#' imposed using the prior means as targets, provided that all
#' constraints are jointly feasible.
#'
#' [ffp_diagnostics()] evaluates the constraints on the second raw
#' moments. Use [ffp_moments()] to inspect the realized covariance
#' matrix or [ffp_covariance()] to examine individual covariances.
#'
#' @section Number of constraints:
#'
#' Since a covariance matrix is symmetric, a single covariance view
#' involving \eqn{K} variables generates \eqn{K} constraints on
#' individual second moments and \eqn{K(K-1)/2} constraints on
#' cross moments.
#'
#' The total number of distinct equality constraints is:
#'
#' \deqn{
#'   K + \frac{K(K-1)}{2} = \frac{K(K+1)}{2}
#' }
#'
#' | Variables | Variances | Covariances | Total constraints |
#' |----------:|----------:|------------:|------------------:|
#' | 2 | 2 | 1 | 3 |
#' | 3 | 3 | 3 | 6 |
#' | 5 | 5 | 10 | 15 |
#' | 10 | 10 | 45 | 55 |
#' | 20 | 20 | 190 | 210 |
#' | 50 | 50 | 1,225 | 1,275 |
#' | 100 | 100 | 4,950 | 5,050 |
#'
#' The number of constraints grows quadratically with the number of
#' variables. Large covariance views may therefore substantially increase
#' the computational cost of fitting the model.
#'
#' The constraints need not be linearly independent. Their dependence
#' structure also depends on the available scenario data.
#'
#' @section Target covariance matrix:
#'
#' The target must be a finite, symmetric, positive semidefinite
#' covariance matrix with one row and column per feature.
#'
#' Singular covariance matrices are permitted. However, a mathematically
#' valid covariance matrix may still be incompatible with the available
#' scenarios or other imposed constraints.
#'
#' Diagonal entries are expressed in squared units of the corresponding
#' variables. Off-diagonal entries are expressed in the product of the
#' units of the two variables involved.
#'
#' The target covariance matrix must correspond to the original frequency
#' of the scenario data. No automatic annualization or frequency
#' conversion is performed.
#'
#' A covariance view requires the complete target matrix, including
#' individual variances. To specify a correlation structure using
#' prior means and standard deviations as references, see
#' [view_correlation()].
#'
#' @param x <[`data-masking`][rlang::args_data_masking]> A numeric
#'   scenario panel or expression resolving to at least two features,
#'   with one row per scenario. External observations must follow
#'   the same order as the model scenarios.
#' @param target A finite, symmetric, positive semidefinite covariance
#'   matrix with one row and column per feature in `x`. Features are
#'   matched by position. When both inputs are named, their names and
#'   order must match. No automatic reordering is performed.
#'
#' @return An object of class `ffp_view_covariance_spec` and
#'   `ffp_view_spec`.
#'
#' @seealso [ffp_view()], [view_mean()], [view_variance()],
#'   [view_volatility()], [view_correlation()], [ffp_covariance()],
#'   [ffp_moments()], [ffp_diagnostics()]
#'
#' @references
#' Meucci, A. (2008). Fully Flexible Views: Theory and Practice.
#'
#' @export
#'
#' @examples
#' # Portfolio risk under a stressed covariance matrix
#' # ------------------------------------------------
#'
#' # A portfolio manager holds a balanced portfolio invested
#' # 60% in equities and 40% in government bonds.
#' #
#' # Consider a symmetric distribution of hypothetical monthly returns.
#' scenarios <- expand.grid(
#'   equity = c(-0.06, -0.04, -0.02, 0.02, 0.04, 0.06),
#'   bonds = c(-0.03, -0.02, -0.01, 0.01, 0.02, 0.03)
#' )
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Inspect the prior covariance matrix
#' prior <- ffp_moments(scenarios)
#' prior$sigma
#'
#' # The risk department considers a stress scenario in which monthly
#' # volatility increases to 5% for equities and 2.5% for bonds,
#' # while their correlation rises to 0.80.
#' volatility <- c(0.05, 0.025)
#'
#' correlation <- matrix(
#'   c(
#'     1.00, 0.80,
#'     0.80, 1.00
#'   ),
#'   nrow = 2,
#'   byrow = TRUE
#' )
#'
#' # Construct the target covariance matrix
#' target_cov <- diag(volatility) %*%
#'   correlation %*%
#'   diag(volatility)
#'
#' target_cov
#'
#' # Incorporate the stressed covariance matrix
#' fit <- model |>
#'   ffp_view(
#'     view_covariance(
#'       x = scenarios,
#'       target = target_cov
#'     )
#'   ) |>
#'   ffp_fit()
#'
#' # Inspect the three underlying equality constraints
#' ffp_diagnostics(fit, level = "constraint")
#'
#' # Compare the target and realized covariance matrices
#' posterior <- ffp_moments(fit)
#'
#' target_cov
#' posterior$sigma
#'
#' # Examine the implications for covariance and correlation
#' ffp_covariance(fit, equity, bonds)
#' ffp_correlation(fit, equity, bonds)
#'
#' # How does the deterioration in diversification affect
#' # the volatility of the balanced portfolio?
#' ffp_volatility(
#'   fit,
#'   equity,
#'   bonds,
#'   balanced = 0.60 * equity + 0.40 * bonds
#' )
#'
#'
#' # Linear covariance shrinkage
#' # ----------------------------------------
#'
#' # Suppose the portfolio manager wants to assess the sensitivity
#' # of portfolio risk to a more regularized covariance estimate.
#' #
#' # Apply linear shrinkage to the stressed covariance matrix using
#' # a scaled identity matrix as the structured target.
#' sigma <- posterior$sigma
#' lambda <- 0.20
#'
#' # Construct the structured target using the average variance
#' average_variance <- mean(diag(sigma))
#' structured_cov <- average_variance * diag(ncol(sigma))
#'
#' # Shrink individual variances toward their average and
#' # pairwise covariances toward zero
#' shrunk_cov <- (1 - lambda) * sigma + lambda * structured_cov
#'
#' # Apply the new covariance target to the original model
#' shrunk_fit <- model |>
#'   ffp_view(
#'     view_covariance(
#'       x = scenarios,
#'       target = shrunk_cov
#'     )
#'   ) |>
#'   ffp_fit()
#'
#' # Compare the stressed, shrunk, and realized covariance matrices
#' sigma
#' shrunk_cov
#' ffp_moments(shrunk_fit)$sigma
#'
#' # Examine the implied correlation after shrinkage
#' ffp_correlation(shrunk_fit, equity, bonds)
#'
#' # Assess the impact of covariance shrinkage on portfolio volatility
#' ffp_volatility(
#'   shrunk_fit,
#'   equity,
#'   bonds,
#'   balanced = 0.60 * equity + 0.40 * bonds
#' )
view_covariance <- function(x, target) {

  call <- rlang::caller_env()

  if (missing(target)) {
    ffp_abort(
      c(
        "{.fn view_covariance} requires {.arg target}.",
        "i" = "Supply the complete target covariance matrix."
      ),
      class = "ffp_error_invalid_view",
      call = call
    )
  }

  x <- rlang::enquo(x)
  validate_view_x_spec(x = x, constructor = "view_covariance", call = call)
  target <- validate_covariance_target(target = target, call = call)

  new_view_spec(
    method = "covariance",
    x = x,
    target = target,
    parameters = list(),
    class = "ffp_view_covariance_spec"
  )
}


#' @exportS3Method
#' @noRd
bind_view.ffp_view_covariance_spec <- function(view, model, call = rlang::caller_env()) {

  features <- resolve_view_features(expression = view$x, model = model, arg = "x", call = call)

  validate_covariance_features(features = features, call = call)
  validate_covariance_compatibility(target = view$target, features = features, call = call)

  new_bound_view(
    method = "covariance",
    features = features,
    target = view$target,
    parameters = list(),
    metadata = list(
      expression = compact_view_label(view$x)
    ),
    class = "ffp_view_covariance"
  )
}


validate_covariance_target <- function(target, call = rlang::caller_env()) {

  tolerance <- sqrt(.Machine$double.eps)

  if (!is.matrix(target) || !is.numeric(target)) {
    ffp_abort(
      c(
        "{.arg target} must be a numeric matrix.",
        "i" = "Supply the complete target covariance matrix."
      ),
      class = c(
        "ffp_error_invalid_view_target",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (nrow(target) != ncol(target) || nrow(target) < 2L) {
    ffp_abort(
      c(
        "{.arg target} must be a square matrix with at least two features.",
        "x" = paste0(
          "Received a ",
          nrow(target),
          " by ",
          ncol(target),
          " matrix."
        )
      ),
      class = c(
        "ffp_error_invalid_view_target",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (anyNA(target)) {
    ffp_abort(
      c(
        "{.arg target} must not contain missing values.",
        "x" = "Found at least one {.val NA} or {.val NaN} value."
      ),
      class = c(
        "ffp_error_invalid_view_target",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (any(!is.finite(target))) {
    ffp_abort(
      c(
        "{.arg target} must contain only finite values.",
        "x" = "Found at least one {.val Inf} or {.val -Inf} value."
      ),
      class = c(
        "ffp_error_invalid_view_target",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (max(abs(target - t(target))) > tolerance) {
    ffp_abort(
      c(
        "{.arg target} must be symmetric.",
        "i" = "A covariance matrix must equal its transpose."
      ),
      class = c(
        "ffp_error_invalid_view_target",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  eigenvalues <- eigen(target, symmetric = TRUE, only.values = TRUE)$values

  if (min(eigenvalues) < -tolerance) {
    ffp_abort(
      c(
        "{.arg target} must be positive semidefinite.",
        "i" = "Supply a valid covariance matrix."
      ),
      class = c(
        "ffp_error_invalid_view_target",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  validate_covariance_target_names(target = target, call = call)

  target
}


validate_covariance_target_names <- function(target, call = rlang::caller_env()) {

  row_names <- rownames(target)
  col_names <- colnames(target)

  if (is.null(row_names) && is.null(col_names)) {
    return(invisible(target))
  }

  if (is.null(row_names) || is.null(col_names)) {
    ffp_abort(
      c(
        "Dimnames in {.arg target} must be complete.",
        "x" = "Supply both row names and column names, or neither."
      ),
      class = c(
        "ffp_error_invalid_view_target",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  invalid_names <- is.na(row_names) | !nzchar(row_names) | is.na(col_names) | !nzchar(col_names)

  if (any(invalid_names)) {
    ffp_abort(
      "{.arg target} must not contain missing or empty dimension names.",
      class = c(
        "ffp_error_invalid_view_target",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (anyDuplicated(row_names) || anyDuplicated(col_names)) {
    ffp_abort(
      "{.arg target} dimension names must be unique.",
      class = c(
        "ffp_error_invalid_view_target",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (!identical(row_names, col_names)) {
    ffp_abort(
      c(
        "Row and column names in {.arg target} must be identical.",
        "i" = "Use the same feature order on both dimensions."
      ),
      class = c(
        "ffp_error_invalid_view_target",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  invisible(target)
}


validate_covariance_features <- function(features, call = rlang::caller_env()) {

  if (feature_count(features) < 2L) {
    ffp_abort(
      c(
        "{.fn view_covariance} requires at least two features.",
        "i" = "Supply a scenario panel containing the variables to covary."
      ),
      class = c(
        "ffp_error_invalid_view_features",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  values <- features$values

  numeric_features <- if (inherits(values, "data.frame")) {
    vapply(values, is.numeric, logical(1))
  } else {
    is.numeric(values)
  }

  if (!all(numeric_features)) {
    ffp_abort(
      c(
        "{.fn view_covariance} requires numeric features.",
        "x" = "At least one feature in {.arg x} is not numeric."
      ),
      class = c(
        "ffp_error_invalid_view_features",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (anyNA(values)) {
    ffp_abort(
      c(
        "Covariance-view features must not contain missing values.",
        "x" = "Found at least one {.val NA} or {.val NaN} value."
      ),
      class = c(
        "ffp_error_invalid_view_features",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  if (has_non_finite_feature_values(values)) {
    ffp_abort(
      c(
        "Covariance-view features must contain only finite values.",
        "x" = "Found at least one {.val Inf} or {.val -Inf} value."
      ),
      class = c(
        "ffp_error_invalid_view_features",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  invisible(features)
}


validate_covariance_compatibility <- function(target, features, call = rlang::caller_env()) {

  n_features <- feature_count(features)

  if (nrow(target) != n_features) {
    ffp_abort(
      c(
        "{.arg target} must match the features in {.arg x}.",
        "x" = paste0(
          "{.arg x} contains ",
          n_features,
          " feature(s), but {.arg target} is a ",
          nrow(target),
          " by ",
          ncol(target),
          " matrix."
        )
      ),
      class = c(
        "ffp_error_incompatible_view",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  target_names <- rownames(target)
  feature_names <- features$names

  if (!is.null(target_names) && !is.null(feature_names)) {
    if (!identical(target_names, feature_names)) {
      ffp_abort(
        c(
          "Names in {.arg target} must match the feature order in {.arg x}.",
          "i" = "The package never reorders covariance targets automatically."
        ),
        class = c(
          "ffp_error_incompatible_view",
          "ffp_error_invalid_view"
        ),
        call = call
      )
    }
  }

  invisible(target)
}

# Marginal-distribution view ----------------------------------------------

#' Marginal distribution view
#'
#' @description
#' Specifies a view on one or more marginal distributions by matching
#' the raw moments of a target sample.
#'
#' The target sample provides a convenient way to incorporate
#' distributional information from historical observations, simulated
#' scenarios, or external forecasting models.
#'
#' @param x <[`data-masking`][rlang::args_data_masking]> A numeric
#'   vector, matrix, data frame, or expression that evaluates to one of
#'   these objects. Each row represents a scenario and each column
#'   represents a feature. External observations must follow the same
#'   order as the model scenarios. All values must be finite.
#'
#' @param target A numeric vector, matrix, or data frame representing
#'   the desired marginal distributions. Each observation is treated
#'   as equally likely. The sample may contain a different number of
#'   observations from `x` but must contain one variable per feature.
#'   When both inputs have variable names, their names and order must
#'   match exactly. All values must be finite.
#'
#' @param order The highest order of the raw moments to match.
#'   Supported values are `2L`, `3L`, and `4L`. Defaults to `2L`.
#'   All raw moments up to and including the specified order are
#'   matched simultaneously.
#'
#' @details
#' A marginal distribution view allows the user to specify desired
#' distributional characteristics through a sample of observations
#' without having to calculate and specify individual moment targets.
#'
#' Let \eqn{X_{t,j}} denote the realization of feature
#' \eqn{j = 1, \ldots, K} in scenario \eqn{t = 1, \ldots, T}, and let
#' \eqn{\widetilde{p}_t} denote the corresponding full-confidence
#' posterior probability.
#'
#' Let \eqn{Y_{n,j}} denote observation \eqn{n = 1, \ldots, N} of
#' feature \eqn{j} in the target sample.
#'
#' For a specified order \eqn{R}, the marginal moment constraints
#' are:
#'
#' \deqn{
#'   \sum_{t = 1}^{T} \widetilde{p}_t X_{t,j}^{r}
#'   =
#'   \frac{1}{N} \sum_{n = 1}^{N} Y_{n,j}^{r}
#' }
#'
#' for:
#'
#' \deqn{
#'   j = 1, \ldots, K
#'   \qquad
#'   r = 1, \ldots, R
#' }
#'
#' The original scenarios remain unchanged. Their probabilities are
#' adjusted to reproduce the specified marginal moments of the target
#' sample.
#'
#' The number of target observations \eqn{N} may differ from the
#' number of model scenarios \eqn{T}. Individual target observations
#' do not need to coincide with existing scenario realizations.
#'
#' @section Raw moments and distributional characteristics:
#' The `order` argument determines which characteristics of the
#' target distributions are incorporated into the posterior.
#'
#' | Order | Raw moments | Distributional characteristics |
#' |:------|:------------|:-------------------------------|
#' | `2L` | First through second | Mean and variance |
#' | `3L` | First through third | Mean, variance, and skewness |
#' | `4L` | First through fourth | Mean, variance, skewness, and kurtosis |
#'
#' Raw moments are used because they produce linear constraints on
#' the posterior probabilities.
#'
#' For example, the variance of a feature can be expressed in terms
#' of its first two raw moments:
#'
#' \deqn{
#'   \operatorname{Var}_{\widetilde{p}}(X)
#'   =
#'   \mathbb{E}_{\widetilde{p}}[X^2]
#'   -
#'   \left(\mathbb{E}_{\widetilde{p}}[X]\right)^2
#' }
#'
#' Matching the first two raw moments therefore reproduces both the
#' mean and the variance of the target distribution.
#'
#' Similarly, matching the first three or four raw moments reproduces
#' skewness or both skewness and kurtosis, respectively, provided
#' that the target variance is positive.
#'
#' The target moments are calculated using equal observation weights
#' without sample-size corrections. [ffp_stats()] reports kurtosis
#' as excess kurtosis.
#'
#' @section Number of constraints:
#' For \eqn{K} features and a maximum moment order of \eqn{R},
#' `view_marginal_distribution()` generates the following number of
#' linear equality constraints:
#'
#' \deqn{
#'   C = KR
#' }
#'
#' The number of constraints grows linearly with the number of
#' features and is independent of the number of observations in
#' the target sample.
#'
#' For example, matching the first four marginal moments of 25
#' features generates 100 equality constraints.
#'
#' @section Marginal distributions and dependence:
#' When multiple features are supplied, their marginal moments are
#' matched individually using the same posterior probability vector.
#'
#' The association between observations across columns of `target`
#' does not enter the moment constraints. Independently permuting
#' the observations within each target column therefore leaves the
#' constraints unchanged.
#'
#' This property allows marginal forecasts from separate models to
#' be incorporated without requiring their observations to represent
#' jointly simulated scenarios.
#'
#' Cross-moments, such as those involved in covariance, coskewness,
#' and cokurtosis, are not explicitly constrained. The dependence
#' structure among the original scenario variables may nevertheless
#' change as a consequence of probability reweighting.
#'
#' Use [view_joint_distribution()] to incorporate information about
#' both marginal moments and cross-moments.
#'
#' @section Distributional interpretation:
#' Matching a finite number of moments does not generally determine
#' a unique probability distribution.
#'
#' Two distributions may share the same mean, variance, skewness,
#' and kurtosis while exhibiting different quantiles, tail
#' probabilities, and other distributional characteristics.
#'
#' The entropy pooling problem determines the posterior probabilities
#' that satisfy the specified constraints while minimizing relative
#' entropy with respect to the prior distribution.
#'
#' @section Feasibility and numerical considerations:
#' Feasibility depends on the available scenarios, the support of the
#' prior distribution, and the other views imposed on the model.
#'
#' A valid target sample may imply moments that cannot be reproduced
#' by reweighting the available scenarios.
#'
#' Increasing `order` introduces additional constraints and may
#' reduce the set of feasible probability distributions. A target
#' sample that is feasible at a lower order may become infeasible
#' at a higher order.
#'
#' Higher-order moments are particularly sensitive to extreme
#' observations. Large differences in scale across features or
#' moment orders may also affect numerical stability.
#'
#' Solver settings can be customized through
#' [entropy_solver_control()]. Increasing the number of iterations
#' cannot resolve mathematically infeasible constraints.
#'
#' Use [ffp_diagnostics()] with `level = "constraint"` to inspect
#' the individual moment constraints.
#'
#' @section Temporal indices:
#' For data frames and tibbles, a single `Date` or `POSIXt` column
#' is treated as an observation index and excluded from the moment
#' calculations.
#'
#' The temporal indices of `x` and `target` need not match.
#'
#' @return
#' An object of class `ffp_view_marginal_distribution_spec` and
#' `ffp_view_spec` containing the marginal distribution view
#' specification.
#'
#' @references
#' Meucci, A. (2008). Fully Flexible Views: Theory and Practice.
#' *Risk*, 21(10), 97-102.
#'
#' @seealso
#' [ffp_view()], [view_mean()], [view_variance()],
#' [view_joint_distribution()], [view_copula()],
#' [ffp_stats()], and [ffp_diagnostics()].
#'
#' @export
#'
#' @examples
#' # Example 1: Same mean and variance, different tail risk
#' # -----------------------------------------------------------------
#' # A trading desk is reviewing the daily profit and loss (P&L)
#' # distribution of a trading strategy.
#' #
#' # An external risk model produces a new distribution with the
#' # same mean, variance and skewness as the original distribution
#' # but with a higher probability of extreme outcomes.
#' #
#' # P&L is expressed in millions of USD.
#'
#' scenarios <- data.frame(
#'   pnl = rep(
#'     c(-3, -2, 0, 2, 3),
#'     times = c(1, 10, 3, 10, 1)
#'   )
#' )
#'
#' target <- data.frame(
#'   pnl = rep(
#'     c(-3, -2, 0, 2, 3),
#'     times = c(5, 1, 13, 1, 5)
#'   )
#' )
#'
#' # Compare the original and target distributional characteristics.
#' ffp_stats(scenarios)
#' ffp_stats(target)
#'
#' # Both distributions have a mean of zero, a variance of 3.92,
#' # and zero skewness. Their fourth moments differ substantially.
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Match the first two raw moments.
#' fit_2 <- model |>
#'   ffp_view(
#'     view_marginal_distribution(
#'       x = pnl,
#'       target = target,
#'       order = 2L
#'     )
#'   ) |>
#'   ffp_fit()
#'
#' # Match the first four raw moments.
#' fit_4 <- model |>
#'   ffp_view(
#'     view_marginal_distribution(
#'       x = pnl,
#'       target = target,
#'       order = 4L
#'     )
#'   ) |>
#'   ffp_fit()
#'
#' # Compare the resulting distributional characteristics.
#' ffp_stats(fit_2)
#' ffp_stats(fit_4)
#'
#' # Inspect the four underlying moment constraints.
#' ffp_diagnostics(fit_4, level = "constraint")
#'
#' # Evaluate the probability of losing at least USD 3 million.
#' ffp_probability(
#'   fit_2,
#'   severe_loss = pnl <= -3
#' )
#'
#' ffp_probability(
#'   fit_4,
#'   severe_loss = pnl <= -3
#' )
#'
#' # Matching the first two moments leaves the prior probabilities
#' # unchanged. The same would hold for the first three moments.
#' #
#' # Incorporating the fourth moment increases the probability of
#' # a severe loss from 4% to 20%.
#' #
#' # The probability of a severe loss is now five times as high,
#' # even though expected P&L, volatility, and skewness remain
#' # unchanged.
#' #
#' # In this particular example, the five distinct P&L outcomes and
#' # the four moment constraints, together with normalization,
#' # uniquely determine the probability mass at each outcome.
#'
#'
#' # Example 2: Electricity demand and renewable generation risk
#' # -----------------------------------------------------------------
#' # An electricity retailer is assessing its exposure to the
#' # short-term electricity market.
#' #
#' # The commercial team provides a forecast distribution for
#' # electricity demand. A separate meteorological model provides
#' # a forecast distribution for wind generation.
#' #
#' # The two forecasts are produced independently, so observations
#' # in corresponding rows do not represent joint scenarios.
#' #
#' # All energy quantities are expressed in MWh.
#'
#' scenarios <- expand.grid(
#'   demand = c(100, 120, 140),
#'   wind_generation = c(10, 30, 50)
#' )
#'
#' target <- data.frame(
#'   demand = c(100, 120, 140, 140),
#'   wind_generation = c(10, 10, 30, 50)
#' )
#'
#' # Incorporate the marginal forecasts from both models.
#' fit <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform()) |>
#'   ffp_view(
#'     view_marginal_distribution(
#'       x = scenarios,
#'       target = target,
#'       order = 2L
#'     )
#'   ) |>
#'   ffp_fit()
#'
#' # Compare the target and fitted marginal moments.
#' ffp_stats(target)
#' ffp_stats(fit)
#'
#' # Two features and two moment orders generate four constraints.
#' ffp_diagnostics(fit, level = "constraint")
#'
#' # Expected demand increases from 120 to 125 MWh.
#' # Expected wind generation decreases from 30 to 25 MWh.
#'
#' # Evaluate the resulting net electricity demand.
#' ffp_mean(
#'   fit,
#'   net_demand = demand - wind_generation
#' )
#'
#' # The retailer has already contracted an additional 110 MWh
#' # of electricity supply.
#'
#' contracted_energy <- 110
#'
#' # Evaluate the probability of an energy shortfall.
#' ffp_probability(
#'   fit,
#'   energy_shortfall =
#'     demand - wind_generation > contracted_energy
#' )
#'
#' # Estimate the volume of additional electricity purchases.
#' ffp_mean(
#'   fit,
#'   spot_purchase = pmax(
#'     demand - wind_generation - contracted_energy,
#'     0
#'   )
#' )
#'
#' # Assume a spot electricity price of USD 200 per MWh.
#' spot_price <- 200
#'
#' # Evaluate the expected cost of additional electricity purchases.
#' ffp_mean(
#'   fit,
#'   procurement_cost = spot_price * pmax(
#'     demand - wind_generation - contracted_energy,
#'     0
#'   )
#' )
#'
#' # Expected net demand increases from 90 to 100 MWh, remaining
#' # below the contracted supply of 110 MWh.
#' #
#' # Nevertheless, the probability of an energy shortfall increases
#' # from approximately 11.11% to 25%.
#' #
#' # Expected additional electricity purchases increase from
#' # approximately 2.22 to 5 MWh, raising the expected procurement
#' # cost from approximately USD 444.44 to USD 1,000.
#' #
#' # The retailer can use these results to reassess its contracted
#' # supply and exposure to the short-term electricity market.
#' #
#' # All scenarios, forecasts, and operating assumptions are
#' # hypothetical.
view_marginal_distribution <- function(x, target, order = 2L) {

  call <- rlang::caller_env()

  if (missing(target)) {
    ffp_abort(
      c(
        "{.fn view_marginal_distribution} requires {.arg target}.",
        "i" = "Supply an empirical sample representing the desired marginal distribution."
      ),
      class = "ffp_error_invalid_view",
      call = call
    )
  }

  x <- rlang::enquo(x)

  validate_view_x_spec(x = x, constructor = "view_marginal_distribution", call = call)

  order <- validate_distribution_view_order(order = order, call = call)
  target_features <- as_distribution_target_features(target = target, call = call)
  validate_distribution_view_features(features = target_features, constructor = "view_marginal_distribution", arg = "target", call = call)

  new_view_spec(
    method = "marginal_distribution",
    x = x,
    target = target,
    parameters = list(order = order),
    class = "ffp_view_marginal_distribution_spec"
  )
}


#' @exportS3Method
#' @noRd
bind_view.ffp_view_marginal_distribution_spec <- function(view, model, call = rlang::caller_env()) {

  features <- resolve_view_features(expression = view$x, model = model, arg = "x", call = call)
  features <- normalize_distribution_features(features = features, arg = "x", call = call)

  validate_distribution_view_features(features = features, constructor = "view_marginal_distribution", arg = "x", call = call)

  target <- as_distribution_target_features(target = view$target, call = call)

  validate_distribution_view_features(features = target,constructor = "view_marginal_distribution", arg = "target", call = call)
  validate_distribution_target_compatibility(features = features, target = target, call = call)

  new_bound_view(
    method = "marginal_distribution",
    features = features,
    target = target,
    parameters = list(order = view$parameters$order),
    metadata = list(expression = compact_view_label(view$x)),
    class = "ffp_view_marginal_distribution"
  )
}


as_distribution_target_features <- function(target, call = rlang::caller_env()) {

  source_class <- first_class(target)
  target <- strip_distribution_temporal_column(x = target, arg = "target", call = call)

  if (inherits(target, "xts")) {
    values        <- as.matrix(target)
    feature_names <- colnames(values)

  } else if (inherits(target, "ts")) {
    values <- if (is.null(dim(target))) {
      as.vector(target)
    } else {
      as.matrix(target)
    }

    feature_names <- if (is.null(dim(values))) {
      NULL
    } else {
      colnames(values)
    }

  } else if (inherits(target, "data.frame")) {

    list_columns <- vapply(target, is.list, logical(1))

    if (any(list_columns)) {

      column_names <- names(target)[list_columns]
      column_names <- paste0("`", column_names, "`", collapse = ", ")

      ffp_abort(
        c(
          "{.arg target} must not contain list-columns.",
          "x" = paste0("Found list-column(s): ", column_names, "."),
          "i" = "Each target variable must be stored in an atomic column."
        ),
        class = distribution_input_error_class("target"),
        call = call
      )
    }

    values        <- target
    feature_names <- names(target)

  } else if (is.matrix(target)) {

    values        <- target
    feature_names <- colnames(target)

  } else if (is.array(target)) {

    if (length(dim(target)) > 2L) {
      ffp_abort(
        c(
          "{.arg target} must have at most two dimensions.",
          "x" = "Arrays with more than two dimensions are not supported."
        ),
        class = distribution_input_error_class("target"),
        call = call
      )
    }

    values        <- as.matrix(target)
    feature_names <- colnames(values)

  } else if (is.atomic(target) && is.null(dim(target))) {

    values        <- target
    feature_names <- NULL

  } else {
    ffp_abort(
      c(
        "Unsupported distribution input in {.arg target}.",
        "x" = paste0("Received an object of class `", source_class, "`."),
        "i" = paste0("Use a numeric vector, matrix, data frame, tibble, {.cls ts}, {.cls mts}, or {.cls xts} object.")
      ),
      class = distribution_input_error_class("target"),
      call = call
    )
  }

  features <- new_ffp_feature_set(values = values, feature_names = feature_names, source_class = source_class)

  if (feature_observation_count(features) == 0L) {
    ffp_abort(
      c(
        "{.arg target} must contain at least one observation.",
        "i" = "Each row represents one draw from the target distribution."
      ),
      class = distribution_input_error_class("target"),
      call = call
    )
  }

  if (feature_count(features) == 0L) {
    ffp_abort(
      "{.arg target} must contain at least one distribution variable.",
      class = distribution_input_error_class("target"),
      call = call
    )
  }

  validate_distribution_target_names(feature_names = features$names,call = call)

  features
}

validate_distribution_target_names <- function(feature_names, call = rlang::caller_env()) {

  if (is.null(feature_names)) {
    return(invisible(feature_names))
  }

  unnamed <- is.na(feature_names) | !nzchar(feature_names)

  if (all(unnamed)) {
    return(invisible(feature_names))
  }

  if (any(unnamed)) {
    ffp_abort(
      c(
        "Variable names in {.arg target} must be complete.",
        "x" = "Some target variables are named while others are unnamed."
      ),
      class = distribution_input_error_class("target"),
      call = call
    )
  }

  duplicated_names <- unique(feature_names[duplicated(feature_names)])

  if (length(duplicated_names) > 0L) {
    duplicated_names <- paste0("`", duplicated_names, "`", collapse = ", ")

    ffp_abort(
      c(
        "Variable names in {.arg target} must be unique.",
        "x" = paste0("Duplicated name(s): ", duplicated_names, ".")
      ),
      class = distribution_input_error_class("target"),
      call = call
    )
  }

  invisible(feature_names)
}

distribution_input_error_class <- function(arg) {
  if (identical(arg, "target")) {
    return(c("ffp_error_invalid_view_target", "ffp_error_invalid_view"))
  }
  c("ffp_error_invalid_view_features", "ffp_error_invalid_view")
}

is_temporal_distribution_column <- function(x) {
  inherits(x, "Date") || inherits(x, "POSIXt")
}


strip_distribution_temporal_column <- function(x, arg, call = rlang::caller_env()) {

  if (!inherits(x, "data.frame")) {
    return(x)
  }

  temporal  <- vapply(x, is_temporal_distribution_column, logical(1))
  positions <- which(temporal)

  if (length(positions) > 1L) {
    column_names <- names(x)[positions]
    column_names <- paste0("`", column_names, "`", collapse = ", ")

    ffp_abort(
      c(
        paste0("Cannot determine a unique temporal index in {.arg ", arg, "}."),
        "x" = paste0("Found multiple {.cls Date} or {.cls POSIXt} columns: ", column_names, "."),
        "i" = paste0("Keep at most one temporal column identifying the observations.")
      ),
      class = distribution_input_error_class(arg),
      call = call
    )
  }

  if (length(positions) == 1L) {
    x <- x[-positions]
  }

  if (NCOL(x) == 0L) {
    ffp_abort(
      c(
        paste0(
          "{.arg ", arg, "} must contain at least one distribution variable."),
          "i" = paste0("Temporal index columns are not treated as distribution variables."
        )
      ),
      class = distribution_input_error_class(arg),
      call = call
    )
  }

  x
}


validate_distribution_view_order <- function(order, call = rlang::caller_env()) {

  valid <- is.numeric(order) && is.null(dim(order)) && length(order) == 1L && !is.na(order) && is.finite(order) && order == as.integer(order) && order %in% 2:4

  if (!valid) {
    ffp_abort(
      c(
        "{.arg order} must be one of {.val 2}, {.val 3}, or {.val 4}.",
        "i" = "The default {.code order = 2L} matches the first two raw moments."
      ),
      class = c(
        "ffp_error_invalid_view_order",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  as.integer(order)
}


validate_distribution_view_features <- function(features, constructor, arg, call = rlang::caller_env()) {

  values <- features$values

  numeric_features <- if (inherits(values, "data.frame")) {
    vapply(values, is.numeric, logical(1))
  } else {
    is.numeric(values)
  }

  if (!all(numeric_features)) {
    ffp_abort(
      c(
        paste0("{.fn ", constructor, "} requires numeric distributions."),
        "x" = paste0("At least one variable in {.arg ", arg, "} is not numeric.")
      ),
      class = distribution_input_error_class(arg),
      call = call
    )
  }

  if (anyNA(values)) {
    ffp_abort(
      c(
        paste0("{.arg ", arg, "} must not contain missing values."),
        "x" = "Found at least one {.val NA} or {.val NaN} value."
      ),
      class = distribution_input_error_class(arg),
      call = call
    )
  }

  if (has_non_finite_feature_values(values)) {
    ffp_abort(
      c(
        paste0("{.arg ", arg, "} must contain only finite values."),
        "x" = "Found at least one {.val Inf} or {.val -Inf} value."
      ),
      class = distribution_input_error_class(arg),
      call = call
    )
  }

  invisible(features)
}


validate_distribution_target_compatibility <- function(features, target, call = rlang::caller_env()) {

  n_features        <- feature_count(features)
  n_target_features <- feature_count(target)

  if (n_target_features != n_features) {
    ffp_abort(
      c(
        "{.arg target} is incompatible with the view features.",
        "x" = paste0("{.arg x} contains ", n_features, " feature(s), but {.arg target} contains ", n_target_features, "."),
        "i" = "Supply exactly one target distribution per feature in {.arg x}."
      ),
      class = c(
        "ffp_error_incompatible_view",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  feature_names <- features$names
  target_names  <- target$names

  if (!is.null(feature_names) && !is.null(target_names) && !identical(feature_names, target_names)) {
    ffp_abort(
      c(
        "Variable names in {.arg target} must match {.arg x} exactly.",
        "x" = "The target variables have different names or a different order.",
        "i" = "The package never reorders distribution targets automatically."
      ),
      class = c(
        "ffp_error_incompatible_view",
        "ffp_error_invalid_view"
      ),
      call = call
    )
  }

  invisible(target)
}

#' Joint distribution view
#'
#' @description
#' Specifies a view on the joint distribution of two or more features
#' by matching the raw moments and cross-moments of a target sample.
#'
#' Joint distribution views incorporate information about both the
#' marginal distributions of individual features and their dependence
#' structure.
#'
#' @param x <[`data-masking`][rlang::args_data_masking]> A numeric
#'   matrix, data frame, or expression that evaluates to a rectangular
#'   panel containing at least two features. Each row represents a
#'   scenario and each column represents a feature. External observations
#'   must follow the same order as the model scenarios. All values must
#'   be finite.
#'
#' @param target A numeric matrix or data frame representing the desired
#'   joint distribution. Each row represents an equally likely joint
#'   observation. The sample may contain a different number of
#'   observations from `x` but must contain one variable per feature.
#'   When both inputs have variable names, their names and order must
#'   match exactly. All values must be finite.
#'
#' @param order The highest total degree of the raw moments and
#'   cross-moments to match. Supported values are `2L`, `3L`, and `4L`.
#'   Defaults to `2L`. All moments up to and including the specified
#'   order are matched simultaneously.
#'
#' @details
#' A joint distribution view allows the user to specify desired
#' distributional characteristics through a sample of joint observations
#' without having to calculate and specify individual moment and
#' cross-moment targets.
#'
#' Let \eqn{X_{t,j}} denote the realization of feature
#' \eqn{j = 1, \ldots, K} in scenario \eqn{t = 1, \ldots, T}, and let
#' \eqn{\widetilde{p}_t} denote the corresponding full-confidence
#' posterior probability.
#'
#' Let \eqn{Y_{n,j}} denote observation \eqn{n = 1, \ldots, N} of
#' feature \eqn{j} in the target sample.
#'
#' For a specified order \eqn{R}, the joint moment constraints are:
#'
#' \deqn{
#'   \sum_{t = 1}^{T}
#'   \widetilde{p}_t
#'   \prod_{j = 1}^{K} X_{t,j}^{r_j}
#'   =
#'   \frac{1}{N}
#'   \sum_{n = 1}^{N}
#'   \prod_{j = 1}^{K} Y_{n,j}^{r_j}
#' }
#'
#' for all combinations of non-negative integer exponents
#' \eqn{r_1, \ldots, r_K} satisfying:
#'
#' \deqn{
#'   1 \leq \sum_{j = 1}^{K} r_j \leq R
#' }
#'
#' The original scenarios remain unchanged. Their probabilities are
#' adjusted to reproduce the specified moments and cross-moments of
#' the target sample.
#'
#' The number of target observations \eqn{N} may differ from the
#' number of model scenarios \eqn{T}. Individual target observations
#' do not need to coincide with existing scenario realizations.
#'
#' @section Understanding joint moments:
#' Consider two features \eqn{X} and \eqn{Y}. The following table
#' illustrates the terms introduced at each degree and the cumulative
#' number of moment constraints.
#'
#' | Degree | Additional terms | Cumulative constraints |
#' |:------:|:-----------------|-----------------------:|
#' | 1 | \eqn{X,\ Y} | 2 |
#' | 2 | \eqn{X^2,\ XY,\ Y^2} | 5 |
#' | 3 | \eqn{X^3,\ X^2Y,\ XY^2,\ Y^3} | 9 |
#' | 4 | \eqn{X^4,\ X^3Y,\ X^2Y^2,\ XY^3,\ Y^4} | 14 |
#'
#' Each term represents an expectation that is matched to its
#' counterpart in the target sample.
#'
#' The `order` argument is cumulative. For example, `order = 3L`
#' incorporates all first-, second-, and third-degree terms.
#'
#' - `order = 2L` matches means, variances, and covariances.
#' - `order = 3L` additionally matches third-order moments, including
#'   those associated with skewness and coskewness.
#' - `order = 4L` additionally matches fourth-order moments, including
#'   those associated with kurtosis and cokurtosis.
#'
#' Standardized moments are defined when the corresponding marginal
#' variances are positive.
#'
#' Raw moments are used because they produce linear constraints on
#' the posterior probabilities. The corresponding central moments
#' can be obtained from combinations of these raw moments.
#'
#' @section Interpreting cross-moments:
#' Cross-moments describe how different features behave together.
#'
#' Let \eqn{\mu_X} and \eqn{\mu_Y} denote the posterior means of
#' \eqn{X} and \eqn{Y}, respectively.
#'
#' The second-order central cross-moment is the covariance:
#'
#' \deqn{
#'   \operatorname{Cov}_{\widetilde{p}}(X,Y)
#'   =
#'   \mathbb{E}_{\widetilde{p}}
#'   \left[(X - \mu_X)(Y - \mu_Y)\right]
#' }
#'
#' It measures the linear association between the two features.
#'
#' A third-order central cross-moment is:
#'
#' \deqn{
#'   \mathbb{E}_{\widetilde{p}}
#'   \left[(X - \mu_X)^2(Y - \mu_Y)\right]
#' }
#'
#' This quantity captures whether large deviations of one feature
#' tend to occur when the other feature is above or below its mean.
#'
#' A fourth-order central cross-moment is:
#'
#' \deqn{
#'   \mathbb{E}_{\widetilde{p}}
#'   \left[(X - \mu_X)^2(Y - \mu_Y)^2\right]
#' }
#'
#' This quantity captures information about the joint magnitude of
#' deviations from the respective means.
#'
#' Higher-order cross-moments can reveal forms of dependence that
#' are not captured by covariance or linear correlation.
#'
#' @section Marginal and joint distribution views:
#' [view_marginal_distribution()] matches the marginal moments of
#' each feature individually. `view_joint_distribution()` additionally
#' matches the cross-moments among features.
#'
#' For two features and `order = 2L`, both specifications match the
#' expectations of:
#'
#' \deqn{
#'   X,\quad Y,\quad X^2,\quad Y^2
#' }
#'
#' The joint distribution view also matches:
#'
#' \deqn{
#'   \mathbb{E}_{\widetilde{p}}[XY]
#' }
#'
#' Consequently, each row of `target` must represent a meaningful
#' joint observation.
#'
#' Permuting entire rows of the target sample leaves all moment
#' constraints unchanged. Independently permuting observations within
#' individual columns may change the cross-moments while preserving
#' the marginal moments.
#'
#' Use [view_marginal_distribution()] when the target variables
#' represent separate marginal forecasts without a meaningful
#' association across observations.
#'
#' @section Number of constraints:
#' For \eqn{K} features and a maximum moment order of \eqn{R},
#' [view_marginal_distribution()] generates the following number of
#' linear equality constraints:
#'
#' \deqn{
#'   C_{\mathrm{marginal}} = KR
#' }
#'
#' The corresponding number of constraints generated by
#' `view_joint_distribution()` is:
#'
#' \deqn{
#'   C_{\mathrm{joint}} =
#'   \binom{K + R}{R} - 1
#' }
#'
#' The following table illustrates how the number of constraints
#' grows across different specifications.
#'
#' | Features | Marginal (4) | Joint (2) | Joint (3) | Joint (4) |
#' |---------:|-------------:|----------:|----------:|----------:|
#' | 2        | 8            | 5         | 9         | 14        |
#' | 5        | 20           | 20        | 55        | 125       |
#' | 10       | 40           | 65        | 285       | 1,000     |
#' | 20       | 80           | 230       | 1,770     | 10,625    |
#' | 50       | 200          | 1,325     | 23,425    | 316,250   |
#'
#' Numbers in parentheses indicate the maximum moment order.
#' Constraint counts exclude probability normalization and include
#' potentially redundant moment constraints.
#'
#' When working with a large number of features, consider applying
#' higher-order joint distribution views to selected groups of
#' variables for which the additional dependence information is
#' economically relevant.
#'
#' @section Distributional interpretation:
#' Matching a finite number of joint moments does not generally
#' determine a unique joint probability distribution.
#'
#' Two distributions may share the same moments and cross-moments
#' through the fourth order while exhibiting different joint tail
#' probabilities and other dependence characteristics.
#'
#' The entropy pooling problem determines the posterior probabilities
#' that satisfy the specified constraints while minimizing relative
#' entropy with respect to the prior distribution.
#'
#' @section Feasibility and numerical considerations:
#' Feasibility depends on the available scenarios, the support of the
#' prior distribution, and the other views imposed on the model.
#'
#' A target sample may have feasible marginal moments while implying
#' cross-moments that cannot be reproduced by reweighting the
#' available scenarios.
#'
#' Increasing `order` introduces additional constraints and may
#' reduce the set of feasible probability distributions. Higher-order
#' moments may also introduce linear dependencies among constraints.
#'
#' Extreme observations and large differences in scale across
#' features or moment orders may affect numerical stability.
#'
#' Solver settings can be customized through
#' [entropy_solver_control()]. Increasing the number of iterations
#' cannot resolve mathematically infeasible constraints.
#'
#' Use [ffp_diagnostics()] with `level = "constraint"` to inspect
#' the individual moment and cross-moment constraints.
#'
#' @section Temporal indices:
#' For data frames and tibbles, a single `Date` or `POSIXt` column
#' is treated as an observation index and excluded from the moment
#' calculations.
#'
#' The temporal indices of `x` and `target` need not match.
#'
#' @return
#' An object of class `ffp_view_joint_distribution_spec` and
#' `ffp_view_spec` containing the joint distribution view
#' specification.
#'
#' @references
#' Meucci, A. (2008). Fully Flexible Views: Theory and Practice.
#' *Risk*, 21(10), 97-102.
#'
#' @seealso
#' [ffp_view()], [view_marginal_distribution()],
#' [view_covariance()], [view_correlation()], [view_copula()],
#' [ffp_moments()], and [ffp_diagnostics()].
#'
#' @export
#'
#' @examples
#' # Example 1: Basis risk in a futures hedge
#' # -----------------------------------------------------------------
#' # A commodity producer uses futures contracts to hedge its
#' # exposure to changes in the spot price of a commodity.
#' #
#' # The effectiveness of the hedge depends on how closely changes
#' # in the futures price track changes in the spot price.
#' #
#' # Price changes are expressed in USD per unit.
#'
#' scenarios <- expand.grid(
#'   spot = c(-5, 0, 5),
#'   futures = c(-5, 0, 5)
#' )
#'
#' # Construct a target sample in which simultaneous price movements
#' # in the same direction occur more frequently.
#'
#' target <- rbind(
#'   scenarios,
#'   data.frame(
#'     spot = rep(c(-5, 0, 5), each = 9),
#'     futures = rep(c(-5, 0, 5), each = 9)
#'   )
#' )
#'
#' # The original and target samples have identical marginal
#' # distributions. Their correlations are 0 and 0.75, respectively.
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Match the marginal moments of both price changes.
#' marginal_fit <- model |>
#'   ffp_view(
#'     view_marginal_distribution(
#'       x = scenarios,
#'       target = target,
#'       order = 2L
#'     )
#'   ) |>
#'   ffp_fit()
#'
#' # Additionally incorporate the covariance between price changes.
#' joint_fit <- model |>
#'   ffp_view(
#'     view_joint_distribution(
#'       x = scenarios,
#'       target = target,
#'       order = 2L
#'     )
#'   ) |>
#'   ffp_fit()
#'
#' # Compare the marginal volatilities.
#' ffp_volatility(marginal_fit, spot, futures)
#' ffp_volatility(joint_fit, spot, futures)
#'
#' # Compare the implied correlations.
#' ffp_correlation(marginal_fit, spot, futures)
#' ffp_correlation(joint_fit, spot, futures)
#'
#' # Consider a long position in the physical commodity hedged
#' # with an equivalent short position in futures.
#'
#' ffp_volatility(
#'   marginal_fit,
#'   hedged_pnl = spot - futures
#' )
#'
#' ffp_volatility(
#'   joint_fit,
#'   hedged_pnl = spot - futures
#' )
#'
#' # Both specifications preserve the individual price volatilities
#' # of approximately USD 4.08 per unit.
#' #
#' # The marginal view leaves the correlation unchanged at zero.
#' # The joint view increases the correlation to 0.75.
#' #
#' # Incorporating the dependence information reduces the estimated
#' # volatility of the hedged position from approximately USD 5.77
#' # to USD 2.89 per unit, a reduction of 50%.
#' #
#' # The difference in estimated hedge effectiveness arises entirely
#' # from the covariance between the two price changes.
#'
#'
#' # Example 2: Option portfolios and implied volatility shocks
#' # -----------------------------------------------------------------
#' # A derivatives desk manages a delta-neutral option portfolio
#' # with negative gamma and negative vega.
#' #
#' # The portfolio is exposed to large movements in the underlying
#' # asset and increases in implied volatility.
#' #
#' # The risk management team believes that large movements in the
#' # underlying asset tend to coincide with increases in implied
#' # volatility, regardless of the direction of the price movement.
#' #
#' # How does this dependence affect portfolio risk?
#'
#' scenarios <- expand.grid(
#'   spot_change = -2:2,
#'   iv_change = -2:2
#' )
#'
#' # Spot returns are expressed in percentage points.
#' # Changes in implied volatility are expressed in volatility points.
#'
#' # Construct scenario frequencies that associate large absolute
#' # spot returns with increases in implied volatility.
#'
#' frequency <- with(
#'   scenarios,
#'   5 + (spot_change^2 - 2) * iv_change
#' )
#'
#' target <- scenarios[
#'   rep(seq_len(nrow(scenarios)), times = frequency),
#' ]
#'
#' # Inspect the frequency of each combination of risk factors.
#' with(target, table(spot_change, iv_change))
#'
#' # The original and target samples have identical marginal
#' # distributions and zero linear correlation.
#' #
#' # Their higher-order dependence characteristics differ.
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform())
#'
#' # Match means, variances, and covariance.
#' fit_2 <- model |>
#'   ffp_view(
#'     view_joint_distribution(
#'       x = scenarios,
#'       target = target,
#'       order = 2L
#'     )
#'   ) |>
#'   ffp_fit()
#'
#' # Incorporate all moments and cross-moments through order four.
#' fit_4 <- model |>
#'   ffp_view(
#'     view_joint_distribution(
#'       x = scenarios,
#'       target = target,
#'       order = 4L
#'     )
#'   ) |>
#'   ffp_fit()
#'
#' # Compare the linear correlations between the risk factors.
#' ffp_correlation(fit_2, spot_change, iv_change)
#' ffp_correlation(fit_4, spot_change, iv_change)
#'
#' # Examine the third-order cross-moment relating squared spot
#' # returns to changes in implied volatility.
#' ffp_mean(
#'   fit_2,
#'   cross_moment = spot_change^2 * iv_change
#' )
#'
#' ffp_mean(
#'   fit_4,
#'   cross_moment = spot_change^2 * iv_change
#' )
#'
#' # Linear correlation remains zero under both specifications.
#' # The third-order cross-moment increases from zero to 1.12
#' # under the fourth-order specification.
#'
#' # Consider a simplified gamma-vega approximation to portfolio
#' # profit and loss (P&L), expressed in thousands of USD.
#' #
#' # The gamma contribution is -10 times the squared spot return.
#' # The vega contribution is -15 times the change in implied
#' # volatility.
#'
#' ffp_mean(
#'   fit_4,
#'   option_pnl = -10 * spot_change^2 - 15 * iv_change
#' )
#'
#' # Compare the estimated portfolio volatilities.
#' ffp_volatility(
#'   fit_2,
#'   option_pnl = -10 * spot_change^2 - 15 * iv_change
#' )
#'
#' ffp_volatility(
#'   fit_4,
#'   option_pnl = -10 * spot_change^2 - 15 * iv_change
#' )
#'
#' # Expected P&L remains unchanged at approximately -USD 20,000.
#' #
#' # Portfolio volatility increases from approximately USD 27,019
#' # to USD 32,650, an increase of approximately 20.84%.
#' #
#' # The means, variances, and linear correlation of the underlying
#' # risk factors remain unchanged.
#' #
#' # The additional risk arises because losses associated with
#' # negative gamma tend to coincide with losses associated with
#' # negative vega.
#' #
#' # The fourth-order specification also matches the fourth moment
#' # of spot returns, which is required to determine the variance
#' # of the quadratic gamma contribution.
#'
#' # Inspect the 14 underlying moment constraints.
#' ffp_diagnostics(fit_4, level = "constraint")
#'
#' # This hypothetical example ignores time decay, rebalancing
#' # costs, and other option sensitivities to isolate the effect
#' # of higher-order dependence.
view_joint_distribution <- function(x, target, order = 2L) {

  call <- rlang::caller_env()

  if (missing(target)) {
    ffp_abort(
      c(
        "{.fn view_joint_distribution} requires {.arg target}.",
        "i" = "Supply an empirical sample representing the desired joint distribution."
      ),
      class = "ffp_error_invalid_view",
      call = call
    )
  }

  x <- rlang::enquo(x)

  validate_view_x_spec(x = x, constructor = "view_joint_distribution", call = call)

  order <- validate_distribution_view_order(order = order, call = call)
  target_features <- as_distribution_target_features(target = target, call = call)

  validate_distribution_view_features(features = target_features, constructor = "view_joint_distribution", arg = "target", call = call)
  validate_joint_distribution_dimension(features = target_features, arg = "target", call = call)

  new_view_spec(
    method = "joint_distribution",
    x = x,
    target = target,
    parameters = list(order = order),
    class = "ffp_view_joint_distribution_spec"
  )
}


#' @exportS3Method
#' @noRd
bind_view.ffp_view_joint_distribution_spec <- function(view, model, call = rlang::caller_env()) {

  features <- resolve_view_features(expression = view$x, model = model, arg = "x", call = call)
  features <- normalize_distribution_features(features = features, arg = "x", call = call)

  validate_distribution_view_features(features = features, constructor = "view_joint_distribution", arg = "x", call = call)
  validate_joint_distribution_dimension(features = features, arg = "x", call = call)

  target <- as_distribution_target_features(target = view$target, call = call)
  validate_distribution_view_features(features = target, constructor = "view_joint_distribution", arg = "target", call = call)
  validate_joint_distribution_dimension(features = target,arg = "target", call = call)
  validate_distribution_target_compatibility(features = features,target = target, call = call)

  new_bound_view(
    method = "joint_distribution",
    features = features,
    target = target,
    parameters = list(order = view$parameters$order),
    metadata = list(expression = compact_view_label(view$x)),
    class = "ffp_view_joint_distribution"
  )
}


validate_joint_distribution_dimension <- function(features, arg, call = rlang::caller_env()) {

  n_features <- feature_count(features)

  if (n_features < 2L) {
    ffp_abort(
      c(
        "{.fn view_joint_distribution} requires at least two variables.",
        "x" = paste0(
          "{.arg ",
          arg,
          "} contains ",
          n_features,
          " variable."
        ),
        "i" = "Use {.fn view_marginal_distribution} for a univariate distribution."
      ),
      class = distribution_input_error_class(arg),
      call = call
    )
  }

  invisible(features)
}

#' Copula view
#'
#' @description
#' Specifies a view on the dependence structure of two or more
#' features expressed on the uniform scale.
#'
#' The view combines the theoretical moments of uniform marginal
#' distributions with empirical cross-moments obtained from a
#' target copula.
#'
#' @param x <[`data-masking`][rlang::args_data_masking]> A numeric
#'   matrix, data frame, or expression that evaluates to a rectangular
#'   panel containing at least two features on the uniform scale.
#'   Each row represents a scenario and each column represents a
#'   feature. External observations must follow the same order as
#'   the model scenarios. All values must be finite and lie in
#'   `[0, 1]`.
#'
#' @param target A numeric matrix or data frame representing the
#'   desired copula. Each row represents an equally likely joint
#'   observation on the uniform scale. The sample may contain a
#'   different number of observations from `x` but must contain one
#'   variable per feature. When both inputs have variable names,
#'   their names and order must match exactly. All values must be
#'   finite and lie in `[0, 1]`.
#'
#' @param order The highest total degree of the raw moments and
#'   cross-moments to match. Supported values are `2L`, `3L`, and
#'   `4L`. Defaults to `2L`. All moments up to and including the
#'   specified order are matched simultaneously.
#'
#' @details
#' A copula describes the dependence structure among random variables
#' independently of their individual marginal distributions.
#'
#' Expressing observations on the uniform scale allows dependence
#' relationships to be studied across variables with different units,
#' scales, and distributional characteristics.
#'
#' Let \eqn{X_1, \ldots, X_K} denote continuous random variables with
#' marginal cumulative distribution functions
#' \eqn{F_1, \ldots, F_K}.
#'
#' The probability integral transform maps each variable to the
#' uniform scale:
#'
#' \deqn{
#'   U_j = F_j(X_j)
#' }
#'
#' Each transformed variable has a uniform marginal distribution:
#'
#' \deqn{
#'   U_j \sim \mathcal{U}(0,1)
#' }
#'
#' The copula is the joint cumulative distribution function of the
#' transformed variables:
#'
#' \deqn{
#'   C(u_1, \ldots, u_K)
#'   =
#'   \mathbb{P}(U_1 \leq u_1, \ldots, U_K \leq u_K)
#' }
#'
#' By Sklar's theorem, the original joint cumulative distribution
#' function can be expressed as:
#'
#' \deqn{
#'   F(x_1, \ldots, x_K)
#'   =
#'   C\left(F_1(x_1), \ldots, F_K(x_K)\right)
#' }
#'
#' This representation separates the marginal distributions from
#' the dependence structure among the variables.
#'
#' @section Constructing pseudo-observations:
#' Both `x` and `target` must be supplied on the uniform scale.
#' The transformation is performed by the user before specifying
#' the copula view.
#'
#' When the marginal distributions are unknown, empirical
#' pseudo-observations can be constructed using normalized ranks.
#'
#' For a sample of \eqn{T} scenarios, the pseudo-observation
#' associated with feature \eqn{j} in scenario \eqn{t} is:
#'
#' \deqn{
#'   U_{t,j}
#'   =
#'   \frac{\operatorname{rank}(X_{t,j})}{T + 1}
#' }
#'
#' Similarly, for a target sample containing \eqn{N} observations:
#'
#' \deqn{
#'   V_{n,j}
#'   =
#'   \frac{\operatorname{rank}(Y_{n,j})}{N + 1}
#' }
#'
#' Ranks are calculated separately within each feature and sample
#' when estimating their respective empirical marginal distributions.
#' Dividing by the sample size plus one keeps pseudo-observations
#' strictly inside the unit interval.
#'
#' Average ranks provide one possible convention for handling tied
#' observations. Variables with many ties may provide a poor
#' approximation to continuous uniform marginals.
#'
#' Conventional empirical ranks assign equal weight to observations.
#' When pseudo-observations are intended to reflect a nonuniform
#' prior distribution, an appropriate weighted cumulative distribution
#' function should be used instead.
#'
#' @section Marginal moment constraints:
#' Let \eqn{U_{t,j}} denote the realization of feature
#' \eqn{j = 1, \ldots, K} on the uniform scale in scenario
#' \eqn{t = 1, \ldots, T}, and let \eqn{\widetilde{p}_t} denote the
#' corresponding full-confidence posterior probability.
#'
#' The raw moments of a continuous uniform distribution on
#' \eqn{[0,1]} are known analytically:
#'
#' \deqn{
#'   \mathbb{E}[U^r]
#'   =
#'   \int_0^1 u^r \, du
#'   =
#'   \frac{1}{r + 1}
#' }
#'
#' For a specified order \eqn{R}, the marginal moment constraints
#' are therefore:
#'
#' \deqn{
#'   \sum_{t = 1}^{T}
#'   \widetilde{p}_t U_{t,j}^{r}
#'   =
#'   \frac{1}{r + 1}
#' }
#'
#' for:
#'
#' \deqn{
#'   j = 1, \ldots, K
#'   \qquad
#'   r = 1, \ldots, R
#' }
#'
#' The following table presents the theoretical marginal moments
#' used by `view_copula()`.
#'
#' | Moment | Theoretical value |
#' |:-------|:------------------|
#' | \eqn{\mathbb{E}[U]} | \eqn{1/2} |
#' | \eqn{\mathbb{E}[U^2]} | \eqn{1/3} |
#' | \eqn{\mathbb{E}[U^3]} | \eqn{1/4} |
#' | \eqn{\mathbb{E}[U^4]} | \eqn{1/5} |
#'
#' Matching the first two marginal moments implies:
#'
#' \deqn{
#'   \operatorname{Var}_{\widetilde{p}}(U)
#'   =
#'   \frac{1}{3} - \frac{1}{4}
#'   =
#'   \frac{1}{12}
#' }
#'
#' These marginal moment targets are independent of the empirical
#' marginal moments of the target sample.
#'
#' @section Cross-moment constraints:
#' Let \eqn{V_{n,j}} denote observation \eqn{n = 1, \ldots, N} of
#' feature \eqn{j} in the target copula.
#'
#' Cross-moments are estimated from the joint observations of the
#' target sample:
#'
#' \deqn{
#'   \sum_{t = 1}^{T}
#'   \widetilde{p}_t
#'   \prod_{j = 1}^{K} U_{t,j}^{r_j}
#'   =
#'   \frac{1}{N}
#'   \sum_{n = 1}^{N}
#'   \prod_{j = 1}^{K} V_{n,j}^{r_j}
#' }
#'
#' for all combinations of non-negative integer exponents
#' \eqn{r_1, \ldots, r_K} containing at least two positive
#' exponents and satisfying:
#'
#' \deqn{
#'   2 \leq \sum_{j = 1}^{K} r_j \leq R
#' }
#'
#' For two features \eqn{U} and \eqn{V}, `order = 2L` matches the
#' empirical cross-moment associated with \eqn{UV}.
#'
#' Setting `order = 3L` additionally incorporates the cross-moments
#' associated with:
#'
#' \deqn{
#'   U^2V,\quad UV^2
#' }
#'
#' Setting `order = 4L` further incorporates the cross-moments
#' associated with:
#'
#' \deqn{
#'   U^3V,\quad U^2V^2,\quad UV^3
#' }
#'
#' Higher-order cross-moments capture additional information about
#' the dependence structure among the transformed variables.
#'
#' @section Joint distribution views and copula views:
#' [view_joint_distribution()] obtains both marginal moments and
#' cross-moments from the target sample.
#'
#' `view_copula()` combines theoretical uniform marginal moments
#' with empirical cross-moments from the target sample.
#'
#' For two features on the uniform scale and `order = 2L`, the
#' corresponding moment targets are:
#'
#' | Moment | Joint distribution view | Copula view |
#' |:-------|:------------------------|:------------|
#' | \eqn{\mathbb{E}[U]} | Empirical | \eqn{1/2} |
#' | \eqn{\mathbb{E}[V]} | Empirical | \eqn{1/2} |
#' | \eqn{\mathbb{E}[U^2]} | Empirical | \eqn{1/3} |
#' | \eqn{\mathbb{E}[V^2]} | Empirical | \eqn{1/3} |
#' | \eqn{\mathbb{E}[UV]} | Empirical | Empirical |
#'
#' Both specifications generate the same number of linear equality
#' constraints for a given number of features and moment order:
#'
#' \deqn{
#'   C = \binom{K + R}{R} - 1
#' }
#'
#' Each row of `target` must represent a meaningful joint observation.
#' Independently permuting observations within individual columns
#' may change the implied dependence structure.
#'
#' @section Copula views and rank correlation:
#' For two variables with continuous uniform marginal distributions,
#' their correlation can be expressed as:
#'
#' \deqn{
#'   \operatorname{Corr}(U,V)
#'   =
#'   \frac{
#'     \mathbb{E}[UV] - 1/4
#'   }{
#'     1/12
#'   }
#'   =
#'   12\mathbb{E}[UV] - 3
#' }
#'
#' When the variables are obtained through the probability integral
#' transform of continuous random variables, this expression
#' corresponds to Spearman's rank correlation.
#'
#' For a two-dimensional target copula, the correlation implied by
#' the second-order moment constraints is:
#'
#' \deqn{
#'   \rho_{\widetilde{p}}
#'   =
#'   \frac{12}{N}
#'   \sum_{n = 1}^{N} V_{n,1}V_{n,2} - 3
#' }
#'
#' In finite samples, this value may differ from the sample
#' correlation of the target pseudo-observations because their
#' empirical marginal moments may differ from the theoretical
#' uniform moments.
#'
#' @section Distributional interpretation:
#' A copula view adjusts the probabilities assigned to the original
#' scenarios through moment constraints imposed on the uniform scale.
#'
#' The model itself may retain the original scenario variables in
#' their measurement units. An external panel of pseudo-observations
#' can be supplied to `x`, provided that its rows correspond to the
#' same scenarios in the same order.
#'
#' This allows the implications of a dependence view to be evaluated
#' directly on the original variables and on quantities derived
#' from them.
#'
#' Matching a finite number of moments does not generally reproduce
#' the entire target copula or preserve the complete original marginal
#' distributions.
#'
#' In particular, matching higher-order cross-moments does not
#' guarantee the reproduction of joint tail probabilities or tail
#' dependence coefficients.
#'
#' Use [view_probability()] when the objective is to impose a specific
#' probability on a joint event.
#'
#' @section Feasibility and numerical considerations:
#' Feasibility depends on the available scenarios, the support of the
#' prior distribution, and the other views imposed on the model.
#'
#' A finite sample of pseudo-observations may be unable to reproduce
#' the theoretical uniform marginal moments together with the
#' empirical cross-moments of the target sample.
#'
#' Small samples, repeated observations, and limited coverage of the
#' unit interval may restrict the set of feasible moment combinations.
#'
#' Increasing `order` introduces additional constraints and may
#' increase the numerical difficulty of the optimization problem.
#'
#' Solver settings can be customized through
#' [entropy_solver_control()]. Increasing the number of iterations
#' cannot resolve mathematically infeasible constraints.
#'
#' Use [ffp_diagnostics()] with `level = "constraint"` to inspect
#' the individual marginal and cross-moment constraints.
#'
#' @section Temporal indices:
#' For data frames and tibbles, a single `Date` or `POSIXt` column
#' is treated as an observation index and excluded from the moment
#' calculations.
#'
#' The temporal indices of `x` and `target` need not match.
#'
#' @return
#' An object of class `ffp_view_copula_spec` and `ffp_view_spec`
#' containing the copula view specification.
#'
#' @references
#' Meucci, A. (2008). Fully Flexible Views: Theory and Practice.
#' *Risk*, 21(10), 97-102.
#'
#' Sklar, A. (1959). Fonctions de repartition a n dimensions et
#' leurs marges. *Publications de l'Institut de Statistique de
#' l'Universite de Paris*, 8, 229-231.
#'
#' @seealso
#' [ffp_view()], [view_marginal_distribution()],
#' [view_joint_distribution()], [view_correlation()],
#' [view_probability()], [ffp_correlation()],
#' and [ffp_diagnostics()].
#'
#' @export
#'
#' @examples
#' # Example 1: Understanding dependence on the uniform scale
#' # -----------------------------------------------------------------
#' # Consider two independent variables represented on a grid of
#' # equally likely scenarios on the uniform scale.
#'
#' grid <- seq(0.1, 0.9, by = 0.1)
#'
#' scenarios <- expand.grid(
#'   u = grid,
#'   v = grid
#' )
#'
#' # An external sample provides information about the desired
#' # dependence structure between the two variables.
#'
#' observations <- data.frame(
#'   u = c(10, 20, 30, 40, 50),
#'   v = c(15, 35, 25, 55, 45)
#' )
#'
#' # Construct empirical pseudo-observations using normalized ranks.
#' to_uniform <- function(x) {
#'   rank(x, ties.method = "average") / (length(x) + 1)
#' }
#'
#' target <- as.data.frame(
#'   lapply(observations, to_uniform)
#' )
#'
#' target
#'
#' # Calculate the empirical cross-moment of the target copula.
#' target_cross_moment <- mean(target$u * target$v)
#'
#' target_cross_moment
#'
#' # Calculate the correlation implied by the copula constraints.
#' 12 * target_cross_moment - 3
#'
#' # Compare it with the sample correlation of the pseudo-observations.
#' stats::cor(target$u, target$v)
#'
#' # The empirical cross-moment is approximately 0.2944.
#' # Combined with the theoretical uniform marginal moments, it
#' # implies a correlation of approximately 0.5333.
#' #
#' # The sample correlation of the pseudo-observations is 0.8.
#' # The difference arises from the finite-sample marginal moments.
#'
#' fit <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform()) |>
#'   ffp_view(
#'     view_copula(
#'       x = scenarios,
#'       target = target,
#'       order = 2L
#'     )
#'   ) |>
#'   ffp_fit()
#'
#' # Verify the five moment constraints directly.
#' ffp_mean(
#'   fit,
#'   u,
#'   v,
#'   u_squared = u^2,
#'   v_squared = v^2,
#'   cross_moment = u * v
#' )
#'
#' # Both posterior means equal 1/2.
#' # Both posterior second raw moments equal 1/3.
#' # The posterior cross-moment equals approximately 0.2944.
#'
#' # Compare the prior and posterior correlations.
#' ffp_correlation(fit, u, v)
#'
#' # The correlation increases from zero to approximately 0.5333.
#'
#' # Inspect the underlying marginal and cross-moment constraints.
#' ffp_diagnostics(fit, level = "constraint")
#'
#'
#' # Example 2: Bank liquidity risk and simultaneous funding pressures
#' # -----------------------------------------------------------------
#' # A commercial bank is assessing the adequacy of its liquidity
#' # buffer under adverse funding conditions.
#' #
#' # The bank faces two potential sources of cash outflows.
#' #
#' # - Customers withdrawing deposits.
#' # - Borrowers drawing on committed credit facilities.
#' #
#' # The risk management team believes that unusually large deposit
#' # withdrawals may coincide with unusually large credit drawdowns
#' # during periods of financial distress.
#' #
#' # How would stronger dependence between these two sources of
#' # funding pressure affect the bank's liquidity requirements?
#'
#' # Construct a grid of 400 equally likely joint scenarios.
#' n <- 20L
#'
#' grid <- (seq_len(n) - 0.5) / n
#'
#' copula <- expand.grid(
#'   withdrawals = grid,
#'   credit_drawdowns = grid
#' )
#'
#' # Map the uniform observations into hypothetical cash outflows
#' # expressed in millions of USD.
#'
#' scenarios <- data.frame(
#'   withdrawals = 100 * copula$withdrawals^2,
#'   credit_drawdowns = 80 * copula$credit_drawdowns^2
#' )
#'
#' # Construct a target copula with stronger positive dependence.
#' # The aligned observations represent simultaneous movements
#' # toward the same marginal percentiles.
#'
#' aligned <- data.frame(
#'   withdrawals = grid,
#'   credit_drawdowns = grid
#' )
#'
#' target <- rbind(
#'   copula,
#'   aligned[
#'     rep(seq_len(n), each = 3L * n),
#'   ]
#' )
#'
#' # The target sample combines 25% independent observations with
#' # 75% perfectly aligned observations while preserving the
#' # empirical marginal distributions of the original grid.
#'
#' # Calculate the correlation implied by the target cross-moment.
#' 12 * mean(target$withdrawals * target$credit_drawdowns) - 3
#'
#' # Specify the model in monetary units and impose the dependence
#' # view using the corresponding observations on the uniform scale.
#'
#' fit <- ffp_model(scenarios) |>
#'   ffp_prior(prior_uniform()) |>
#'   ffp_view(
#'     view_copula(
#'       x = copula,
#'       target = target,
#'       order = 2L
#'     )
#'   ) |>
#'   ffp_fit()
#'
#' # Verify the dependence view on the uniform scale.
#' ffp_correlation(fit, copula)
#'
#' # The correlation increases from zero to approximately 0.7481.
#'
#' # Evaluate the implications in the original monetary units.
#' ffp_mean(
#'   fit,
#'   withdrawals,
#'   credit_drawdowns,
#'   total_outflow = withdrawals + credit_drawdowns
#' )
#'
#' # The bank maintains a liquidity buffer of USD 120 million.
#' liquidity_buffer <- 120
#'
#' # Evaluate the probability that total cash outflows exceed
#' # the available liquidity buffer.
#' ffp_probability(
#'   fit,
#'   liquidity_shortfall =
#'     withdrawals + credit_drawdowns > liquidity_buffer
#' )
#'
#' # Estimate the expected amount of emergency funding required.
#' ffp_mean(
#'   fit,
#'   emergency_funding = pmax(
#'     withdrawals + credit_drawdowns - liquidity_buffer,
#'     0
#'   )
#' )
#'
#' # Evaluate the probability that both sources of cash outflows
#' # exceed the 90th percentiles of their respective continuous
#' # reference distributions.
#'
#' withdrawal_threshold <- 100 * 0.90^2
#' drawdown_threshold <- 80 * 0.90^2
#'
#' ffp_probability(
#'   fit,
#'   simultaneous_stress =
#'     withdrawals > withdrawal_threshold &
#'     credit_drawdowns > drawdown_threshold
#' )
#'
#' # Expected total cash outflows remain close to USD 60 million
#' # under both distributions.
#' #
#' # The probability of simultaneous funding pressures increases
#' # from 1% to approximately 3.39%.
#' #
#' # The probability of exceeding the liquidity buffer increases
#' # from 7.75% to approximately 17.10%.
#' #
#' # Expected emergency funding requirements increase from
#' # approximately USD 1.37 million to USD 3.66 million.
#' #
#' # Stronger dependence more than doubles the probability of a
#' # liquidity shortfall despite little change in expected outflows.
#' #
#' # The bank can use these results to reassess the adequacy of
#' # its liquidity buffer and contingent funding arrangements.
#' #
#' # All distributions, scenarios, and funding assumptions are
#' # hypothetical.
view_copula <- function(x, target, order = 2L) {

  call <- rlang::caller_env()

  if (missing(target)) {
    ffp_abort(
      c(
        "{.fn view_copula} requires {.arg target}.",
        "i" = "Supply an empirical sample representing the desired target copula."
      ),
      class = "ffp_error_invalid_view",
      call = call
    )
  }

  x <- rlang::enquo(x)

  validate_view_x_spec(x = x, constructor = "view_copula", call = call)
  order <- validate_distribution_view_order(order = order, call = call)
  target_features <- as_distribution_target_features(target = target, call = call)
  validate_copula_features(features = target_features, arg = "target", call = call)
  validate_copula_dimension(features = target_features, arg = "target", call = call)

  new_view_spec(
    method = "copula",
    x = x,
    target = target,
    parameters = list(order = order),
    class = "ffp_view_copula_spec"
  )
}


#' @exportS3Method
#' @noRd
bind_view.ffp_view_copula_spec <- function(view, model, call = rlang::caller_env()) {

  features <- resolve_view_features(expression = view$x, model = model, arg = "x", call = call)
  features <- normalize_distribution_features(features = features, arg = "x", call = call)

  validate_copula_features(features = features, arg = "x", call = call)
  validate_copula_dimension(features = features, arg = "x", call = call)

  target <- as_distribution_target_features(target = view$target, call = call)

  validate_copula_features(features = target, arg = "target", call = call)
  validate_copula_dimension(features = target, arg = "target", call = call)

  validate_distribution_target_compatibility(features = features, target = target, call = call)

  new_bound_view(
    method = "copula",
    features = features,
    target = target,
    parameters = list(order = view$parameters$order),
    metadata = list(expression = compact_view_label(view$x)),
    class = "ffp_view_copula"
  )
}


validate_copula_features <- function(features, arg, call = rlang::caller_env()) {

  validate_distribution_view_features(
    features = features,
    constructor = "view_copula",
    arg = arg,
    call = call
  )

  values <- features$values

  outside_unit_interval <- if (inherits(values, "data.frame")) {
    any(
      vapply(
        values,
        function(column) {
          any(column < 0 | column > 1)
        },
        logical(1)
      )
    )
  } else {
    any(values < 0 | values > 1)
  }

  if (outside_unit_interval) {
    ffp_abort(
      c(
        paste0(
          "{.arg ",
          arg,
          "} must contain copula values in [0, 1]."
        ),
        "x" = "Found at least one value outside the unit interval.",
        "i" = paste0(
          "Supply copula observations or pseudo-observations rather ",
          "than raw scenario values."
        )
      ),
      class = distribution_input_error_class(arg),
      call = call
    )
  }

  invisible(features)
}


validate_copula_dimension <- function(features, arg, call = rlang::caller_env()) {

  n_features <- feature_count(features)

  if (n_features < 2L) {
    ffp_abort(
      c(
        "{.fn view_copula} requires at least two variables.",
        "x" = paste0(
          "{.arg ",
          arg,
          "} contains ",
          n_features,
          " variable."
        ),
        "i" = "A copula describes dependence between two or more variables."
      ),
      class = distribution_input_error_class(arg),
      call = call
    )
  }

  invisible(features)
}

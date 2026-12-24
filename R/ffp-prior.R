# Prior specifications ----------------------------------------------------

new_prior_spec <- function(method, parameters = list(), class) {
  structure(
    list(method = method, parameters = parameters),
    class = c(class, "ffp_prior_spec")
  )
}


#' Uniform prior
#'
#' Creates a prior specification that assigns equal probability to every
#' scenario in an FFP model.
#'
#' Given \eqn{T} scenarios, the probability assigned to each scenario is:
#'
#' \deqn{
#'   p_t = \frac{1}{T}
#'   \qquad t = 1, \ldots, T
#' }
#'
#' When applied to historical observations, a uniform prior corresponds
#' to the empirical distribution, with each observation receiving the
#' same weight regardless of its age or market conditions.
#'
#' A uniform prior maximizes the effective number of scenarios (ENS),
#' which equals the total number of scenarios.
#'
#' The probabilities are realized only when the specification is applied
#' to an [ffp_model] with [ffp_prior()].
#'
#' @return An object of class `ffp_prior_uniform` and `ffp_prior_spec`.
#'
#' @seealso [ffp_prior()], [prior_custom()], [ffp_ens()]
#'
#' @export
#'
#' @examples
#' # Consider five equally likely asset returns
#' returns <- c(-0.08, -0.03, 0.01, 0.04, 0.07)
#'
#' model <- ffp_model(returns) |>
#'   ffp_prior(prior_uniform())
#'
#' # Each scenario receives a probability of 20%
#' model$prior
#'
#' # Uniform probabilities reproduce the arithmetic mean
#' mean(returns)
#' ffp_mean(model)
#'
#' # The effective number of scenarios equals the sample size
#' ffp_ens(model)
prior_uniform <- function() {
  new_prior_spec(method = "uniform", parameters = list(), class = "ffp_prior_uniform")
}


#' Custom prior
#'
#' Creates a prior specification from a user-supplied vector of
#' probabilities.
#'
#' A custom prior allows scenario probabilities to be obtained from
#' external models, expert assessments or other sources of information.
#'
#' Given \eqn{T} scenarios, the supplied probability vector
#' \eqn{\mathbf{p} = (p_1, \ldots, p_T)} must satisfy:
#'
#' \deqn{
#'   p_t \geq 0
#'   \quad \text{for all } t
#'   \qquad \text{and} \qquad
#'   \sum_{t=1}^{T} p_t = 1
#' }
#'
#' The supplied probabilities must be finite and sum to one within
#' numerical tolerance. Small floating-point deviations from unity
#' are corrected automatically.
#'
#' Zero probabilities are allowed. Scenarios assigned zero prior
#' probability cannot receive positive posterior probability through
#' Entropy Pooling.
#'
#' Probabilities are matched to scenarios strictly by position. Names
#' attached to probabilities are ignored and removed with a warning.
#'
#' The number of probabilities must match the number of scenarios when
#' the specification is applied with [ffp_prior()].
#'
#' @param probabilities A numeric vector of nonnegative probabilities
#'   that sum to one.
#'
#' @return An object of class `ffp_prior_custom` and `ffp_prior_spec`.
#'
#' @seealso [ffp_prior()], [prior_uniform()], [ffp_mean()],
#'   [ffp_probability()]
#'
#' @export
#'
#' @examples
#' # A Brazilian exporter expects to receive USD 10 million in three months.
#' # The economic research department provides five exchange rate scenarios
#' # expressed in Brazilian reais per US dollar.
#' scenarios <- data.frame(
#'   exchange_rate = c(4.60, 4.90, 5.20, 5.50, 5.90)
#' )
#'
#' # Assign the probabilities provided by the research department
#' probabilities <- c(0.10, 0.20, 0.40, 0.20, 0.10)
#'
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_custom(probabilities))
#'
#' model$prior
#'
#' # The treasury department considers hedging 70% of the receivables
#' # by selling US dollars forward at BRL 5.25 per US dollar.
#' receivables <- 10
#' forward_rate <- 5.25
#' hedge_ratio <- 0.70
#'
#' # Compute cash inflows in millions of Brazilian reais
#' # under each exchange rate scenario
#' unhedged <- receivables * scenarios$exchange_rate
#'
#' hedged <- receivables * (
#'   hedge_ratio * forward_rate +
#'     (1 - hedge_ratio) * scenarios$exchange_rate
#' )
#'
#' # Compare expected cash inflows with and without the hedge
#' ffp_mean(model, unhedged, hedged)
#'
#' # What is the probability that cash inflows fall below BRL 50 million?
#' ffp_probability(
#'   model,
#'   unhedged = unhedged < 50,
#'   hedged = hedged < 50
#' )
prior_custom <- function(probabilities) {
  call <- rlang::caller_env()
  validate_probability_vector(probabilities = probabilities, arg = "probabilities", call = call)
  if (!is.null(names(probabilities))) {
    cli::cli_warn(
      c(
        "Names in {.arg probabilities} are ignored.",
        "i" = "Probabilities are matched to scenarios by position.",
        "i" = "Scenario labels and indexes belong to the scenario data."
      ),
      class = c("ffp_warning_named_probabilities", "ffp_warning"),
      call = call
    )
  }
  probabilities <- canonicalize_probabilities(probabilities)
  new_prior_spec(method = "custom", parameters = list(probabilities = probabilities), class = "ffp_prior_custom")
}


#' Exponential-decay prior
#'
#' Creates a prior specification that assigns progressively greater
#' probability to more recent scenarios using exponential decay.
#'
#' Exponential decay is useful when recent observations are considered
#' more representative of current market conditions than older observations.
#'
#' @section Mathematical definition:
#'
#' Let \eqn{T} denote the number of scenarios and \eqn{h} the half-life
#' measured in observations. The probability assigned to scenario
#' \eqn{t} is:
#'
#' \deqn{
#'   p_t =
#'   \frac{2^{-(T-t)/h}}
#'   {\sum_{s=1}^{T} 2^{-(T-s)/h}}
#' }
#'
#' The last scenario is treated as the most recent observation and
#' receives the highest probability.
#'
#' For an integer half-life \eqn{h < T}, the probability assigned to
#' a scenario observed \eqn{h} periods earlier is half that of the
#' most recent scenario:
#'
#' \deqn{
#'   p_{T-h} = \frac{1}{2}p_T
#' }
#'
#' The corresponding exponential decay rate \eqn{\lambda} is:
#'
#' \deqn{
#'   \lambda = \frac{\log(2)}{h}
#' }
#'
#' @section Interpreting the half-life:
#'
#' The half-life determines how quickly the influence of past
#' observations declines.
#'
#' For example, with monthly observations and `half_life = 12`,
#' the relative weights decline as follows:
#'
#' | Scenario age | Relative weight |
#' |:-------------|----------------:|
#' | Most recent observation | 100% |
#' | 12 months | 50% |
#' | 24 months | 25% |
#' | 36 months | 12.5% |
#' | 48 months | 6.25% |
#' | 60 months | 3.125% |
#'
#' These weights are expressed relative to the most recent observation.
#' The resulting scenario probabilities are normalized to sum to one.
#'
#' Shorter half-lives concentrate probability on recent observations
#' and reduce the effective number of scenarios (ENS). Longer half-lives
#' distribute probability more evenly across observations, approaching
#' a uniform prior as the half-life increases.
#'
#' @section Temporal ordering:
#'
#' The half-life is measured in observations rather than calendar time.
#' The elapsed time between consecutive observations does not affect
#' the decay rate, even when a temporal index is available.
#'
#' If the model contains a temporal scenario index, the index must be
#' ordered from oldest to newest. Scenarios are never reordered
#' automatically.
#'
#' @param half_life A positive finite number giving the half-life in
#'   observations.
#'
#' @return An object of class `ffp_prior_exp_decay` and `ffp_prior_spec`.
#'
#' @seealso [ffp_prior()], [prior_uniform()], [prior_rolling_window()],
#'   [half_life()], [ffp_ens()]
#'
#' @export
#'
#' @examples
#' # A risk manager wants to assess how the choice of half-life
#' # affects monthly volatility estimates for stocks and bonds.
#' model <- ffp_model(market_scenarios)
#'
#' # Assign equal probability to all observations
#' uniform <- model |>
#'   ffp_prior(prior_uniform())
#'
#' # Assign greater probability to recent observations using
#' # half-lives of five years and one year, respectively
#' slow_decay <- model |>
#'   ffp_prior(prior_exp_decay(half_life = 60))
#'
#' fast_decay <- model |>
#'   ffp_prior(prior_exp_decay(half_life = 12))
#'
#' # Visualize how probability declines with the age of each observation
#' ffp_plot_probabilities(fast_decay) +
#'   theme_ffp()
#'
#' # Compare monthly volatility estimates under the three priors
#' ffp_volatility(uniform, stocks, bonds)
#' ffp_volatility(slow_decay, stocks, bonds)
#' ffp_volatility(fast_decay, stocks, bonds)
#'
#' # How many scenarios effectively contribute to each distribution?
#' ffp_ens(uniform)
#' ffp_ens(slow_decay)
#' ffp_ens(fast_decay)
#'
#' # What proportion of the total probability is assigned
#' # to the most recent 12 months?
#' sum(tail(uniform$prior, 12))
#' sum(tail(slow_decay$prior, 12))
#' sum(tail(fast_decay$prior, 12))
prior_exp_decay <- function(half_life) {
  call <- rlang::caller_env()
  validate_half_life(half_life = half_life, call = call)
  new_prior_spec(method = "exp_decay", parameters = list(half_life = as.double(half_life)), class = "ffp_prior_exp_decay")
}


#' Rolling-window prior
#'
#' Creates a prior specification that assigns equal probability to the
#' most recent scenarios within a rolling window and zero probability
#' to all earlier scenarios.
#'
#' A rolling-window prior is useful when only recent observations are
#' considered representative of current market conditions.
#'
#' @section Mathematical definition:
#'
#' Let \eqn{T} denote the number of available scenarios and \eqn{w} the
#' window size, where \eqn{1 \leq w \leq T}. The probability assigned
#' to scenario \eqn{t} is:
#'
#' \deqn{
#'   p_t =
#'   \begin{cases}
#'     \frac{1}{w} & \text{if } T-w < t \leq T \\
#'     0 & \text{otherwise}
#'   \end{cases}
#' }
#'
#' Since all scenarios within the window receive equal probability,
#' the effective number of scenarios (ENS) equals the window size:
#'
#' \deqn{
#'   \mathrm{ENS}(\mathbf{p}) = w
#' }
#'
#' A window of one assigns all probability to the most recent scenario.
#' A window equal to the number of available scenarios is equivalent to
#' [prior_uniform()]. The window cannot exceed the number of scenarios
#' in the model.
#'
#' @section Interpreting the window size:
#'
#' Shorter windows concentrate probability on more recent observations,
#' while longer windows retain more historical information.
#'
#' Unlike [prior_exp_decay()], a rolling-window prior introduces a
#' sharp cutoff. When a new observation enters a full window, the
#' oldest observation loses its entire probability. Consequently,
#' risk estimates may change abruptly when an extreme
#' observation leaves the window.
#'
#' A single application produces a probability distribution for the
#' most recent window. It does not generate a time series of rolling
#' estimates.
#'
#' @section Temporal ordering:
#'
#' The window size is measured in observations rather than calendar time.
#' The last scenario is treated as the most recent observation.
#'
#' If the model contains a temporal scenario index, the index must be
#' ordered from oldest to newest. Scenarios are never reordered
#' automatically.
#'
#' @param window A positive whole number giving the number of most recent
#'   scenarios that receive positive probability.
#'
#' @return An object of class `ffp_prior_rolling_window` and `ffp_prior_spec`.
#'
#' @seealso [ffp_prior()], [prior_uniform()], [prior_exp_decay()],
#'   [prior_crisp()], [ffp_ens()]
#'
#' @export
#'
#' @examples
#' # A treasury department uses the most recent 12 months of margin
#' # calls on a derivatives portfolio to assess its liquidity needs.
#' # Margin calls are expressed in millions of US dollars.
#' scenarios <- data.frame(
#'   date = seq.Date(
#'     from = as.Date("2025-01-01"),
#'     by = "month",
#'     length.out = 13
#'   ),
#'   margin_calls = c(18, 3, 4, 2, 5, 3, 4, 2, 6, 3, 5, 4, 3)
#' )
#'
#' # In December 2025, the window still includes an exceptional
#' # margin call of USD 18 million from January 2025.
#' december <- ffp_model(scenarios[1:12, ]) |>
#'   ffp_prior(prior_rolling_window(window = 12))
#'
#' # In January 2026, the exceptional margin call leaves the window
#' # as a new observation becomes available.
#' january <- ffp_model(scenarios) |>
#'   ffp_prior(prior_rolling_window(window = 12))
#'
#' # The treasury department maintains a liquidity reserve of
#' # USD 10 million. What is the probability of exceeding this reserve?
#' ffp_probability(december, margin_calls > 10)
#' ffp_probability(january, margin_calls > 10)
#'
#' # Compare the 95th percentile of monthly margin calls
#' ffp_quantile(december, margin_calls, level = 0.95)
#' ffp_quantile(january, margin_calls, level = 0.95)
#'
#' # Both distributions have the same effective number of scenarios
#' ffp_ens(december)
#' ffp_ens(january)
#'
#' # Alternatively, exponential decay gradually reduces the influence
#' # of older observations while retaining the historical stress event.
#' decay <- ffp_model(scenarios) |>
#'   ffp_prior(prior_exp_decay(half_life = 12))
#'
#' ffp_probability(decay, margin_calls > 10)
#'
#' # A zero empirical probability under the rolling window reflects
#' # the absence of such events within the selected observations.
#' # It does not imply that future margin calls cannot exceed the reserve.
prior_rolling_window <- function(window) {
  call <- rlang::caller_env()
  validate_window(window = window, call = call)
  new_prior_spec(method = "rolling_window", parameters = list(window = as.double(window)), class = "ffp_prior_rolling_window")
}


#' Crisp-conditioning prior
#'
#' Creates a prior specification that assigns equal probability to all
#' scenarios satisfying the specified conditions and zero probability
#' to all remaining scenarios.
#'
#' Crisp conditioning is useful for examining the behavior of financial
#' variables under particular economic or market conditions.
#'
#' @section Mathematical definition:
#'
#' Let \eqn{T} denote the number of scenarios, \eqn{X_t} the realization
#' of the scenario variables, and \eqn{A} the conditioning event.
#' The probability assigned to scenario \eqn{t} is:
#'
#' \deqn{
#'   p_t =
#'   \frac{\mathbf{1}_{\{X_t \in A\}}}
#'   {\sum_{s=1}^{T} \mathbf{1}_{\{X_s \in A\}}}
#' }
#'
#' When multiple conditions are supplied, the conditioning event
#' corresponds to the intersection of the individual events:
#'
#' \deqn{
#'   A = A_1 \cap A_2 \cap \cdots \cap A_K
#' }
#'
#' Since all selected scenarios receive equal probability, the effective
#' number of scenarios (ENS) equals the number of scenarios satisfying
#' all conditions:
#'
#' \deqn{
#'   \mathrm{ENS}(\mathbf{p}) =
#'   \sum_{t=1}^{T} \mathbf{1}_{\{X_t \in A\}}
#' }
#'
#' @section Evaluation of conditions:
#'
#' Conditioning expressions use data-masking semantics similar to
#' [dplyr::filter()]. Scenario variables can be referenced directly
#' by name, and multiple expressions supplied through `...` are
#' combined with logical AND.
#'
#' Expressions are captured when `prior_crisp()` is called and evaluated
#' only when the specification is applied to an [ffp_model] with
#' [ffp_prior()]. This allows expressions to use summaries such as
#' `mean()`, `median()`, and `quantile()`, as well as values from the
#' environment in which the prior was created.
#'
#' Each expression must evaluate to a single logical value or one logical
#' value per scenario. Missing logical values are not allowed.
#'
#' If all scenarios satisfy the conditions, the resulting distribution
#' is equivalent to [prior_uniform()]. If no scenario satisfies all
#' conditions, an error is raised.
#'
#' @section Interpreting conditional probabilities:
#'
#' Conditioning changes the probabilities assigned to the scenarios
#' while preserving the original scenario data and their ordering.
#'
#' More restrictive conditions generally reduce the effective number
#' of scenarios available to characterize the conditional distribution.
#'
#' Crisp conditioning assigns the entire probability mass to scenarios
#' satisfying the specified conditions. To assign a particular probability
#' to an event while allowing other scenarios to retain positive
#' probability, see [view_probability()].
#'
#' @param ... <[`data-masking`][rlang::args_data_masking]> One or more
#'   logical conditioning expressions. Multiple expressions are combined
#'   with logical AND.
#'
#' @return An object of class `ffp_prior_crisp` and `ffp_prior_spec`.
#'
#' @seealso [ffp_prior()], [prior_uniform()], [prior_kernel()],
#'   [view_probability()], [ffp_ens()]
#'
#' @export
#'
#' @examples
#' # Do government bonds still provide protection against equity losses
#' # during periods of stagflation?
#' #
#' # Consider eight hypothetical annual scenarios for inflation,
#' # economic growth, stock returns, and government bond returns.
#' # All variables are expressed in decimal units.
#' scenarios <- data.frame(
#'   inflation = c(0.02, 0.01, 0.03, 0.02, 0.06, 0.07, 0.08, 0.05),
#'   growth = c(0.03, -0.02, 0.04, -0.01, -0.03, 0.02, -0.04, -0.02),
#'   stocks = c(0.12, -0.10, 0.15, -0.06, -0.18, 0.08, -0.25, -0.12),
#'   bonds = c(0.04, 0.09, 0.02, 0.07, -0.08, -0.03, -0.12, -0.05)
#' )
#'
#' model <- ffp_model(scenarios)
#'
#' # Assign equal probability to all economic scenarios
#' unconditional <- model |>
#'   ffp_prior(prior_uniform())
#'
#' # Condition on periods of economic contraction
#' contraction <- model |>
#'   ffp_prior(prior_crisp(growth < 0))
#'
#' # Define stagflation as the simultaneous occurrence of
#' # above-average inflation and negative economic growth
#' stagflation <- model |>
#'   ffp_prior(
#'     prior_crisp(
#'       inflation > mean(inflation),
#'       growth < 0
#'     )
#'   )
#'
#' # Inspect the probabilities assigned to each scenario
#' stagflation$prior
#'
#' # Compare expected stock and bond returns across economic regimes
#' ffp_mean(unconditional, stocks, bonds)
#' ffp_mean(contraction, stocks, bonds)
#' ffp_mean(stagflation, stocks, bonds)
#'
#' # What is the probability that stocks and bonds lose value
#' # simultaneously under each regime?
#' ffp_probability(
#'   unconditional,
#'   joint_losses = stocks < 0 & bonds < 0
#' )
#'
#' ffp_probability(
#'   contraction,
#'   joint_losses = stocks < 0 & bonds < 0
#' )
#'
#' ffp_probability(
#'   stagflation,
#'   joint_losses = stocks < 0 & bonds < 0
#' )
#'
#' # How many scenarios support each probability estimate?
#' ffp_ens(unconditional)
#' ffp_ens(contraction)
#' ffp_ens(stagflation)
#'
#' # Stocks and bonds lose value simultaneously in all three
#' # stagflation scenarios. This is a simulation.
prior_crisp <- function(...) {
  call       <- rlang::caller_env()
  conditions <- rlang::enquos(..., .ignore_empty = "none")
  validate_crisp_conditions(conditions = conditions, call = call)
  new_prior_spec(method = "crisp", parameters = list(conditions = conditions), class = "ffp_prior_crisp")
}


#' Gaussian kernel-conditioning prior
#'
#' Creates a smooth conditioning prior by assigning greater probability
#' to scenarios whose conditioning variable is closer to a specified
#' target.
#'
#' Kernel conditioning is useful when the objective is to emphasize
#' scenarios resembling a particular economic or market environment
#' while retaining information from other observations.
#'
#' @section Mathematical definition:
#'
#' Let \eqn{X_t} denote the realization of the conditioning variable
#' in scenario \eqn{t}, \eqn{x^*} the target, and \eqn{h > 0} the
#' bandwidth.
#'
#' The Gaussian kernel assigns the following unnormalized weight to
#' each scenario:
#'
#' \deqn{
#'   w_t =
#'   \exp\left[
#'     -\frac{1}{2}
#'     \left(
#'       \frac{X_t - x^*}{h}
#'     \right)^2
#'   \right]
#' }
#'
#' Given \eqn{T} scenarios, the corresponding probabilities are:
#'
#' \deqn{
#'   p_t =
#'   \frac{w_t}{\sum_{s=1}^{T} w_s}
#' }
#'
#' Scenarios at equal distances from the target receive equal probability,
#' regardless of whether they lie above or below the target.
#'
#' @section Understanding the target:
#'
#' `target` specifies the center of the Gaussian kernel. Scenarios closer
#' to the target receive greater probability than scenarios farther away.
#' The target does not need to coincide with an observed value.
#'
#' The target must be expressed in the same units as the conditioning
#' variable. For example, if implied volatility is expressed in decimal
#' units, a target of 25% is specified as `target = 0.25`.
#'
#' The target does not require the probability-weighted mean of the
#' conditioning variable to equal the specified value. To impose a
#' constraint on the expected value of a variable, see [view_mean()].
#'
#' @section Understanding the bandwidth:
#'
#' `bandwidth` controls how broadly probability is distributed around
#' the target. It must be strictly positive and expressed in the same
#' units as the conditioning variable.
#'
#' A smaller bandwidth concentrates probability more sharply on scenarios
#' closest to the target, even when no scenario matches it exactly.
#' A larger bandwidth distributes probability more evenly across scenarios,
#' approaching a uniform prior as the bandwidth increases.
#'
#' The bandwidth determines the rate at which scenario weights decline
#' with distance from the target. For a Gaussian kernel, the relative
#' weights are:
#'
#' | Distance from target | Relative weight |
#' |:---------------------|----------------:|
#' | At the target | 100.00% |
#' | 0.5 bandwidths | 88.25% |
#' | 1 bandwidth | 60.65% |
#' | 1.5 bandwidths | 32.47% |
#' | 2 bandwidths | 13.53% |
#' | 3 bandwidths | 1.11% |
#'
#' These weights are expressed relative to a scenario located exactly
#' at the target. The bandwidth does not define a hard interval around
#' the target.
#'
#' Smaller bandwidths generally reduce the effective number of scenarios
#' (ENS), increasing the influence of observations close to the target.
#'
#' There is no automatic default because the bandwidth is part of the
#' conditioning assumption. Its choice should reflect how narrowly or
#' broadly the user wants to emphasize scenarios around the target.
#'
#' @param variable <[`data-masking`][rlang::args_data_masking]> A numeric
#'   scenario variable or expression that produces exactly one finite
#'   numeric value per scenario.
#' @param target A single finite numeric value specifying the center of
#'   the Gaussian kernel. It must be expressed in the same units as
#'   `variable`.
#' @param bandwidth A single positive finite number controlling the
#'   dispersion of the conditioning weights around the target. It must
#'   be expressed in the same units as `variable`.
#'
#' @return An object of class `ffp_prior_kernel` and `ffp_prior_spec`.
#'
#' @seealso [ffp_prior()], [prior_uniform()], [prior_crisp()],
#'   [view_mean()], [ffp_ens()]
#'
#' @references
#' Meucci, A. (2010). Historical Scenarios with Fully Flexible Probabilities.
#'
#' @export
#'
#' @examples
#' # A risk manager observes an annualized implied volatility of 25%
#' # for one-month at-the-money options on an equity index.
#' #
#' # How likely is an index decline exceeding 5% over the next month
#' # under similar market conditions?
#' #
#' # Each simulated scenario contains the implied volatility observed
#' # at the beginning of a month and the subsequent monthly index return.
#' scenarios <- data.frame(
#'   implied_volatility = c(
#'     0.12, 0.15, 0.18, 0.20, 0.23, 0.27, 0.32, 0.40
#'   ),
#'   next_month_return = c(
#'     0.02, -0.03, 0.04, -0.06, 0.03, -0.09, 0.07, -0.14
#'   )
#' )
#'
#' model <- ffp_model(scenarios)
#'
#' # Concentrate probability around an implied volatility of 25%
#' # using a bandwidth of 2 percentage points
#' narrow <- model |>
#'   ffp_prior(
#'     prior_kernel(
#'       implied_volatility,
#'       target = 0.25,
#'       bandwidth = 0.02
#'     )
#'   )
#'
#' # Allow a broader range of market conditions by increasing
#' # the bandwidth to 6 percentage points
#' wide <- model |>
#'   ffp_prior(
#'     prior_kernel(
#'       implied_volatility,
#'       target = 0.25,
#'       bandwidth = 0.06
#'     )
#'   )
#'
#' # Compare the probabilities assigned to each scenario
#' data.frame(
#'   implied_volatility = scenarios$implied_volatility,
#'   narrow = narrow$prior,
#'   wide = wide$prior
#' )
#'
#' # Implied volatilities of 23% and 27% receive equal probability
#' # because they are equally distant from the target.
#'
#' # Estimate the probability of a monthly loss exceeding 5%
#' ffp_probability(narrow, large_loss = next_month_return < -0.05)
#' ffp_probability(wide, large_loss = next_month_return < -0.05)
#'
#' # The weighted mean of implied volatility need not equal the target
#' ffp_mean(narrow, implied_volatility)
#' ffp_mean(wide, implied_volatility)
#'
#' # Assess how the bandwidth affects the effective number of scenarios
#' ffp_ens(narrow)
#' ffp_ens(wide)
prior_kernel <- function(variable, target, bandwidth) {
  call     <- rlang::caller_env()
  variable <- rlang::enquo(variable)

  validate_kernel_variable_spec(variable = variable, call = call)
  validate_kernel_target(target = target, call = call)
  validate_kernel_bandwidth(bandwidth = bandwidth, call = call)

  new_prior_spec(
    method = "kernel",
    parameters = list(variable = variable, target = as.double(target), bandwidth = as.double(bandwidth)),
    class = "ffp_prior_kernel"
  )
}


#' Product of prior specifications
#'
#' Combines two or more prior specifications by multiplying their scenario
#' probabilities and normalizing the result.
#'
#' A product prior allows multiple criteria to influence the probability
#' assigned to each scenario simultaneously.
#'
#' @section Mathematical definition:
#'
#' Let \eqn{\mathbf{p}^{(1)}, \ldots, \mathbf{p}^{(K)}} denote the
#' probability vectors associated with \eqn{K} component priors over
#' the same set of \eqn{T} scenarios.
#'
#' The probability assigned to scenario \eqn{t} is:
#'
#' \deqn{
#'   p_t =
#'   \frac{
#'     \prod_{k=1}^{K} p_t^{(k)}
#'   }{
#'     \sum_{s=1}^{T} \prod_{k=1}^{K} p_s^{(k)}
#'   }
#' }
#'
#' A uniform prior is neutral in a product because it multiplies all
#' scenario probabilities by the same constant, which cancels during
#' normalization.
#'
#' @section Scenario support:
#'
#' A scenario receives positive probability only if every component
#' prior assigns positive probability to that scenario. The support
#' of the product is therefore the intersection of the supports of
#' the component distributions.
#'
#' At least one scenario must receive positive probability from every
#' component prior. Otherwise, the product cannot be normalized and
#' an error is raised when the specification is applied to the model.
#'
#' All component priors are evaluated against the same scenario data.
#' The original scenario values and their ordering are preserved.
#'
#' @section Combining prior specifications:
#'
#' A product prior emphasizes scenarios that receive relatively high
#' probability across multiple component distributions.
#'
#' The resulting probabilities depend on the interaction between the
#' component distributions. Their combination may increase or decrease
#' the concentration of probability across scenarios.
#'
#' To combine alternative probability distributions using explicit
#' mixture weights, see [prior_mixture()].
#'
#' @param ... Two or more `ffp_prior_spec` objects.
#'
#' @return An object of class `ffp_prior_product` and `ffp_prior_spec`.
#'
#' @seealso [ffp_prior()], [prior_mixture()], [prior_uniform()]
#'
#' @export
#'
#' @examples
#' # An industrial company purchases electricity at spot market prices.
#' # Its risk management team wants to assess electricity costs during
#' # unusually hot days while giving greater weight to recent observations.
#' #
#' # Consider eight hypothetical daily observations of temperature
#' # in degrees Celsius and electricity prices in USD per MWh.
#' scenarios <- data.frame(
#'   date = as.Date("2026-07-01") + 0:7,
#'   temperature = c(26, 34, 28, 30, 29, 35, 31, 37),
#'   electricity_price = c(55, 90, 60, 75, 65, 110, 85, 160)
#' )
#'
#' model <- ffp_model(scenarios)
#'
#' # Condition on days with temperatures exceeding 32 degrees Celsius
#' hot_days <- model |>
#'   ffp_prior(prior_crisp(temperature > 32))
#'
#' # Assign greater probability to recent observations
#' recent <- model |>
#'   ffp_prior(prior_exp_decay(half_life = 2))
#'
#' # Combine both criteria into a single prior distribution
#' combined <- model |>
#'   ffp_prior(
#'     prior_product(
#'       prior_crisp(temperature > 32),
#'       prior_exp_decay(half_life = 2)
#'     )
#'   )
#'
#' # Compare the component probabilities with the resulting product
#' data.frame(
#'   temperature = scenarios$temperature,
#'   electricity_price = scenarios$electricity_price,
#'   hot_days = hot_days$prior,
#'   recent = recent$prior,
#'   combined = combined$prior
#' )
#'
#' # Verify that the product equals the normalized multiplication
#' # of the component probabilities
#' weights <- hot_days$prior * recent$prior
#'
#' all.equal(
#'   combined$prior,
#'   weights / sum(weights)
#' )
#'
#' # How does greater emphasis on recent observations affect
#' # expected electricity prices during hot days?
#' ffp_mean(hot_days, electricity_price)
#' ffp_mean(combined, electricity_price)
#'
#' # The company has budgeted USD 120 per MWh for electricity.
#' # What is the probability of exceeding this budget?
#' ffp_probability(
#'   hot_days,
#'   above_budget = electricity_price > 120
#' )
#'
#' ffp_probability(
#'   combined,
#'   above_budget = electricity_price > 120
#' )
prior_product <- function(...) {
  call   <- rlang::caller_env()
  priors <- unname(rlang::list2(...))

  validate_prior_components(priors = priors, constructor = "prior_product", call = call)

  new_prior_spec(
    method = "product",
    parameters = list(priors = priors),
    class = "ffp_prior_product"
  )
}


#' Mixture of prior specifications
#'
#' Combines two or more prior specifications into a single probability
#' distribution using a weighted mixture.
#'
#' A mixture prior allows different assumptions about the relevance of
#' historical observations, economic regimes, or market conditions to
#' contribute to a single probability distribution.
#'
#' For example, an analyst may combine an unconditional historical
#' distribution with a distribution emphasizing periods of market stress.
#'
#' @section Mathematical definition:
#'
#' Let \eqn{\mathbf{p}^{(1)}, \ldots, \mathbf{p}^{(K)}} denote the
#' probability vectors associated with \eqn{K} component priors and
#' \eqn{w_1, \ldots, w_K} their corresponding mixture weights.
#'
#' The probability assigned to scenario \eqn{t} is:
#'
#' \deqn{
#'   p_t = \sum_{k=1}^{K} w_k p_t^{(k)}
#' }
#'
#' The mixture weights must satisfy:
#'
#' \deqn{
#'   w_k \geq 0
#'   \quad \text{for all } k
#'   \qquad \text{and} \qquad
#'   \sum_{k=1}^{K} w_k = 1
#' }
#'
#' A scenario receives positive probability whenever at least one
#' component with a positive mixture weight assigns positive probability
#' to that scenario.
#'
#' Consequently, a mixture can combine prior distributions representing
#' mutually exclusive economic regimes.
#'
#' @section Interpreting mixture weights:
#'
#' Mixture weights determine the contribution of each component
#' distribution to the resulting prior. They do not necessarily
#' correspond to the probabilities of particular events.
#'
#' For any event \eqn{A}, its probability under the mixture is:
#'
#' \deqn{
#'   P_p(A) =
#'   \sum_{k=1}^{K} w_k P_{p^{(k)}}(A)
#' }
#'
#' For example, assigning a weight of 30% to a distribution conditioned
#' on market stress can result in a probability of market stress greater
#' than 30% if other components also assign positive probability to
#' that event.
#'
#' To impose a specific probability on an event through Entropy Pooling,
#' see [view_probability()].
#'
#' @section Specifying mixture weights:
#'
#' Mixture weights are required explicitly because they are part of the
#' modeling assumption. No equal-weight default is imposed automatically.
#'
#' Weights are matched to component priors strictly by position. Names
#' attached to weights are ignored and removed with a warning.
#'
#' All component priors must be valid for the scenario data, including
#' components assigned zero weight.
#'
#' @param ... Two or more `ffp_prior_spec` objects.
#' @param weights A numeric vector of finite, nonnegative mixture weights
#'   that sum to one, with one weight per component prior.
#'
#' @return An object of class `ffp_prior_mixture` and `ffp_prior_spec`.
#'
#' @seealso [ffp_prior()], [prior_product()], [view_probability()],
#'   [ffp_opinion_pooling()]
#'
#' @export
#'
#' @examples
#' # A bank treasury department wants to assess the interest rate risk
#' # of a fixed-rate bond portfolio under normal and stressed conditions.
#' #
#' # Consider eight hypothetical parallel shifts in the yield curve,
#' # expressed in basis points.
#' scenarios <- data.frame(
#'   yield_change = c(-100, -50, -25, 0, 25, 50, 125, 200)
#' )
#'
#' model <- ffp_model(scenarios)
#'
#' # Assign equal probability to all scenarios
#' unconditional <- model |>
#'   ffp_prior(prior_uniform())
#'
#' # Define a stress regime as an increase in yields exceeding
#' # 100 basis points
#' stress <- model |>
#'   ffp_prior(prior_crisp(yield_change > 100))
#'
#' # Assign 70% weight to the unconditional distribution and
#' # 30% weight to the stress distribution
#' mixture <- model |>
#'   ffp_prior(
#'     prior_mixture(
#'       prior_uniform(),
#'       prior_crisp(yield_change > 100),
#'       weights = c(0.70, 0.30)
#'     )
#'   )
#'
#' # Compare scenario probabilities across the three distributions
#' data.frame(
#'   yield_change = scenarios$yield_change,
#'   unconditional = unconditional$prior,
#'   stress = stress$prior,
#'   mixture = mixture$prior
#' )
#'
#' # What is the probability of a rate increase exceeding 100 basis points?
#' ffp_probability(
#'   mixture,
#'   rate_shock = yield_change > 100
#' )
#'
#' # The probability of a rate shock is 47.5%, since the unconditional
#' # distribution already assigns a 25% probability to this event.
#'
#' # The bond portfolio has a DV01 of USD 50,000. The treasury department
#' # considers entering a pay-fixed, receive-floating interest rate swap
#' # that offsets USD 35,000 of the portfolio's DV01.
#' bond_dv01 <- 50000
#' swap_dv01 <- 35000
#'
#' # Approximate portfolio profit and loss using first-order interest
#' # rate sensitivities, ignoring convexity, carry, and transaction costs.
#' unhedged <- -bond_dv01 * scenarios$yield_change
#' hedged <- -(bond_dv01 - swap_dv01) * scenarios$yield_change
#'
#' # Compare expected portfolio profit and loss before and after hedging
#' ffp_mean(mixture, unhedged, hedged)
#'
#' # How does the hedge affect the probability of a portfolio loss
#' # exceeding USD 5 million?
#' ffp_probability(
#'   mixture,
#'   unhedged = unhedged < -5e6,
#'   hedged = hedged < -5e6
#' )
prior_mixture <- function(..., weights) {
  call   <- rlang::caller_env()
  priors <- unname(rlang::list2(...))

  validate_prior_components(priors = priors, constructor = "prior_mixture", call = call)

  if (missing(weights)) {
    ffp_abort(
      c(
        "{.fn prior_mixture} requires explicit {.arg weights}.",
        "i" = paste0(
          "Supply one non-negative weight per component prior, with the ",
          "weights summing to 1."
        )
      ),
      class = "ffp_error_invalid_prior",
      call = call
    )
  }

  weights <- validate_mixture_weights(weights = weights, n_priors = length(priors), call = call)

  new_prior_spec(
    method = "mixture",
    parameters = list(priors = priors, weights = weights),
    class = "ffp_prior_mixture"
  )
}


#' Set the prior distribution of an FFP model
#'
#' Applies a prior specification to the scenario support of an [ffp_model].
#'
#' The prior distribution determines how much probability each scenario
#' receives before any views are incorporated. It represents the baseline
#' distribution against which the impact of subsequent views is assessed.
#'
#' Different prior specifications can emphasize recent observations,
#' particular market conditions or externally supplied scenario
#' probabilities.
#'
#' The realized probabilities are available in `model$prior`, while the
#' specification that generated them is retained in `model$prior_spec`.
#'
#' Applying `ffp_prior()` again replaces the existing prior rather than
#' combining it with the previous one. To combine several prior assumptions,
#' use [prior_product()] or [prior_mixture()] explicitly. Replacing the prior
#' preserves the scenario values and any previously attached views. This allows
#' the same set of views to be evaluated under different prior distributions.
#'
#' @section Prior specifications:
#'
#' Different prior specifications use the scenario support in different ways.
#' A uniform prior assigns equal probability to all scenarios, while a custom
#' prior assigns externally supplied probabilities according to scenario
#' order.
#'
#' Conditioning priors such as [prior_crisp()] and [prior_kernel()] evaluate
#' scenario variables when the specification is applied.
#'
#' Time-dependent priors such as [prior_exp_decay()] and
#' [prior_rolling_window()] interpret later scenario rows as more recent
#' observations. When a temporal scenario index is available, its ordering
#' is validated. Scenarios are never reordered automatically.
#'
#' Raw probability vectors are not accepted directly by `ffp_prior()`. Use
#' [prior_custom()] when the desired prior probabilities are already known.
#'
#' @param model An [ffp_model] containing the scenario support.
#' @param prior An `ffp_prior_spec`, such as one created by [prior_uniform()],
#'   [prior_custom()], [prior_exp_decay()], [prior_rolling_window()],
#'   [prior_crisp()], [prior_kernel()], [prior_product()] or
#'   [prior_mixture()].
#'
#' @return The updated [ffp_model] containing the realized prior probabilities
#'   in `prior` and the corresponding prior specification in `prior_spec`.
#'
#' @seealso [ffp_model()], [ffp_view()], [ffp_fit()],
#'   [prior_uniform()], [prior_custom()], [prior_exp_decay()],
#'   [prior_rolling_window()], [prior_crisp()], [prior_kernel()],
#'   [prior_product()], [prior_mixture()].
#'
#' @export
#'
#' @examples
#' # Assign equal probability to all monthly market scenarios
#' model <- ffp_model(market_scenarios) |>
#'   ffp_prior(prior_uniform())
#' model
#'
#' # Inspect the realized probabilities and their specification
#' head(model$prior)
#' model$prior_spec
#'
#' # What are the expected monthly stock and bond returns?
#' ffp_mean(model, stocks, bonds)
#'
#' # How do these expectations change during periods of credit distress?
#' # Assign equal probability to months in which credit spreads exceed
#' # 300 basis points and zero probability to all other months.
#' distress <- model |>
#'   ffp_prior(prior_crisp(credit_spread > 300))
#' distress
#'
#' # Compare expected returns under the two prior distributions
#' ffp_mean(model, stocks, bonds)
#' ffp_mean(distress, stocks, bonds)
#'
#' # Alternatively, an investment committee may assign probabilities
#' # directly to a set of forward-looking macroeconomic scenarios.
#' # Stock and bond returns represent hypothetical one-year returns.
#' scenarios <- data.frame(
#'   regime = c("Soft landing", "Recession", "Stagflation", "Strong growth"),
#'   stocks = c(0.12, -0.20, -0.15, 0.22),
#'   bonds = c(0.05, 0.10, -0.08, -0.03)
#' )
#'
#' # The committee considers a soft landing the most likely outcome
#' probabilities <- c(0.45, 0.25, 0.15, 0.15)
#'
#' outlook <- ffp_model(scenarios) |>
#'   ffp_prior(prior_custom(probabilities))
#' outlook
#'
#' # Compute expected annual returns under the committee's outlook
#' ffp_mean(outlook, stocks, bonds)
ffp_prior <- function(model, prior) {
  call <- rlang::caller_env()
  validate_ffp_model(model, call = call)
  validate_prior_spec(prior, call = call)

  probabilities <- realize_prior(prior = prior, model = model, call = call)
  probabilities <- validate_realized_prior(probabilities = probabilities, model = model, call = call)

  model$prior      <- probabilities
  model$prior_spec <- prior
  model

}


# Prior realization -------------------------------------------------------

#' @noRd
realize_prior <- function(prior, model, call = rlang::caller_env()) {
  UseMethod("realize_prior")
}


#' @exportS3Method
#' @noRd
realize_prior.ffp_prior_uniform <- function(prior, model, call = rlang::caller_env()) {
  n_scenarios <- scenario_count(model$scenarios)
  rep(1 / n_scenarios, n_scenarios)
}


#' @exportS3Method
#' @noRd
realize_prior.ffp_prior_custom <- function(prior, model, call = rlang::caller_env()) {
  prior$parameters$probabilities
}


#' @exportS3Method
#' @noRd
realize_prior.ffp_prior_exp_decay <- function(prior, model, call = rlang::caller_env()) {
  validate_temporal_scenario_order(model = model, call = call)
  exp_decay_probabilities(n_scenarios = scenario_count(model$scenarios), half_life = prior$parameters$half_life, call = call)
}


#' @exportS3Method
#' @noRd
realize_prior.ffp_prior_rolling_window <- function(prior, model, call = rlang::caller_env()) {
  validate_temporal_scenario_order(model = model, call = call)
  n_scenarios <- scenario_count(model$scenarios)
  window      <- prior$parameters$window
  validate_window_compatibility(window = window, n_scenarios = n_scenarios, call = call)
  rolling_window_probabilities(n_scenarios = n_scenarios, window = window)
}


#' @exportS3Method
#' @noRd
realize_prior.ffp_prior_crisp <- function(prior, model, call = rlang::caller_env()) {
  n_scenarios <- scenario_count(model$scenarios)
  data        <- scenario_data_mask(model$scenarios)
  selected    <- rep(TRUE, n_scenarios)

  for (i in seq_along(prior$parameters$conditions)) {
    condition <- prior$parameters$conditions[[i]]
    result <- evaluate_crisp_condition(
      condition   = condition,
      data        = data,
      n_scenarios = n_scenarios,
      condition_number = i,
      call        = call
    )
    selected <- selected & result
  }

  if (!any(selected)) {
    ffp_abort(
      c(
        "The crisp conditioning set is empty.",
        "x" = "No scenario satisfies all conditioning expressions.",
        "i" = paste0(
          "Adjust the conditions so that at least one scenario receives ",
          "positive probability."
        )
      ),
      class = c("ffp_error_empty_conditioning_set", "ffp_error_invalid_prior"),
      call = call
    )
  }

  crisp_conditioning_probabilities(selected)
}


#' @exportS3Method
#' @noRd
realize_prior.ffp_prior_kernel <- function(prior, model, call = rlang::caller_env()) {
  n_scenarios <- scenario_count(model$scenarios)
  data        <- scenario_data_mask(model$scenarios)

  values <- evaluate_kernel_variable(
    variable    = prior$parameters$variable,
    data        = data,
    n_scenarios = n_scenarios,
    call        = call
  )

  kernel_conditioning_probabilities(
    values    = values,
    target    = prior$parameters$target,
    bandwidth = prior$parameters$bandwidth,
    call      = call
  )
}


#' @exportS3Method
#' @noRd
realize_prior.ffp_prior_product <- function(prior, model, call = rlang::caller_env()) {
  probabilities <- lapply(
    prior$parameters$priors,
    realize_prior_component,
    model = model,
    call = call
  )

  prior_product_probabilities(probabilities = probabilities, call = call)
}


#' @exportS3Method
#' @noRd
realize_prior.ffp_prior_mixture <- function(prior, model, call = rlang::caller_env()) {
  probabilities <- lapply(
    prior$parameters$priors,
    realize_prior_component,
    model = model,
    call = call
  )
  prior_mixture_probabilities(probabilities = probabilities, weights = prior$parameters$weights)
}


#' @exportS3Method
#' @noRd
realize_prior.ffp_prior_spec <- function(prior, model, call = rlang::caller_env()) {
  ffp_abort(
    c(
      "Unsupported prior specification.",
      "x" = paste0("No realization method is available for class `", class(prior)[[1]], "`.")
    ),
    class = "ffp_error_invalid_prior",
    call = call
  )
}


#' @exportS3Method
#' @noRd
realize_prior.default <- function(prior, model, call = rlang::caller_env()) {
  ffp_abort(
    c(
      "Unsupported prior specification.",
      "x" = "{.arg prior} must inherit from {.cls ffp_prior_spec}."
    ),
    class = "ffp_error_invalid_prior",
    call = call
  )
}


realize_prior_component <- function(prior, model, call = rlang::caller_env()) {
  validate_prior_spec(prior = prior, call = call)
  probabilities <- realize_prior(prior = prior, model = model, call = call)
  validate_realized_prior(probabilities = probabilities,model = model, call = call)
}


# Prior computation -------------------------------------------------------

exp_decay_probabilities <- function(n_scenarios, half_life, call = rlang::caller_env()) {
  ages        <- n_scenarios - seq_len(n_scenarios)
  log_weights <- -log(2) * ages / half_life
  normalize_log_weights(log_weights = log_weights, context = "exponential-decay prior", call = call)
}


rolling_window_probabilities <- function(n_scenarios, window) {
  probabilities <- numeric(n_scenarios)
  first_active  <- n_scenarios - window + 1
  active        <- seq.int(first_active, n_scenarios)
  probabilities[active] <- 1 / window
  probabilities

}


crisp_conditioning_probabilities <- function(selected) {
  weights <- as.double(selected)
  weights / sum(weights)
}


kernel_conditioning_probabilities <- function(values, target, bandwidth, call = rlang::caller_env()) {
  scaled_distance <- (values - target) / bandwidth
  log_weights     <- -0.5 * scaled_distance^2
  normalize_log_weights(log_weights = log_weights, context = "kernel-conditioning prior", call = call)
}


prior_product_probabilities <- function(probabilities, call = rlang::caller_env()) {
  probability_matrix <- do.call(cbind, probabilities)
  structural_zero    <- apply(probability_matrix == 0, 1, any)

  if (all(structural_zero)) {
    ffp_abort(
      c(
        "The component priors have no common positive support.",
        "x" = paste0(
          "Every scenario receives zero probability from at least one ",
          "component prior."
        ),
        "i" = paste0(
          "A product prior requires at least one scenario with positive ",
          "probability in every component."
        )
      ),
      class = c(
        "ffp_error_empty_prior_product_support",
        "ffp_error_incompatible_prior"
      ),
      call = call
    )
  }

  log_probabilities <- log(probability_matrix)
  log_weights <- rowSums(log_probabilities)

  normalize_log_weights(log_weights = log_weights, structural_zero = structural_zero, context = "product prior", call = call)
}


prior_mixture_probabilities <- function(probabilities, weights) {
  probability_matrix <- do.call(cbind, probabilities)
  mixture <- as.vector(probability_matrix %*% weights)
  canonicalize_probabilities(mixture)
}


normalize_log_weights <- function(log_weights,
                                  structural_zero = rep(FALSE, length(log_weights)),
                                  context = "prior",
                                  call = rlang::caller_env()) {

  active        <- !structural_zero
  finite_active <- active & is.finite(log_weights)

  if (!any(finite_active)) {
    ffp_abort(
      c(
        paste0("The ", context, " weights could not be computed reliably."),
        "x" = "No finite log-weight is available for normalization.",
        "i" = paste0(
          "Check the prior parameters and the scale of the scenario ",
          "variables."
        )
      ),
      class = "ffp_error_invalid_prior",
      call = call
    )
  }

  max_log_weight <- max(log_weights[finite_active])
  shifted        <- log_weights - max_log_weight
  min_log_weight <- log(.Machine$double.xmin)
  non_finite_active <- active & !is.finite(shifted)

  shifted[non_finite_active] <- min_log_weight
  shifted[active]            <- pmax(shifted[active], min_log_weight)

  weights         <- numeric(length(log_weights))
  weights[active] <- exp(shifted[active])

  total <- sum(weights)

  if (!is.finite(total) || total <= 0) {
    ffp_abort(
      c(
        paste0("The ", context, " weights could not be normalized."),
        "i" = "Check the prior parameters and scenario support."
      ),
      class = "ffp_error_invalid_prior",
      call = call
    )
  }

  weights / total
}


# Crisp conditioning ------------------------------------------------------

evaluate_crisp_condition <- function(
    condition,
    data,
    n_scenarios,
    condition_number,
    call = rlang::caller_env()
) {
  condition_label <- rlang::as_label(condition)

  result <- tryCatch(
    rlang::eval_tidy(condition, data = data),
    error = function(error) {
      ffp_abort(
        c(
          "Failed to evaluate a crisp conditioning expression.",
          "x" = paste0("Condition ", condition_number, ": ", condition_label),
          "i" = paste0(
            "Conditions are evaluated against the scenario variables and ",
            "the environment in which the prior was created."
          )
        ),
        class = c(
          "ffp_error_invalid_prior_condition",
          "ffp_error_invalid_prior"
        ),
        parent = error,
        call = call
      )
    }
  )

  validate_crisp_condition_result(
    result = result,
    n_scenarios = n_scenarios,
    condition_number = condition_number,
    condition_label = condition_label,
    call = call
  )
}


validate_crisp_condition_result <- function(
    result,
    n_scenarios,
    condition_number,
    condition_label,
    call = rlang::caller_env()
) {
  if (!is.logical(result) || !is.null(dim(result))) {
    ffp_abort(
      c(
        "A crisp conditioning expression must return logical values.",
        "x" = paste0(
          "Condition ",
          condition_number,
          " did not return a logical vector: ",
          condition_label
        ),
        "i" = paste0(
          "Each condition must identify which scenarios satisfy the ",
          "conditioning rule."
        )
      ),
      class = c(
        "ffp_error_invalid_prior_condition",
        "ffp_error_invalid_prior"
      ),
      call = call
    )
  }

  result_size <- length(result)

  if (!(result_size %in% c(1L, n_scenarios))) {
    ffp_abort(
      c(
        "A crisp conditioning expression has an incompatible size.",
        "x" = paste0(
          "Condition ",
          condition_number,
          " returned ",
          result_size,
          " value(s), but the model contains ",
          n_scenarios,
          " scenario(s)."
        ),
        "i" = paste0(
          "Each condition must return either one logical value or one ",
          "logical value per scenario."
        )
      ),
      class = c(
        "ffp_error_invalid_prior_condition",
        "ffp_error_invalid_prior"
      ),
      call = call
    )
  }

  if (anyNA(result)) {
    ffp_abort(
      c(
        "A crisp conditioning expression produced missing values.",
        "x" = paste0(
          "Condition ",
          condition_number,
          " contains at least one {.val NA} result."
        ),
        "i" = paste0(
          "Every scenario must resolve unambiguously to {.val TRUE} or ",
          "{.val FALSE}."
        )
      ),
      class = c(
        "ffp_error_invalid_prior_condition",
        "ffp_error_invalid_prior"
      ),
      call = call
    )
  }

  if (result_size == 1L) {
    result <- rep(result, n_scenarios)
  }

  unname(result)
}


# Kernel conditioning -----------------------------------------------------

evaluate_kernel_variable <- function(
    variable,
    data,
    n_scenarios,
    call = rlang::caller_env()
) {
  variable_label <- rlang::as_label(variable)

  values <- tryCatch(
    rlang::eval_tidy(variable, data = data),
    error = function(error) {
      ffp_abort(
        c(
          "Failed to evaluate the kernel conditioning variable.",
          "x" = paste0(
            "Could not evaluate: ",
            variable_label
          ),
          "i" = paste0(
            "The conditioning variable is evaluated against the scenario ",
            "variables and the environment in which the prior was created."
          )
        ),
        class = c(
          "ffp_error_invalid_prior_condition",
          "ffp_error_invalid_prior"
        ),
        parent = error,
        call = call
      )
    }
  )

  validate_kernel_variable_result(
    values = values,
    n_scenarios = n_scenarios,
    variable_label = variable_label,
    call = call
  )

  unname(as.double(values))
}


validate_kernel_variable_result <- function(
    values,
    n_scenarios,
    variable_label,
    call = rlang::caller_env()
) {
  if (!is.numeric(values) || !is.null(dim(values))) {
    ffp_abort(
      c(
        "The kernel conditioning variable must be numeric.",
        "x" = paste0(
          "`",
          variable_label,
          "` did not evaluate to a numeric vector."
        ),
        "i" = paste0(
          "Gaussian kernel conditioning requires a quantitative variable ",
          "with one value per scenario."
        )
      ),
      class = c(
        "ffp_error_invalid_prior_condition",
        "ffp_error_invalid_prior"
      ),
      call = call
    )
  }

  if (length(values) != n_scenarios) {
    ffp_abort(
      c(
        "The kernel conditioning variable has an incompatible size.",
        "x" = paste0(
          "`",
          variable_label,
          "` returned ",
          length(values),
          " value(s), but the model contains ",
          n_scenarios,
          " scenario(s)."
        ),
        "i" = "The conditioning variable must provide one value per scenario."
      ),
      class = c(
        "ffp_error_invalid_prior_condition",
        "ffp_error_invalid_prior"
      ),
      call = call
    )
  }

  if (anyNA(values)) {
    ffp_abort(
      c(
        "The kernel conditioning variable must not contain missing values.",
        "x" = paste0(
          "`",
          variable_label,
          "` produced at least one {.val NA} or {.val NaN} value."
        )
      ),
      class = c(
        "ffp_error_invalid_prior_condition",
        "ffp_error_invalid_prior"
      ),
      call = call
    )
  }

  if (any(!is.finite(values))) {
    ffp_abort(
      c(
        "The kernel conditioning variable must contain only finite values.",
        "x" = paste0(
          "`",
          variable_label,
          "` produced at least one {.val Inf} or {.val -Inf} value."
        )
      ),
      class = c(
        "ffp_error_invalid_prior_condition",
        "ffp_error_invalid_prior"
      ),
      call = call
    )
  }

  invisible(values)
}


scenario_data_mask <- function(scenarios) {
  variable_names <- scenario_variable_names(scenarios)

  if (is.null(variable_names)) {
    return(list())
  }

  unnamed <- is.na(variable_names) | !nzchar(variable_names)

  if (all(unnamed)) {
    return(list())
  }

  if (inherits(scenarios, "data.frame")) {
    return(as.list(scenarios))
  }

  values  <- as.matrix(scenarios)
  columns <- lapply(seq_len(NCOL(values)), function(i) values[, i])
  names(columns) <- variable_names
  columns
}


# Validation --------------------------------------------------------------

validate_ffp_model <- function(model, call = rlang::caller_env()) {

  if (!inherits(model, "ffp_model")) {
    ffp_abort(
      c(
        "{.arg model} must be an {.cls ffp_model} object.",
        "i" = "Create a model with {.fn ffp_model} before defining a prior."
      ),
      class = "ffp_error_invalid_model",
      call = call
    )
  }

  invisible(model)
}


validate_prior_spec <- function(prior, call = rlang::caller_env()) {
  if (!inherits(prior, "ffp_prior_spec")) {
    ffp_abort(
      c(
        "{.arg prior} must be an {.cls ffp_prior_spec} object.",
        "i" = paste0(
          "Create a prior specification with a prior constructor such as ",
          "{.fn prior_uniform}, {.fn prior_custom}, {.fn prior_exp_decay}, ",
          "{.fn prior_rolling_window}, {.fn prior_crisp}, {.fn prior_kernel}, ",
          "{.fn prior_product}, or {.fn prior_mixture}."
        )
      ),
      class = "ffp_error_invalid_prior",
      call = call
    )
  }

  invisible(prior)
}


validate_prior_components <- function(priors, constructor, call = rlang::caller_env()) {
  if (length(priors) < 2L) {
    ffp_abort(
      c(
        paste0(
          "{.fn ",
          constructor,
          "} requires at least two prior specifications."
        ),
        "i" = "Supply two or more {.cls ffp_prior_spec} objects."
      ),
      class = "ffp_error_invalid_prior",
      call = call
    )
  }

  valid <- vapply(priors, inherits, logical(1), what = "ffp_prior_spec")

  if (!all(valid)) {
    invalid <- which(!valid)[[1]]

    ffp_abort(
      c(
        paste0(
          "All components of {.fn ",
          constructor,
          "} must be {.cls ffp_prior_spec} objects."
        ),
        "x" = paste0(
          "Component ",
          invalid,
          " has class `",
          class(priors[[invalid]])[[1]],
          "`."
        )
      ),
      class = "ffp_error_invalid_prior",
      call = call
    )
  }

  invisible(priors)
}


validate_half_life <- function(half_life, call = rlang::caller_env()) {
  if (!is.numeric(half_life) || length(half_life) != 1L || !is.null(dim(half_life)) || is.na(half_life) || !is.finite(half_life) || half_life <= 0) {
    ffp_abort(
      c(
        "{.arg half_life} must be a positive finite number.",
        "i" = "The half-life is measured in number of observations."
      ),
      class = "ffp_error_invalid_prior",
      call = call
    )
  }

  invisible(half_life)
}


validate_window <- function(window, call = rlang::caller_env()) {

  if (!is.numeric(window) || length(window) != 1L || !is.null(dim(window)) || is.na(window) || !is.finite(window) || window <= 0 || window != floor(window)) {

    ffp_abort(
      c(
        "{.arg window} must be a positive whole number.",
        "i" = "The rolling window is measured in number of observations."
      ),
      class = "ffp_error_invalid_prior",
      call = call
    )

  }

  invisible(window)

}


validate_window_compatibility <- function(window, n_scenarios, call = rlang::caller_env()) {
  if (window > n_scenarios) {
    ffp_abort(
      c(
        "The rolling-window prior is incompatible with the scenario support.",
        "x" = paste0(
          "The requested window contains ",
          format(window, scientific = FALSE, trim = TRUE),
          " observation(s), but the model contains only ",
          format(n_scenarios, scientific = FALSE, trim = TRUE),
          " scenario(s)."
        ),
        "i" = "Choose a window no larger than the number of scenarios."
      ),
      class = "ffp_error_incompatible_prior",
      call = call
    )
  }

  invisible(window)
}


validate_crisp_conditions <- function(conditions, call = rlang::caller_env()) {
  if (length(conditions) == 0L) {
    ffp_abort(
      c(
        "{.fn prior_crisp} requires at least one conditioning expression.",
        "i" = paste0(
          "Supply one or more logical expressions identifying the ",
          "scenarios to retain."
        )
      ),
      class = "ffp_error_invalid_prior",
      call = call
    )
  }

  missing_conditions <- vapply(conditions, rlang::quo_is_missing, logical(1))

  if (any(missing_conditions)) {
    ffp_abort(
      c(
        "Crisp conditioning expressions must not be empty.",
        "i" = "Remove empty arguments or supply a logical expression."
      ),
      class = "ffp_error_invalid_prior",
      call = call
    )
  }

  invisible(conditions)
}


validate_kernel_variable_spec <- function(variable, call = rlang::caller_env()) {
  if (rlang::quo_is_missing(variable)) {
    ffp_abort(
      c(
        "{.fn prior_kernel} requires a conditioning variable.",
        "i" = paste0(
          "Supply a numeric scenario variable or expression to be ",
          "conditioned around the target."
        )
      ),
      class = "ffp_error_invalid_prior",
      call = call
    )
  }

  invisible(variable)
}


validate_kernel_target <- function(target, call = rlang::caller_env()) {
  if (!is.numeric(target) || length(target) != 1L || !is.null(dim(target)) || is.na(target) || !is.finite(target)) {
    ffp_abort(
      c(
        "{.arg target} must be a single finite number.",
        "i" = paste0(
          "The target is the value of the conditioning variable around ",
          "which probability is concentrated."
        )
      ),
      class = "ffp_error_invalid_prior",
      call = call
    )
  }

  invisible(target)
}


validate_kernel_bandwidth <- function(bandwidth, call = rlang::caller_env()) {
  if (!is.numeric(bandwidth) || length(bandwidth) != 1L || !is.null(dim(bandwidth)) || is.na(bandwidth) || !is.finite(bandwidth) || bandwidth <= 0) {
    ffp_abort(
      c(
        "{.arg bandwidth} must be a single positive finite number.",
        "i" = paste0(
          "The bandwidth controls how broadly probability is distributed ",
          "around the target."
        ),
        "i" = paste0(
          "Use the same units for {.arg bandwidth}, {.arg target}, and ",
          "the conditioning variable."
        )
      ),
      class = "ffp_error_invalid_prior",
      call = call
    )
  }

  invisible(bandwidth)
}


validate_mixture_weights <- function(weights, n_priors, call = rlang::caller_env()) {
  if (length(weights) != n_priors) {
    ffp_abort(
      c(
        "{.arg weights} must contain one value per component prior.",
        "x" = paste0(
          "Received ",
          length(weights),
          " weight(s) for ",
          n_priors,
          " component prior(s)."
        ),
        "i" = "Mixture weights are matched to component priors by position."
      ),
      class = "ffp_error_invalid_prior",
      call = call
    )
  }

  validate_probability_vector(probabilities = weights, arg = "weights", call = call)

  if (!is.null(names(weights))) {
    cli::cli_warn(
      c(
        "Names in {.arg weights} are ignored.",
        "i" = "Mixture weights are matched to component priors by position."
      ),
      class = c(
        "ffp_warning_named_mixture_weights",
        "ffp_warning"
      ),
      call = call
    )
  }

  canonicalize_probabilities(weights)
}


validate_probability_vector <- function(probabilities, arg, call = rlang::caller_env()) {
  if (!is.numeric(probabilities) || !is.null(dim(probabilities))) {
    ffp_abort(
      c(
        paste0("`", arg, "` must be a numeric vector."),
        "x" = "Matrices, arrays, and non-numeric objects are not supported."
      ),
      class = "ffp_error_invalid_prior",
      call = call
    )
  }

  if (length(probabilities) == 0L) {
    ffp_abort(
      paste0("`", arg, "` must contain at least one probability."),
      class = "ffp_error_invalid_prior",
      call = call
    )
  }

  if (anyNA(probabilities)) {
    ffp_abort(
      c(
        paste0("`", arg, "` must not contain missing values."),
        "x" = "Found at least one {.val NA} or {.val NaN} value."
      ),
      class = "ffp_error_invalid_prior",
      call = call
    )
  }

  if (any(!is.finite(probabilities))) {
    ffp_abort(
      c(
        paste0("`", arg, "` must contain only finite values."),
        "x" = "Found at least one {.val Inf} or {.val -Inf} value."
      ),
      class = "ffp_error_invalid_prior",
      call = call
    )
  }

  if (any(probabilities < 0)) {
    ffp_abort(
      c(
        paste0("`", arg, "` must be non-negative."),
        "x" = "Probabilities smaller than zero are not valid."
      ),
      class = "ffp_error_invalid_prior",
      call = call
    )
  }

  total <- sum(probabilities)

  if (!probability_sum_is_one(total)) {
    ffp_abort(
      c(
        paste0("`", arg, "` must sum to 1."),
        "x" = paste0(
          "Current sum is ",
          format(total, digits = 15, scientific = FALSE, trim = TRUE),
          "."
        ),
        "i" = "Probabilities are not normalized automatically."
      ),
      class = "ffp_error_invalid_prior",
      call = call
    )
  }

  invisible(probabilities)
}


validate_realized_prior <- function(probabilities, model, call = rlang::caller_env()) {
  n_scenarios <- scenario_count(model$scenarios)

  if (length(probabilities) != n_scenarios) {
    ffp_abort(
      c(
        "The prior is incompatible with the scenario support.",
        "x" = paste0(
          "The prior contains ",
          length(probabilities),
          " probability value(s), but the model contains ",
          n_scenarios,
          " scenario(s)."
        ),
        "i" = "A prior must provide exactly one probability per scenario."
      ),
      class = "ffp_error_incompatible_prior",
      call = call
    )
  }

  validate_probability_vector(probabilities = probabilities, arg = "prior", call = call)
  canonicalize_probabilities(probabilities)
}


validate_temporal_scenario_order <- function(model, call = rlang::caller_env()) {
  index <- model$metadata$index

  if (is.null(index) || !is_temporal_index(index) || length(index) <= 1L) {
    return(invisible(model))
  }

  index_numeric <- as.numeric(index)

  if (any(diff(index_numeric) < 0)) {
    ffp_abort(
      c(
        "The temporal scenario index must be ordered from oldest to newest.",
        "x" = "The current index decreases at least once.",
        "i" = paste0(
          "Time-sensitive priors assign special meaning to the order of ",
          "scenarios."
        ),
        "i" = "Reorder the scenario data before applying the prior."
      ),
      class = "ffp_error_invalid_scenario_order",
      call = call
    )
  }

  invisible(model)
}


is_temporal_index <- function(index) {
  inherits(index, "Date") || inherits(index, "POSIXt")
}


probability_sum_is_one <- function(total) {
  tolerance <- sqrt(.Machine$double.eps)
  abs(total - 1) <= tolerance
}


canonicalize_probabilities <- function(probabilities) {
  probabilities <- unname(as.double(probabilities))
  probabilities / sum(probabilities)
}


# Printing ----------------------------------------------------------------

#' @export
#' @noRd
print.ffp_prior_spec <- function(x, ...) {
  cat("<ffp_prior_spec>\n\n")

  cat(
    "Method: ",
    format_prior_method(x$method),
    "\n",
    sep = ""
  )

  if (identical(x$method, "custom")) {
    cat(
      "Probabilities: ",
      length(x$parameters$probabilities),
      "\n",
      sep = ""
    )
  }

  if (identical(x$method, "exp_decay")) {
    cat(
      "Half-life: ",
      format(
        x$parameters$half_life,
        scientific = FALSE,
        trim = TRUE
      ),
      " observations\n",
      sep = ""
    )
  }

  if (identical(x$method, "rolling_window")) {
    cat(
      "Window: ",
      format(
        x$parameters$window,
        scientific = FALSE,
        trim = TRUE
      ),
      " observations\n",
      sep = ""
    )
  }

  if (identical(x$method, "crisp")) {
    cat(
      "Conditions: ",
      length(x$parameters$conditions),
      "\n",
      sep = ""
    )
  }

  if (identical(x$method, "kernel")) {
    cat(
      "Variable: ",
      rlang::as_label(x$parameters$variable),
      "\n",
      sep = ""
    )

    cat(
      "Target: ",
      format_prior_number(x$parameters$target),
      "\n",
      sep = ""
    )

    cat(
      "Bandwidth: ",
      format_prior_number(x$parameters$bandwidth),
      "\n",
      sep = ""
    )
  }

  if (identical(x$method, "product")) {
    print_prior_components(
      x$parameters$priors
    )
  }

  if (identical(x$method, "mixture")) {
    print_prior_components(
      x$parameters$priors,
      weights = x$parameters$weights
    )
  }

  invisible(x)
}


print_prior_components <- function(priors, weights = NULL) {
  cat(
    "Components: ",
    length(priors),
    "\n",
    sep = ""
  )

  for (i in seq_along(priors)) {
    cat(
      "  ",
      i,
      ". ",
      format_prior_method(priors[[i]]$method),
      sep = ""
    )

    if (!is.null(weights)) {
      cat(
        " [weight: ",
        format_prior_number(weights[[i]]),
        "]",
        sep = ""
      )
    }

    cat("\n")
  }

  invisible(NULL)
}


format_prior_method <- function(method) {
  switch(
    method,
    uniform = "uniform",
    custom = "custom",
    exp_decay = "exponential decay",
    rolling_window = "rolling window",
    crisp = "crisp conditioning",
    kernel = "kernel conditioning",
    product = "product",
    mixture = "mixture",
    method
  )
}


format_prior_number <- function(x) {
  format(x, digits = 15, scientific = FALSE, trim = TRUE)
}

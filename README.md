
<!-- README.md is generated from README.Rmd. Please edit that file -->

<img src="man/figures/ffp_sticker.png"
     align="right"
     width="147"
     height="170" />

# Fully Flexible Probabilities

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/Reckziegel/FFP/workflows/R-CMD-check/badge.svg)](https://github.com/Reckziegel/FFP/actions)
[![Codecov test
coverage](https://codecov.io/gh/Reckziegel/FFP/branch/main/graph/badge.svg)](https://app.codecov.io/gh/Reckziegel/FFP?branch=main)
[![CRAN
status](https://www.r-pkg.org/badges/version/ffp)](https://CRAN.R-project.org/package=ffp)
[![CRAN RStudio mirror
downloads](https://cranlogs.r-pkg.org/badges/last-month/ffp?color=blue)](https://r-pkg.org/pkg/ffp)
[![CRAN RStudio mirror
downloads](https://cranlogs.r-pkg.org/badges/grand-total/ffp?color=blue)](https://r-pkg.org/pkg/ffp)

<!-- badges: end -->

The `ffp` package provides a framework for incorporating user
expectations, commonly known as *views*, into scenario-based models. It
uses Entropy Pooling to update existing probability distributions,
explore alternative market conditions and evaluate their implications
for risk management and portfolio allocation.

Rather than generating new scenarios, the approach adjusts their
probabilities to reflect user’s assumptions while preserving as much
information as possible from the original distribution.

<!-- Suppose you expect stock returns to decline and inflation to remain stubbornly high. How can you incorporate these expectations into a model based on historical data? -->

<!-- The `ffp` package provides a framework for doing exactly that. Using Fully Flexible Probabilities and entropy pooling, you can incorporate your views into an existing distribution, explore alternative market conditions, and evaluate their implications for risk and portfolio allocation. -->

<!-- Rather than generating new scenarios, the approach adjusts their probabilities to reflect your assumptions while preserving as much information as possible from the original distribution. -->

<!-- Empirical distributions are often built from historical scenarios -->

<!-- that receive equal probability. This is a natural starting point when there is -->

<!-- no reason to consider some scenarios more plausible than others. -->

<!-- In practice, an expert may have an additional information. Fully Flexible Probabilities  -->

<!-- provide a way to incorporate this information without touching in the scenarios.  -->

<!-- Only probabilities are allowed to change. -->

<!-- `ffp` organizes this process into a model workflow. You define the scenario -->

<!-- support, choose prior probabilities, express views about the distribution, and -->

<!-- use Entropy Pooling to obtain posterior probabilities that satisfy those views -->

<!-- while remaining as close as possible to the prior. -->

## Installation

Install the released version from CRAN with:

``` r
install.packages("ffp")
```

You can install the development version from GitHub with:

``` r
# install.packages("devtools")
devtools::install_github("Reckziegel/FFP")
```

## A model-first workflow

Consider 500 simulated scenarios for equity returns, bond returns and
inflation:

``` r
library(ffp)

set.seed(123)

scenarios <- tibble::tibble(
  equity    = rnorm(500, mean = 0.006, sd = 0.04),
  bonds     = rnorm(500, mean = 0.002, sd = 0.012),
  inflation = rnorm(500, mean = 0.025, sd = 0.007)
)
scenarios
#> # A tibble: 500 × 3
#>      equity     bonds inflation
#>       <dbl>     <dbl>     <dbl>
#>  1 -0.0164  -0.00522    0.0180 
#>  2 -0.00321 -0.00992    0.0177 
#>  3  0.0683   0.0143     0.0249 
#>  4  0.00882  0.0110     0.0241 
#>  5  0.0112  -0.0161     0.00715
#>  6  0.0746   0.000858   0.0323 
#>  7  0.0244  -0.00875    0.0267 
#>  8 -0.0446  -0.0228     0.0419 
#>  9 -0.0215   0.00380    0.0298 
#> 10 -0.0118   0.00105    0.0219 
#> # ℹ 490 more rows
```

Each row represents one possible scenario. We will use these data to
illustrate how `ffp` incorporates market views into an empirical
distribution.

## Define the scenario support

The first step is to create an `ffp` model from the scenarios:

``` r
model <- ffp_model(scenarios)
model
#> <ffp_model>
#> 
#> Scenarios
#>   Count:     500
#>   Variables: 3
#> 
#> Prior
#>   None
#> 
#> Views
#>   None
#> 
#> Confidence
#>   Full
```

`ffp_model()` defines the support of the empirical distribution. These
scenarios remain fixed throughout the Entropy Pooling workflow.

## Choose a prior

The same set of scenarios can represent different distributions
depending on the probabilities assigned to them. For instance, we may
give more weight to recent observations.

For simplicity, we start with a uniform prior, assigning equal
probability to every scenario:

``` r
model <- model |>
  ffp_prior(
    prior_uniform()
  )
model
#> <ffp_model>
#> 
#> Scenarios
#>   Count:     500
#>   Variables: 3
#> 
#> Prior
#>   Specified
#> 
#> Views
#>   None
#> 
#> Confidence
#>   Full
```

## Add a view

Suppose we believe that the expected equity return should be 1%. We
express this directly as a view on the model:

``` r
model <- model |>
  ffp_view(
    view_mean(equity, target = 0.01)
  )
model
#> <ffp_model>
#> 
#> Scenarios
#>   Count:     500
#>   Variables: 3
#> 
#> Prior
#>   Specified
#> 
#> Views
#>   1 view(s)
#> 
#> Confidence
#>   Full
```

A view describes a property that we want the posterior distribution to
satisfy. Here, it concerns the posterior mean of `equity`.

## Fit the model

Finally, we combine the prior and the view using Entropy Pooling:

``` r
fit <- ffp_fit(model)
fit
#> <ffp_fit>
#> Scenarios:      500
#> Views:          1
#> Status:         converged
#> KL divergence:  0.00226086
#> Max residual:   6.66e-16
```

`ffp_fit()` finds posterior scenario probabilities that satisfy the view
while remaining as close as possible to the prior in relative-entropy
terms. The scenario support remains unchanged; only the probabilities
are updated.

Once the individual steps are familiar, the same model can be written as
a single pipeline:

``` r
fit <- scenarios |>
  ffp_model() |>
  ffp_prior(
    prior_uniform()
  ) |>
  ffp_view(
    view_mean(equity, target = 0.01)
  ) |>
  ffp_fit()
```

## Understanding the posterior

Distributional changes can be inspected directly:

``` r
stats <- ffp_stats(fit)
stats
#> <<ffp_stats>>
#> Prior -> Posterior Full Confidence Distribution
#> 
#> Scenarios: 500
#> Variables: 3
#> Tail probability: 1.0%
#> 
#> Effective scenarios
#> Prior ENS: 500.0 (100.0%)
#> Posterior ENS: 498.9 (99.8%)
#> ENS retained: 99.8%
```

To understand what happened to a particular variable:

``` r
summary(stats, variable = "equity")
#> <summary_ffp_stats>
#> Variable: "equity"
#> 
#> # A tibble: 6 × 4
#>   statistic             prior posterior    change
#>   <chr>                 <dbl>     <dbl>     <dbl>
#> 1 mean                0.00738    0.0100  0.00262 
#> 2 sd                  0.0389     0.0390  0.000110
#> 3 skewness            0.0861     0.0818 -0.00430 
#> 4 kurtosis            2.95       2.94   -0.0145  
#> 5 quantile           -0.0830    -0.0803  0.00269 
#> 6 expected_shortfall -0.0924    -0.0904  0.00201
```

Tail risk can be inspected using the usual loss convention:

``` r
ffp_risk(fit, confidence = 0.99)
#> <ffp_risk>
#> Prior -> posterior tail risk at 99.0% confidence
#> 
#> # A tibble: 3 × 5
#>   variable  value_at_risk_prior expected_shortfall_prior value_at_risk_posterior
#>   <chr>                   <dbl>                    <dbl>                   <dbl>
#> 1 equity                0.0803                   0.0924                  0.0803 
#> 2 bonds                 0.0233                   0.0277                  0.0245 
#> 3 inflation            -0.00978                 -0.00801                -0.00978
#> # ℹ 1 more variable: expected_shortfall_posterior <dbl>
#> 
#> Prior ENS: 500.0
#> Posterior ENS: 498.9
#> ENS retained: 99.8%
```

The same posterior probabilities can therefore be used to study changes
in location, dispersion, shape, tail risk and the effective number of
scenarios.

## Priors and views

A uniform prior is only the simplest starting point.

`ffp` can construct priors from time decay (`prior_exp_decay()`),
rolling windows (`prior_rolling_window()`), market conditioning
(`prior_crisp()`), custom probabilities (`prior_custom()`) or
combinations of different prior specifications (`prior_product()` and
`prior_mixture()`).

Several views can be attached to the same model and processed jointly.

## Partial confidence

`ffp_fit()` computes the full-confidence Entropy Pooling posterior.

When a view should influence the distribution without being imposed with
full confidence, the prior and full-confidence posterior can
subsequently be combined through opinion pooling:

``` r
pooled <- ffp_opinion_pooling(fit, confidence = 0.75)
pooled
#> <ffp_opinion_pool>
#> Scenarios:   500
#> Confidence:  75%
```

View confidence is a modeling choice and is distinct from numerical
solver tolerances.

Additional details of the final fit can be inspected with the `summary`
helper:

``` r
summary(pooled)
#> <ffp_opinion_pool summary>
#> 
#> Scenarios:      500
#> Views:          1
#> Confidence:     75%
#> 
#> KL divergence:
#>   Full confidence:  0.002261
#>   Posterior:        0.001273
#> 
#> Probability mass reallocated:
#>   Full confidence:  2.667%
#>   Posterior:        2.001%
```

## ffp 1.0.0

`ffp` 1.0.0 introduces a higher-level, model-first interface built
around `ffp_model()`, `ffp_prior()`, `ffp_view()`, and `ffp_fit()`.

Lower-level probability, view and Entropy Pooling functions remain
available, but the model workflow is the recommended starting point for
new analyses.

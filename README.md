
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

`ffp` is an R package for incorporating investment views into
scenario-based probability distributions. It allows you to explore how
changes in market expectations affect asset returns, portfolio risk and
investment decisions.

To do so, `ffp` uses Entropy Pooling to adjust scenario probabilities
while preserving as much information as possible from the original
distribution. The scenarios themselves remain unchanged.

## Installation

You can install the released version of `ffp` from CRAN with:

``` r
install.packages("ffp")
```

You can install the development version from GitHub with:

``` r
# install.packages("devtools")
devtools::install_github("Reckziegel/FFP", ref = "ffp_2.0")
```

## Example

How would a higher probability of an equity market downturn affect a
diversified portfolio?

Consider an investor holding 60% in equities and 40% in government
bonds. We simulate 2,000 scenarios of annual returns for both asset
classes and calculate the corresponding portfolio returns.

``` r
library(ffp)

set.seed(123)

scenarios <- tibble::tibble(
  equity = rnorm(2000, mean = 0.07, sd = 0.16),
  bonds = rnorm(2000, mean = 0.03, sd = 0.06),
  portfolio = 0.60 * equity + 0.40 * bonds
)
```

When all scenarios are equally likely, the probability of equities
losing more than 10% over the coming year is approximately 15%.

``` r
mean(scenarios$equity < -0.10)
#> [1] 0.1465
```

Suppose the investor believes this probability should be 25%.

We can incorporate this view into the original distribution using a
single modeling pipeline.

``` r
fit <- scenarios |>
  ffp_model() |>
  ffp_prior(prior_uniform()) |>
  ffp_view(
    view_probability(equity < -0.10, target = 0.25)
  ) |>
  ffp_fit()
```

Although the view concerns equities alone, the updated probabilities
also affect the distribution of portfolio returns.

``` r
ffp_plot_distribution(
  fit,
  feature = "portfolio",
  type = "density"
) + 
  theme_ffp() + 
  scale_color_ffp()
```

<img src="man/figures/README-portfolio-distribution-1.png" alt="" style="display: block; margin: auto;" />

Scenarios involving large equity losses now receive more probability. As
a result, the expected portfolio return declines from approximately
5.65% to 3.83%.

We can examine how the update affects the entire set of variables.

``` r
ffp_stats(fit)
#> # A tibble: 9 × 6
#>   variable  distribution       mean      sd skewness excess_kurtosis
#>   <chr>     <chr>             <dbl>   <dbl>    <dbl>           <dbl>
#> 1 equity    prior            0.0747  0.160   0.0271         -0.0710 
#> 2 bonds     prior            0.0291  0.0591 -0.0142         -0.00740
#> 3 portfolio prior            0.0565  0.0986  0.0183         -0.0194 
#> 4 equity    full_confidence  0.0442  0.172   0.0983         -0.400  
#> 5 bonds     full_confidence  0.0295  0.0595  0.00500         0.0103 
#> 6 portfolio full_confidence  0.0383  0.106   0.0806         -0.322  
#> 7 equity    posterior       NA      NA      NA              NA      
#> 8 bonds     posterior       NA      NA      NA              NA      
#> 9 portfolio posterior       NA      NA      NA              NA
```

The same probabilities can be used to evaluate downside risk, including
Value at Risk and Expected Shortfall.

``` r
ffp_risk(fit, tail_prob = 0.05)
#> # A tibble: 9 × 4
#>   variable  distribution    value_at_risk expected_shortfall
#>   <chr>     <chr>                   <dbl>              <dbl>
#> 1 equity    prior                  0.194              0.252 
#> 2 bonds     prior                  0.0708             0.0948
#> 3 portfolio prior                  0.108              0.145 
#> 4 equity    full_confidence        0.232              0.281 
#> 5 bonds     full_confidence        0.0724             0.0948
#> 6 portfolio full_confidence        0.128              0.165 
#> 7 equity    posterior             NA                 NA     
#> 8 bonds     posterior             NA                 NA     
#> 9 portfolio posterior             NA                 NA
```

## What can you do with ffp?

- **Construct flexible priors** using time decay, rolling windows,
  market conditions or custom scenario probabilities.
- **Express investment views** on expected returns, volatility,
  correlations, quantiles and event probabilities.
- **Model complex dependencies** through marginal distributions, joint
  distributions and copulas.
- **Incorporate partial confidence** in your investment views through
  opinion pooling.
- **Evaluate portfolio risk** using probability-weighted statistics and
  tail risk measures.
- **Visualize and diagnose results** to understand how your assumptions
  affect the distribution.

## Learn more

- [Getting
  started](https://reckziegel.github.io/FFP/articles/getting-started.html)
  — Build your first model and explore the resulting distribution.
- [Working with
  views](https://reckziegel.github.io/FFP/articles/Working-with-Views.html)
  — Translate investment expectations into probability constraints.
- [Diagnosing Entropy Pooling
  fits](https://reckziegel.github.io/FFP/articles/diagnosing-entropy-pooling-fits.html)
  — Evaluate numerical accuracy and constraint satisfaction.
- [Function
  reference](https://reckziegel.github.io/FFP/reference/index.html) —
  Explore the complete API.

# Test fixtures -----------------------------------------------------------

make_volatility_test_model <- function() {
  scenarios <- tibble::tibble(
    date = as.Date("2025-01-01") + 0:3,
    stocks = c(0.02, -0.01, 0.03, -0.05),
    bonds = c(0.01, 0.02, -0.01, 0.03),
    stress = c(FALSE, FALSE, TRUE, TRUE)
  )

  ffp_model(scenarios) |>
    ffp_prior(prior_uniform())
}


make_volatility_test_fit <- function() {
  make_volatility_test_model() |>
    ffp_view(
      view_probability(stress, target = 0.75)
    ) |>
    ffp_fit()
}


make_volatility_test_pool <- function() {
  make_volatility_test_fit() |>
    ffp_opinion_pooling(confidence = 0.50)
}


# Output structure --------------------------------------------------------

test_that("ffp_volatility returns a structured statistic", {
  model <- make_volatility_test_model()

  result <- ffp_volatility(model)

  expect_s3_class(result, "ffp_volatility")
  expect_s3_class(result, "ffp_statistic")
  expect_s3_class(result, "tbl_df")

  expect_named(
    result,
    c("variable", "prior", "full_confidence", "posterior")
  )

  expect_identical(result$variable, c("stocks", "bonds"))

  expect_type(result$variable, "character")
  expect_type(result$prior, "double")
  expect_type(result$full_confidence, "double")
  expect_type(result$posterior, "double")

  expect_identical(attr(result, "statistic"), "volatility")
  expect_equal(attr(result, "n_scenarios"), 4)
})


test_that("ffp_volatility preserves unavailable distributions", {
  model <- make_volatility_test_model()

  result <- ffp_volatility(model)

  expect_false(anyNA(result$prior))

  expect_identical(
    result$full_confidence,
    rep(NA_real_, 2)
  )

  expect_identical(
    result$posterior,
    rep(NA_real_, 2)
  )
})


# Numerical correctness ---------------------------------------------------

test_that("ffp_volatility computes population standard deviation", {
  scenarios <- tibble::tibble(
    asset = c(1, 2, 3, 4)
  )

  model <- ffp_model(scenarios) |>
    ffp_prior(prior_uniform())

  result <- ffp_volatility(model, asset)

  expect_equal(result$prior, sqrt(1.25))

  expect_false(
    isTRUE(all.equal(result$prior, stats::sd(scenarios$asset)))
  )
})


test_that("ffp_volatility computes correct prior volatilities", {
  model <- make_volatility_test_model()

  result <- ffp_volatility(model)

  stocks <- c(0.02, -0.01, 0.03, -0.05)
  bonds <- c(0.01, 0.02, -0.01, 0.03)

  expected <- c(
    sqrt(mean((stocks - mean(stocks))^2)),
    sqrt(mean((bonds - mean(bonds))^2))
  )

  expect_equal(result$prior, expected)
})


test_that("ffp_volatility supports fitted models", {
  fit <- make_volatility_test_fit()

  result <- ffp_volatility(fit, stocks)

  stocks <- c(0.02, -0.01, 0.03, -0.05)
  probabilities <- c(0.125, 0.125, 0.375, 0.375)

  location <- sum(probabilities * stocks)

  expected <- sqrt(
    sum(probabilities * (stocks - location)^2)
  )

  expect_equal(
    result$full_confidence,
    expected,
    tolerance = 1e-7
  )

  expect_identical(result$posterior, NA_real_)
})


test_that("ffp_volatility supports opinion pooling", {
  pool <- make_volatility_test_pool()

  result <- ffp_volatility(pool, stocks)

  stocks <- c(0.02, -0.01, 0.03, -0.05)
  posterior <- c(0.1875, 0.1875, 0.3125, 0.3125)

  location <- sum(posterior * stocks)

  expected <- sqrt(
    sum(posterior * (stocks - location)^2)
  )

  expect_equal(
    result$posterior,
    expected,
    tolerance = 1e-7
  )

  expect_equal(attr(result, "confidence"), 0.50)
})


# Data masking ------------------------------------------------------------

test_that("ffp_volatility supports named portfolio expressions", {
  model <- make_volatility_test_model()

  result <- ffp_volatility(
    model,
    balanced = 0.60 * stocks + 0.40 * bonds
  )

  portfolio <- c(0.016, 0.002, 0.014, -0.018)

  expected <- sqrt(
    mean((portfolio - mean(portfolio))^2)
  )

  expect_identical(result$variable, "balanced")
  expect_equal(result$prior, expected)
})


test_that("ffp_volatility supports multiple expressions", {
  pool <- make_volatility_test_pool()

  result <- ffp_volatility(
    pool,
    stocks,
    bonds,
    spread = stocks - bonds,
    portfolio = 0.60 * stocks + 0.40 * bonds
  )

  expect_identical(
    result$variable,
    c("stocks", "bonds", "spread", "portfolio")
  )

  expect_equal(nrow(result), 4)

  expect_true(all(result$prior >= 0))
  expect_true(all(result$full_confidence >= 0))
  expect_true(all(result$posterior >= 0))
})


test_that("ffp_volatility supports nonlinear expressions", {
  model <- make_volatility_test_model()

  result <- ffp_volatility(
    model,
    unhedged = stocks,
    protected = pmax(stocks, -0.02)
  )

  protected <- c(0.02, -0.01, 0.03, -0.02)

  expected <- sqrt(
    mean((protected - mean(protected))^2)
  )

  expect_equal(result$prior[2], expected)
  expect_lt(result$prior[2], result$prior[1])
})


test_that("ffp_volatility supports environment variables", {
  pool <- make_volatility_test_pool()

  equity_weight <- 0.60

  result <- ffp_volatility(
    pool,
    portfolio = .env$equity_weight * stocks +
      (1 - .env$equity_weight) * bonds
  )

  expected <- ffp_volatility(
    pool,
    portfolio = 0.60 * stocks + 0.40 * bonds
  )

  expect_equal(result, expected)
})


# Mathematical properties -------------------------------------------------

test_that("ffp_volatility is the square root of ffp_variance", {
  pool <- make_volatility_test_pool()

  volatility <- ffp_volatility(
    pool,
    stocks,
    bonds,
    portfolio = 0.60 * stocks + 0.40 * bonds
  )

  variance <- ffp_variance(
    pool,
    stocks,
    bonds,
    portfolio = 0.60 * stocks + 0.40 * bonds
  )

  expect_identical(volatility$variable, variance$variable)

  expect_equal(
    volatility$prior,
    sqrt(variance$prior)
  )

  expect_equal(
    volatility$full_confidence,
    sqrt(variance$full_confidence)
  )

  expect_equal(
    volatility$posterior,
    sqrt(variance$posterior)
  )
})


test_that("ffp_volatility is translation invariant", {
  pool <- make_volatility_test_pool()

  result <- ffp_volatility(
    pool,
    original = stocks,
    shifted = stocks + 0.05
  )

  expect_equal(result$prior[1], result$prior[2])

  expect_equal(
    result$full_confidence[1],
    result$full_confidence[2]
  )

  expect_equal(result$posterior[1], result$posterior[2])
})


test_that("ffp_volatility scales by absolute exposure", {
  pool <- make_volatility_test_pool()

  result <- ffp_volatility(
    pool,
    original = stocks,
    leveraged = -3 * stocks
  )

  expect_equal(result$prior[2], 3 * result$prior[1])

  expect_equal(
    result$full_confidence[2],
    3 * result$full_confidence[1]
  )

  expect_equal(
    result$posterior[2],
    3 * result$posterior[1]
  )
})


test_that("ffp_volatility returns zero for a constant exposure", {
  pool <- make_volatility_test_pool()

  result <- ffp_volatility(
    pool,
    cash = 0 * stocks
  )

  expect_equal(result$prior, 0)
  expect_equal(result$full_confidence, 0)
  expect_equal(result$posterior, 0)
})


test_that("opposite exposures have identical volatility", {
  pool <- make_volatility_test_pool()

  result <- ffp_volatility(
    pool,
    long = stocks,
    short = -stocks
  )

  expect_equal(result$prior[1], result$prior[2])

  expect_equal(
    result$full_confidence[1],
    result$full_confidence[2]
  )

  expect_equal(result$posterior[1], result$posterior[2])
})


# Volatility views --------------------------------------------------------

test_that("ffp_volatility uses the mean of each distribution", {
  scenarios <- tibble::tibble(
    asset = c(0, 0, 2, 2)
  )

  fit <- ffp_model(scenarios) |>
    ffp_prior(prior_uniform()) |>
    ffp_view(
      view_volatility(asset, target = sqrt(2))
    ) |>
    ffp_fit()

  location <- ffp_mean(fit, asset)
  second_moment <- ffp_mean(fit, asset^2)
  volatility <- ffp_volatility(fit, asset)

  expect_equal(location$prior, 1)
  expect_equal(volatility$prior, 1)

  expect_equal(
    second_moment$full_confidence,
    3,
    tolerance = 1e-7
  )

  expect_equal(
    location$full_confidence,
    1.5,
    tolerance = 1e-7
  )

  expect_equal(
    volatility$full_confidence,
    sqrt(0.75),
    tolerance = 1e-7
  )

  expect_equal(
    volatility$full_confidence^2,
    second_moment$full_confidence - location$full_confidence^2,
    tolerance = 1e-7
  )
})


# Input validation --------------------------------------------------------

test_that("ffp_volatility requires a specified prior", {
  model <- ffp_model(
    tibble::tibble(asset = c(1, 2, 3, 4))
  )

  expect_error(
    ffp_volatility(model, asset),
    class = "ffp_error_missing_prior"
  )
})


test_that("ffp_volatility rejects logical expressions", {
  model <- make_volatility_test_model()

  expect_error(
    ffp_volatility(model, stocks > 0),
    class = "ffp_error_invalid_analysis_type"
  )
})


test_that("ffp_volatility rejects duplicated feature names", {
  model <- make_volatility_test_model()

  expect_error(
    ffp_volatility(model, asset = stocks, asset = bonds),
    class = "ffp_error_duplicate_analysis_names"
  )
})


test_that("ffp_volatility rejects unknown variables", {
  model <- make_volatility_test_model()

  expect_error(
    ffp_volatility(model, unknown_asset),
    class = "ffp_error_invalid_analysis_expression"
  )
})


test_that("ffp_volatility rejects unsupported conditioning", {
  model <- make_volatility_test_model()

  expect_error(
    ffp_volatility(model, stocks, given = stress),
    class = "ffp_error_unsupported_analysis_condition"
  )
})

# Test fixtures -----------------------------------------------------------

make_variance_test_model <- function() {
  scenarios <- tibble::tibble(
    date = as.Date("2025-01-01") + 0:3,
    stocks = c(0.02, -0.01, 0.03, -0.05),
    bonds = c(0.01, 0.02, -0.01, 0.03),
    stress = c(FALSE, FALSE, TRUE, TRUE)
  )

  ffp_model(scenarios) |>
    ffp_prior(prior_uniform())
}


make_variance_test_fit <- function() {
  make_variance_test_model() |>
    ffp_view(
      view_probability(stress, target = 0.75)
    ) |>
    ffp_fit()
}


make_variance_test_pool <- function() {
  make_variance_test_fit() |>
    ffp_opinion_pooling(confidence = 0.50)
}


# Output structure --------------------------------------------------------

test_that("ffp_variance returns a structured statistic", {
  model <- make_variance_test_model()

  result <- ffp_variance(model)

  expect_s3_class(result, "ffp_variance")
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

  expect_identical(attr(result, "statistic"), "variance")
  expect_equal(attr(result, "n_scenarios"), 4)
})


test_that("ffp_variance preserves unavailable distributions", {
  model <- make_variance_test_model()

  result <- ffp_variance(model, stocks, bonds)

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

test_that("ffp_variance computes population variance", {
  scenarios <- tibble::tibble(
    asset = c(1, 2, 3, 4)
  )

  model <- ffp_model(scenarios) |>
    ffp_prior(prior_uniform())

  result <- ffp_variance(model, asset)

  expect_equal(result$prior, 1.25)

  expect_false(
    isTRUE(all.equal(result$prior, stats::var(scenarios$asset)))
  )
})


test_that("ffp_variance computes correct prior variances", {
  model <- make_variance_test_model()

  result <- ffp_variance(model)

  stocks <- c(0.02, -0.01, 0.03, -0.05)
  bonds <- c(0.01, 0.02, -0.01, 0.03)

  expected <- c(
    mean((stocks - mean(stocks))^2),
    mean((bonds - mean(bonds))^2)
  )

  expect_equal(result$prior, expected)
})


test_that("ffp_variance supports fitted models", {
  fit <- make_variance_test_fit()

  result <- ffp_variance(fit, stocks)

  stocks <- c(0.02, -0.01, 0.03, -0.05)
  probabilities <- c(0.125, 0.125, 0.375, 0.375)

  location <- sum(probabilities * stocks)
  expected <- sum(probabilities * (stocks - location)^2)

  expect_equal(
    result$full_confidence,
    expected,
    tolerance = 1e-7
  )

  expect_identical(result$posterior, NA_real_)
})


test_that("ffp_variance supports opinion pooling", {
  pool <- make_variance_test_pool()

  result <- ffp_variance(pool, stocks)

  stocks <- c(0.02, -0.01, 0.03, -0.05)

  prior <- rep(0.25, 4)
  full <- c(0.125, 0.125, 0.375, 0.375)
  posterior <- 0.50 * prior + 0.50 * full

  expected_prior <- sum(prior * (stocks - sum(prior * stocks))^2)
  expected_full <- sum(full * (stocks - sum(full * stocks))^2)

  expected_posterior <- sum(
    posterior * (stocks - sum(posterior * stocks))^2
  )

  expect_equal(result$prior, expected_prior)

  expect_equal(
    result$full_confidence,
    expected_full,
    tolerance = 1e-7
  )

  expect_equal(
    result$posterior,
    expected_posterior,
    tolerance = 1e-7
  )

  expect_equal(attr(result, "confidence"), 0.50)
})


# Data masking ------------------------------------------------------------

test_that("ffp_variance supports named expressions", {
  model <- make_variance_test_model()

  result <- ffp_variance(
    model,
    balanced = 0.60 * stocks + 0.40 * bonds
  )

  portfolio <- c(0.016, 0.002, 0.014, -0.018)

  expected <- mean((portfolio - mean(portfolio))^2)

  expect_identical(result$variable, "balanced")
  expect_equal(result$prior, expected)
})


test_that("ffp_variance supports multiple expressions", {
  model <- make_variance_test_model()

  result <- ffp_variance(
    model,
    stocks,
    bonds,
    spread = stocks - bonds,
    balanced = 0.60 * stocks + 0.40 * bonds
  )

  expect_identical(
    result$variable,
    c("stocks", "bonds", "spread", "balanced")
  )

  expect_equal(nrow(result), 4)
})


test_that("ffp_variance supports environment variables", {
  model <- make_variance_test_model()

  equity_weight <- 0.60

  result <- ffp_variance(
    model,
    portfolio = .env$equity_weight * stocks +
      (1 - .env$equity_weight) * bonds
  )

  expected <- ffp_variance(
    model,
    portfolio = 0.60 * stocks + 0.40 * bonds
  )

  expect_equal(result, expected)
})


# Mathematical properties -------------------------------------------------

test_that("ffp_variance is translation invariant", {
  pool <- make_variance_test_pool()

  result <- ffp_variance(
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


test_that("ffp_variance scales quadratically", {
  pool <- make_variance_test_pool()

  result <- ffp_variance(
    pool,
    original = stocks,
    leveraged = -3 * stocks
  )

  expect_equal(result$prior[2], 9 * result$prior[1])

  expect_equal(
    result$full_confidence[2],
    9 * result$full_confidence[1]
  )

  expect_equal(
    result$posterior[2],
    9 * result$posterior[1]
  )
})


test_that("ffp_variance returns zero for a constant exposure", {
  pool <- make_variance_test_pool()

  result <- ffp_variance(
    pool,
    cash = 0 * stocks
  )

  expect_equal(result$prior, 0)
  expect_equal(result$full_confidence, 0)
  expect_equal(result$posterior, 0)
})


test_that("posterior variance accounts for changes in the mean", {
  pool <- make_variance_test_pool()

  variance <- ffp_variance(pool, stocks)
  location <- ffp_mean(pool, stocks)

  confidence <- 0.50

  within_variance <- (1 - confidence) * variance$prior +
    confidence * variance$full_confidence

  between_variance <- confidence * (1 - confidence) *
    (location$prior - location$full_confidence)^2

  expect_equal(
    variance$posterior,
    within_variance + between_variance,
    tolerance = 1e-7
  )

  expect_gt(variance$posterior, within_variance)
})


# Variance views ----------------------------------------------------------

test_that("ffp_variance uses the mean of each distribution", {
  scenarios <- tibble::tibble(
    asset = c(0, 0, 2, 2)
  )

  fit <- ffp_model(scenarios) |>
    ffp_prior(prior_uniform()) |>
    ffp_view(
      view_variance(asset, target = 2)
    ) |>
    ffp_fit()

  location <- ffp_mean(fit, asset)
  second_moment <- ffp_mean(fit, asset^2)
  variance <- ffp_variance(fit, asset)

  expect_equal(location$prior, 1)
  expect_equal(variance$prior, 1)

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
    variance$full_confidence,
    0.75,
    tolerance = 1e-7
  )

  expect_equal(
    variance$full_confidence,
    second_moment$full_confidence - location$full_confidence^2,
    tolerance = 1e-7
  )
})


# Input validation --------------------------------------------------------

test_that("ffp_variance requires a specified prior", {
  model <- ffp_model(
    tibble::tibble(asset = c(1, 2, 3, 4))
  )

  expect_error(
    ffp_variance(model, asset),
    class = "ffp_error_missing_prior"
  )
})


test_that("ffp_variance rejects logical expressions", {
  model <- make_variance_test_model()

  expect_error(
    ffp_variance(model, stocks > 0),
    class = "ffp_error_invalid_analysis_type"
  )
})


test_that("ffp_variance rejects duplicated feature names", {
  model <- make_variance_test_model()

  expect_error(
    ffp_variance(model, asset = stocks, asset = bonds),
    class = "ffp_error_duplicate_analysis_names"
  )
})


test_that("ffp_variance rejects unknown variables", {
  model <- make_variance_test_model()

  expect_error(
    ffp_variance(model, unknown_asset),
    class = "ffp_error_invalid_analysis_expression"
  )
})


test_that("ffp_variance rejects unsupported conditioning", {
  model <- make_variance_test_model()

  expect_error(
    ffp_variance(model, stocks, given = stress),
    class = "ffp_error_unsupported_analysis_condition"
  )
})

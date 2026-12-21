# Output structure --------------------------------------------------------

test_that("ffp_covariance returns a structured statistic", {
  model <- make_pair_analysis_model()

  result <- ffp_covariance(model)

  expect_s3_class(result, "ffp_covariance")
  expect_s3_class(result, "ffp_statistic")
  expect_s3_class(result, "tbl_df")

  expect_named(
    result,
    c("variable", "prior", "full_confidence", "posterior")
  )

  expect_type(result$variable, "character")
  expect_type(result$prior, "double")
  expect_type(result$full_confidence, "double")
  expect_type(result$posterior, "double")

  expect_identical(attr(result, "statistic"), "covariance")
  expect_equal(attr(result, "n_scenarios"), 4)
})


test_that("ffp_covariance returns unique pairs including the diagonal", {
  model <- make_pair_analysis_model()

  result <- ffp_covariance(model)

  expect_equal(nrow(result), 6)

  expect_identical(
    result$variable,
    c(
      "cov(stocks, stocks)",
      "cov(stocks, bonds)",
      "cov(stocks, oil)",
      "cov(bonds, bonds)",
      "cov(bonds, oil)",
      "cov(oil, oil)"
    )
  )
})


test_that("ffp_covariance preserves unavailable distributions", {
  model <- make_pair_analysis_model()

  result <- ffp_covariance(model, stocks, bonds)

  expect_false(anyNA(result$prior))

  expect_identical(
    result$full_confidence,
    rep(NA_real_, 3)
  )

  expect_identical(
    result$posterior,
    rep(NA_real_, 3)
  )
})


test_that("ffp_covariance accepts a single feature", {
  model <- make_pair_analysis_model()

  result <- ffp_covariance(model, stocks)
  variance <- ffp_variance(model, stocks)

  expect_equal(nrow(result), 1)
  expect_identical(result$variable, "cov(stocks, stocks)")
  expect_equal(result$prior, variance$prior)
})


# Numerical correctness ---------------------------------------------------

test_that("ffp_covariance computes population covariance", {
  scenarios <- tibble::tibble(
    asset_a = c(1, 2, 3, 4),
    asset_b = c(2, 4, 6, 8)
  )

  model <- ffp_model(scenarios) |>
    ffp_prior(prior_uniform())

  result <- ffp_covariance(model)

  expect_equal(
    result$prior,
    c(1.25, 2.50, 5.00)
  )
})


test_that("ffp_covariance agrees with independent prior estimates", {
  model <- make_pair_analysis_model()

  result <- ffp_covariance(model, stocks, bonds, oil)

  values <- make_pair_analysis_data()[c("stocks", "bonds", "oil")]

  reference <- pair_analysis_reference(
    values,
    pair_analysis_weights()$prior
  )

  expected <- reference$cov[
    lower.tri(reference$cov, diag = TRUE)
  ]

  expect_equal(result$prior, expected)
})


test_that("ffp_covariance supports fitted models", {
  fit <- make_pair_analysis_fit()

  result <- ffp_covariance(fit, stocks, bonds)

  values <- make_pair_analysis_data()[c("stocks", "bonds")]

  reference <- pair_analysis_reference(
    values,
    pair_analysis_weights()$full_confidence
  )

  expected <- reference$cov[
    lower.tri(reference$cov, diag = TRUE)
  ]

  expect_equal(
    result$full_confidence,
    expected,
    tolerance = 1e-7
  )

  expect_identical(
    result$posterior,
    rep(NA_real_, 3)
  )
})


test_that("ffp_covariance supports opinion pooling", {
  pool <- make_pair_analysis_pool()

  result <- ffp_covariance(pool)

  values <- make_pair_analysis_data()[c("stocks", "bonds", "oil")]
  weights <- pair_analysis_weights()

  for (distribution in names(weights)) {
    reference <- pair_analysis_reference(
      values,
      weights[[distribution]]
    )

    expected <- reference$cov[
      lower.tri(reference$cov, diag = TRUE)
    ]

    expect_equal(
      result[[distribution]],
      expected,
      tolerance = 1e-7
    )
  }

  expect_equal(attr(result, "confidence"), 0.50)
})


# Data masking ------------------------------------------------------------

test_that("ffp_covariance supports named expressions", {
  model <- make_pair_analysis_model()

  result <- ffp_covariance(
    model,
    balanced = 0.60 * stocks + 0.40 * bonds,
    oil
  )

  expect_identical(
    result$variable,
    c(
      "cov(balanced, balanced)",
      "cov(balanced, oil)",
      "cov(oil, oil)"
    )
  )

  scenarios <- make_pair_analysis_data()

  portfolio <- 0.60 * scenarios$stocks +
    0.40 * scenarios$bonds

  expected <- mean(
    (portfolio - mean(portfolio)) *
      (scenarios$oil - mean(scenarios$oil))
  )

  expect_equal(result$prior[2], expected)
})


test_that("ffp_covariance supports environment variables", {
  pool <- make_pair_analysis_pool()

  equity_weight <- 0.60

  result <- ffp_covariance(
    pool,
    portfolio = .env$equity_weight * stocks +
      (1 - .env$equity_weight) * bonds,
    oil
  )

  expected <- ffp_covariance(
    pool,
    portfolio = 0.60 * stocks + 0.40 * bonds,
    oil
  )

  expect_equal(result, expected)
})


test_that("ffp_covariance supports multivariate expressions", {
  model <- make_pair_analysis_model()

  result <- ffp_covariance(
    model,
    cbind(stocks, bonds)
  )

  expected <- ffp_covariance(model, stocks, bonds)

  expect_equal(result, expected)
})


test_that("ffp_covariance preserves the supplied feature order", {
  model <- make_pair_analysis_model()

  result <- ffp_covariance(model, bonds, stocks)

  expect_identical(
    result$variable,
    c(
      "cov(bonds, bonds)",
      "cov(bonds, stocks)",
      "cov(stocks, stocks)"
    )
  )
})


# Mathematical properties -------------------------------------------------

test_that("covariance diagonal agrees with ffp_variance", {
  pool <- make_pair_analysis_pool()

  covariance <- ffp_covariance(pool)
  variance <- ffp_variance(pool)

  diagonal <- c(1, 4, 6)

  expect_equal(
    covariance$prior[diagonal],
    variance$prior
  )

  expect_equal(
    covariance$full_confidence[diagonal],
    variance$full_confidence
  )

  expect_equal(
    covariance$posterior[diagonal],
    variance$posterior
  )
})


test_that("ffp_covariance is symmetric", {
  pool <- make_pair_analysis_pool()

  first <- ffp_covariance(pool, stocks, bonds)
  second <- ffp_covariance(pool, bonds, stocks)

  expect_equal(first$prior[2], second$prior[2])

  expect_equal(
    first$full_confidence[2],
    second$full_confidence[2]
  )

  expect_equal(first$posterior[2], second$posterior[2])
})


test_that("ffp_covariance is translation invariant", {
  pool <- make_pair_analysis_pool()

  original <- ffp_covariance(pool, stocks, bonds)

  shifted <- ffp_covariance(
    pool,
    equity = stocks + 0.10,
    fixed_income = bonds - 0.05
  )

  expect_equal(original$prior, shifted$prior)

  expect_equal(
    original$full_confidence,
    shifted$full_confidence
  )

  expect_equal(original$posterior, shifted$posterior)
})


test_that("ffp_covariance is bilinear", {
  pool <- make_pair_analysis_pool()

  original <- ffp_covariance(pool, stocks, bonds)

  scaled <- ffp_covariance(
    pool,
    equity = 2 * stocks,
    fixed_income = -3 * bonds
  )

  expect_equal(
    scaled$prior[2],
    -6 * original$prior[2]
  )

  expect_equal(
    scaled$full_confidence[2],
    -6 * original$full_confidence[2]
  )

  expect_equal(
    scaled$posterior[2],
    -6 * original$posterior[2]
  )
})


test_that("constant features have zero covariance", {
  pool <- make_pair_analysis_pool()

  result <- ffp_covariance(
    pool,
    stocks,
    cash = 0 * stocks + 0.01
  )

  expect_equal(result$prior[2:3], c(0, 0))
  expect_equal(result$full_confidence[2:3], c(0, 0))
  expect_equal(result$posterior[2:3], c(0, 0))
})


test_that("portfolio variance agrees with the covariance decomposition", {
  pool <- make_pair_analysis_pool()

  covariance <- ffp_covariance(pool, stocks, bonds)

  portfolio <- ffp_variance(
    pool,
    balanced = 0.60 * stocks + 0.40 * bonds
  )

  distributions <- c("prior", "full_confidence", "posterior")

  for (distribution in distributions) {
    estimates <- covariance[[distribution]]

    expected <- 0.60^2 * estimates[1] +
      2 * 0.60 * 0.40 * estimates[2] +
      0.40^2 * estimates[3]

    expect_equal(
      portfolio[[distribution]],
      expected,
      tolerance = 1e-10
    )
  }
})


test_that("posterior covariance accounts for changes in means", {
  pool <- make_pair_analysis_pool()

  covariance <- ffp_covariance(pool, stocks, bonds)
  location <- ffp_mean(pool, stocks, bonds)

  confidence <- 0.50

  within_covariance <- (1 - confidence) * covariance$prior[2] +
    confidence * covariance$full_confidence[2]

  mean_difference <- location$prior - location$full_confidence

  between_covariance <- confidence * (1 - confidence) *
    prod(mean_difference)

  expect_equal(
    covariance$posterior[2],
    within_covariance + between_covariance,
    tolerance = 1e-7
  )
})


# Input validation --------------------------------------------------------

test_that("ffp_covariance requires a specified prior", {
  model <- ffp_model(make_pair_analysis_data())

  expect_error(
    ffp_covariance(model, stocks, bonds),
    class = "ffp_error_missing_prior"
  )
})


test_that("ffp_covariance rejects logical features", {
  model <- make_pair_analysis_model()

  expect_error(
    ffp_covariance(model, stocks, stress),
    class = "ffp_error_invalid_analysis_type"
  )
})


test_that("ffp_covariance rejects duplicated feature names", {
  model <- make_pair_analysis_model()

  expect_error(
    ffp_covariance(model, asset = stocks, asset = bonds),
    class = "ffp_error_duplicate_analysis_names"
  )
})


test_that("ffp_covariance rejects unknown variables", {
  model <- make_pair_analysis_model()

  expect_error(
    ffp_covariance(model, stocks, unknown_asset),
    class = "ffp_error_invalid_analysis_expression"
  )
})


test_that("ffp_covariance rejects unsupported conditioning", {
  model <- make_pair_analysis_model()

  expect_error(
    ffp_covariance(model, stocks, bonds, given = stress),
    class = "ffp_error_unsupported_analysis_condition"
  )
})

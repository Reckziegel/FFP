# Output structure --------------------------------------------------------

test_that("ffp_median returns a structured statistic", {
  model <- make_quantile_analysis_model()

  result <- ffp_median(model)

  expect_s3_class(result, "ffp_median")
  expect_s3_class(result, "ffp_statistic")
  expect_s3_class(result, "tbl_df")

  expect_named(
    result,
    c("variable", "prior", "full_confidence", "posterior")
  )

  expect_identical(
    result$variable,
    c("stocks", "bonds", "oil")
  )

  expect_type(result$variable, "character")
  expect_type(result$prior, "double")
  expect_type(result$full_confidence, "double")
  expect_type(result$posterior, "double")

  expect_identical(attr(result, "statistic"), "median")
  expect_equal(attr(result, "n_scenarios"), 4)
  expect_identical(attr(result, "level"), 0.50)
})


test_that("ffp_median preserves unavailable distributions", {
  model <- make_quantile_analysis_model()

  result <- ffp_median(model, stocks, bonds)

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

test_that("ffp_median returns the lower empirical median", {
  model <- ffp_model(
    tibble::tibble(asset = 1:4)
  ) |>
    ffp_prior(prior_uniform())

  result <- ffp_median(model, asset)

  expect_equal(result$prior, 2)

  expect_false(
    isTRUE(all.equal(result$prior, stats::median(1:4)))
  )
})


test_that("ffp_median handles odd sample sizes", {
  model <- ffp_model(
    tibble::tibble(asset = 1:5)
  ) |>
    ffp_prior(prior_uniform())

  result <- ffp_median(model, asset)

  expect_equal(result$prior, 3)
  expect_equal(result$prior, stats::median(1:5))
})


test_that("ffp_median computes the correct prior medians", {
  model <- make_quantile_analysis_model()

  result <- ffp_median(model)

  expect_equal(
    result$prior,
    c(-0.02, 0.00, 0.10)
  )
})


test_that("ffp_median supports fitted models", {
  fit <- make_quantile_analysis_fit()

  result <- ffp_median(fit)

  expect_equal(
    result$full_confidence,
    c(-0.02, 0.02, 0.20)
  )

  expect_identical(
    result$posterior,
    rep(NA_real_, 3)
  )
})


test_that("ffp_median supports opinion pooling", {
  pool <- make_quantile_analysis_pool()

  result <- ffp_median(pool)

  expect_equal(
    result$prior,
    c(-0.02, 0.00, 0.10)
  )

  expect_equal(
    result$full_confidence,
    c(-0.02, 0.02, 0.20)
  )

  expect_equal(
    result$posterior,
    c(-0.02, 0.02, 0.20)
  )

  expect_equal(attr(result, "confidence"), 0.50)
})


test_that("ffp_median agrees with ffp_quantile at level 0.5", {
  pool <- make_quantile_analysis_pool()

  median <- ffp_median(pool)

  quantile <- ffp_quantile(
    pool,
    level = 0.50
  )

  expect_equal(median$prior, quantile$prior)

  expect_equal(
    median$full_confidence,
    quantile$full_confidence
  )

  expect_equal(median$posterior, quantile$posterior)
})


# Data masking ------------------------------------------------------------

test_that("ffp_median supports named portfolio expressions", {
  model <- make_quantile_analysis_model()
  scenarios <- make_quantile_analysis_data()

  result <- ffp_median(
    model,
    balanced = 0.60 * stocks + 0.40 * bonds
  )

  portfolio <- 0.60 * scenarios$stocks +
    0.40 * scenarios$bonds

  expected <- stats::quantile(
    portfolio,
    probs = 0.50,
    type = 1,
    names = FALSE
  )

  expect_identical(result$variable, "balanced")
  expect_equal(result$prior, expected)
})


test_that("ffp_median supports multiple expressions", {
  pool <- make_quantile_analysis_pool()

  result <- ffp_median(
    pool,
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


test_that("ffp_median supports environment variables", {
  pool <- make_quantile_analysis_pool()

  equity_weight <- 0.60

  result <- ffp_median(
    pool,
    portfolio = .env$equity_weight * stocks +
      (1 - .env$equity_weight) * bonds
  )

  expected <- ffp_median(
    pool,
    portfolio = 0.60 * stocks + 0.40 * bonds
  )

  expect_equal(result, expected)
})


test_that("ffp_median supports multivariate expressions", {
  model <- make_quantile_analysis_model()

  result <- ffp_median(
    model,
    cbind(stocks, bonds)
  )

  expected <- ffp_median(model, stocks, bonds)

  expect_equal(result, expected)
})


test_that("ffp_median supports nonlinear expressions", {
  pool <- make_quantile_analysis_pool()

  result <- ffp_median(
    pool,
    protected = pmax(stocks, 0)
  )

  expect_equal(result$prior, 0)
  expect_equal(result$full_confidence, 0)
  expect_equal(result$posterior, 0)
})


# Mathematical properties -------------------------------------------------

test_that("ffp_median is translation equivariant", {
  pool <- make_quantile_analysis_pool()

  result <- ffp_median(
    pool,
    original = stocks,
    shifted = stocks + 0.05
  )

  expect_equal(
    result$prior[2],
    result$prior[1] + 0.05
  )

  expect_equal(
    result$full_confidence[2],
    result$full_confidence[1] + 0.05
  )

  expect_equal(
    result$posterior[2],
    result$posterior[1] + 0.05
  )
})


test_that("ffp_median is equivariant under positive scaling", {
  pool <- make_quantile_analysis_pool()

  result <- ffp_median(
    pool,
    original = stocks,
    leveraged = 3 * stocks
  )

  expect_equal(
    result$prior[2],
    3 * result$prior[1]
  )

  expect_equal(
    result$full_confidence[2],
    3 * result$full_confidence[1]
  )

  expect_equal(
    result$posterior[2],
    3 * result$posterior[1]
  )
})


test_that("ffp_median handles constant features", {
  pool <- make_quantile_analysis_pool()

  result <- ffp_median(
    pool,
    cash = 0 * stocks + 0.01
  )

  expect_equal(result$prior, 0.01)
  expect_equal(result$full_confidence, 0.01)
  expect_equal(result$posterior, 0.01)
})


# Median views ------------------------------------------------------------

test_that("median constraints can admit multiple valid medians", {
  model <- ffp_model(
    tibble::tibble(asset = 1:4)
  ) |>
    ffp_prior(prior_uniform())

  fit <- model |>
    ffp_view(
      view_median(asset, target = 2.5)
    ) |>
    ffp_fit()

  probabilities <- ffp_probability(
    fit,
    below = asset < 2.5,
    above = asset > 2.5
  )

  result <- ffp_median(fit, asset)

  expect_equal(
    probabilities$full_confidence,
    c(0.50, 0.50),
    tolerance = 1e-7
  )

  expect_equal(result$prior, 2)

  expect_true(
    result$full_confidence %in% c(2, 3)
  )

  expect_false(
    isTRUE(all.equal(result$full_confidence, 2.5))
  )
})


# Input validation --------------------------------------------------------

test_that("ffp_median requires a specified prior", {
  model <- ffp_model(make_quantile_analysis_data())

  expect_error(
    ffp_median(model, stocks),
    class = "ffp_error_missing_prior"
  )
})


test_that("ffp_median rejects logical expressions", {
  model <- make_quantile_analysis_model()

  expect_error(
    ffp_median(model, stress),
    class = "ffp_error_invalid_analysis_type"
  )
})


test_that("ffp_median rejects duplicated feature names", {
  model <- make_quantile_analysis_model()

  expect_error(
    ffp_median(model, asset = stocks, asset = bonds),
    class = "ffp_error_duplicate_analysis_names"
  )
})


test_that("ffp_median rejects unknown variables", {
  model <- make_quantile_analysis_model()

  expect_error(
    ffp_median(model, unknown_asset),
    class = "ffp_error_invalid_analysis_expression"
  )
})


test_that("ffp_median rejects unsupported conditioning", {
  model <- make_quantile_analysis_model()

  expect_error(
    ffp_median(model, stocks, given = stress),
    class = "ffp_error_unsupported_analysis_condition"
  )
})

# Output structure --------------------------------------------------------

test_that("ffp_quantile returns a structured statistic", {
  model <- make_quantile_analysis_model()

  result <- ffp_quantile(model, level = 0.05)

  expect_s3_class(result, "ffp_quantile")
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

  expect_identical(attr(result, "statistic"), "quantile")
  expect_equal(attr(result, "n_scenarios"), 4)
  expect_identical(attr(result, "level"), 0.05)
})


test_that("ffp_quantile selects all numeric variables by default", {
  model <- make_quantile_analysis_model()

  result <- ffp_quantile(model, level = 0.25)

  expect_identical(
    result$variable,
    c(
      "quantile(stocks, 0.25)",
      "quantile(bonds, 0.25)",
      "quantile(oil, 0.25)"
    )
  )
})


test_that("ffp_quantile preserves unavailable distributions", {
  model <- make_quantile_analysis_model()

  result <- ffp_quantile(
    model,
    stocks,
    bonds,
    level = c(0.05, 0.95)
  )

  expect_identical(
    result$full_confidence,
    rep(NA_real_, 4)
  )

  expect_identical(
    result$posterior,
    rep(NA_real_, 4)
  )
})


test_that("ffp_quantile expands every feature over all levels", {
  model <- make_quantile_analysis_model()

  level <- c(0.05, 0.50, 0.95)

  result <- ffp_quantile(
    model,
    stocks,
    bonds,
    level = level
  )

  expect_equal(nrow(result), 6)

  expect_identical(
    result$variable,
    c(
      "quantile(stocks, 0.05)",
      "quantile(stocks, 0.5)",
      "quantile(stocks, 0.95)",
      "quantile(bonds, 0.05)",
      "quantile(bonds, 0.5)",
      "quantile(bonds, 0.95)"
    )
  )

  expect_identical(attr(result, "level"), level)
})


test_that("ffp_quantile preserves the requested order", {
  model <- make_quantile_analysis_model()

  result <- ffp_quantile(
    model,
    bonds,
    stocks,
    level = c(0.95, 0.05)
  )

  expect_identical(
    result$variable,
    c(
      "quantile(bonds, 0.95)",
      "quantile(bonds, 0.05)",
      "quantile(stocks, 0.95)",
      "quantile(stocks, 0.05)"
    )
  )

  expect_equal(
    result$prior,
    c(0.04, -0.02, 0.12, -0.10)
  )
})


# Numerical correctness ---------------------------------------------------

test_that("ffp_quantile computes prior empirical quantiles", {
  model <- make_quantile_analysis_model()

  result <- ffp_quantile(
    model,
    stocks,
    level = c(0.25, 0.50, 0.75)
  )

  expect_equal(
    result$prior,
    c(-0.10, -0.02, 0.04)
  )
})


test_that("ffp_quantile supports fitted models", {
  fit <- make_quantile_analysis_fit()

  result <- ffp_quantile(
    fit,
    stocks,
    level = c(0.30, 0.60, 0.80)
  )

  expect_equal(
    result$prior,
    c(-0.02, 0.04, 0.12)
  )

  expect_equal(
    result$full_confidence,
    c(-0.10, -0.02, 0.04)
  )

  expect_identical(
    result$posterior,
    rep(NA_real_, 3)
  )
})


test_that("ffp_quantile supports opinion pooling", {
  pool <- make_quantile_analysis_pool()

  result <- ffp_quantile(
    pool,
    stocks,
    level = c(0.30, 0.35, 0.60, 0.70, 0.85)
  )

  expect_equal(
    result$prior,
    c(-0.02, -0.02, 0.04, 0.04, 0.12)
  )

  expect_equal(
    result$full_confidence,
    c(-0.10, -0.10, -0.02, -0.02, 0.04)
  )

  expect_equal(
    result$posterior,
    c(-0.10, -0.02, -0.02, 0.04, 0.12)
  )

  expect_equal(attr(result, "confidence"), 0.50)
})


test_that("ffp_quantile agrees with independent numerical references", {
  pool <- make_quantile_analysis_pool()
  scenarios <- make_quantile_analysis_data()

  level <- c(0.10, 0.30, 0.55, 0.70, 0.90)
  weights <- quantile_analysis_weights()

  result <- ffp_quantile(
    pool,
    stocks,
    bonds,
    oil,
    level = level
  )

  variables <- c("stocks", "bonds", "oil")

  for (distribution in names(weights)) {
    expected <- unlist(
      lapply(
        variables,
        function(variable) {
          quantile_analysis_reference(
            x = scenarios[[variable]],
            p = weights[[distribution]],
            level = level
          )
        }
      ),
      use.names = FALSE
    )

    expect_equal(result[[distribution]], expected)
  }
})


# Data masking ------------------------------------------------------------

test_that("ffp_quantile supports named portfolio expressions", {
  model <- make_quantile_analysis_model()
  scenarios <- make_quantile_analysis_data()

  result <- ffp_quantile(
    model,
    balanced = 0.60 * stocks + 0.40 * bonds,
    level = c(0.25, 0.75)
  )

  portfolio <- 0.60 * scenarios$stocks +
    0.40 * scenarios$bonds

  expected <- stats::quantile(
    portfolio,
    probs = c(0.25, 0.75),
    type = 1,
    names = FALSE
  )

  expect_identical(
    result$variable,
    c(
      "quantile(balanced, 0.25)",
      "quantile(balanced, 0.75)"
    )
  )

  expect_equal(result$prior, expected)
})


test_that("ffp_quantile supports multiple named expressions", {
  pool <- make_quantile_analysis_pool()

  result <- ffp_quantile(
    pool,
    conservative = 0.20 * stocks + 0.80 * bonds,
    balanced = 0.60 * stocks + 0.40 * bonds,
    aggressive = 0.90 * stocks + 0.10 * bonds,
    level = c(0.05, 0.50, 0.95)
  )

  expect_equal(nrow(result), 9)

  expect_identical(
    result$variable[c(1, 4, 7)],
    c(
      "quantile(conservative, 0.05)",
      "quantile(balanced, 0.05)",
      "quantile(aggressive, 0.05)"
    )
  )
})


test_that("ffp_quantile supports nonlinear exposures", {
  pool <- make_quantile_analysis_pool()

  result <- ffp_quantile(
    pool,
    protected = pmax(stocks, -0.05),
    level = c(0.01, 0.10, 0.20)
  )

  expect_true(all(result$prior >= -0.05))
  expect_true(all(result$full_confidence >= -0.05))
  expect_true(all(result$posterior >= -0.05))
})


test_that("ffp_quantile supports environment variables", {
  pool <- make_quantile_analysis_pool()

  equity_weight <- 0.60
  probabilities <- c(0.10, 0.50, 0.90)

  result <- ffp_quantile(
    pool,
    portfolio = .env$equity_weight * stocks +
      (1 - .env$equity_weight) * bonds,
    level = probabilities
  )

  expected <- ffp_quantile(
    pool,
    portfolio = 0.60 * stocks + 0.40 * bonds,
    level = c(0.10, 0.50, 0.90)
  )

  expect_equal(result, expected)
})


test_that("ffp_quantile supports multivariate expressions", {
  model <- make_quantile_analysis_model()

  result <- ffp_quantile(
    model,
    cbind(stocks, bonds),
    level = c(0.25, 0.75)
  )

  expected <- ffp_quantile(
    model,
    stocks,
    bonds,
    level = c(0.25, 0.75)
  )

  expect_equal(result, expected)
})


# Mathematical properties -------------------------------------------------

test_that("ffp_quantile is equivariant under positive affine transformations", {
  pool <- make_quantile_analysis_pool()

  level <- c(0.10, 0.30, 0.60, 0.90)

  original <- ffp_quantile(
    pool,
    stocks,
    level = level
  )

  transformed <- ffp_quantile(
    pool,
    transformed = 3 * stocks + 0.10,
    level = level
  )

  expect_equal(
    transformed$prior,
    3 * original$prior + 0.10
  )

  expect_equal(
    transformed$full_confidence,
    3 * original$full_confidence + 0.10
  )

  expect_equal(
    transformed$posterior,
    3 * original$posterior + 0.10
  )
})


test_that("ffp_quantile returns observed scenario values", {
  pool <- make_quantile_analysis_pool()
  scenarios <- make_quantile_analysis_data()

  result <- ffp_quantile(
    pool,
    stocks,
    level = seq(0.01, 0.99, by = 0.01)
  )

  expect_true(all(result$prior %in% scenarios$stocks))

  expect_true(
    all(result$full_confidence %in% scenarios$stocks)
  )

  expect_true(all(result$posterior %in% scenarios$stocks))
})


# Input validation --------------------------------------------------------

test_that("ffp_quantile requires an explicit level", {
  model <- make_quantile_analysis_model()

  expect_error(
    ffp_quantile(model, stocks),
    class = "ffp_error_missing_analysis_level"
  )
})


test_that("ffp_quantile rejects invalid levels", {
  model <- make_quantile_analysis_model()

  expect_error(
    ffp_quantile(model, stocks, level = 0),
    class = "ffp_error_invalid_analysis_level"
  )

  expect_error(
    ffp_quantile(model, stocks, level = 1),
    class = "ffp_error_invalid_analysis_level"
  )

  expect_error(
    ffp_quantile(model, stocks, level = c(0.05, NA_real_)),
    class = "ffp_error_invalid_analysis_level"
  )
})


test_that("ffp_quantile rejects duplicated levels", {
  model <- make_quantile_analysis_model()

  expect_error(
    ffp_quantile(model, stocks, level = c(0.05, 0.05)),
    class = "ffp_error_duplicate_analysis_levels"
  )
})


test_that("ffp_quantile requires a specified prior", {
  model <- ffp_model(make_quantile_analysis_data())

  expect_error(
    ffp_quantile(model, stocks, level = 0.05),
    class = "ffp_error_missing_prior"
  )
})


test_that("ffp_quantile rejects logical expressions", {
  model <- make_quantile_analysis_model()

  expect_error(
    ffp_quantile(model, stress, level = 0.05),
    class = "ffp_error_invalid_analysis_type"
  )
})


test_that("ffp_quantile rejects duplicated feature names", {
  model <- make_quantile_analysis_model()

  expect_error(
    ffp_quantile(
      model,
      asset = stocks,
      asset = bonds,
      level = 0.05
    ),
    class = "ffp_error_duplicate_analysis_names"
  )
})


test_that("ffp_quantile rejects unknown variables", {
  model <- make_quantile_analysis_model()

  expect_error(
    ffp_quantile(model, unknown_asset, level = 0.05),
    class = "ffp_error_invalid_analysis_expression"
  )
})


test_that("ffp_quantile rejects unsupported conditioning", {
  model <- make_quantile_analysis_model()

  expect_error(
    ffp_quantile(model, stocks, given = stress, level = 0.05),
    class = "ffp_error_unsupported_analysis_condition"
  )
})

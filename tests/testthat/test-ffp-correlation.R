# Output structure --------------------------------------------------------

test_that("ffp_correlation returns a structured statistic", {
  model <- make_pair_analysis_model()

  result <- ffp_correlation(model)

  expect_s3_class(result, "ffp_correlation")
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

  expect_identical(attr(result, "statistic"), "correlation")
  expect_equal(attr(result, "n_scenarios"), 4)
})


test_that("ffp_correlation returns distinct off-diagonal pairs", {
  model <- make_pair_analysis_model()

  result <- ffp_correlation(model)

  expect_equal(nrow(result), 3)

  expect_identical(
    result$variable,
    c(
      "cor(stocks, bonds)",
      "cor(stocks, oil)",
      "cor(bonds, oil)"
    )
  )
})


test_that("ffp_correlation returns one row for two features", {
  model <- make_pair_analysis_model()

  result <- ffp_correlation(model, stocks, bonds)

  expect_equal(nrow(result), 1)
  expect_identical(result$variable, "cor(stocks, bonds)")
})


test_that("ffp_correlation preserves unavailable distributions", {
  model <- make_pair_analysis_model()

  result <- ffp_correlation(model)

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


# Numerical correctness ---------------------------------------------------

test_that("ffp_correlation agrees with stats cor under uniform priors", {
  model <- make_pair_analysis_model()
  scenarios <- make_pair_analysis_data()

  result <- ffp_correlation(model, stocks, bonds)

  expected <- stats::cor(
    scenarios$stocks,
    scenarios$bonds
  )

  expect_equal(result$prior, expected)
})


test_that("ffp_correlation supports fitted models", {
  fit <- make_pair_analysis_fit()

  result <- ffp_correlation(fit, stocks, bonds)

  values <- make_pair_analysis_data()[c("stocks", "bonds")]

  reference <- pair_analysis_reference(
    values,
    pair_analysis_weights()$full_confidence
  )

  expect_equal(
    result$full_confidence,
    unname(reference$cor[1, 2]),
    tolerance = 1e-7
  )

  expect_identical(result$posterior, NA_real_)
})


test_that("ffp_correlation supports opinion pooling", {
  pool <- make_pair_analysis_pool()

  result <- ffp_correlation(pool)

  values <- make_pair_analysis_data()[c("stocks", "bonds", "oil")]
  weights <- pair_analysis_weights()

  for (distribution in names(weights)) {
    reference <- pair_analysis_reference(
      values,
      weights[[distribution]]
    )

    expected <- reference$cor[
      lower.tri(reference$cor)
    ]

    expect_equal(
      result[[distribution]],
      expected,
      tolerance = 1e-7
    )
  }

  expect_equal(attr(result, "confidence"), 0.50)
})


test_that("ffp_correlation captures changes in dependence", {
  pool <- make_pair_analysis_pool()

  result <- ffp_correlation(pool, stocks, bonds)

  expect_equal(
    result$prior,
    -0.9096512726,
    tolerance = 1e-7
  )

  expect_equal(
    result$full_confidence,
    -0.9516646004,
    tolerance = 1e-7
  )

  expect_equal(
    result$posterior,
    -0.9296502656,
    tolerance = 1e-7
  )
})


# Data masking ------------------------------------------------------------

test_that("ffp_correlation supports named portfolio expressions", {
  model <- make_pair_analysis_model()
  scenarios <- make_pair_analysis_data()

  result <- ffp_correlation(
    model,
    balanced = 0.60 * stocks + 0.40 * bonds,
    oil
  )

  portfolio <- 0.60 * scenarios$stocks +
    0.40 * scenarios$bonds

  expected <- stats::cor(portfolio, scenarios$oil)

  expect_identical(result$variable, "cor(balanced, oil)")
  expect_equal(result$prior, expected)
})


test_that("ffp_correlation supports multiple portfolio expressions", {
  pool <- make_pair_analysis_pool()

  result <- ffp_correlation(
    pool,
    conservative = 0.20 * stocks + 0.80 * bonds,
    balanced = 0.60 * stocks + 0.40 * bonds,
    aggressive = 0.90 * stocks + 0.10 * bonds
  )

  expect_identical(
    result$variable,
    c(
      "cor(conservative, balanced)",
      "cor(conservative, aggressive)",
      "cor(balanced, aggressive)"
    )
  )

  expect_equal(nrow(result), 3)
})


test_that("ffp_correlation supports nonlinear expressions", {
  model <- make_pair_analysis_model()
  scenarios <- make_pair_analysis_data()

  result <- ffp_correlation(
    model,
    protected = pmax(stocks, -0.02),
    bonds
  )

  expected <- stats::cor(
    pmax(scenarios$stocks, -0.02),
    scenarios$bonds
  )

  expect_identical(result$variable, "cor(protected, bonds)")
  expect_equal(result$prior, expected)
})


test_that("ffp_correlation supports environment variables", {
  pool <- make_pair_analysis_pool()

  equity_weight <- 0.60

  result <- ffp_correlation(
    pool,
    portfolio = .env$equity_weight * stocks +
      (1 - .env$equity_weight) * bonds,
    oil
  )

  expected <- ffp_correlation(
    pool,
    portfolio = 0.60 * stocks + 0.40 * bonds,
    oil
  )

  expect_equal(result, expected)
})


test_that("ffp_correlation supports multivariate expressions", {
  model <- make_pair_analysis_model()

  result <- ffp_correlation(
    model,
    cbind(stocks, bonds, oil)
  )

  expected <- ffp_correlation(model, stocks, bonds, oil)

  expect_equal(result, expected)
})


test_that("ffp_correlation preserves the supplied feature order", {
  model <- make_pair_analysis_model()

  result <- ffp_correlation(model, oil, bonds, stocks)

  expect_identical(
    result$variable,
    c(
      "cor(oil, bonds)",
      "cor(oil, stocks)",
      "cor(bonds, stocks)"
    )
  )
})


# Mathematical properties -------------------------------------------------

test_that("ffp_correlation agrees with covariance standardization", {
  pool <- make_pair_analysis_pool()

  correlation <- ffp_correlation(pool, stocks, bonds)
  covariance <- ffp_covariance(pool, stocks, bonds)
  volatility <- ffp_volatility(pool, stocks, bonds)

  distributions <- c("prior", "full_confidence", "posterior")

  for (distribution in distributions) {
    expected <- covariance[[distribution]][2] /
      prod(volatility[[distribution]])

    expect_equal(
      correlation[[distribution]],
      expected,
      tolerance = 1e-10
    )
  }
})


test_that("ffp_correlation is symmetric", {
  pool <- make_pair_analysis_pool()

  first <- ffp_correlation(pool, stocks, bonds)
  second <- ffp_correlation(pool, bonds, stocks)

  expect_equal(first$prior, second$prior)

  expect_equal(
    first$full_confidence,
    second$full_confidence
  )

  expect_equal(first$posterior, second$posterior)
})


test_that("ffp_correlation is invariant to positive affine transformations", {
  pool <- make_pair_analysis_pool()

  original <- ffp_correlation(pool, stocks, bonds)

  transformed <- ffp_correlation(
    pool,
    equity = 3 * stocks + 0.10,
    fixed_income = 2 * bonds - 0.05
  )

  expect_equal(original$prior, transformed$prior)

  expect_equal(
    original$full_confidence,
    transformed$full_confidence
  )

  expect_equal(original$posterior, transformed$posterior)
})


test_that("negative exposure reverses the correlation sign", {
  pool <- make_pair_analysis_pool()

  original <- ffp_correlation(pool, stocks, bonds)

  reversed <- ffp_correlation(
    pool,
    short_equity = -stocks,
    bonds
  )

  expect_equal(reversed$prior, -original$prior)

  expect_equal(
    reversed$full_confidence,
    -original$full_confidence
  )

  expect_equal(reversed$posterior, -original$posterior)
})


test_that("perfectly dependent features have unit correlation", {
  pool <- make_pair_analysis_pool()

  result <- ffp_correlation(
    pool,
    stocks,
    leveraged = 2 * stocks,
    short = -stocks
  )

  expected <- c(1, -1, -1)

  expect_equal(result$prior, expected)
  expect_equal(result$full_confidence, expected)
  expect_equal(result$posterior, expected)
})


test_that("ffp_correlation remains within valid bounds", {
  pool <- make_pair_analysis_pool()

  result <- ffp_correlation(
    pool,
    stocks,
    bonds,
    oil,
    leveraged = 3 * stocks,
    short = -2 * bonds
  )

  expect_true(all(abs(result$prior) <= 1))
  expect_true(all(abs(result$full_confidence) <= 1))
  expect_true(all(abs(result$posterior) <= 1))
})


# Degenerate distributions ------------------------------------------------

test_that("constant features produce undefined correlations", {
  pool <- make_pair_analysis_pool()

  result <- ffp_correlation(
    pool,
    stocks,
    cash = 0 * stocks
  )

  expect_identical(result$prior, NA_real_)
  expect_identical(result$full_confidence, NA_real_)
  expect_identical(result$posterior, NA_real_)
})


test_that("constant features preserve unrelated correlations", {
  pool <- make_pair_analysis_pool()

  result <- ffp_correlation(
    pool,
    stocks,
    bonds,
    cash = 0 * stocks + 0.01
  )

  reference <- ffp_correlation(pool, stocks, bonds)

  expect_equal(result$prior[1], reference$prior)

  expect_equal(
    result$full_confidence[1],
    reference$full_confidence
  )

  expect_equal(result$posterior[1], reference$posterior)

  expect_identical(result$prior[2:3], rep(NA_real_, 2))

  expect_identical(
    result$full_confidence[2:3],
    rep(NA_real_, 2)
  )

  expect_identical(
    result$posterior[2:3],
    rep(NA_real_, 2)
  )
})


test_that("zero-probability scenarios do not create dispersion", {
  values <- cbind(
    stocks = c(1, 1, 2, 3),
    bonds = c(1, 2, 3, 4)
  )

  probabilities <- c(0.50, 0.50, 0, 0)

  pairs <- matrix(
    c(1L, 2L),
    nrow = 1,
    dimnames = list(NULL, c("row", "col"))
  )

  result <- analysis_pair_values(
    values = values,
    probabilities = probabilities,
    pairs = pairs,
    statistic = "correlation"
  )

  expect_identical(result, NA_real_)
})


test_that("low-volatility features retain valid correlations", {
  model <- make_pair_analysis_model()

  original <- ffp_correlation(model, stocks, bonds)

  scaled <- ffp_correlation(
    model,
    small = stocks * 1e-10,
    bonds
  )

  expect_equal(
    scaled$prior,
    original$prior,
    tolerance = 1e-10
  )
})


# Input validation --------------------------------------------------------

test_that("ffp_correlation requires at least two features", {
  model <- make_pair_analysis_model()

  expect_error(
    ffp_correlation(model, stocks),
    class = "ffp_error_insufficient_analysis_features"
  )
})


test_that("ffp_correlation validates automatic feature selection", {
  model <- ffp_model(
    tibble::tibble(
      stocks = c(0.01, -0.02, 0.03),
      stress = c(FALSE, TRUE, FALSE)
    )
  ) |>
    ffp_prior(prior_uniform())

  expect_error(
    ffp_correlation(model),
    class = "ffp_error_insufficient_analysis_features"
  )
})


test_that("ffp_correlation requires a specified prior", {
  model <- ffp_model(make_pair_analysis_data())

  expect_error(
    ffp_correlation(model, stocks, bonds),
    class = "ffp_error_missing_prior"
  )
})


test_that("ffp_correlation rejects logical features", {
  model <- make_pair_analysis_model()

  expect_error(
    ffp_correlation(model, stocks, stress),
    class = "ffp_error_invalid_analysis_type"
  )
})


test_that("ffp_correlation rejects duplicated feature names", {
  model <- make_pair_analysis_model()

  expect_error(
    ffp_correlation(model, asset = stocks, asset = bonds),
    class = "ffp_error_duplicate_analysis_names"
  )
})


test_that("ffp_correlation rejects unknown variables", {
  model <- make_pair_analysis_model()

  expect_error(
    ffp_correlation(model, stocks, unknown_asset),
    class = "ffp_error_invalid_analysis_expression"
  )
})


test_that("ffp_correlation rejects unsupported conditioning", {
  model <- make_pair_analysis_model()

  expect_error(
    ffp_correlation(model, stocks, bonds, given = stress),
    class = "ffp_error_unsupported_analysis_condition"
  )
})

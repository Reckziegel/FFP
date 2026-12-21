# Test fixtures -----------------------------------------------------------

mean_test_scenarios <- function() {
  tibble::tibble(
    date = as.Date("2025-01-01") + 0:3,
    stocks = c(0.02, -0.01, 0.03, -0.05),
    bonds = c(0.01, 0.02, -0.01, 0.03),
    stress = c(FALSE, FALSE, TRUE, TRUE)
  )
}


mean_test_model <- function() {
  mean_test_scenarios() |>
    ffp_model() |>
    ffp_prior(prior_uniform())
}


mean_test_fit <- function() {
  mean_test_model() |>
    ffp_view(
      view_probability(stress, target = 0.75)
    ) |>
    ffp_fit()
}


mean_test_pool <- function() {
  mean_test_fit() |>
    ffp_opinion_pooling(confidence = 0.50)
}


# Output contract ---------------------------------------------------------

test_that("ffp_mean returns a probability-weighted statistic", {
  result <- ffp_mean(mean_test_pool())

  expect_s3_class(result, "ffp_mean")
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

  expect_identical(
    result$variable,
    c("stocks", "bonds")
  )

  expect_identical(attr(result, "statistic"), "mean")
  expect_equal(attr(result, "n_scenarios"), 4L)
  expect_equal(attr(result, "confidence"), 0.50)
})


test_that("ffp_mean preserves unavailable distributions", {
  model <- mean_test_model()
  fit <- mean_test_fit()

  prior <- ffp_mean(model, stocks)
  fitted <- ffp_mean(fit, stocks)

  expect_identical(prior$full_confidence, NA_real_)
  expect_identical(prior$posterior, NA_real_)
  expect_identical(fitted$posterior, NA_real_)

  expect_true(is.finite(fitted$full_confidence))
})


# Numerical correctness ---------------------------------------------------

test_that("ffp_mean agrees with arithmetic means under uniform priors", {
  data <- mean_test_scenarios()
  result <- ffp_mean(mean_test_model())

  expect_equal(
    result$prior,
    c(mean(data$stocks), mean(data$bonds))
  )
})


test_that("ffp_mean agrees with direct weighted means", {
  data <- mean_test_scenarios()
  pool <- mean_test_pool()
  p <- ffp_probabilities(pool)

  result <- ffp_mean(pool, stocks)

  expect_equal(
    result$prior,
    stats::weighted.mean(data$stocks, p$prior)
  )

  expect_equal(
    result$full_confidence,
    stats::weighted.mean(data$stocks, p$full_confidence)
  )

  expect_equal(
    result$posterior,
    stats::weighted.mean(data$stocks, p$posterior)
  )
})


test_that("ffp_mean agrees with ffp_moments", {
  pool <- mean_test_pool()

  result <- ffp_mean(pool, stocks, bonds)

  moments <- ffp_moments(
    pool,
    cols = c(stocks, bonds)
  )

  expect_equal(
    result$posterior,
    unname(moments$mu)
  )
})


test_that("ffp_mean supports nonuniform priors", {
  data <- mean_test_scenarios()
  p <- c(0.10, 0.20, 0.30, 0.40)

  model <- data |>
    ffp_model() |>
    ffp_prior(prior_custom(p))

  result <- ffp_mean(model, stocks)

  expect_equal(
    result$prior,
    stats::weighted.mean(data$stocks, p)
  )
})


test_that("ffp_mean supports priors with zero probabilities", {
  model <- mean_test_scenarios() |>
    ffp_model() |>
    ffp_prior(prior_custom(c(0, 0, 0.50, 0.50)))

  result <- ffp_mean(model, stocks)

  expect_equal(result$prior, -0.01)
})


test_that("ffp_mean recovers a fitted mean view", {
  fit <- mean_test_model() |>
    ffp_view(
      view_mean(stocks, target = 0.01)
    ) |>
    ffp_fit()

  result <- ffp_mean(fit, stocks)

  expect_equal(
    result$full_confidence,
    0.01,
    tolerance = 1e-7
  )
})


test_that("posterior means interpolate prior and full-confidence means", {
  pool <- mean_test_pool()

  result <- ffp_mean(pool, stocks, bonds)

  expected <- 0.50 * result$prior +
    0.50 * result$full_confidence

  expect_equal(
    result$posterior,
    expected
  )
})


# Expressions -------------------------------------------------------------

test_that("ffp_mean supports named portfolio expressions", {
  result <- ffp_mean(
    mean_test_pool(),
    balanced = 0.60 * stocks + 0.40 * bonds
  )

  expect_identical(result$variable, "balanced")

  expect_equal(
    result$prior,
    0.0035
  )

  expect_equal(
    result$full_confidence,
    0.00075,
    tolerance = 1e-7
  )

  expect_equal(
    result$posterior,
    0.002125,
    tolerance = 1e-7
  )
})


test_that("ffp_mean supports multiple derived quantities", {
  data <- mean_test_scenarios()

  result <- ffp_mean(
    mean_test_model(),
    stocks,
    bonds,
    spread = stocks - bonds,
    balanced = 0.60 * stocks + 0.40 * bonds
  )

  expect_identical(
    result$variable,
    c("stocks", "bonds", "spread", "balanced")
  )

  expect_equal(
    result$prior,
    c(
      mean(data$stocks),
      mean(data$bonds),
      mean(data$stocks - data$bonds),
      mean(0.60 * data$stocks + 0.40 * data$bonds)
    )
  )
})


test_that("ffp_mean supports nonlinear payoffs", {
  data <- mean_test_scenarios()

  result <- ffp_mean(
    mean_test_model(),
    put = pmax(-0.02 - stocks, 0)
  )

  expect_equal(
    result$prior,
    mean(pmax(-0.02 - data$stocks, 0))
  )
})


test_that("ffp_mean supports external parameters", {
  w <- 0.60

  result <- ffp_mean(
    mean_test_model(),
    balanced = .env$w * stocks + (1 - .env$w) * bonds
  )

  expect_equal(result$prior, 0.0035)
})


test_that("ffp_mean supports multivariate panels", {
  assets <- mean_test_scenarios() |>
    dplyr::select(stocks, bonds)

  result <- ffp_mean(
    mean_test_model(),
    assets,
    spread = stocks - bonds
  )

  expect_identical(
    result$variable,
    c("stocks", "bonds", "spread")
  )
})


test_that("ffp_mean preserves prefixes for named panels", {
  assets <- mean_test_scenarios() |>
    dplyr::select(stocks, bonds)

  result <- ffp_mean(
    mean_test_model(),
    assets = assets
  )

  expect_identical(
    result$variable,
    c("assets$stocks", "assets$bonds")
  )
})


# Invalid inputs ----------------------------------------------------------

test_that("ffp_mean rejects unsupported objects", {
  expect_error(
    ffp_mean(data.frame(x = 1:4)),
    class = "ffp_error_invalid_analysis_object"
  )
})


test_that("ffp_mean requires an assigned prior", {
  model <- ffp_model(mean_test_scenarios())

  expect_error(
    ffp_mean(model),
    class = "ffp_error_missing_prior"
  )
})


test_that("ffp_mean rejects invalid expressions", {
  model <- mean_test_model()

  expect_error(
    ffp_mean(model, unknown_variable),
    class = "ffp_error_invalid_analysis_expression"
  )

  expect_error(
    ffp_mean(model, stocks > 0),
    class = "ffp_error_invalid_analysis_type"
  )

  expect_error(
    ffp_mean(model, mean(stocks)),
    class = "ffp_error_invalid_analysis_features"
  )

  expect_error(
    ffp_mean(model, stocks / 0),
    class = "ffp_error_non_finite_analysis_features"
  )

  expect_error(
    ffp_mean(model, stocks, stocks),
    class = "ffp_error_duplicate_analysis_names"
  )
})


test_that("ffp_mean reserves given for conditional analysis", {
  expect_error(
    ffp_mean(
      mean_test_model(),
      stocks,
      given = stress
    ),
    class = "ffp_error_unsupported_analysis_condition"
  )
})

# Active probability support ----------------------------------------------

test_that("active probability support excludes structural zeros", {
  result <- active_probability_support(
    x = c(-100, 1, 2, 100),
    p = c(0, 0.25, 0.75, 0)
  )

  expect_identical(
    result$values,
    c(1, 2)
  )

  expect_identical(
    result$probabilities,
    c(0.25, 0.75)
  )
})


test_that("active probability support normalizes positive weights", {
  result <- active_probability_support(
    x = c(1, 2, 3),
    p = c(10, 20, 70)
  )

  expect_equal(
    result$probabilities,
    c(0.10, 0.20, 0.70)
  )

  expect_equal(sum(result$probabilities), 1)
})


test_that("active probability support preserves very small positive weights", {
  result <- active_probability_support(
    x = c(1, 2, 3),
    p = c(1e-20, 0.50, 0.50)
  )

  expect_length(result$values, 3)
  expect_gt(result$probabilities[1], 0)
})


test_that("active probability support rejects invalid probabilities", {
  x <- c(1, 2, 3)

  invalid <- list(
    c(0, 0, 0),
    c(0.50, -0.10, 0.60),
    c(0.50, NA_real_, 0.50),
    c(0.50, Inf, 0.50),
    c(0.50, 0.50)
  )

  for (probabilities in invalid) {
    expect_error(
      active_probability_support(x, probabilities),
      class = "ffp_error_invalid_prior"
    )
  }
})


# Stable Euclidean norm ---------------------------------------------------

test_that("stable Euclidean norm agrees with ordinary calculations", {
  expect_equal(
    stable_euclidean_norm(c(3, 4)),
    5
  )

  expect_equal(
    stable_euclidean_norm(c(-3, -4)),
    5
  )
})


test_that("stable Euclidean norm handles zero vectors", {
  expect_identical(
    stable_euclidean_norm(rep(0, 10)),
    0
  )
})


test_that("stable Euclidean norm avoids intermediate overflow", {
  result <- stable_euclidean_norm(
    c(3e200, 4e200)
  )

  expect_true(is.finite(result))

  expect_equal(
    result / 1e200,
    5,
    tolerance = 1e-14
  )
})


test_that("stable Euclidean norm avoids intermediate underflow", {
  result <- stable_euclidean_norm(
    c(3e-200, 4e-200)
  )

  expect_gt(result, 0)

  expect_equal(
    result / 1e-200,
    5,
    tolerance = 1e-14
  )
})


# Reference moments -------------------------------------------------------

test_that("reference moments ignore extreme zero-probability scenarios", {
  x <- c(1, 2, 1e200)
  p <- c(0.50, 0.50, 0)

  expect_equal(
    reference_mean(x, p),
    1.50
  )

  expect_equal(
    reference_second_moment(x, p),
    2.50
  )

  expect_equal(
    reference_variance(x, p),
    0.25
  )

  expect_equal(
    reference_sd(x, p),
    0.50
  )
})


test_that("reference moments ignore extreme values on both tails", {
  x <- c(-1e250, -1, 1, 1e250)
  p <- c(0, 0.50, 0.50, 0)

  expect_equal(reference_mean(x, p), 0)
  expect_equal(reference_second_moment(x, p), 1)
  expect_equal(reference_variance(x, p), 1)
  expect_equal(reference_sd(x, p), 1)
})


test_that("reference volatility remains finite when variance overflows", {
  x <- c(-1e200, 1e200)
  p <- c(0.50, 0.50)

  volatility <- reference_sd(x, p)
  variance <- reference_variance(x, p)

  expect_true(is.finite(volatility))

  expect_equal(
    volatility / 1e200,
    1,
    tolerance = 1e-14
  )

  expect_identical(variance, Inf)
})


test_that("reference volatility survives variance underflow", {
  x <- c(-1e-200, 1e-200)
  p <- c(0.50, 0.50)

  volatility <- reference_sd(x, p)
  variance <- reference_variance(x, p)

  expect_gt(volatility, 0)

  expect_equal(
    volatility / 1e-200,
    1,
    tolerance = 1e-14
  )

  expect_identical(variance, 0)
})


test_that("reference second moments avoid squaring before weighting", {
  x <- c(0, 1e200)
  p <- c(1 - 1e-100, 1e-100)

  result <- reference_second_moment(x, p)

  expect_true(is.finite(result))

  expect_equal(
    result / 1e300,
    1,
    tolerance = 1e-14
  )
})


test_that("reference variance handles very small probabilities", {
  x <- c(0, 1e200)
  p <- c(1 - 1e-100, 1e-100)

  result <- reference_variance(x, p)

  expect_true(is.finite(result))

  expect_equal(
    result / 1e300,
    1,
    tolerance = 1e-14
  )
})


test_that("reference dispersion handles overflow during centering", {
  x <- c(-1.5e308, 1.5e308)
  p <- c(0.10, 0.90)

  result <- reference_sd(x, p)

  expect_true(is.finite(result))

  expect_equal(
    result / 1e308,
    0.90,
    tolerance = 1e-14
  )
})


test_that("reference moments handle a single active scenario", {
  x <- c(-1e200, 0.03, 1e200)
  p <- c(0, 1, 0)

  expect_identical(reference_mean(x, p), 0.03)
  expect_identical(reference_variance(x, p), 0)
  expect_identical(reference_sd(x, p), 0)
})


test_that("reference moments preserve constant exposures exactly", {
  x <- rep(0.01, 7)

  p <- c(
    0.03,
    0.07,
    0.11,
    0.13,
    0.17,
    0.19,
    0.30
  )

  expect_identical(reference_mean(x, p), 0.01)
  expect_identical(reference_variance(x, p), 0)
  expect_identical(reference_sd(x, p), 0)
})


test_that("reference moments preserve constant active support", {
  x <- c(-1e200, 0.01, 0.01, 0.01, 1e200)
  p <- c(0, 0.10, 0.30, 0.60, 0)

  expect_identical(reference_mean(x, p), 0.01)
  expect_identical(reference_variance(x, p), 0)
  expect_identical(reference_sd(x, p), 0)
})


test_that("reference moments remain invariant to probability rescaling", {
  x <- c(-0.10, 0.03, 0.06, 0.12)
  p <- c(0.10, 0.20, 0.30, 0.40)

  expect_equal(
    reference_mean(x, p),
    reference_mean(x, 100 * p),
    tolerance = 1e-14
  )

  expect_equal(
    reference_variance(x, p),
    reference_variance(x, 100 * p),
    tolerance = 1e-14
  )

  expect_equal(
    reference_sd(x, p),
    reference_sd(x, 100 * p),
    tolerance = 1e-14
  )

  expect_equal(
    reference_second_moment(x, p),
    reference_second_moment(x, 100 * p),
    tolerance = 1e-14
  )
})


# Standardized moments ----------------------------------------------------

test_that("standardized moments agree with independent calculations", {
  x <- c(-2, -1, 0, 1, 3)
  p <- c(0.10, 0.15, 0.20, 0.25, 0.30)

  result <- stable_standardized_moments(x, p)

  location <- sum(p * x)
  dispersion <- sqrt(sum(p * (x - location)^2))

  standardized <- (x - location) / dispersion

  expected <- c(
    location,
    dispersion,
    sum(p * standardized^3),
    sum(p * standardized^4) - 3
  )

  expect_equal(
    result,
    expected,
    tolerance = 1e-12
  )
})


test_that("standardized moments preserve constant distributions", {
  result <- stable_standardized_moments(
    x = rep(0.01, 4),
    p = c(0.10, 0.20, 0.30, 0.40)
  )

  expect_identical(
    result,
    c(0.01, 0, NA_real_, NA_real_)
  )
})


test_that("standardized moments ignore inactive extreme observations", {
  x <- c(-1e250, -1, 1, 1e250)
  p <- c(0, 0.50, 0.50, 0)

  result <- stable_standardized_moments(x, p)

  expect_equal(
    result,
    c(0, 1, 0, -2),
    tolerance = 1e-14
  )
})


test_that("standardized moments handle very large exposures", {
  result <- stable_standardized_moments(
    x = c(-1e200, 1e200),
    p = c(0.50, 0.50)
  )

  expect_true(all(is.finite(result)))

  expect_equal(result[1], 0)

  expect_equal(
    result[2] / 1e200,
    1,
    tolerance = 1e-14
  )

  expect_equal(result[3], 0, tolerance = 1e-14)
  expect_equal(result[4], -2, tolerance = 1e-14)
})


test_that("standardized moments handle very small exposures", {
  result <- stable_standardized_moments(
    x = c(-1e-200, 1e-200),
    p = c(0.50, 0.50)
  )

  expect_true(all(is.finite(result)))
  expect_gt(result[2], 0)

  expect_equal(
    result[2] / 1e-200,
    1,
    tolerance = 1e-14
  )

  expect_equal(result[3], 0, tolerance = 1e-14)
  expect_equal(result[4], -2, tolerance = 1e-14)
})


test_that("standardized moments preserve positive scale invariance", {
  x <- c(-3, -1, 0, 2, 5)
  p <- c(0.10, 0.20, 0.30, 0.25, 0.15)

  original <- stable_standardized_moments(x, p)

  large <- stable_standardized_moments(
    x * 1e150,
    p
  )

  small <- stable_standardized_moments(
    x * 1e-150,
    p
  )

  expect_equal(
    large[3:4],
    original[3:4],
    tolerance = 1e-12
  )

  expect_equal(
    small[3:4],
    original[3:4],
    tolerance = 1e-12
  )
})


test_that("negative scaling reverses skewness and preserves kurtosis", {
  x <- c(-3, -1, 0, 2, 5)
  p <- c(0.10, 0.20, 0.30, 0.25, 0.15)

  original <- stable_standardized_moments(x, p)
  reversed <- stable_standardized_moments(-x, p)

  expect_equal(reversed[1], -original[1])
  expect_equal(reversed[2], original[2])
  expect_equal(reversed[3], -original[3])
  expect_equal(reversed[4], original[4])
})


test_that("standardized moments remain finite under rare extreme events", {
  x <- c(0, 1)
  p <- c(1, 1e-200)

  result <- stable_standardized_moments(x, p)

  expect_true(all(is.finite(result)))

  expect_equal(
    result[2] / 1e-100,
    1,
    tolerance = 1e-12
  )

  expect_equal(
    result[3] / 1e100,
    1,
    tolerance = 1e-12
  )

  expect_equal(
    result[4] / 1e200,
    1,
    tolerance = 1e-12
  )
})


# Public API integration --------------------------------------------------

test_that("analysis utilities ignore inactive extreme scenarios", {
  scenarios <- tibble::tibble(
    asset = c(1, 2, 1e200)
  )

  model <- ffp_model(scenarios) |>
    ffp_prior(
      prior_custom(c(0.50, 0.50, 0))
    )

  expect_equal(
    ffp_mean(model, asset)$prior,
    1.50
  )

  expect_equal(
    ffp_variance(model, asset)$prior,
    0.25
  )

  expect_equal(
    ffp_volatility(model, asset)$prior,
    0.50
  )
})


test_that("ffp_volatility preserves representable extreme volatility", {
  scenarios <- tibble::tibble(
    large = c(-1e200, 1e200),
    small = c(-1e-200, 1e-200)
  )

  model <- ffp_model(scenarios) |>
    ffp_prior(prior_uniform())

  result <- ffp_volatility(model)

  expect_true(all(is.finite(result$prior)))

  expect_equal(
    result$prior[1] / 1e200,
    1,
    tolerance = 1e-14
  )

  expect_equal(
    result$prior[2] / 1e-200,
    1,
    tolerance = 1e-14
  )
})


test_that("ffp_stats agrees with stable reference estimators", {
  scenarios <- tibble::tibble(
    asset = c(-0.10, -0.03, 0.02, 0.06, 0.12)
  )

  p <- c(0.10, 0.15, 0.20, 0.25, 0.30)

  result <- ffp_stats(scenarios, p = p)

  expect_equal(
    result$mean,
    reference_mean(scenarios$asset, p),
    tolerance = 1e-14
  )

  expect_equal(
    result$sd,
    reference_sd(scenarios$asset, p),
    tolerance = 1e-14
  )
})


test_that("ffp_stats preserves representable extreme volatility", {
  scenarios <- tibble::tibble(
    large = c(-1e200, 1e200),
    small = c(-1e-200, 1e-200)
  )

  result <- ffp_stats(scenarios)

  expect_true(all(is.finite(result$sd)))

  expect_equal(
    result$sd[1] / 1e200,
    1,
    tolerance = 1e-14
  )

  expect_equal(
    result$sd[2] / 1e-200,
    1,
    tolerance = 1e-14
  )

  expect_equal(
    result$excess_kurtosis,
    c(-2, -2),
    tolerance = 1e-14
  )
})


test_that("analysis utilities preserve constant exposures exactly", {
  model <- ffp_model(market_scenarios) |>
    ffp_prior(prior_uniform())

  variance <- ffp_variance(
    model,
    cash = 0 * stocks + 0.01
  )

  volatility <- ffp_volatility(
    model,
    cash = 0 * stocks + 0.01
  )

  expect_identical(variance$prior, 0)
  expect_identical(volatility$prior, 0)
})

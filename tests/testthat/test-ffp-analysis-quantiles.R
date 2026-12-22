# Level validation --------------------------------------------------------

test_that("analysis levels accept valid numeric vectors", {
  expect_identical(
    validate_analysis_levels(c(0.05, 0.50, 0.95)),
    c(0.05, 0.50, 0.95)
  )
})


test_that("analysis levels preserve the requested order", {
  expect_identical(
    validate_analysis_levels(c(0.95, 0.05, 0.50)),
    c(0.95, 0.05, 0.50)
  )
})


test_that("analysis levels remove names", {
  level <- c(lower = 0.05, upper = 0.95)

  expect_identical(
    validate_analysis_levels(level),
    c(0.05, 0.95)
  )
})


test_that("analysis levels reject missing levels", {
  expect_error(
    validate_analysis_levels(),
    class = "ffp_error_missing_analysis_level"
  )
})


test_that("analysis levels reject invalid inputs", {
  invalid <- list(
    NULL,
    numeric(),
    "0.50",
    TRUE,
    NA_real_,
    NaN,
    Inf,
    -Inf,
    0,
    1,
    -0.10,
    1.10,
    c(0.05, NA_real_),
    matrix(0.50, nrow = 1)
  )

  for (level in invalid) {
    expect_error(
      validate_analysis_levels(level),
      class = "ffp_error_invalid_analysis_level"
    )
  }
})


test_that("analysis levels reject duplicated values", {
  expect_error(
    validate_analysis_levels(c(0.05, 0.50, 0.05)),
    class = "ffp_error_duplicate_analysis_levels"
  )
})


# Weighted empirical quantiles --------------------------------------------

test_that("weighted quantiles use the generalized inverse", {
  result <- analysis_weighted_quantiles(
    x = 1:4,
    p = rep(0.25, 4),
    level = c(0.25, 0.50, 0.75)
  )

  expect_identical(result, c(1, 2, 3))
})


test_that("weighted quantiles agree with type one quantiles", {
  x <- c(8, 3, 1, 6, 10, 4, 7, 2, 9, 5)
  level <- c(0.01, 0.10, 0.25, 0.50, 0.90, 0.99)

  result <- analysis_weighted_quantiles(
    x = x,
    p = rep(0.10, 10),
    level = level
  )

  expected <- stats::quantile(
    x,
    probs = level,
    type = 1,
    names = FALSE
  )

  expect_equal(result, expected)
})


test_that("weighted quantiles handle unequal probabilities", {
  result <- analysis_weighted_quantiles(
    x = c(1, 2, 3, 4),
    p = c(0.10, 0.20, 0.30, 0.40),
    level = c(0.05, 0.15, 0.50, 0.80)
  )

  expect_equal(result, c(1, 2, 3, 4))
})


test_that("weighted quantiles handle cumulative probability boundaries", {
  result <- analysis_weighted_quantiles(
    x = c(1, 2, 3, 4),
    p = c(0.10, 0.20, 0.30, 0.40),
    level = c(0.10, 0.30, 0.60)
  )

  expect_equal(result, c(1, 2, 3))
})


test_that("weighted quantiles preserve the order of levels", {
  result <- analysis_weighted_quantiles(
    x = 1:4,
    p = rep(0.25, 4),
    level = c(0.90, 0.10, 0.50)
  )

  expect_equal(result, c(4, 1, 2))
})


test_that("weighted quantiles handle tied observations", {
  result <- analysis_weighted_quantiles(
    x = c(1, 1, 2, 2, 3),
    p = c(0.15, 0.15, 0.20, 0.20, 0.30),
    level = c(0.10, 0.30, 0.50, 0.70, 0.95)
  )

  expect_equal(result, c(1, 1, 2, 2, 3))
})


test_that("weighted quantiles exclude zero-probability scenarios", {
  result <- analysis_weighted_quantiles(
    x = c(-100, 1, 2, 3, 100),
    p = c(0, 0.25, 0.50, 0.25, 0),
    level = c(0.01, 0.50, 0.99)
  )

  expect_equal(result, c(1, 2, 3))
})


test_that("weighted quantiles handle a single active scenario", {
  result <- analysis_weighted_quantiles(
    x = c(1, 2, 3, 4),
    p = c(0, 0, 1, 0),
    level = c(0.01, 0.50, 0.99)
  )

  expect_equal(result, c(3, 3, 3))
})


test_that("weighted quantiles handle constant exposures", {
  result <- analysis_weighted_quantiles(
    x = rep(0.01, 4),
    p = rep(0.25, 4),
    level = c(0.01, 0.50, 0.99)
  )

  expect_equal(result, rep(0.01, 3))
})


test_that("weighted quantiles are invariant to scenario ordering", {
  x <- c(10, 20, 30, 40)
  p <- c(0.10, 0.20, 0.30, 0.40)

  permutation <- c(3, 1, 4, 2)
  level <- c(0.05, 0.25, 0.50, 0.95)

  original <- analysis_weighted_quantiles(x, p, level)

  reordered <- analysis_weighted_quantiles(
    x = x[permutation],
    p = p[permutation],
    level = level
  )

  expect_equal(original, reordered)
})


test_that("weighted quantiles are invariant to probability rescaling", {
  x <- c(10, 20, 30, 40)
  p <- c(0.10, 0.20, 0.30, 0.40)
  level <- c(0.05, 0.25, 0.50, 0.95)

  original <- analysis_weighted_quantiles(x, p, level)
  rescaled <- analysis_weighted_quantiles(x, 100 * p, level)

  expect_equal(original, rescaled)
})


test_that("weighted quantiles are non-decreasing", {
  level <- seq(0.01, 0.99, by = 0.01)

  result <- analysis_weighted_quantiles(
    x = c(3, 7, 1, 9, 2),
    p = c(0.10, 0.30, 0.15, 0.25, 0.20),
    level = level
  )

  expect_true(all(diff(result) >= 0))
})


# Legacy compatibility ----------------------------------------------------

test_that("weighted quantiles agree with the existing lower-tail helper", {
  x <- c(-0.10, -0.04, -0.04, 0.02, 0.08, 0.15)
  p <- c(0, 0.15, 0.20, 0.25, 0.30, 0.10)

  level <- c(0.01, 0.05, 0.15, 0.35, 0.50, 0.60, 0.90, 0.99)

  result <- analysis_weighted_quantiles(
    x = x,
    p = p,
    level = level
  )

  expected <- vapply(
    level,
    function(probability) {
      ffp_stats_lower_tail(
        x = x,
        p = p,
        prob = probability
      )[["quantile"]]
    },
    numeric(1)
  )

  expect_equal(result, expected)
})

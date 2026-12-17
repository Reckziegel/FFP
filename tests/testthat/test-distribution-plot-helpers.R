# Statistic labels --------------------------------------------------------

test_that("mean and median have descriptive labels", {
  expect_identical(
    distribution_plot_statistic_label("mean"),
    "Mean"
  )

  expect_identical(
    distribution_plot_statistic_label("median"),
    "Median"
  )
})


test_that("quantile labels use percentage notation", {
  expect_identical(
    distribution_plot_quantile_label(0.01),
    "1% quantile"
  )

  expect_identical(
    distribution_plot_quantile_label(0.05),
    "5% quantile"
  )

  expect_identical(
    distribution_plot_quantile_label(0.50),
    "50% quantile"
  )

  expect_identical(
    distribution_plot_quantile_label(0.95),
    "95% quantile"
  )

  expect_identical(
    distribution_plot_quantile_label(0.99),
    "99% quantile"
  )
})


test_that("quantile labels preserve fractional percentages", {
  expect_identical(
    distribution_plot_quantile_label(0.025),
    "2.5% quantile"
  )

  expect_identical(
    distribution_plot_quantile_label(0.975),
    "97.5% quantile"
  )

  expect_identical(
    distribution_plot_quantile_label(0.001),
    "0.1% quantile"
  )
})


test_that("statistic labels combine statistics and quantiles", {
  labels <- distribution_plot_statistic_labels(
    statistics = c("mean", "median"),
    quantiles = c(0.05, 0.95)
  )

  expect_identical(
    labels,
    c(
      "Mean",
      "Median",
      "5% quantile",
      "95% quantile"
    )
  )
})


test_that("statistic labels preserve the requested order", {
  labels <- distribution_plot_statistic_labels(
    statistics = c("median", "mean"),
    quantiles = c(0.95, 0.05)
  )

  expect_identical(
    labels,
    c(
      "Median",
      "Mean",
      "95% quantile",
      "5% quantile"
    )
  )
})


test_that("statistic labels can be requested without quantiles", {
  labels <- distribution_plot_statistic_labels(
    statistics = c("mean", "median"),
    quantiles = NULL
  )

  expect_identical(
    labels,
    c("Mean", "Median")
  )
})


test_that("quantile labels can be requested without statistics", {
  labels <- distribution_plot_statistic_labels(
    statistics = NULL,
    quantiles = c(0.01, 0.99)
  )

  expect_identical(
    labels,
    c("1% quantile", "99% quantile")
  )
})


test_that("omitting all markers produces an empty character vector", {
  labels <- distribution_plot_statistic_labels(
    statistics = NULL,
    quantiles = NULL
  )

  expect_identical(
    labels,
    character()
  )
})


test_that("statistic labels do not inherit input names", {
  labels <- distribution_plot_statistic_labels(
    statistics = c(location = "mean"),
    quantiles = c(lower = 0.05, upper = 0.95)
  )

  expect_null(names(labels))

  expect_identical(
    labels,
    c(
      "Mean",
      "5% quantile",
      "95% quantile"
    )
  )
})


# Statistic validation ----------------------------------------------------

test_that("supported statistics are accepted", {
  valid <- list(
    NULL,
    "mean",
    "median",
    c("mean", "median"),
    c("median", "mean")
  )

  purrr::walk(valid, function(statistics) {
    expect_no_error(
      validate_distribution_plot_statistics(statistics)
    )
  })
})


test_that("statistic validation preserves the supplied values", {
  statistics <- c("median", "mean")

  result <- withVisible(
    validate_distribution_plot_statistics(statistics)
  )

  expect_false(result$visible)

  expect_identical(
    result$value,
    statistics
  )
})


test_that("unsupported statistics are rejected", {
  invalid <- list(
    "unknown",
    "sd",
    "variance",
    "skewness",
    "excess_kurtosis",
    "expected_shortfall",
    c("mean", "unknown")
  )

  purrr::walk(invalid, function(statistics) {
    expect_error(
      validate_distribution_plot_statistics(statistics),
      class = "ffp_error_invalid_plot_statistics"
    )
  })
})


test_that("duplicate statistics are rejected", {
  expect_error(
    validate_distribution_plot_statistics(
      c("mean", "mean")
    ),
    class = "ffp_error_invalid_plot_statistics"
  )
})


test_that("invalid statistic types are rejected", {
  invalid <- list(
    1,
    TRUE,
    NA_character_,
    "",
    c("mean", NA_character_),
    matrix("mean", nrow = 1L),
    list("mean")
  )

  purrr::walk(invalid, function(statistics) {
    expect_error(
      validate_distribution_plot_statistics(statistics),
      class = "ffp_error_invalid_plot_statistics"
    )
  })
})


# Quantile validation -----------------------------------------------------

test_that("valid quantile probabilities are accepted", {
  valid <- list(
    NULL,
    0.01,
    0.50,
    0.99,
    c(0.05, 0.95),
    c(0.95, 0.05),
    c(0.01, 0.05, 0.50, 0.95, 0.99)
  )

  purrr::walk(valid, function(quantiles) {
    expect_no_error(
      validate_distribution_plot_quantiles(quantiles)
    )
  })
})


test_that("quantile validation preserves the supplied values", {
  quantiles <- c(0.95, 0.50, 0.05)

  result <- withVisible(
    validate_distribution_plot_quantiles(quantiles)
  )

  expect_false(result$visible)

  expect_identical(
    result$value,
    quantiles
  )
})


test_that("quantiles must lie strictly inside the unit interval", {
  invalid <- list(
    -1,
    -0.01,
    0,
    1,
    1.01,
    2,
    c(0, 0.95),
    c(0.05, 1)
  )

  purrr::walk(invalid, function(quantiles) {
    expect_error(
      validate_distribution_plot_quantiles(quantiles),
      class = "ffp_error_invalid_plot_quantiles"
    )
  })
})


test_that("duplicate quantiles are rejected", {
  expect_error(
    validate_distribution_plot_quantiles(
      c(0.05, 0.05)
    ),
    class = "ffp_error_invalid_plot_quantiles"
  )
})


test_that("invalid quantile types are rejected", {
  invalid <- list(
    NA_real_,
    NaN,
    Inf,
    -Inf,
    TRUE,
    "0.05",
    c(0.05, NA_real_),
    matrix(0.05, nrow = 1L),
    list(0.05)
  )

  purrr::walk(invalid, function(quantiles) {
    expect_error(
      validate_distribution_plot_quantiles(quantiles),
      class = "ffp_error_invalid_plot_quantiles"
    )
  })
})

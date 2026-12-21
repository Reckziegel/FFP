# Test fixtures -----------------------------------------------------------

probability_test_scenarios <- function() {
  tibble::tibble(
    stocks = c(0.02, -0.01, 0.03, -0.05),
    bonds = c(0.01, 0.02, -0.01, 0.03),
    stress = c(FALSE, FALSE, TRUE, TRUE)
  )
}


probability_test_model <- function() {
  probability_test_scenarios() |>
    ffp_model() |>
    ffp_prior(prior_uniform())
}


probability_test_fit <- function() {
  probability_test_model() |>
    ffp_view(
      view_probability(stress, target = 0.75)
    ) |>
    ffp_fit()
}


probability_test_pool <- function() {
  probability_test_fit() |>
    ffp_opinion_pooling(confidence = 0.50)
}


# Output contract ---------------------------------------------------------

test_that("ffp_probability returns a probability-weighted statistic", {
  result <- ffp_probability(
    probability_test_pool(),
    stress
  )

  expect_s3_class(result, "ffp_probability")
  expect_s3_class(result, "ffp_statistic")
  expect_s3_class(result, "tbl_df")

  expect_named(
    result,
    c("variable", "prior", "full_confidence", "posterior")
  )

  expect_identical(result$variable, "stress")

  expect_type(result$prior, "double")
  expect_type(result$full_confidence, "double")
  expect_type(result$posterior, "double")

  expect_identical(attr(result, "statistic"), "probability")
  expect_equal(attr(result, "n_scenarios"), 4L)
  expect_equal(attr(result, "confidence"), 0.50)
})


test_that("ffp_probability selects logical variables automatically", {
  result <- ffp_probability(probability_test_model())

  expect_identical(result$variable, "stress")
  expect_equal(result$prior, 0.50)

  expect_identical(result$full_confidence, NA_real_)
  expect_identical(result$posterior, NA_real_)
})


test_that("ffp_probability preserves unavailable distributions", {
  result <- ffp_probability(
    probability_test_fit(),
    stress
  )

  expect_true(is.finite(result$prior))
  expect_true(is.finite(result$full_confidence))
  expect_identical(result$posterior, NA_real_)
})


# Numerical correctness ---------------------------------------------------

test_that("ffp_probability recovers the fitted event probability", {
  result <- ffp_probability(
    probability_test_pool(),
    stress
  )

  expect_equal(result$prior, 0.50)

  expect_equal(
    result$full_confidence,
    0.75,
    tolerance = 1e-7
  )

  expect_equal(
    result$posterior,
    0.625,
    tolerance = 1e-7
  )
})


test_that("ffp_probability agrees with direct probability aggregation", {
  data <- probability_test_scenarios()
  pool <- probability_test_pool()

  p <- ffp_probabilities(pool)

  result <- ffp_probability(
    pool,
    loss = stocks < 0
  )

  event <- data$stocks < 0

  expect_equal(
    result$prior,
    sum(p$prior[event])
  )

  expect_equal(
    result$full_confidence,
    sum(p$full_confidence[event])
  )

  expect_equal(
    result$posterior,
    sum(p$posterior[event])
  )
})


test_that("ffp_probability supports custom priors", {
  model <- probability_test_scenarios() |>
    ffp_model() |>
    ffp_prior(
      prior_custom(c(0.10, 0.20, 0.30, 0.40))
    )

  result <- ffp_probability(model, stress)

  expect_equal(result$prior, 0.70)
})


test_that("ffp_probability supports impossible and certain events", {
  result <- ffp_probability(
    probability_test_pool(),
    impossible = stocks > 1,
    certain = stocks < 1
  )

  expect_equal(result$prior, c(0, 1))
  expect_equal(result$full_confidence, c(0, 1))
  expect_equal(result$posterior, c(0, 1))
})


test_that("complementary events sum to one", {
  result <- ffp_probability(
    probability_test_pool(),
    event = stocks < 0,
    complement = stocks >= 0
  )

  expect_equal(sum(result$prior), 1)
  expect_equal(sum(result$full_confidence), 1)
  expect_equal(sum(result$posterior), 1)
})


test_that("event probabilities satisfy inclusion-exclusion", {
  result <- ffp_probability(
    probability_test_pool(),
    a = stress,
    b = stocks < 0,
    intersection = stress & stocks < 0,
    union = stress | stocks < 0
  )

  distributions <- c(
    "prior",
    "full_confidence",
    "posterior"
  )

  for (distribution in distributions) {
    p <- result[[distribution]]

    expect_equal(
      p[[4L]],
      p[[1L]] + p[[2L]] - p[[3L]]
    )
  }
})


test_that("event probabilities interpolate under opinion pooling", {
  result <- ffp_probability(
    probability_test_pool(),
    stress,
    stocks < 0,
    bonds < 0
  )

  expected <- 0.50 * result$prior +
    0.50 * result$full_confidence

  expect_equal(result$posterior, expected)
})


# Event expressions -------------------------------------------------------

test_that("ffp_probability supports multiple named events", {
  result <- ffp_probability(
    probability_test_pool(),
    credit_stress = stress,
    equity_loss = stocks < 0,
    stress_loss = stress & stocks < 0
  )

  expect_identical(
    result$variable,
    c("credit_stress", "equity_loss", "stress_loss")
  )

  expect_equal(
    result$prior,
    c(0.50, 0.50, 0.25)
  )

  expect_equal(
    result$full_confidence,
    c(0.75, 0.50, 0.375),
    tolerance = 1e-7
  )

  expect_equal(
    result$posterior,
    c(0.625, 0.50, 0.3125),
    tolerance = 1e-7
  )
})


test_that("ffp_probability supports portfolio events", {
  data <- probability_test_scenarios()

  portfolio <- 0.60 * data$stocks + 0.40 * data$bonds

  result <- ffp_probability(
    probability_test_model(),
    portfolio_loss = 0.60 * stocks + 0.40 * bonds < 0
  )

  expect_equal(
    result$prior,
    mean(portfolio < 0)
  )
})


test_that("ffp_probability supports external thresholds", {
  threshold <- -0.02

  result <- ffp_probability(
    probability_test_model(),
    severe_loss = stocks < .env$threshold
  )

  expect_equal(result$prior, 0.25)
})


test_that("ffp_probability supports multivariate logical panels", {
  data <- probability_test_scenarios()

  events <- data.frame(
    stress = data$stress,
    loss = data$stocks < 0
  )

  result <- ffp_probability(
    probability_test_model(),
    events
  )

  expect_identical(
    result$variable,
    c("stress", "loss")
  )

  expect_equal(result$prior, c(0.50, 0.50))
})


# Invalid inputs ----------------------------------------------------------

test_that("ffp_probability requires an assigned prior", {
  model <- ffp_model(probability_test_scenarios())

  expect_error(
    ffp_probability(model, stress),
    class = "ffp_error_missing_prior"
  )
})


test_that("ffp_probability requires logical events", {
  model <- probability_test_model()

  expect_error(
    ffp_probability(model, stocks),
    class = "ffp_error_invalid_analysis_type"
  )

  expect_error(
    ffp_probability(model, stocks + bonds),
    class = "ffp_error_invalid_analysis_type"
  )
})


test_that("ffp_probability rejects missing event values", {
  event <- c(TRUE, FALSE, NA, TRUE)

  expect_error(
    ffp_probability(
      probability_test_model(),
      event
    ),
    class = "ffp_error_non_finite_analysis_features"
  )
})


test_that("ffp_probability rejects duplicate event names", {
  expect_error(
    ffp_probability(
      probability_test_model(),
      loss = stocks < 0,
      loss = bonds < 0
    ),
    class = "ffp_error_duplicate_analysis_names"
  )
})


test_that("ffp_probability handles models without logical features", {
  model <- ffp_model(1:4) |>
    ffp_prior(prior_uniform())

  expect_error(
    ffp_probability(model),
    class = "ffp_error_empty_analysis_features"
  )
})


test_that("ffp_probability reserves given for conditional analysis", {
  expect_error(
    ffp_probability(
      probability_test_model(),
      stocks < 0,
      given = stress
    ),
    class = "ffp_error_unsupported_analysis_condition"
  )
})

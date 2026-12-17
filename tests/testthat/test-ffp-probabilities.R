# Helpers -----------------------------------------------------------------

make_probabilities_test_model <- function() {
  scenarios <- data.frame(
    x = c(-2, -1, 0, 1, 2)
  )

  ffp_model(scenarios) |>
    ffp_prior(prior_uniform())
}


make_probabilities_test_fit <- function() {
  make_probabilities_test_model() |>
    ffp_view(
      view_mean(x, target = 0.50)
    ) |>
    ffp_fit()
}


make_probabilities_test_pool <- function(confidence = 0.50) {
  make_probabilities_test_fit() |>
    ffp_opinion_pooling(confidence = confidence)
}


# Output contract ---------------------------------------------------------

test_that("ffp_probabilities() returns a stable schema across objects", {
  model <- make_probabilities_test_model()
  fit <- make_probabilities_test_fit()
  pooled <- ffp_opinion_pooling(fit, confidence = 0.50)

  objects <- list(
    model = model,
    fit = fit,
    pooled = pooled
  )

  expected_names <- c(
    "scenario",
    "index",
    "prior",
    "full_confidence",
    "posterior"
  )

  purrr::walk(objects, function(object) {
    probabilities <- ffp_probabilities(object)

    expect_s3_class(probabilities, "tbl_df")
    expect_named(probabilities, expected_names)
    expect_identical(nrow(probabilities), 5L)
    expect_identical(ncol(probabilities), 5L)
  })
})


test_that("ffp_probabilities() preserves column types across objects", {
  model <- make_probabilities_test_model()
  fit <- make_probabilities_test_fit()
  pooled <- ffp_opinion_pooling(fit, confidence = 0.50)

  objects <- list(model, fit, pooled)

  purrr::walk(objects, function(object) {
    probabilities <- ffp_probabilities(object)

    expect_type(probabilities$scenario, "integer")
    expect_type(probabilities$index, "double")
    expect_type(probabilities$prior, "double")
    expect_type(probabilities$full_confidence, "double")
    expect_type(probabilities$posterior, "double")
  })
})


test_that("ffp_probabilities() preserves scenario positions", {
  model <- make_probabilities_test_model()
  fit <- make_probabilities_test_fit()
  pooled <- ffp_opinion_pooling(fit, confidence = 0.50)

  objects <- list(model, fit, pooled)

  purrr::walk(objects, function(object) {
    probabilities <- ffp_probabilities(object)

    expect_identical(
      probabilities$scenario,
      seq_len(5L)
    )
  })
})


# Models ------------------------------------------------------------------

test_that("ffp_probabilities() supports models without a prior", {
  scenarios <- data.frame(
    x = c(-2, -1, 0, 1, 2)
  )

  model <- ffp_model(scenarios)

  probabilities <- ffp_probabilities(model)

  expect_s3_class(probabilities, "tbl_df")

  expect_named(
    probabilities,
    c(
      "scenario",
      "index",
      "prior",
      "full_confidence",
      "posterior"
    )
  )

  expect_identical(probabilities$scenario, 1:5)
  expect_identical(probabilities$prior, rep(NA_real_, 5L))
  expect_identical(probabilities$full_confidence, rep(NA_real_, 5L))
  expect_identical(probabilities$posterior, rep(NA_real_, 5L))
})


test_that("ffp_probabilities() returns the realized prior", {
  model <- make_probabilities_test_model()

  probabilities <- ffp_probabilities(model)

  expect_identical(
    probabilities$prior,
    as.double(model$prior)
  )

  expect_equal(
    probabilities$prior,
    rep(0.20, 5L)
  )

  expect_identical(
    probabilities$full_confidence,
    rep(NA_real_, 5L)
  )

  expect_identical(
    probabilities$posterior,
    rep(NA_real_, 5L)
  )
})


test_that("ffp_probabilities() does not evaluate pending views", {
  model <- make_probabilities_test_model() |>
    ffp_view(
      view_mean(x, target = 0.50)
    )

  probabilities <- ffp_probabilities(model)

  expect_identical(
    probabilities$prior,
    as.double(model$prior)
  )

  expect_identical(
    probabilities$full_confidence,
    rep(NA_real_, 5L)
  )

  expect_identical(
    probabilities$posterior,
    rep(NA_real_, 5L)
  )
})


# Fitted models -----------------------------------------------------------

test_that("ffp_probabilities() returns full-confidence probabilities", {
  fit <- make_probabilities_test_fit()

  probabilities <- ffp_probabilities(fit)

  expect_identical(
    probabilities$prior,
    as.double(fit$prior)
  )

  expect_identical(
    probabilities$full_confidence,
    as.double(fit$posterior)
  )

  expect_identical(
    probabilities$posterior,
    rep(NA_real_, fit$n_scenarios)
  )
})


test_that("ffp_probabilities() preserves the prior when there are no views", {
  fit <- make_probabilities_test_model() |>
    ffp_fit()

  probabilities <- ffp_probabilities(fit)

  expect_identical(
    probabilities$full_confidence,
    probabilities$prior
  )

  expect_identical(
    probabilities$posterior,
    rep(NA_real_, fit$n_scenarios)
  )
})


test_that("ffp_probabilities() preserves exact zero prior probabilities", {
  scenarios <- data.frame(
    x = c(-2, -1, 0, 1, 2)
  )

  prior <- c(0, 0, 0.20, 0.30, 0.50)

  fit <- ffp_model(scenarios) |>
    ffp_prior(prior_custom(prior)) |>
    ffp_fit()

  probabilities <- ffp_probabilities(fit)

  expect_identical(probabilities$prior, prior)

  expect_identical(
    probabilities$full_confidence,
    probabilities$prior
  )

  expect_identical(
    which(probabilities$prior == 0),
    c(1L, 2L)
  )

  expect_identical(
    probabilities$posterior,
    rep(NA_real_, 5L)
  )
})


# Opinion pooling ---------------------------------------------------------

test_that("ffp_probabilities() returns all three distributions after pooling", {
  pooled <- make_probabilities_test_pool()

  probabilities <- ffp_probabilities(pooled)

  expect_identical(
    probabilities$prior,
    as.double(pooled$fit$prior)
  )

  expect_identical(
    probabilities$full_confidence,
    as.double(pooled$full_confidence_posterior)
  )

  expect_identical(
    probabilities$posterior,
    as.double(pooled$posterior)
  )

  expect_false(anyNA(probabilities$prior))
  expect_false(anyNA(probabilities$full_confidence))
  expect_false(anyNA(probabilities$posterior))
})


test_that("ffp_probabilities() preserves the full-confidence distribution", {
  fit <- make_probabilities_test_fit()

  pooled <- ffp_opinion_pooling(
    fit,
    confidence = 0.35
  )

  fit_probabilities <- ffp_probabilities(fit)
  pooled_probabilities <- ffp_probabilities(pooled)

  expect_identical(
    pooled_probabilities$prior,
    fit_probabilities$prior
  )

  expect_identical(
    pooled_probabilities$full_confidence,
    fit_probabilities$full_confidence
  )

  expect_identical(
    pooled_probabilities$scenario,
    fit_probabilities$scenario
  )

  expect_identical(
    pooled_probabilities$index,
    fit_probabilities$index
  )
})


test_that("ffp_probabilities() returns the confidence-weighted posterior", {
  confidence <- 0.35

  pooled <- make_probabilities_test_pool(
    confidence = confidence
  )

  probabilities <- ffp_probabilities(pooled)

  expected_posterior <-
    (1 - confidence) * probabilities$prior +
    confidence * probabilities$full_confidence

  expect_equal(
    probabilities$posterior,
    expected_posterior,
    tolerance = 1e-12
  )
})


test_that("zero confidence recovers the prior distribution", {
  pooled <- make_probabilities_test_pool(
    confidence = 0
  )

  probabilities <- ffp_probabilities(pooled)

  expect_equal(
    probabilities$posterior,
    probabilities$prior,
    tolerance = 1e-12
  )

  expect_identical(
    probabilities$full_confidence,
    as.double(pooled$full_confidence_posterior)
  )
})


test_that("full confidence recovers the full-confidence distribution", {
  pooled <- make_probabilities_test_pool(
    confidence = 1
  )

  probabilities <- ffp_probabilities(pooled)

  expect_equal(
    probabilities$posterior,
    probabilities$full_confidence,
    tolerance = 1e-12
  )

  expect_identical(
    probabilities$prior,
    as.double(pooled$fit$prior)
  )
})


# Probability properties --------------------------------------------------

test_that("available distributions are valid probability vectors", {
  pooled <- make_probabilities_test_pool()

  probabilities <- ffp_probabilities(pooled)

  distributions <- probabilities[
    c("prior", "full_confidence", "posterior")
  ]

  purrr::walk(distributions, function(p) {
    expect_true(all(is.finite(p)))
    expect_true(all(p >= 0))
    expect_true(all(p <= 1))

    expect_equal(
      sum(p),
      1,
      tolerance = 1e-10
    )
  })
})


# Scenario indices --------------------------------------------------------

test_that("ffp_probabilities() uses NA_real_ when no index is available", {
  model <- make_probabilities_test_model()
  fit <- ffp_fit(model)
  pooled <- ffp_opinion_pooling(fit, confidence = 0.50)

  objects <- list(model, fit, pooled)

  purrr::walk(objects, function(object) {
    probabilities <- ffp_probabilities(object)

    expect_identical(
      probabilities$index,
      rep(NA_real_, 5L)
    )
  })
})


test_that("ffp_probabilities() preserves a Date scenario index", {
  scenarios <- data.frame(
    date = as.Date("2026-01-01") + 0:4,
    x = c(-2, -1, 0, 1, 2)
  )

  model <- ffp_model(scenarios) |>
    ffp_prior(prior_uniform())

  fit <- ffp_fit(model)
  pooled <- ffp_opinion_pooling(fit, confidence = 0.50)

  objects <- list(model, fit, pooled)

  purrr::walk(objects, function(object) {
    probabilities <- ffp_probabilities(object)

    expect_s3_class(probabilities$index, "Date")

    expect_identical(
      probabilities$index,
      scenarios$date
    )
  })
})


test_that("ffp_probabilities() preserves a character scenario index", {
  scenarios <- matrix(
    c(-2, -1, 0, 1, 2),
    ncol = 1L,
    dimnames = list(
      paste0("scenario_", 1:5),
      "x"
    )
  )

  model <- ffp_model(scenarios) |>
    ffp_prior(prior_uniform())

  fit <- ffp_fit(model)
  pooled <- ffp_opinion_pooling(fit, confidence = 0.50)

  objects <- list(model, fit, pooled)

  purrr::walk(objects, function(object) {
    probabilities <- ffp_probabilities(object)

    expect_identical(
      probabilities$index,
      rownames(scenarios)
    )
  })
})


# Tibble coercion ---------------------------------------------------------

test_that("as_tibble() returns the probability table for an ffp_model", {
  model <- make_probabilities_test_model()

  expect_identical(
    tibble::as_tibble(model),
    ffp_probabilities(model)
  )
})


test_that("as_tibble() supports models without a prior", {
  model <- ffp_model(
    data.frame(x = c(-2, -1, 0, 1, 2))
  )

  expect_identical(
    tibble::as_tibble(model),
    ffp_probabilities(model)
  )
})


test_that("as_tibble() returns the probability table for an ffp_fit", {
  fit <- make_probabilities_test_fit()

  expect_identical(
    tibble::as_tibble(fit),
    ffp_probabilities(fit)
  )
})


test_that("as_tibble() returns the probability table for an opinion pool", {
  pooled <- make_probabilities_test_pool()

  expect_identical(
    tibble::as_tibble(pooled),
    ffp_probabilities(pooled)
  )
})


# Analytical benchmark ----------------------------------------------------

test_that("recession probabilities match their analytical values", {
  scenarios <- data.frame(
    year = as.Date(paste0(2010:2019, "-12-31")),
    gdp_growth = c(
      0.030, 0.025, -0.015, 0.018, 0.022,
      0.035, 0.012, -0.025, 0.028, 0.020
    )
  )

  recession <- scenarios$gdp_growth < 0

  model <- ffp_model(scenarios) |>
    ffp_prior(prior_uniform())

  fit <- model |>
    ffp_view(
      view_probability(gdp_growth < 0, target = 0.50)
    ) |>
    ffp_fit()

  pooled <- ffp_opinion_pooling(
    fit,
    confidence = 0.50
  )

  probabilities <- ffp_probabilities(pooled)

  expected_prior <- rep(0.10, 10L)

  expected_full_confidence <- ifelse(
    recession,
    0.25,
    0.0625
  )

  expected_posterior <- ifelse(
    recession,
    0.175,
    0.08125
  )

  expect_identical(
    probabilities$index,
    scenarios$year
  )

  expect_equal(
    probabilities$prior,
    expected_prior,
    tolerance = 1e-12
  )

  expect_equal(
    probabilities$full_confidence,
    expected_full_confidence,
    tolerance = 1e-7
  )

  expect_equal(
    probabilities$posterior,
    expected_posterior,
    tolerance = 1e-7
  )

  expect_equal(
    sum(probabilities$prior[recession]),
    0.20,
    tolerance = 1e-12
  )

  expect_equal(
    sum(probabilities$full_confidence[recession]),
    0.50,
    tolerance = 1e-7
  )

  expect_equal(
    sum(probabilities$posterior[recession]),
    0.35,
    tolerance = 1e-7
  )
})


# Validation --------------------------------------------------------------

test_that("ffp_probabilities() rejects unsupported objects", {
  expect_error(
    ffp_probabilities(list()),
    class = "ffp_error_invalid_fit"
  )

  expect_error(
    ffp_probabilities(1:5),
    class = "ffp_error_invalid_fit"
  )

  expect_error(
    ffp_probabilities(data.frame(x = 1:5)),
    class = "ffp_error_invalid_fit"
  )
})

# Helpers -----------------------------------------------------------------

make_distribution_plot_fit <- function() {
  scenarios <- data.frame(
    equity = c(-0.08, -0.03, 0.01, 0.04, 0.06),
    inflation = c(0.02, 0.03, 0.035, 0.045, 0.05),
    recession = c(TRUE, TRUE, FALSE, FALSE, FALSE)
  )

  ffp_model(scenarios) |>
    ffp_prior(prior_uniform()) |>
    ffp_view(view_mean(equity, target = 0.02)) |>
    ffp_fit()
}


# Object resolution -------------------------------------------------------

test_that("fits and opinion pools resolve to the original model", {
  fit <- make_distribution_plot_fit()

  pooled <- ffp_opinion_pooling(
    fit,
    confidence = 0.6
  )

  expect_identical(
    distribution_plot_model(fit),
    fit$model
  )

  expect_identical(
    distribution_plot_model(pooled),
    fit$model
  )
})


test_that("model resolution rejects unsupported objects and malformed pools", {
  pool <- structure(
    list(fit = NULL),
    class = "ffp_opinion_pool"
  )

  expect_error(
    distribution_plot_model(list()),
    class = "ffp_error_invalid_distribution_plot"
  )

  expect_error(
    distribution_plot_model(pool),
    class = "ffp_error_invalid_distribution_plot"
  )
})


# Feature validation ------------------------------------------------------

test_that("feature names must be single non-empty strings", {
  invalid <- list(
    NULL,
    character(),
    c("equity", "inflation"),
    NA_character_,
    "",
    1,
    matrix("equity")
  )

  expect_identical(
    validate_distribution_feature_name("equity"),
    "equity"
  )

  purrr::walk(invalid, function(feature) {
    expect_error(
      validate_distribution_feature_name(feature),
      class = "ffp_error_invalid_plot_feature"
    )
  })
})


# Feature selection -------------------------------------------------------

test_that("feature selection preserves values and scenario order", {
  model <- make_distribution_plot_fit()$model

  expect_identical(
    distribution_feature_values(model, "equity"),
    c(-0.08, -0.03, 0.01, 0.04, 0.06)
  )

  expect_identical(
    distribution_feature_values(model, "inflation"),
    c(0.02, 0.03, 0.035, 0.045, 0.05)
  )
})


test_that("unknown and non-numeric features produce distinct errors", {
  model <- make_distribution_plot_fit()$model

  expect_error(
    distribution_feature_values(model, "rates"),
    class = "ffp_error_unknown_plot_feature"
  )

  expect_error(
    distribution_feature_values(model, "recession"),
    class = "ffp_error_non_numeric_plot_feature"
  )
})


# Matrix scenarios --------------------------------------------------------

test_that("named matrices support selection by column name", {
  scenarios <- cbind(
    equity = c(-0.08, -0.03, 0.01, 0.04, 0.06),
    inflation = c(0.02, 0.03, 0.035, 0.045, 0.05)
  )

  model <- ffp_model(scenarios) |>
    ffp_prior(prior_uniform())

  expect_identical(
    distribution_feature_values(model, "inflation"),
    scenarios[, "inflation"]
  )
})


test_that("unnamed matrices cannot be selected by feature name", {
  scenarios <- matrix(
    c(-0.08, -0.03, 0.01, 0.04, 0.06),
    ncol = 1
  )

  model <- ffp_model(scenarios) |>
    ffp_prior(prior_uniform())

  expect_error(
    distribution_feature_values(model, "equity"),
    class = "ffp_error_unnamed_plot_features"
  )
})


# Histogram integration ---------------------------------------------------

test_that("histogram densities integrate to one for each available distribution", {
  fit <- make_distribution_plot_fit()

  pooled <- ffp_opinion_pooling(
    fit,
    confidence = 0.6
  )

  values <- distribution_feature_values(
    fit$model,
    "equity"
  )

  check_integrals <- function(object, expected) {
    histogram <- weighted_distribution_histograms(
      values = values,
      probabilities = ffp_probabilities(object),
      bins = 3L
    )

    areas <- histogram |>
      dplyr::group_by(distribution) |>
      dplyr::summarise(
        area = sum(density * width),
        .groups = "drop"
      )

    expect_identical(
      as.character(areas$distribution),
      expected
    )

    expect_equal(
      areas$area,
      rep(1, length(expected)),
      tolerance = 1e-8
    )
  }

  check_integrals(
    fit,
    c("prior", "full_confidence")
  )

  check_integrals(
    pooled,
    c("prior", "full_confidence", "posterior")
  )
})

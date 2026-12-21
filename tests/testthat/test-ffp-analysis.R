# Test fixtures -----------------------------------------------------------

analysis_test_data <- function() {
  tibble::tibble(
    date = as.Date("2025-01-01") + 0:3,
    stocks = c(0.02, -0.01, 0.03, -0.05),
    bonds = c(0.01, 0.02, -0.01, 0.03),
    stress = c(FALSE, FALSE, TRUE, TRUE)
  )
}


analysis_test_model <- function() {
  analysis_test_data() |>
    ffp_model() |>
    ffp_prior(prior_uniform())
}


analysis_test_fit <- function() {
  analysis_test_model() |>
    ffp_view(
      view_probability(stress, target = 0.75)
    ) |>
    ffp_fit()
}


analysis_test_pool <- function() {
  analysis_test_fit() |>
    ffp_opinion_pooling(confidence = 0.50)
}


# Model resolution --------------------------------------------------------

test_that("analysis_model supports all modeling stages", {
  model <- analysis_test_model()
  fit <- analysis_test_fit()
  pool <- analysis_test_pool()

  expect_identical(analysis_model(model), model)
  expect_identical(analysis_model(fit), fit$model)
  expect_identical(analysis_model(pool), pool$fit$model)
})


test_that("analysis_model rejects unsupported objects", {
  expect_error(
    analysis_model(data.frame(x = 1:4)),
    class = "ffp_error_invalid_analysis_object"
  )
})


# Probability resolution --------------------------------------------------

test_that("analysis probabilities preserve the distribution contract", {
  model <- analysis_test_model()
  fit <- analysis_test_fit()
  pool <- analysis_test_pool()

  prior <- analysis_probabilities(model)
  fitted <- analysis_probabilities(fit)
  pooled <- analysis_probabilities(pool)

  expected_names <- c(
    "prior",
    "full_confidence",
    "posterior"
  )

  expect_named(prior, expected_names)
  expect_named(fitted, expected_names)
  expect_named(pooled, expected_names)

  expect_equal(prior$prior, rep(0.25, 4))

  expect_true(all(is.na(prior$full_confidence)))
  expect_true(all(is.na(prior$posterior)))

  expect_true(all(is.na(fitted$posterior)))

  expect_equal(
    fitted$full_confidence,
    as.double(fit$posterior)
  )

  expect_equal(
    pooled$posterior,
    as.double(pool$posterior)
  )

  expect_type(prior$full_confidence, "double")
  expect_type(prior$posterior, "double")
})


test_that("analysis requires an explicitly assigned prior", {
  model <- ffp_model(analysis_test_data())

  expect_error(
    analysis_probabilities(model),
    class = "ffp_error_missing_prior"
  )
})


# Automatic feature selection ---------------------------------------------

test_that("empty expressions select numeric variables automatically", {
  model <- analysis_test_model()

  inputs <- prepare_analysis_inputs(
    x = model,
    expressions = rlang::quos(),
    type = "numeric"
  )

  expect_s3_class(inputs$features, "ffp_feature_set")

  expect_identical(
    inputs$features$names,
    c("stocks", "bonds")
  )

  expect_equal(
    feature_count(inputs$features),
    2L
  )

  expect_equal(
    feature_observation_count(inputs$features),
    4L
  )
})


test_that("empty expressions select logical variables automatically", {
  model <- analysis_test_model()

  inputs <- prepare_analysis_inputs(
    x = model,
    expressions = rlang::quos(),
    type = "logical"
  )

  expect_identical(
    inputs$features$names,
    "stress"
  )

  expect_identical(
    feature_column(inputs$features),
    analysis_test_data()$stress
  )
})


test_that("automatic selection rejects unavailable feature types", {
  model <- ffp_model(1:4) |>
    ffp_prior(prior_uniform())

  expect_error(
    prepare_analysis_inputs(
      x = model,
      expressions = rlang::quos(),
      type = "logical"
    ),
    class = "ffp_error_empty_analysis_features"
  )
})


# Expression evaluation ---------------------------------------------------

test_that("analysis supports named and unnamed expressions", {
  model <- analysis_test_model()
  data <- analysis_test_data()

  inputs <- prepare_analysis_inputs(
    x = model,
    expressions = rlang::quos(
      stocks,
      bonds,
      spread = stocks - bonds,
      balanced = 0.60 * stocks + 0.40 * bonds
    )
  )

  expect_identical(
    inputs$features$names,
    c("stocks", "bonds", "spread", "balanced")
  )

  expect_equal(
    feature_column(inputs$features, 3L),
    data$stocks - data$bonds
  )

  expect_equal(
    feature_column(inputs$features, 4L),
    0.60 * data$stocks + 0.40 * data$bonds
  )
})


test_that("unnamed expressions preserve their labels", {
  inputs <- prepare_analysis_inputs(
    x = analysis_test_model(),
    expressions = rlang::quos(
      stocks - bonds
    )
  )

  expect_identical(
    inputs$features$names,
    "stocks - bonds"
  )
})


test_that("analysis evaluates expressions in the original environment", {
  data <- analysis_test_data()
  model <- analysis_test_model()

  w <- 0.60
  benchmark <- c(0.01, 0.02, 0.01, 0.03)

  inputs <- prepare_analysis_inputs(
    x = model,
    expressions = rlang::quos(
      balanced = .env$w * .data$stocks +
        (1 - .env$w) * .data$bonds,
      excess = stocks - benchmark
    )
  )

  expect_equal(
    feature_column(inputs$features, 1L),
    w * data$stocks + (1 - w) * data$bonds
  )

  expect_equal(
    feature_column(inputs$features, 2L),
    data$stocks - benchmark
  )
})


test_that("scenario variables take precedence over external variables", {
  stocks <- rep(1, 4)

  inputs <- prepare_analysis_inputs(
    x = analysis_test_model(),
    expressions = rlang::quos(
      stocks,
      external = .env$stocks
    )
  )

  expect_equal(
    feature_column(inputs$features, 1L),
    analysis_test_data()$stocks
  )

  expect_equal(
    feature_column(inputs$features, 2L),
    stocks
  )
})


test_that("logical expressions can describe multiple events", {
  data <- analysis_test_data()

  inputs <- prepare_analysis_inputs(
    x = analysis_test_model(),
    expressions = rlang::quos(
      stock_loss = stocks < 0,
      joint_loss = stocks < 0 & bonds < 0,
      stress_loss = stress & stocks < 0
    ),
    type = "logical"
  )

  expect_identical(
    inputs$features$names,
    c("stock_loss", "joint_loss", "stress_loss")
  )

  expect_identical(
    feature_column(inputs$features, 1L),
    data$stocks < 0
  )

  expect_identical(
    feature_column(inputs$features, 2L),
    data$stocks < 0 & data$bonds < 0
  )

  expect_identical(
    feature_column(inputs$features, 3L),
    data$stress & data$stocks < 0
  )
})


# Multivariate expressions ------------------------------------------------

test_that("multivariate expressions preserve original column names", {
  assets <- analysis_test_data() |>
    dplyr::select(stocks, bonds)

  inputs <- prepare_analysis_inputs(
    x = analysis_test_model(),
    expressions = rlang::quos(
      assets,
      balanced = 0.60 * stocks + 0.40 * bonds
    )
  )

  expect_identical(
    inputs$features$names,
    c("stocks", "bonds", "balanced")
  )

  expect_equal(
    feature_column(inputs$features, 1L),
    assets$stocks
  )

  expect_equal(
    feature_column(inputs$features, 2L),
    assets$bonds
  )
})


test_that("named panels receive a common prefix", {
  assets <- analysis_test_data() |>
    dplyr::select(stocks, bonds)

  inputs <- prepare_analysis_inputs(
    x = analysis_test_model(),
    expressions = rlang::quos(
      assets = assets
    )
  )

  expect_identical(
    inputs$features$names,
    c("assets$stocks", "assets$bonds")
  )
})


test_that("unnamed matrices receive deterministic analysis labels", {
  panel <- matrix(1:8, nrow = 4)

  inputs <- prepare_analysis_inputs(
    x = analysis_test_model(),
    expressions = rlang::quos(panel)
  )

  expect_identical(
    inputs$features$names,
    c("variable_1", "variable_2")
  )
})


test_that("numeric vectors are supported by automatic selection", {
  model <- ffp_model(1:4) |>
    ffp_prior(prior_uniform())

  inputs <- prepare_analysis_inputs(
    x = model,
    expressions = rlang::quos()
  )

  expect_identical(inputs$features$names, "x")

  expect_equal(
    feature_column(inputs$features),
    1:4
  )
})


# Invalid expressions -----------------------------------------------------

test_that("unknown variables produce analysis-specific errors", {
  expect_error(
    prepare_analysis_inputs(
      x = analysis_test_model(),
      expressions = rlang::quos(unknown_asset)
    ),
    class = "ffp_error_invalid_analysis_expression"
  )
})


test_that("scalar expressions are rejected", {
  expect_error(
    prepare_analysis_inputs(
      x = analysis_test_model(),
      expressions = rlang::quos(mean(stocks))
    ),
    class = "ffp_error_invalid_analysis_features"
  )
})


test_that("incompatible external vectors are rejected", {
  external <- 1:3

  expect_error(
    prepare_analysis_inputs(
      x = analysis_test_model(),
      expressions = rlang::quos(external)
    ),
    class = "ffp_error_invalid_analysis_features"
  )
})


test_that("numeric utilities reject logical expressions", {
  expect_error(
    prepare_analysis_inputs(
      x = analysis_test_model(),
      expressions = rlang::quos(stocks > 0),
      type = "numeric"
    ),
    class = "ffp_error_invalid_analysis_type"
  )
})


test_that("probability utilities reject numeric expressions", {
  expect_error(
    prepare_analysis_inputs(
      x = analysis_test_model(),
      expressions = rlang::quos(stocks),
      type = "logical"
    ),
    class = "ffp_error_invalid_analysis_type"
  )
})


test_that("duplicate feature names are rejected", {
  expect_error(
    prepare_analysis_inputs(
      x = analysis_test_model(),
      expressions = rlang::quos(stocks, stocks)
    ),
    class = "ffp_error_duplicate_analysis_names"
  )
})


test_that("duplicate names across panels are rejected", {
  assets <- analysis_test_data() |>
    dplyr::select(stocks, bonds)

  expect_error(
    prepare_analysis_inputs(
      x = analysis_test_model(),
      expressions = rlang::quos(assets, stocks)
    ),
    class = "ffp_error_duplicate_analysis_names"
  )
})


test_that("non-finite numeric expressions are rejected", {
  expect_error(
    prepare_analysis_inputs(
      x = analysis_test_model(),
      expressions = rlang::quos(stocks / 0)
    ),
    class = "ffp_error_non_finite_analysis_features"
  )

  expect_error(
    prepare_analysis_inputs(
      x = analysis_test_model(),
      expressions = rlang::quos(stocks + NA_real_)
    ),
    class = "ffp_error_non_finite_analysis_features"
  )
})


test_that("logical expressions with missing observations are rejected", {
  expect_error(
    prepare_analysis_inputs(
      x = analysis_test_model(),
      expressions = rlang::quos(
        event = c(TRUE, FALSE, NA, TRUE)
      ),
      type = "logical"
    ),
    class = "ffp_error_non_finite_analysis_features"
  )
})


# Statistic construction --------------------------------------------------

test_that("analysis statistics preserve the wide output contract", {
  inputs <- prepare_analysis_inputs(
    x = analysis_test_pool(),
    expressions = rlang::quos(
      stocks,
      bonds,
      balanced = 0.60 * stocks + 0.40 * bonds
    )
  )

  result <- compute_analysis_statistic(
    inputs = inputs,
    estimator = reference_mean,
    statistic = "mean"
  )

  expect_s3_class(result, "ffp_mean")
  expect_s3_class(result, "ffp_statistic")
  expect_s3_class(result, "tbl_df")

  expect_named(
    result,
    c("variable", "prior", "full_confidence", "posterior")
  )

  expect_identical(
    result$variable,
    c("stocks", "bonds", "balanced")
  )

  expect_type(result$prior, "double")
  expect_type(result$full_confidence, "double")
  expect_type(result$posterior, "double")

  expect_identical(attr(result, "statistic"), "mean")
  expect_equal(attr(result, "n_scenarios"), 4L)
  expect_equal(attr(result, "confidence"), 0.50)
})


test_that("analysis statistics agree with direct weighted means", {
  pool <- analysis_test_pool()
  data <- analysis_test_data()

  inputs <- prepare_analysis_inputs(
    x = pool,
    expressions = rlang::quos(
      balanced = 0.60 * stocks + 0.40 * bonds
    )
  )

  result <- compute_analysis_statistic(
    inputs = inputs,
    estimator = reference_mean,
    statistic = "mean"
  )

  values <- 0.60 * data$stocks + 0.40 * data$bonds
  probabilities <- ffp_probabilities(pool)

  expect_equal(
    result$prior,
    stats::weighted.mean(values, probabilities$prior)
  )

  expect_equal(
    result$full_confidence,
    stats::weighted.mean(values, probabilities$full_confidence)
  )

  expect_equal(
    result$posterior,
    stats::weighted.mean(values, probabilities$posterior)
  )
})


test_that("unavailable distributions return NA_real_", {
  inputs <- prepare_analysis_inputs(
    x = analysis_test_model(),
    expressions = rlang::quos(stocks)
  )

  result <- compute_analysis_statistic(
    inputs = inputs,
    estimator = reference_mean,
    statistic = "mean"
  )

  expect_identical(result$full_confidence, NA_real_)
  expect_identical(result$posterior, NA_real_)

  inputs <- prepare_analysis_inputs(
    x = analysis_test_fit(),
    expressions = rlang::quos(stocks)
  )

  result <- compute_analysis_statistic(
    inputs = inputs,
    estimator = reference_mean,
    statistic = "mean"
  )

  expect_false(is.na(result$full_confidence))
  expect_identical(result$posterior, NA_real_)
})


test_that("analysis supports event probability estimators", {
  inputs <- prepare_analysis_inputs(
    x = analysis_test_pool(),
    expressions = rlang::quos(stress),
    type = "logical"
  )

  result <- compute_analysis_statistic(
    inputs = inputs,
    estimator = function(x, p) sum(p[x]),
    statistic = "probability"
  )

  expect_s3_class(result, "ffp_probability")

  expect_equal(result$prior, 0.50)
  expect_equal(result$full_confidence, 0.75, tolerance = 1e-7)
  expect_equal(result$posterior, 0.625, tolerance = 1e-7)
})


test_that("analysis supports existing variance and volatility estimators", {
  inputs <- prepare_analysis_inputs(
    x = analysis_test_pool(),
    expressions = rlang::quos(stocks, bonds)
  )

  variance <- compute_analysis_statistic(
    inputs = inputs,
    estimator = reference_variance,
    statistic = "variance"
  )

  volatility <- compute_analysis_statistic(
    inputs = inputs,
    estimator = reference_sd,
    statistic = "volatility"
  )

  expect_s3_class(variance, "ffp_variance")
  expect_s3_class(volatility, "ffp_volatility")

  expect_equal(variance$prior, volatility$prior^2)

  expect_equal(
    variance$full_confidence,
    volatility$full_confidence^2
  )

  expect_equal(
    variance$posterior,
    volatility$posterior^2
  )
})

# Error interpolation -----------------------------------------------------

test_that("ffp_abort evaluates messages in the calling environment", {
  local_error <- function() {
    invalid <- "credit_spread"

    ffp_abort(
      c(
        "Invalid scenario variable.",
        "x" = "Unexpected variable: {.val {invalid}}."
      ),
      class = "ffp_error_test_interpolation"
    )
  }

  expect_error(
    local_error(),
    regexp = "credit_spread",
    class = "ffp_error_test_interpolation"
  )
})


test_that("ffp_abort separates message evaluation from error attribution", {
  local_error <- function(call = rlang::caller_env()) {
    variable <- "stocks"
    expected <- 100L

    ffp_abort(
      c(
        "Invalid feature.",
        "x" = paste0(
          "Variable {.val {variable}} must contain ",
          "{.val {expected}} observations."
        )
      ),
      class = "ffp_error_test_interpolation",
      call = call
    )
  }

  expect_error(
    local_error(),
    regexp = "stocks",
    class = "ffp_error_test_interpolation"
  )
})

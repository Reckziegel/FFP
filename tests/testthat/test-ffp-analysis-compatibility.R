# Analysis compatibility fixtures -----------------------------------------

analysis_compatibility_fixture <- local({
  fixture <- NULL

  function() {
    if (is.null(fixture)) {
      model <- ffp_model(market_scenarios) |>
        ffp_prior(prior_uniform())

      fit <- model |>
        ffp_view(
          view_probability(credit_spread > 300, target = 0.30),
          view_mean(oil, target = 0.05)
        ) |>
        ffp_fit()

      confidence <- 0.70

      pool <- ffp_opinion_pooling(
        fit,
        confidence = confidence
      )

      fixture <<- list(
        model = model,
        fit = fit,
        pool = pool,
        confidence = confidence,
        probabilities = ffp_probabilities(pool),
        scenarios = market_scenarios
      )
    }

    fixture
  }
})


analysis_compatibility_distributions <- function() {
  c("prior", "full_confidence", "posterior")
}


analysis_compatibility_assets <- function() {
  c("stocks", "bonds", "oil")
}


analysis_compatibility_results <- function(x) {
  list(
    mean = ffp_mean(x, stocks, bonds, oil),
    probability = ffp_probability(
      x,
      equity_loss = stocks < 0,
      bond_loss = bonds < 0,
      joint_loss = stocks < 0 & bonds < 0
    ),
    variance = ffp_variance(x, stocks, bonds, oil),
    volatility = ffp_volatility(x, stocks, bonds, oil),
    covariance = ffp_covariance(x, stocks, bonds, oil),
    correlation = ffp_correlation(x, stocks, bonds, oil),
    quantile = ffp_quantile(
      x,
      stocks,
      bonds,
      oil,
      level = c(0.05, 0.50, 0.95)
    ),
    median = ffp_median(x, stocks, bonds, oil)
  )
}


analysis_compatibility_moments <- function(fixture) {
  list(
    prior = ffp_moments(
      fixture$scenarios,
      p = fixture$probabilities$prior,
      cols = c(stocks, bonds, oil)
    ),
    full_confidence = ffp_moments(
      fixture$fit,
      cols = c(stocks, bonds, oil)
    ),
    posterior = ffp_moments(
      fixture$pool,
      cols = c(stocks, bonds, oil)
    )
  )
}


# Shared output contract --------------------------------------------------

test_that("all analysis utilities share the same output structure", {
  fixture <- analysis_compatibility_fixture()

  results <- analysis_compatibility_results(fixture$pool)

  expected_columns <- c(
    "variable",
    "prior",
    "full_confidence",
    "posterior"
  )

  for (statistic in names(results)) {
    result <- results[[statistic]]

    expect_s3_class(result, paste0("ffp_", statistic))
    expect_s3_class(result, "ffp_statistic")
    expect_s3_class(result, "tbl_df")

    expect_named(result, expected_columns)

    expect_type(result$variable, "character")
    expect_type(result$prior, "double")
    expect_type(result$full_confidence, "double")
    expect_type(result$posterior, "double")

    expect_identical(attr(result, "statistic"), statistic)

    expect_equal(
      attr(result, "n_scenarios"),
      nrow(fixture$scenarios)
    )

    expect_equal(
      attr(result, "confidence"),
      fixture$confidence
    )

    expect_false(anyNA(result$variable))
    expect_true(all(nzchar(result$variable)))
    expect_equal(anyDuplicated(result$variable), 0L)
  }
})


test_that("all analysis utilities preserve the modeling stage", {
  fixture <- analysis_compatibility_fixture()

  model_results <- analysis_compatibility_results(fixture$model)
  fit_results <- analysis_compatibility_results(fixture$fit)
  pool_results <- analysis_compatibility_results(fixture$pool)

  for (statistic in names(model_results)) {
    model <- model_results[[statistic]]
    fit <- fit_results[[statistic]]
    pool <- pool_results[[statistic]]

    expect_identical(model$variable, fit$variable)
    expect_identical(fit$variable, pool$variable)

    expect_equal(model$prior, fit$prior)
    expect_equal(fit$prior, pool$prior)

    expect_equal(
      fit$full_confidence,
      pool$full_confidence
    )

    expect_identical(
      model$full_confidence,
      rep(NA_real_, nrow(model))
    )

    expect_identical(
      model$posterior,
      rep(NA_real_, nrow(model))
    )

    expect_identical(
      fit$posterior,
      rep(NA_real_, nrow(fit))
    )

    expect_false(anyNA(pool$prior))
    expect_false(anyNA(pool$full_confidence))
    expect_false(anyNA(pool$posterior))
  }
})


test_that("analysis utilities preserve the original scenario index", {
  fixture <- analysis_compatibility_fixture()

  objects <- list(
    fixture$model,
    fixture$fit,
    fixture$pool
  )

  for (object in objects) {
    before <- ffp_probabilities(object)

    invisible(analysis_compatibility_results(object))

    after <- ffp_probabilities(object)

    expect_identical(
      after$index,
      fixture$scenarios$date
    )

    expect_identical(before, after)
  }
})


# Compatibility with ffp_stats --------------------------------------------

test_that("ffp_mean agrees with ffp_stats", {
  fixture <- analysis_compatibility_fixture()

  means <- ffp_mean(fixture$pool)

  statistics <- ffp_stats(fixture$pool) |>
    tibble::as_tibble()

  for (distribution in analysis_compatibility_distributions()) {
    reference <- statistics[
      statistics$distribution == distribution,
    ]

    expect_identical(
      means$variable,
      reference$variable
    )

    expect_equal(
      means[[distribution]],
      reference$mean,
      tolerance = 1e-10
    )
  }
})


test_that("ffp_volatility agrees with ffp_stats", {
  fixture <- analysis_compatibility_fixture()

  volatility <- ffp_volatility(fixture$pool)

  statistics <- ffp_stats(fixture$pool) |>
    tibble::as_tibble()

  for (distribution in analysis_compatibility_distributions()) {
    reference <- statistics[
      statistics$distribution == distribution,
    ]

    expect_identical(
      volatility$variable,
      reference$variable
    )

    expect_equal(
      volatility[[distribution]],
      reference$sd,
      tolerance = 1e-10
    )
  }
})


test_that("ffp_variance agrees with squared standard deviations", {
  fixture <- analysis_compatibility_fixture()

  variance <- ffp_variance(fixture$pool)

  statistics <- ffp_stats(fixture$pool) |>
    tibble::as_tibble()

  for (distribution in analysis_compatibility_distributions()) {
    reference <- statistics[
      statistics$distribution == distribution,
    ]

    expect_equal(
      variance[[distribution]],
      reference$sd^2,
      tolerance = 1e-10
    )
  }
})


test_that("ffp_stats and analysis utilities agree for fitted models", {
  fixture <- analysis_compatibility_fixture()

  means <- ffp_mean(fixture$fit)
  volatility <- ffp_volatility(fixture$fit)

  statistics <- ffp_stats(fixture$fit) |>
    tibble::as_tibble()

  reference <- statistics[
    statistics$distribution == "full_confidence",
  ]

  expect_equal(
    means$full_confidence,
    reference$mean,
    tolerance = 1e-10
  )

  expect_equal(
    volatility$full_confidence,
    reference$sd,
    tolerance = 1e-10
  )

  expect_true(all(is.na(means$posterior)))
  expect_true(all(is.na(volatility$posterior)))
})


# Compatibility with ffp_moments ------------------------------------------

test_that("ffp_mean agrees with ffp_moments", {
  fixture <- analysis_compatibility_fixture()

  moments <- analysis_compatibility_moments(fixture)

  means <- ffp_mean(
    fixture$pool,
    stocks,
    bonds,
    oil
  )

  for (distribution in names(moments)) {
    reference <- moments[[distribution]]

    expect_identical(
      means$variable,
      names(reference$mu)
    )

    expect_equal(
      means[[distribution]],
      unname(reference$mu),
      tolerance = 1e-10
    )
  }
})


test_that("ffp_variance agrees with the covariance diagonal", {
  fixture <- analysis_compatibility_fixture()

  moments <- analysis_compatibility_moments(fixture)

  variance <- ffp_variance(
    fixture$pool,
    stocks,
    bonds,
    oil
  )

  for (distribution in names(moments)) {
    sigma <- moments[[distribution]]$sigma

    expect_equal(
      variance[[distribution]],
      unname(diag(sigma)),
      tolerance = 1e-10
    )
  }
})


test_that("ffp_volatility agrees with the covariance diagonal", {
  fixture <- analysis_compatibility_fixture()

  moments <- analysis_compatibility_moments(fixture)

  volatility <- ffp_volatility(
    fixture$pool,
    stocks,
    bonds,
    oil
  )

  for (distribution in names(moments)) {
    sigma <- moments[[distribution]]$sigma

    expect_equal(
      volatility[[distribution]],
      unname(sqrt(diag(sigma))),
      tolerance = 1e-10
    )
  }
})


test_that("ffp_covariance agrees with ffp_moments", {
  fixture <- analysis_compatibility_fixture()

  moments <- analysis_compatibility_moments(fixture)

  covariance <- ffp_covariance(
    fixture$pool,
    stocks,
    bonds,
    oil
  )

  for (distribution in names(moments)) {
    sigma <- moments[[distribution]]$sigma

    expected <- sigma[lower.tri(sigma, diag = TRUE)]

    expect_equal(
      covariance[[distribution]],
      expected,
      tolerance = 1e-10
    )
  }
})


test_that("ffp_correlation agrees with covariance standardization", {
  fixture <- analysis_compatibility_fixture()

  moments <- analysis_compatibility_moments(fixture)

  correlation <- ffp_correlation(
    fixture$pool,
    stocks,
    bonds,
    oil
  )

  for (distribution in names(moments)) {
    sigma <- moments[[distribution]]$sigma

    reference <- stats::cov2cor(sigma)

    expected <- reference[lower.tri(reference)]

    expect_equal(
      correlation[[distribution]],
      expected,
      tolerance = 1e-10
    )
  }
})


test_that("moment selection preserves the requested variable order", {
  fixture <- analysis_compatibility_fixture()

  moments <- ffp_moments(
    fixture$pool,
    cols = c(oil, bonds, stocks)
  )

  means <- ffp_mean(
    fixture$pool,
    oil,
    bonds,
    stocks
  )

  covariance <- ffp_covariance(
    fixture$pool,
    oil,
    bonds,
    stocks
  )

  expect_identical(
    names(moments$mu),
    means$variable
  )

  expect_equal(
    unname(moments$mu),
    means$posterior,
    tolerance = 1e-10
  )

  expect_equal(
    moments$sigma[lower.tri(moments$sigma, diag = TRUE)],
    covariance$posterior,
    tolerance = 1e-10
  )
})


# Independent numerical references ---------------------------------------

test_that("ffp_mean agrees with weighted.mean", {
  fixture <- analysis_compatibility_fixture()

  variables <- analysis_compatibility_assets()

  means <- ffp_mean(
    fixture$pool,
    stocks,
    bonds,
    oil
  )

  for (distribution in analysis_compatibility_distributions()) {
    probabilities <- fixture$probabilities[[distribution]]

    expected <- vapply(
      variables,
      function(variable) {
        stats::weighted.mean(
          fixture$scenarios[[variable]],
          w = probabilities
        )
      },
      numeric(1),
      USE.NAMES = FALSE
    )

    expect_equal(
      means[[distribution]],
      expected,
      tolerance = 1e-10
    )
  }
})


test_that("weighted second moments agree with stats cov.wt", {
  fixture <- analysis_compatibility_fixture()

  variables <- analysis_compatibility_assets()

  values <- as.matrix(
    fixture$scenarios[variables]
  )

  variance <- ffp_variance(fixture$pool, stocks, bonds, oil)
  volatility <- ffp_volatility(fixture$pool, stocks, bonds, oil)
  covariance <- ffp_covariance(fixture$pool, stocks, bonds, oil)
  correlation <- ffp_correlation(fixture$pool, stocks, bonds, oil)

  for (distribution in analysis_compatibility_distributions()) {
    reference <- stats::cov.wt(
      x = values,
      wt = fixture$probabilities[[distribution]],
      method = "ML",
      cor = TRUE
    )

    sigma <- reference$cov
    rho <- reference$cor

    expect_equal(
      variance[[distribution]],
      unname(diag(sigma)),
      tolerance = 1e-10
    )

    expect_equal(
      volatility[[distribution]],
      unname(sqrt(diag(sigma))),
      tolerance = 1e-10
    )

    expect_equal(
      covariance[[distribution]],
      sigma[lower.tri(sigma, diag = TRUE)],
      tolerance = 1e-10
    )

    expect_equal(
      correlation[[distribution]],
      rho[lower.tri(rho)],
      tolerance = 1e-10
    )
  }
})


# Compatibility with ffp_probabilities ------------------------------------

test_that("event probabilities agree with scenario probability aggregation", {
  fixture <- analysis_compatibility_fixture()

  events <- ffp_probability(
    fixture$pool,
    distress = credit_spread > 300,
    oil_shock = oil > 0.20,
    joint_loss = stocks < 0 & bonds < 0,
    portfolio_loss = 0.60 * stocks + 0.40 * bonds < -0.05
  )

  scenarios <- fixture$scenarios

  indicators <- cbind(
    distress = scenarios$credit_spread > 300,
    oil_shock = scenarios$oil > 0.20,
    joint_loss = scenarios$stocks < 0 & scenarios$bonds < 0,
    portfolio_loss = 0.60 * scenarios$stocks +
      0.40 * scenarios$bonds < -0.05
  )

  expect_identical(
    events$variable,
    colnames(indicators)
  )

  for (distribution in analysis_compatibility_distributions()) {
    probabilities <- fixture$probabilities[[distribution]]

    expected <- as.numeric(
      crossprod(probabilities, indicators)
    )

    expect_equal(
      events[[distribution]],
      expected,
      tolerance = 1e-10
    )
  }
})


test_that("event probabilities agree with indicator expectations", {
  fixture <- analysis_compatibility_fixture()

  probabilities <- ffp_probability(
    fixture$pool,
    distress = credit_spread > 300,
    loss = stocks < 0
  )

  expectations <- ffp_mean(
    fixture$pool,
    distress = as.numeric(credit_spread > 300),
    loss = as.numeric(stocks < 0)
  )

  for (distribution in analysis_compatibility_distributions()) {
    expect_equal(
      probabilities[[distribution]],
      expectations[[distribution]],
      tolerance = 1e-10
    )
  }
})


test_that("event probabilities satisfy inclusion-exclusion", {
  fixture <- analysis_compatibility_fixture()

  result <- ffp_probability(
    fixture$pool,
    first = stocks < 0,
    second = bonds < 0,
    intersection = stocks < 0 & bonds < 0,
    union = stocks < 0 | bonds < 0
  )

  for (distribution in analysis_compatibility_distributions()) {
    probabilities <- result[[distribution]]

    expect_equal(
      probabilities[4],
      probabilities[1] + probabilities[2] - probabilities[3],
      tolerance = 1e-10
    )
  }
})


test_that("complementary event probabilities sum to one", {
  fixture <- analysis_compatibility_fixture()

  result <- ffp_probability(
    fixture$pool,
    loss = stocks < 0,
    no_loss = stocks >= 0
  )

  for (distribution in analysis_compatibility_distributions()) {
    expect_equal(
      sum(result[[distribution]]),
      1,
      tolerance = 1e-10
    )
  }
})


# Compatibility with ffp_risk ---------------------------------------------

test_that("quantiles agree with the Value at Risk convention", {
  fixture <- analysis_compatibility_fixture()

  levels <- c(0.01, 0.05, 0.10, 0.25)

  for (level in levels) {
    quantiles <- ffp_quantile(
      fixture$pool,
      level = level
    )

    risk <- ffp_risk(
      fixture$pool,
      tail_prob = level
    ) |>
      tibble::as_tibble()

    for (distribution in analysis_compatibility_distributions()) {
      reference <- risk[
        risk$distribution == distribution,
      ]

      expected_labels <- paste0(
        "quantile(",
        reference$variable,
        ", ",
        format(
          level,
          trim = TRUE,
          scientific = FALSE,
          decimal.mark = "."
        ),
        ")"
      )

      expect_identical(
        quantiles$variable,
        expected_labels
      )

      expect_equal(
        quantiles[[distribution]],
        -reference$value_at_risk,
        tolerance = 1e-10
      )
    }
  }
})


test_that("median estimates agree with the 50 percent quantile", {
  fixture <- analysis_compatibility_fixture()

  objects <- list(
    fixture$model,
    fixture$fit,
    fixture$pool
  )

  for (object in objects) {
    medians <- ffp_median(object)
    quantiles <- ffp_quantile(object, level = 0.50)

    for (distribution in analysis_compatibility_distributions()) {
      expect_equal(
        medians[[distribution]],
        quantiles[[distribution]]
      )
    }
  }
})


test_that("quantiles satisfy empirical distribution inequalities", {
  fixture <- analysis_compatibility_fixture()

  levels <- c(0.01, 0.05, 0.25, 0.50, 0.75, 0.95, 0.99)

  quantiles <- ffp_quantile(
    fixture$pool,
    stocks,
    level = levels
  )

  stocks <- fixture$scenarios$stocks

  for (distribution in analysis_compatibility_distributions()) {
    probabilities <- fixture$probabilities[[distribution]]

    for (i in seq_along(levels)) {
      value <- quantiles[[distribution]][i]

      below <- sum(probabilities[stocks < value])
      at_or_below <- sum(probabilities[stocks <= value])

      expect_lte(below, levels[i] + 1e-12)
      expect_gte(at_or_below, levels[i] - 1e-12)
    }
  }
})


test_that("quantiles and event probabilities describe the same distribution", {
  fixture <- analysis_compatibility_fixture()

  level <- 0.05

  quantiles <- ffp_quantile(
    fixture$pool,
    stocks,
    level = level
  )

  for (distribution in analysis_compatibility_distributions()) {
    threshold <- quantiles[[distribution]]

    events <- ffp_probability(
      fixture$pool,
      below = stocks < .env$threshold,
      at_or_below = stocks <= .env$threshold
    )

    expect_lte(events[[distribution]][1], level + 1e-12)
    expect_gte(events[[distribution]][2], level - 1e-12)
  }
})


# Confidence endpoints ----------------------------------------------------

test_that("zero confidence recovers every prior statistic", {
  fixture <- analysis_compatibility_fixture()

  pool <- ffp_opinion_pooling(
    fixture$fit,
    confidence = 0
  )

  results <- analysis_compatibility_results(pool)

  for (statistic in names(results)) {
    result <- results[[statistic]]

    expect_equal(
      result$posterior,
      result$prior,
      tolerance = 1e-10
    )

    expect_equal(attr(result, "confidence"), 0)
  }
})


test_that("full confidence recovers every fitted statistic", {
  fixture <- analysis_compatibility_fixture()

  pool <- ffp_opinion_pooling(
    fixture$fit,
    confidence = 1
  )

  results <- analysis_compatibility_results(pool)

  for (statistic in names(results)) {
    result <- results[[statistic]]

    expect_equal(
      result$posterior,
      result$full_confidence,
      tolerance = 1e-10
    )

    expect_equal(attr(result, "confidence"), 1)
  }
})


test_that("confidence changes preserve prior and full-confidence statistics", {
  fixture <- analysis_compatibility_fixture()

  low <- ffp_opinion_pooling(
    fixture$fit,
    confidence = 0.20
  )

  high <- ffp_opinion_pooling(
    fixture$fit,
    confidence = 0.80
  )

  low_results <- analysis_compatibility_results(low)
  high_results <- analysis_compatibility_results(high)

  for (statistic in names(low_results)) {
    first <- low_results[[statistic]]
    second <- high_results[[statistic]]

    expect_identical(first$variable, second$variable)
    expect_equal(first$prior, second$prior)

    expect_equal(
      first$full_confidence,
      second$full_confidence
    )
  }
})


# Opinion pooling identities ----------------------------------------------

test_that("posterior expectations are linear in confidence", {
  fixture <- analysis_compatibility_fixture()

  confidence_levels <- c(0.10, 0.25, 0.50, 0.75, 0.90)

  for (confidence in confidence_levels) {
    pool <- ffp_opinion_pooling(
      fixture$fit,
      confidence = confidence
    )

    means <- ffp_mean(
      pool,
      stocks,
      bonds,
      oil,
      portfolio = 0.60 * stocks + 0.40 * bonds
    )

    expected <- (1 - confidence) * means$prior +
      confidence * means$full_confidence

    expect_equal(
      means$posterior,
      expected,
      tolerance = 1e-10
    )
  }
})


test_that("posterior event probabilities are linear in confidence", {
  fixture <- analysis_compatibility_fixture()

  confidence_levels <- c(0.10, 0.25, 0.50, 0.75, 0.90)

  for (confidence in confidence_levels) {
    pool <- ffp_opinion_pooling(
      fixture$fit,
      confidence = confidence
    )

    events <- ffp_probability(
      pool,
      distress = credit_spread > 300,
      supply_shock = oil > 0.20,
      joint_loss = stocks < 0 & bonds < 0
    )

    expected <- (1 - confidence) * events$prior +
      confidence * events$full_confidence

    expect_equal(
      events$posterior,
      expected,
      tolerance = 1e-10
    )
  }
})


test_that("posterior covariance satisfies the total covariance identity", {
  fixture <- analysis_compatibility_fixture()

  moments <- analysis_compatibility_moments(fixture)

  confidence <- fixture$confidence

  prior <- moments$prior
  full <- moments$full_confidence
  posterior <- moments$posterior

  difference <- prior$mu - full$mu

  within_covariance <- (1 - confidence) * prior$sigma +
    confidence * full$sigma

  between_covariance <- confidence * (1 - confidence) *
    tcrossprod(difference)

  expected <- within_covariance + between_covariance

  expect_equal(
    unname(posterior$sigma),
    unname(expected),
    tolerance = 1e-10
  )

  covariance <- ffp_covariance(
    fixture$pool,
    stocks,
    bonds,
    oil
  )

  expect_equal(
    covariance$posterior,
    expected[lower.tri(expected, diag = TRUE)],
    tolerance = 1e-10
  )
})


test_that("posterior variances include between-distribution dispersion", {
  fixture <- analysis_compatibility_fixture()

  confidence <- fixture$confidence

  means <- ffp_mean(
    fixture$pool,
    stocks,
    bonds,
    oil
  )

  variances <- ffp_variance(
    fixture$pool,
    stocks,
    bonds,
    oil
  )

  within_variance <- (1 - confidence) * variances$prior +
    confidence * variances$full_confidence

  between_variance <- confidence * (1 - confidence) *
    (means$prior - means$full_confidence)^2

  expect_equal(
    variances$posterior,
    within_variance + between_variance,
    tolerance = 1e-10
  )

  expect_true(
    all(variances$posterior >= within_variance - 1e-12)
  )
})


# Portfolio identities ----------------------------------------------------

test_that("portfolio means agree with matrix multiplication", {
  fixture <- analysis_compatibility_fixture()

  moments <- analysis_compatibility_moments(fixture)

  weights <- c(0.50, 0.40, 0.10)

  portfolio <- ffp_mean(
    fixture$pool,
    diversified = 0.50 * stocks + 0.40 * bonds + 0.10 * oil
  )

  for (distribution in names(moments)) {
    mu <- moments[[distribution]]$mu

    expected <- as.numeric(crossprod(weights, mu))

    expect_equal(
      portfolio[[distribution]],
      expected,
      tolerance = 1e-10
    )
  }
})


test_that("portfolio variance agrees with the covariance quadratic form", {
  fixture <- analysis_compatibility_fixture()

  moments <- analysis_compatibility_moments(fixture)

  weights <- c(0.50, 0.40, 0.10)

  variance <- ffp_variance(
    fixture$pool,
    diversified = 0.50 * stocks + 0.40 * bonds + 0.10 * oil
  )

  volatility <- ffp_volatility(
    fixture$pool,
    diversified = 0.50 * stocks + 0.40 * bonds + 0.10 * oil
  )

  for (distribution in names(moments)) {
    sigma <- moments[[distribution]]$sigma

    expected <- as.numeric(
      crossprod(weights, sigma %*% weights)
    )

    expect_equal(
      variance[[distribution]],
      expected,
      tolerance = 1e-10
    )

    expect_equal(
      volatility[[distribution]],
      sqrt(expected),
      tolerance = 1e-10
    )
  }
})


test_that("portfolio covariance agrees with matrix multiplication", {
  fixture <- analysis_compatibility_fixture()

  moments <- analysis_compatibility_moments(fixture)

  first_weights <- c(0.60, 0.40, 0.00)
  second_weights <- c(0.50, 0.40, 0.10)

  result <- ffp_covariance(
    fixture$pool,
    traditional = 0.60 * stocks + 0.40 * bonds,
    diversified = 0.50 * stocks + 0.40 * bonds + 0.10 * oil
  )

  for (distribution in names(moments)) {
    sigma <- moments[[distribution]]$sigma

    expected <- as.numeric(
      crossprod(
        first_weights,
        sigma %*% second_weights
      )
    )

    expect_equal(
      result[[distribution]][2],
      expected,
      tolerance = 1e-10
    )
  }
})


test_that("portfolio correlations agree with matrix standardization", {
  fixture <- analysis_compatibility_fixture()

  moments <- analysis_compatibility_moments(fixture)

  weights <- cbind(
    traditional = c(0.60, 0.40, 0.00),
    diversified = c(0.50, 0.40, 0.10)
  )

  result <- ffp_correlation(
    fixture$pool,
    traditional = 0.60 * stocks + 0.40 * bonds,
    diversified = 0.50 * stocks + 0.40 * bonds + 0.10 * oil
  )

  for (distribution in names(moments)) {
    sigma <- moments[[distribution]]$sigma

    portfolio_covariance <- crossprod(
      weights,
      sigma %*% weights
    )

    expected <- stats::cov2cor(portfolio_covariance)[1, 2]

    expect_equal(
      result[[distribution]],
      unname(expected),
      tolerance = 1e-10
    )
  }
})


# Scenario support and invariance -----------------------------------------

test_that("zero-probability scenarios do not affect analysis results", {
  scenarios <- tibble::tibble(
    stocks = c(-0.08, -0.02, 0.04, 0.10, 0.90),
    bonds = c(0.03, 0.02, -0.01, 0.01, -0.80),
    oil = c(0.20, -0.10, 0.05, 0.15, 1.50)
  )

  probabilities <- c(0.10, 0.20, 0.30, 0.40, 0)

  full_model <- ffp_model(scenarios) |>
    ffp_prior(prior_custom(probabilities))

  reduced_model <- ffp_model(scenarios[1:4, ]) |>
    ffp_prior(prior_custom(probabilities[1:4]))

  full <- analysis_compatibility_results(full_model)
  reduced <- analysis_compatibility_results(reduced_model)

  for (statistic in names(full)) {
    expect_identical(
      full[[statistic]]$variable,
      reduced[[statistic]]$variable
    )

    expect_equal(
      full[[statistic]]$prior,
      reduced[[statistic]]$prior,
      tolerance = 1e-10
    )
  }
})


test_that("analysis results are invariant to scenario permutations", {
  scenarios <- tibble::tibble(
    stocks = c(-0.08, -0.02, 0.04, 0.10, 0.15),
    bonds = c(0.03, 0.02, -0.01, 0.01, -0.03),
    oil = c(0.20, -0.10, 0.05, 0.15, 0.25)
  )

  probabilities <- c(0.10, 0.15, 0.20, 0.25, 0.30)
  permutation <- c(3, 5, 1, 4, 2)

  original_model <- ffp_model(scenarios) |>
    ffp_prior(prior_custom(probabilities))

  reordered_model <- ffp_model(scenarios[permutation, ]) |>
    ffp_prior(prior_custom(probabilities[permutation]))

  original <- analysis_compatibility_results(original_model)
  reordered <- analysis_compatibility_results(reordered_model)

  for (statistic in names(original)) {
    expect_equal(
      original[[statistic]]$prior,
      reordered[[statistic]]$prior,
      tolerance = 1e-10
    )
  }
})


test_that("splitting scenario probability preserves distributional statistics", {
  scenarios <- tibble::tibble(
    stocks = c(-0.08, -0.02, 0.04, 0.10),
    bonds = c(0.03, 0.02, -0.01, 0.01),
    oil = c(0.20, -0.10, 0.05, 0.15)
  )

  original_model <- ffp_model(scenarios) |>
    ffp_prior(
      prior_custom(c(0.10, 0.20, 0.30, 0.40))
    )

  expanded_scenarios <- scenarios[c(1, 2, 3, 4, 4), ]

  expanded_model <- ffp_model(expanded_scenarios) |>
    ffp_prior(
      prior_custom(c(0.10, 0.20, 0.30, 0.15, 0.25))
    )

  original <- analysis_compatibility_results(original_model)
  expanded <- analysis_compatibility_results(expanded_model)

  for (statistic in names(original)) {
    expect_equal(
      original[[statistic]]$prior,
      expanded[[statistic]]$prior,
      tolerance = 1e-10
    )
  }
})


# Scenario representation -------------------------------------------------

test_that("matrix and tibble inputs produce equivalent statistics", {
  fixture <- analysis_compatibility_fixture()

  variables <- analysis_compatibility_assets()

  scenarios <- fixture$scenarios[variables]
  probabilities <- fixture$probabilities$posterior

  tibble_model <- ffp_model(scenarios) |>
    ffp_prior(prior_custom(probabilities))

  matrix_model <- ffp_model(as.matrix(scenarios)) |>
    ffp_prior(prior_custom(probabilities))

  tibble_results <- analysis_compatibility_results(tibble_model)
  matrix_results <- analysis_compatibility_results(matrix_model)

  for (statistic in names(tibble_results)) {
    expect_identical(
      tibble_results[[statistic]]$variable,
      matrix_results[[statistic]]$variable
    )

    expect_equal(
      tibble_results[[statistic]]$prior,
      matrix_results[[statistic]]$prior,
      tolerance = 1e-10
    )
  }
})


test_that("posterior probabilities reproduce the same distribution as a custom prior", {
  fixture <- analysis_compatibility_fixture()

  model <- ffp_model(fixture$scenarios) |>
    ffp_prior(
      prior_custom(fixture$probabilities$posterior)
    )

  original <- analysis_compatibility_results(fixture$pool)
  reconstructed <- analysis_compatibility_results(model)

  for (statistic in names(original)) {
    expect_identical(
      original[[statistic]]$variable,
      reconstructed[[statistic]]$variable
    )

    expect_equal(
      original[[statistic]]$posterior,
      reconstructed[[statistic]]$prior,
      tolerance = 1e-10
    )
  }
})


# Tidy evaluation ---------------------------------------------------------

test_that("analysis utilities support expression injection", {
  fixture <- analysis_compatibility_fixture()

  variables <- rlang::syms(
    c("stocks", "bonds", "oil")
  )

  injected <- ffp_mean(
    fixture$pool,
    !!!variables
  )

  explicit <- ffp_mean(
    fixture$pool,
    stocks,
    bonds,
    oil
  )

  expect_equal(injected, explicit)
})


test_that("analysis utilities support dynamic expression names", {
  fixture <- analysis_compatibility_fixture()

  portfolio_name <- "balanced"

  dynamic <- ffp_mean(
    fixture$pool,
    "{portfolio_name}" := 0.60 * stocks + 0.40 * bonds
  )

  explicit <- ffp_mean(
    fixture$pool,
    balanced = 0.60 * stocks + 0.40 * bonds
  )

  expect_equal(dynamic, explicit)
})


test_that("analysis utilities support forwarding expressions", {
  fixture <- analysis_compatibility_fixture()

  portfolio_volatility <- function(object, portfolio) {
    ffp_volatility(
      object,
      portfolio = {{ portfolio }}
    )
  }

  forwarded <- portfolio_volatility(
    fixture$pool,
    0.60 * stocks + 0.40 * bonds
  )

  explicit <- ffp_volatility(
    fixture$pool,
    portfolio = 0.60 * stocks + 0.40 * bonds
  )

  expect_equal(forwarded, explicit)
})


test_that("analysis utilities distinguish data and environment variables", {
  fixture <- analysis_compatibility_fixture()

  stocks <- 0.60
  bonds <- 0.40

  result <- ffp_mean(
    fixture$pool,
    portfolio = .env$stocks * .data$stocks +
      .env$bonds * .data$bonds
  )

  expected <- ffp_mean(
    fixture$pool,
    portfolio = 0.60 * stocks + 0.40 * bonds
  )

  expect_equal(result, expected)
})

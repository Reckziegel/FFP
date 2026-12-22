# Dataset structure -------------------------------------------------------

test_that("market_scenarios has the expected structure", {
  expect_s3_class(market_scenarios, "tbl_df")

  expect_equal(nrow(market_scenarios), 360)
  expect_equal(ncol(market_scenarios), 6)

  expect_named(
    market_scenarios,
    c(
      "date",
      "stocks",
      "bonds",
      "oil",
      "inflation",
      "credit_spread"
    )
  )
})


test_that("market_scenarios contains a complete monthly index", {
  expected_dates <- seq.Date(
    from = as.Date("1995-01-01"),
    to = as.Date("2024-12-01"),
    by = "month"
  )

  expect_s3_class(market_scenarios$date, "Date")

  expect_identical(
    market_scenarios$date,
    expected_dates
  )

  expect_false(anyDuplicated(market_scenarios$date) > 0L)
})


test_that("market_scenarios contains finite numeric variables", {
  variables <- market_scenarios[-1]

  expect_true(
    all(vapply(variables, is.double, logical(1)))
  )

  expect_true(
    all(vapply(
      variables,
      function(x) all(is.finite(x)),
      logical(1)
    ))
  )

  expect_false(anyNA(market_scenarios))
})


test_that("market_scenarios contains valid simple returns", {
  expect_true(all(market_scenarios$stocks > -1))
  expect_true(all(market_scenarios$bonds > -1))
  expect_true(all(market_scenarios$oil > -1))
  expect_true(all(market_scenarios$inflation > -1))
})


test_that("market_scenarios contains positive credit spreads", {
  expect_true(all(market_scenarios$credit_spread > 0))
})


# Economic properties -----------------------------------------------------

test_that("credit spreads exhibit persistent dynamics", {
  spreads <- market_scenarios$credit_spread

  persistence <- stats::cor(
    spreads[-length(spreads)],
    spreads[-1]
  )

  expect_gt(persistence, 0.75)
  expect_lt(persistence, 1)
})


test_that("inflation exhibits persistent dynamics", {
  inflation <- market_scenarios$inflation

  persistence <- stats::cor(
    inflation[-length(inflation)],
    inflation[-1]
  )

  expect_gt(persistence, 0.70)
  expect_lt(persistence, 1)
})


test_that("financial distress scenarios have sufficient support", {
  distress <- market_scenarios$credit_spread > 300

  expect_gt(sum(distress), 15)
  expect_lt(mean(distress), 0.30)
})


test_that("oil supply shock scenarios have sufficient support", {
  oil_shock <- market_scenarios$oil > 0.20

  expect_gt(sum(oil_shock), 10)
  expect_lt(mean(oil_shock), 0.20)
})


test_that("credit distress and oil shocks capture distinct regimes", {
  distress <- market_scenarios$credit_spread > 300
  oil_shock <- market_scenarios$oil > 0.20

  expect_true(any(distress & oil_shock))
  expect_true(any(distress & !oil_shock))
  expect_true(any(!distress & oil_shock))
  expect_true(any(!distress & !oil_shock))

  overlap <- sum(distress & oil_shock) /
    min(sum(distress), sum(oil_shock))

  expect_lt(overlap, 0.50)
})


test_that("the simulated assets exhibit distinct risk profiles", {
  equity_volatility <- stats::sd(market_scenarios$stocks)
  bond_volatility <- stats::sd(market_scenarios$bonds)
  oil_volatility <- stats::sd(market_scenarios$oil)

  expect_gt(equity_volatility, bond_volatility)
  expect_gt(oil_volatility, equity_volatility)
})


# Model integration -------------------------------------------------------

test_that("ffp_model recognizes the market scenario index", {
  model <- ffp_model(market_scenarios)

  expect_s3_class(model, "ffp_model")

  expect_identical(
    model$metadata$index,
    market_scenarios$date
  )
})


test_that("ffp_probabilities preserves the monthly scenario index", {
  model <- ffp_model(market_scenarios) |>
    ffp_prior(prior_uniform())

  probabilities <- ffp_probabilities(model)

  expect_equal(nrow(probabilities), 360)

  expect_identical(
    probabilities$index,
    market_scenarios$date
  )

  expect_false(anyNA(probabilities$index))

  expect_equal(
    probabilities$prior,
    rep(1 / 360, 360)
  )
})


test_that("analysis utilities exclude the date index", {
  model <- ffp_model(market_scenarios) |>
    ffp_prior(prior_uniform())

  result <- ffp_mean(model)

  expect_identical(
    result$variable,
    c(
      "stocks",
      "bonds",
      "oil",
      "inflation",
      "credit_spread"
    )
  )

  expect_equal(nrow(result), 5)
})


test_that("event probabilities agree with empirical frequencies", {
  model <- ffp_model(market_scenarios) |>
    ffp_prior(prior_uniform())

  result <- ffp_probability(
    model,
    distress = credit_spread > 300,
    oil_shock = oil > 0.20
  )

  expected <- c(
    mean(market_scenarios$credit_spread > 300),
    mean(market_scenarios$oil > 0.20)
  )

  expect_equal(result$prior, expected)
})


# Entropy Pooling integration ---------------------------------------------

test_that("market_scenarios supports a credit distress view", {
  fit <- ffp_model(market_scenarios) |>
    ffp_prior(prior_uniform()) |>
    ffp_view(
      view_probability(credit_spread > 300, target = 0.30)
    ) |>
    ffp_fit()

  result <- ffp_probability(
    fit,
    distress = credit_spread > 300
  )

  expect_s3_class(fit, "ffp_fit")

  expect_equal(
    result$full_confidence,
    0.30,
    tolerance = 1e-7
  )

  expect_lt(result$prior, result$full_confidence)
})


test_that("market_scenarios supports simultaneous economic views", {
  fit <- ffp_model(market_scenarios) |>
    ffp_prior(prior_uniform()) |>
    ffp_view(
      view_probability(credit_spread > 300, target = 0.30),
      view_mean(oil, target = 0.05)
    ) |>
    ffp_fit()

  distress <- ffp_probability(
    fit,
    distress = credit_spread > 300
  )

  oil_return <- ffp_mean(fit, oil)

  expect_equal(
    distress$full_confidence,
    0.30,
    tolerance = 1e-7
  )

  expect_equal(
    oil_return$full_confidence,
    0.05,
    tolerance = 1e-7
  )

  probabilities <- ffp_probabilities(fit)

  expect_equal(
    sum(probabilities$full_confidence),
    1,
    tolerance = 1e-10
  )

  expect_true(all(probabilities$full_confidence >= 0))
})


test_that("economic views alter stock-bond dependence", {
  model <- ffp_model(market_scenarios) |>
    ffp_prior(prior_uniform())

  credit_fit <- model |>
    ffp_view(
      view_probability(credit_spread > 300, target = 0.30)
    ) |>
    ffp_fit()

  combined_fit <- model |>
    ffp_view(
      view_probability(credit_spread > 300, target = 0.30),
      view_mean(oil, target = 0.05)
    ) |>
    ffp_fit()

  credit <- ffp_correlation(credit_fit, stocks, bonds)
  combined <- ffp_correlation(combined_fit, stocks, bonds)

  expect_lt(
    credit$full_confidence,
    credit$prior
  )

  expect_gt(
    combined$full_confidence,
    credit$full_confidence
  )
})


test_that("market_scenarios supports partial confidence pooling", {
  pool <- ffp_model(market_scenarios) |>
    ffp_prior(prior_uniform()) |>
    ffp_view(
      view_probability(credit_spread > 300, target = 0.30),
      view_mean(oil, target = 0.05)
    ) |>
    ffp_fit() |>
    ffp_opinion_pooling(confidence = 0.70)

  result <- ffp_mean(pool, oil)

  expected <- 0.30 * result$prior +
    0.70 * result$full_confidence

  expect_equal(
    result$posterior,
    expected,
    tolerance = 1e-7
  )
})


# Portfolio analysis ------------------------------------------------------

test_that("market_scenarios supports dynamic portfolio expressions", {
  model <- ffp_model(market_scenarios) |>
    ffp_prior(prior_uniform())

  result <- ffp_mean(
    model,
    balanced = 0.60 * stocks + 0.40 * bonds
  )

  expected <- mean(
    0.60 * market_scenarios$stocks +
      0.40 * market_scenarios$bonds
  )

  expect_identical(result$variable, "balanced")
  expect_equal(result$prior, expected)
})


test_that("market_scenarios supports portfolio moment selection", {
  moments <- ffp_moments(
    market_scenarios,
    cols = c(stocks, bonds)
  )

  expect_equal(length(moments$mu), 2)

  expect_equal(
    dim(moments$sigma),
    c(2, 2)
  )

  expect_identical(
    colnames(moments$sigma),
    c("stocks", "bonds")
  )
})

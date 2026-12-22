# Test fixtures -----------------------------------------------------------

make_statistic_test_model <- function() {
  ffp_model(market_scenarios) |>
    ffp_prior(prior_uniform())
}


make_statistic_test_pool <- function() {
  make_statistic_test_model() |>
    ffp_view(
      view_probability(credit_spread > 300, target = 0.30)
    ) |>
    ffp_fit() |>
    ffp_opinion_pooling(confidence = 0.70)
}


expect_conventional_statistic_tibble <- function(x) {
  expect_s3_class(x, "tbl_df")

  expect_identical(
    class(x),
    c("tbl_df", "tbl", "data.frame")
  )

  expect_false(inherits(x, "ffp_statistic"))

  expect_null(attr(x, "statistic"))
  expect_null(attr(x, "n_scenarios"))
  expect_null(attr(x, "confidence"))
  expect_null(attr(x, "level"))
}


# Class hierarchy ---------------------------------------------------------

test_that("analysis utilities inherit from ffp_statistic", {
  model <- make_statistic_test_model()

  results <- list(
    mean = ffp_mean(model, stocks),
    probability = ffp_probability(model, loss = stocks < 0),
    variance = ffp_variance(model, stocks),
    volatility = ffp_volatility(model, stocks),
    covariance = ffp_covariance(model, stocks, bonds),
    correlation = ffp_correlation(model, stocks, bonds),
    quantile = ffp_quantile(model, stocks, level = 0.05),
    median = ffp_median(model, stocks)
  )

  for (statistic in names(results)) {
    result <- results[[statistic]]

    expect_identical(
      class(result),
      c(
        paste0("ffp_", statistic),
        "ffp_statistic",
        "tbl_df",
        "tbl",
        "data.frame"
      )
    )
  }
})


# Tibble conversion -------------------------------------------------------

test_that("as_tibble converts all analysis statistics to conventional tibbles", {
  pool <- make_statistic_test_pool()

  results <- list(
    ffp_mean(pool, stocks, bonds),
    ffp_probability(pool, loss = stocks < 0),
    ffp_variance(pool, stocks, bonds),
    ffp_volatility(pool, stocks, bonds),
    ffp_covariance(pool, stocks, bonds),
    ffp_correlation(pool, stocks, bonds),
    ffp_quantile(pool, stocks, level = c(0.05, 0.95)),
    ffp_median(pool, stocks, bonds)
  )

  for (result in results) {
    converted <- tibble::as_tibble(result)

    expect_conventional_statistic_tibble(converted)

    expect_identical(names(converted), names(result))
    expect_equal(nrow(converted), nrow(result))

    expect_identical(converted$variable, result$variable)
    expect_identical(converted$prior, result$prior)

    expect_identical(
      converted$full_confidence,
      result$full_confidence
    )

    expect_identical(converted$posterior, result$posterior)
  }
})


test_that("as_tibble preserves unavailable distributions", {
  model <- make_statistic_test_model()

  result <- ffp_mean(model, stocks, bonds)

  converted <- tibble::as_tibble(result)

  expect_conventional_statistic_tibble(converted)

  expect_identical(
    converted$full_confidence,
    rep(NA_real_, 2)
  )

  expect_identical(
    converted$posterior,
    rep(NA_real_, 2)
  )
})


test_that("as_tibble leaves the original statistic unchanged", {
  pool <- make_statistic_test_pool()

  result <- ffp_quantile(
    pool,
    stocks,
    level = c(0.05, 0.50, 0.95)
  )

  original <- result

  converted <- tibble::as_tibble(result)

  expect_identical(result, original)

  expect_s3_class(result, "ffp_quantile")
  expect_s3_class(result, "ffp_statistic")

  expect_identical(
    attr(result, "level"),
    c(0.05, 0.50, 0.95)
  )

  expect_equal(attr(result, "confidence"), 0.70)

  expect_conventional_statistic_tibble(converted)
})


# Base subsetting ---------------------------------------------------------

test_that("row subsetting returns a conventional tibble", {
  model <- make_statistic_test_model()

  result <- ffp_mean(model, stocks, bonds, oil)

  subset <- result[1, ]

  expect_conventional_statistic_tibble(subset)

  expect_equal(nrow(subset), 1)
  expect_identical(subset$variable, "stocks")

  expect_equal(
    subset,
    tibble::as_tibble(result)[1, ]
  )
})


test_that("column subsetting returns a conventional tibble", {
  model <- make_statistic_test_model()

  result <- ffp_mean(model, stocks, bonds)

  subset <- result[c("variable", "prior")]

  expect_conventional_statistic_tibble(subset)

  expect_named(
    subset,
    c("variable", "prior")
  )

  expect_identical(subset$prior, result$prior)
})


test_that("single-column subsetting preserves tibble behavior", {
  model <- make_statistic_test_model()

  result <- ffp_volatility(model, stocks, bonds)

  subset <- result["prior"]

  expect_conventional_statistic_tibble(subset)

  expect_equal(ncol(subset), 1)
  expect_equal(nrow(subset), 2)

  expect_identical(subset$prior, result$prior)
})


test_that("empty row subsets preserve the table structure", {
  model <- make_statistic_test_model()

  result <- ffp_mean(model, stocks, bonds)

  subset <- result[0, ]

  expect_conventional_statistic_tibble(subset)

  expect_equal(nrow(subset), 0)
  expect_identical(names(subset), names(result))
})


test_that("vector extraction preserves ordinary column behavior", {
  model <- make_statistic_test_model()

  result <- ffp_mean(model, stocks, bonds)

  expect_type(result$prior, "double")
  expect_type(result[["prior"]], "double")

  expect_identical(
    result$prior,
    result[["prior"]]
  )
})


# Column renaming ---------------------------------------------------------

test_that("base column renaming removes statistic-specific metadata", {
  model <- make_statistic_test_model()

  result <- ffp_mean(model, stocks, bonds)

  original_prior <- result$prior

  names(result) <- c(
    "asset",
    "expected_return",
    "full_confidence",
    "posterior"
  )

  expect_conventional_statistic_tibble(result)

  expect_identical(
    result$expected_return,
    original_prior
  )
})


# dplyr integration -------------------------------------------------------

test_that("dplyr filter returns a conventional tibble", {
  model <- make_statistic_test_model()

  result <- ffp_mean(model, stocks, bonds, oil)

  filtered <- dplyr::filter(
    result,
    variable == "stocks"
  )

  expect_conventional_statistic_tibble(filtered)

  expect_equal(nrow(filtered), 1)
  expect_identical(filtered$variable, "stocks")

  expect_identical(
    filtered$prior,
    result$prior[1]
  )
})


test_that("dplyr select returns a conventional tibble", {
  pool <- make_statistic_test_pool()

  result <- ffp_volatility(pool, stocks, bonds)

  selected <- dplyr::select(
    result,
    variable,
    posterior
  )

  expect_conventional_statistic_tibble(selected)

  expect_named(
    selected,
    c("variable", "posterior")
  )

  expect_identical(
    selected$posterior,
    result$posterior
  )
})


test_that("dplyr mutate returns a conventional tibble", {
  pool <- make_statistic_test_pool()

  result <- ffp_mean(pool, stocks, bonds)

  transformed <- dplyr::mutate(
    result,
    change = posterior - prior
  )

  expect_conventional_statistic_tibble(transformed)

  expect_equal(
    transformed$change,
    result$posterior - result$prior
  )

  expect_equal(ncol(transformed), 5)
})


test_that("dplyr rename returns a conventional tibble", {
  model <- make_statistic_test_model()

  result <- ffp_variance(model, stocks, bonds)

  renamed <- dplyr::rename(
    result,
    asset = variable,
    prior_variance = prior
  )

  expect_conventional_statistic_tibble(renamed)

  expect_identical(
    renamed$asset,
    result$variable
  )

  expect_identical(
    renamed$prior_variance,
    result$prior
  )
})


test_that("dplyr arrange returns a conventional tibble", {
  model <- make_statistic_test_model()

  result <- ffp_volatility(model, stocks, bonds, oil)

  arranged <- dplyr::arrange(
    result,
    prior
  )

  expect_conventional_statistic_tibble(arranged)

  expect_equal(
    arranged$prior,
    sort(result$prior)
  )
})


test_that("dplyr transformations remove quantile metadata", {
  pool <- make_statistic_test_pool()

  result <- ffp_quantile(
    pool,
    stocks,
    level = c(0.05, 0.50, 0.95)
  )

  transformed <- dplyr::mutate(
    result,
    change = posterior - prior
  )

  expect_conventional_statistic_tibble(transformed)

  expect_null(attr(transformed, "level"))

  expect_identical(
    attr(result, "level"),
    c(0.05, 0.50, 0.95)
  )
})


test_that("analysis statistics support chained dplyr transformations", {
  pool <- make_statistic_test_pool()

  result <- ffp_mean(pool, stocks, bonds, oil)

  transformed <- result |>
    dplyr::mutate(
      change = posterior - prior
    ) |>
    dplyr::arrange(
      dplyr::desc(change)
    ) |>
    dplyr::select(
      variable,
      prior,
      posterior,
      change
    )

  expected <- tibble::as_tibble(result) |>
    dplyr::mutate(
      change = posterior - prior
    ) |>
    dplyr::arrange(
      dplyr::desc(change)
    ) |>
    dplyr::select(
      variable,
      prior,
      posterior,
      change
    )

  expect_conventional_statistic_tibble(transformed)

  expect_identical(transformed, expected)
})


test_that("dplyr transformations preserve the original object", {
  pool <- make_statistic_test_pool()

  result <- ffp_correlation(
    pool,
    stocks,
    bonds,
    oil
  )

  original <- result

  transformed <- result |>
    dplyr::filter(prior < 1) |>
    dplyr::mutate(change = posterior - prior)

  expect_identical(result, original)

  expect_s3_class(result, "ffp_correlation")
  expect_s3_class(result, "ffp_statistic")

  expect_equal(attr(result, "confidence"), 0.70)

  expect_conventional_statistic_tibble(transformed)
})

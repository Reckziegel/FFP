# Helpers -----------------------------------------------------------------

make_ens_test_scenarios <- function() {
  data.frame(
    oil = c(-0.25, 0.00, 0.15, 0.40)
  )
}


make_ens_test_model <- function() {
  make_ens_test_scenarios() |>
    ffp_model() |>
    ffp_prior(
      prior_custom(c(0.10, 0.70, 0.10, 0.10))
    )
}


make_ens_test_fit <- function(target = 0.25) {
  make_ens_test_model() |>
    ffp_view(
      view_probability(oil == 0, target = target)
    ) |>
    ffp_fit()
}


make_ens_test_pool <- function(confidence = 0.50) {
  make_ens_test_fit() |>
    ffp_opinion_pooling(confidence = confidence)
}


# Output contract ---------------------------------------------------------

test_that("ffp_ens returns a tibble subclass", {
  result <- ffp_ens(make_ens_test_model())

  expect_s3_class(result, "ffp_ens")
  expect_s3_class(result, "tbl_df")
  expect_s3_class(result, "data.frame")

  expect_true(tibble::is_tibble(result))

  expect_identical(
    class(result),
    c("ffp_ens", "tbl_df", "tbl", "data.frame")
  )
})


test_that("ffp_ens returns a stable schema across objects", {
  model <- make_ens_test_model()
  fit <- make_ens_test_fit()

  pooled <- ffp_opinion_pooling(
    fit,
    confidence = 0.50
  )

  objects <- list(
    model = model,
    fit = fit,
    pooled = pooled
  )

  expected_names <- c(
    "distribution",
    "ens",
    "scenario_share",
    "ens_change"
  )

  expected_distributions <- c(
    "prior",
    "full_confidence",
    "posterior"
  )

  purrr::walk(objects, function(object) {
    result <- ffp_ens(object)

    expect_s3_class(result, "ffp_ens")
    expect_named(result, expected_names)

    expect_identical(nrow(result), 3L)
    expect_identical(ncol(result), 4L)

    expect_identical(
      result$distribution,
      expected_distributions
    )
  })
})


test_that("ffp_ens preserves column types across objects", {
  model <- make_ens_test_model()
  fit <- make_ens_test_fit()

  pooled <- ffp_opinion_pooling(
    fit,
    confidence = 0.50
  )

  objects <- list(model, fit, pooled)

  purrr::walk(objects, function(object) {
    result <- ffp_ens(object)

    expect_type(result$distribution, "character")
    expect_type(result$ens, "double")
    expect_type(result$scenario_share, "double")
    expect_type(result$ens_change, "double")
  })
})


test_that("ffp_ens stores the number of scenarios as metadata", {
  model <- make_ens_test_model()
  fit <- make_ens_test_fit()

  pooled <- ffp_opinion_pooling(
    fit,
    confidence = 0.50
  )

  objects <- list(model, fit, pooled)

  purrr::walk(objects, function(object) {
    result <- ffp_ens(object)

    expect_identical(
      attr(result, "n_scenarios"),
      4L
    )
  })
})


# Mathematical properties -------------------------------------------------

test_that("uniform probabilities recover the total number of scenarios", {
  scenarios <- data.frame(
    x = seq_len(100L)
  )

  model <- ffp_model(scenarios) |>
    ffp_prior(prior_uniform())

  result <- ffp_ens(model)

  expect_equal(result$ens[1L], 100)
  expect_equal(result$scenario_share[1L], 1)
  expect_equal(result$ens_change[1L], 0)
})


test_that("a fully concentrated distribution has one effective scenario", {
  model <- make_ens_test_scenarios() |>
    ffp_model() |>
    ffp_prior(
      prior_custom(c(1, 0, 0, 0))
    )

  result <- ffp_ens(model)

  expect_equal(result$ens[1L], 1)
  expect_equal(result$scenario_share[1L], 0.25)
  expect_equal(result$ens_change[1L], 0)
})


test_that("zero-probability scenarios do not contribute to entropy", {
  model <- make_ens_test_scenarios() |>
    ffp_model() |>
    ffp_prior(
      prior_custom(c(0.50, 0.50, 0, 0))
    )

  result <- ffp_ens(model)

  expect_equal(result$ens[1L], 2)
  expect_equal(result$scenario_share[1L], 0.50)

  expect_true(is.finite(result$ens[1L]))
})


test_that("equally weighted supported scenarios determine the ENS", {
  scenarios <- data.frame(
    x = seq_len(10L)
  )

  p <- c(
    rep(0.20, 5L),
    rep(0, 5L)
  )

  model <- ffp_model(scenarios) |>
    ffp_prior(prior_custom(p))

  result <- ffp_ens(model)

  expect_equal(result$ens[1L], 5)
  expect_equal(result$scenario_share[1L], 0.50)
})


test_that("ffp_ens agrees with the analytical Shannon entropy", {
  model <- make_ens_test_model()

  result <- ffp_ens(model)

  expected <- exp(
    -0.70 * log(0.70) -
      0.30 * log(0.10)
  )

  expect_equal(
    result$ens[1L],
    expected,
    tolerance = 1e-12
  )

  expect_equal(
    result$scenario_share[1L],
    expected / 4,
    tolerance = 1e-12
  )
})


test_that("permuting probabilities preserves the ENS", {
  scenarios <- make_ens_test_scenarios()

  p <- c(0.10, 0.70, 0.15, 0.05)

  index <- c(4L, 2L, 1L, 3L)

  original <- ffp_model(scenarios) |>
    ffp_prior(prior_custom(p)) |>
    ffp_ens()

  permuted <- ffp_model(scenarios) |>
    ffp_prior(prior_custom(p[index])) |>
    ffp_ens()

  expect_equal(original$ens, permuted$ens)

  expect_equal(
    original$scenario_share,
    permuted$scenario_share
  )
})


test_that("the ENS respects its theoretical bounds", {
  probabilities <- list(
    c(1, 0, 0, 0),
    c(0.97, 0.01, 0.01, 0.01),
    c(0.70, 0.10, 0.10, 0.10),
    c(0.40, 0.30, 0.20, 0.10),
    rep(0.25, 4L)
  )

  purrr::walk(probabilities, function(p) {
    model <- make_ens_test_scenarios() |>
      ffp_model() |>
      ffp_prior(prior_custom(p))

    result <- ffp_ens(model)

    expect_gte(result$ens[1L], 1 - 1e-12)
    expect_lte(result$ens[1L], 4 + 1e-12)

    expect_gte(result$scenario_share[1L], 0.25 - 1e-12)
    expect_lte(result$scenario_share[1L], 1 + 1e-12)
  })
})


test_that("redistributing probability toward uniformity increases the ENS", {
  probabilities <- list(
    c(0.97, 0.01, 0.01, 0.01),
    c(0.70, 0.10, 0.10, 0.10),
    c(0.40, 0.20, 0.20, 0.20),
    c(0.25, 0.25, 0.25, 0.25)
  )

  values <- vapply(
    probabilities,
    function(p) {
      model <- make_ens_test_scenarios() |>
        ffp_model() |>
        ffp_prior(prior_custom(p))

      ffp_ens(model)$ens[1L]
    },
    FUN.VALUE = numeric(1L)
  )

  expect_true(all(diff(values) > 0))
})


# Models ------------------------------------------------------------------

test_that("ffp_ens returns only prior statistics before fitting", {
  result <- ffp_ens(make_ens_test_model())

  expect_true(is.finite(result$ens[1L]))

  expect_identical(
    result$ens[2:3],
    rep(NA_real_, 2L)
  )

  expect_identical(
    result$scenario_share[2:3],
    rep(NA_real_, 2L)
  )

  expect_identical(
    result$ens_change[2:3],
    rep(NA_real_, 2L)
  )

  expect_identical(result$ens_change[1L], 0)
})


test_that("pending views do not affect the prior ENS", {
  model <- make_ens_test_model()

  with_views <- model |>
    ffp_view(
      view_probability(oil == 0, target = 0.25)
    )

  expect_identical(
    ffp_ens(model),
    ffp_ens(with_views)
  )
})


# Fitted models -----------------------------------------------------------

test_that("ffp_ens preserves the prior in the absence of views", {
  fit <- make_ens_test_model() |>
    ffp_fit()

  result <- ffp_ens(fit)

  expect_equal(result$ens[1L], result$ens[2L])

  expect_equal(
    result$scenario_share[1L],
    result$scenario_share[2L]
  )

  expect_equal(
    result$ens_change[1:2],
    c(0, 0)
  )
})


test_that("posterior ENS is missing before opinion pooling", {
  result <- ffp_ens(make_ens_test_fit())

  expect_true(all(is.finite(result$ens[1:2])))

  expect_identical(result$ens[3L], NA_real_)
  expect_identical(result$scenario_share[3L], NA_real_)
  expect_identical(result$ens_change[3L], NA_real_)
})


test_that("views can increase the effective number of scenarios", {
  result <- ffp_ens(make_ens_test_fit())

  expect_gt(
    result$ens[2L],
    result$ens[1L]
  )

  expect_gt(result$ens_change[2L], 0)

  expect_equal(
    result$ens[2L],
    4,
    tolerance = 1e-7
  )

  expect_equal(
    result$scenario_share[2L],
    1,
    tolerance = 1e-7
  )
})


test_that("views can decrease the effective number of scenarios", {
  fit <- make_ens_test_scenarios() |>
    ffp_model() |>
    ffp_prior(prior_uniform()) |>
    ffp_view(
      view_probability(oil == 0, target = 0.70)
    ) |>
    ffp_fit()

  result <- ffp_ens(fit)

  expected <- exp(
    -0.70 * log(0.70) -
      0.30 * log(0.10)
  )

  expect_equal(result$ens[1L], 4)

  expect_equal(
    result$ens[2L],
    expected,
    tolerance = 1e-7
  )

  expect_lt(result$ens[2L], result$ens[1L])
  expect_lt(result$ens_change[2L], 0)
})


# Opinion pooling ---------------------------------------------------------

test_that("opinion pooling preserves prior and full-confidence ENS", {
  pooled <- make_ens_test_pool()

  fit_result <- ffp_ens(pooled$fit)
  pooled_result <- ffp_ens(pooled)

  expect_equal(
    fit_result[1:2, ],
    pooled_result[1:2, ]
  )
})


test_that("all distributions are available after opinion pooling", {
  result <- ffp_ens(make_ens_test_pool())

  expect_false(anyNA(result$ens))
  expect_false(anyNA(result$scenario_share))
  expect_false(anyNA(result$ens_change))

  expect_true(all(is.finite(result$ens)))
  expect_true(all(is.finite(result$scenario_share)))
  expect_true(all(is.finite(result$ens_change)))
})


test_that("zero confidence recovers the prior ENS", {
  result <- make_ens_test_pool(confidence = 0) |>
    ffp_ens()

  expect_equal(
    result$ens[3L],
    result$ens[1L]
  )

  expect_equal(
    result$scenario_share[3L],
    result$scenario_share[1L]
  )

  expect_equal(
    result$ens_change[3L],
    0,
    tolerance = 1e-12
  )
})


test_that("full confidence recovers the full-confidence ENS", {
  result <- make_ens_test_pool(confidence = 1) |>
    ffp_ens()

  expect_equal(
    result$ens[3L],
    result$ens[2L]
  )

  expect_equal(
    result$scenario_share[3L],
    result$scenario_share[2L]
  )

  expect_equal(
    result$ens_change[3L],
    result$ens_change[2L]
  )
})


test_that("the posterior ENS can exceed both component ENS values", {
  scenarios <- data.frame(
    x = c(-1, 1)
  )

  pooled <- ffp_model(scenarios) |>
    ffp_prior(
      prior_custom(c(0.90, 0.10))
    ) |>
    ffp_view(
      view_probability(x < 0, target = 0.10)
    ) |>
    ffp_fit() |>
    ffp_opinion_pooling(confidence = 0.50)

  result <- ffp_ens(pooled)

  expected <- exp(
    -0.90 * log(0.90) -
      0.10 * log(0.10)
  )

  expect_equal(
    result$ens[1L],
    expected,
    tolerance = 1e-7
  )

  expect_equal(
    result$ens[2L],
    expected,
    tolerance = 1e-7
  )

  expect_equal(
    result$ens[3L],
    2,
    tolerance = 1e-7
  )

  expect_gt(
    result$ens[3L],
    max(result$ens[1:2])
  )
})


# Analytical benchmark ----------------------------------------------------

test_that("the oil price example matches the analytical distributions at 50% confidence", {
  fit <- make_ens_test_fit(target = 0.10)
  pooled <- ffp_opinion_pooling(fit, confidence = 0.50)
  probabilities <- ffp_probabilities(pooled)
  result <- ffp_ens(pooled)

  expect_equal(probabilities$full_confidence, c(0.30, 0.10, 0.30, 0.30), tolerance = 1e-7)
  expect_equal(probabilities$posterior, c(0.20, 0.40, 0.20, 0.20), tolerance = 1e-7)

  expected <- c(
    exp(-0.70 * log(0.70) - 0.30 * log(0.10)),
    exp(-0.10 * log(0.10) - 0.90 * log(0.30)),
    exp(-0.40 * log(0.40) - 0.60 * log(0.20))
  )

  expect_equal(result$ens, expected, tolerance = 1e-7)
  expect_equal(result$scenario_share, expected / 4, tolerance = 1e-7)
  expect_equal(result$ens_change, expected / expected[1] - 1, tolerance = 1e-7)
})


test_that("the oil price example reaches its maximum ENS at 75% confidence", {
  fit <- make_ens_test_fit(target = 0.10)
  pooled <- ffp_opinion_pooling(fit, confidence = 0.75)
  result <- ffp_ens(pooled)

  expect_equal(ffp_probabilities(pooled)$posterior, rep(0.25, 4), tolerance = 1e-7)
  expect_equal(result$ens[3], 4, tolerance = 1e-7)
  expect_equal(result$scenario_share[3], 1, tolerance = 1e-7)
  expect_gt(result$ens[3], max(result$ens[1:2]))

  path <- seq(0, 1, by = 0.05) |>
    purrr::map(function(weight) {
      ffp_opinion_pooling(fit, confidence = weight) |>
        ffp_ens() |>
        dplyr::mutate(confidence = weight)
    }) |>
    purrr::list_rbind() |>
    dplyr::filter(distribution == "posterior")

  peak <- which.max(path$ens)
  expect_equal(path$confidence[peak], 0.75)
  expect_true(all(diff(path$ens[seq_len(peak)]) > 0))
  expect_true(all(diff(path$ens[peak:nrow(path)]) < 0))
})


test_that("a 25% target recovers the uniform full-confidence distribution", {
  pooled <- make_ens_test_pool(confidence = 0.50)

  result <- ffp_ens(pooled)

  expected_prior <- exp(
    -0.70 * log(0.70) -
      0.30 * log(0.10)
  )

  expected_full_confidence <- 4

  expected_posterior <- exp(
    -0.475 * log(0.475) -
      0.525 * log(0.175)
  )

  expected_ens <- c(
    expected_prior,
    expected_full_confidence,
    expected_posterior
  )

  expect_equal(
    result$ens,
    expected_ens,
    tolerance = 1e-7
  )

  expect_equal(
    result$scenario_share,
    expected_ens / 4,
    tolerance = 1e-7
  )

  expect_equal(
    result$ens_change,
    expected_ens / expected_prior - 1,
    tolerance = 1e-7
  )
})


test_that("scenario shares use the total number of scenarios", {
  result <- ffp_ens(make_ens_test_pool())

  n_scenarios <- attr(result, "n_scenarios")

  expect_equal(
    result$scenario_share,
    result$ens / n_scenarios
  )
})


test_that("ENS changes are measured relative to the prior", {
  result <- ffp_ens(make_ens_test_pool())

  prior_ens <- result$ens[
    result$distribution == "prior"
  ]

  expect_equal(
    result$ens_change,
    result$ens / prior_ens - 1
  )

  expect_identical(result$ens_change[1L], 0)
})


test_that("posterior ENS is computed from probabilities rather than interpolated", {
  pooled <- make_ens_test_pool(confidence = 0.50)

  result <- ffp_ens(pooled)

  interpolated <- 0.50 * result$ens[1L] +
    0.50 * result$ens[2L]

  expect_gt(
    abs(result$ens[3L] - interpolated),
    1e-4
  )

  expect_equal(
    result$ens[3L],
    ens(as_ffp(pooled$posterior)),
    tolerance = 1e-12
  )
})


# Probability extraction --------------------------------------------------

test_that("ffp_ens agrees with the probabilities returned by fitted models", {
  fit <- make_ens_test_fit()

  probabilities <- ffp_probabilities(fit)
  result <- ffp_ens(fit)

  expect_equal(
    result$ens[1L],
    ens(as_ffp(probabilities$prior))
  )

  expect_equal(
    result$ens[2L],
    ens(as_ffp(probabilities$full_confidence))
  )
})


test_that("ffp_ens agrees with all opinion pool probabilities", {
  pooled <- make_ens_test_pool()

  probabilities <- ffp_probabilities(pooled)
  result <- ffp_ens(pooled)

  expected <- c(
    ens(as_ffp(probabilities$prior)),
    ens(as_ffp(probabilities$full_confidence)),
    ens(as_ffp(probabilities$posterior))
  )

  expect_equal(result$ens, expected)
})


# Legacy interface --------------------------------------------------------

test_that("the legacy ens function still returns a scalar double", {
  p <- as_ffp(c(0.10, 0.70, 0.10, 0.10))

  result <- ens(p)

  expect_type(result, "double")
  expect_length(result, 1L)

  expect_false(inherits(result, "ffp_ens"))
  expect_false(tibble::is_tibble(result))
})


test_that("ffp_ens agrees with the legacy ens function", {
  p <- as_ffp(c(0.10, 0.70, 0.10, 0.10))

  result <- ffp_ens(make_ens_test_model())

  expect_equal(
    result$ens[1L],
    ens(p)
  )
})


test_that("the legacy ens function continues to require ffp objects", {
  expect_error(
    ens(c(0.50, 0.50))
  )
})


# Tibble coercion ---------------------------------------------------------

test_that("as_tibble returns a conventional tibble", {
  result <- ffp_ens(make_ens_test_pool())

  out <- tibble::as_tibble(result)

  expect_identical(
    class(out),
    c("tbl_df", "tbl", "data.frame")
  )

  expect_false(inherits(out, "ffp_ens"))

  expect_identical(names(out), names(result))
  expect_identical(nrow(out), nrow(result))

  expect_null(attr(out, "n_scenarios"))

  expect_identical(
    out$distribution,
    result$distribution
  )

  expect_identical(out$ens, result$ens)

  expect_identical(
    out$scenario_share,
    result$scenario_share
  )

  expect_identical(
    out$ens_change,
    result$ens_change
  )
})


# Printing ----------------------------------------------------------------

test_that("printing ffp_ens displays only the underlying tibble", {
  result <- ffp_ens(make_ens_test_pool())

  actual <- capture.output(
    print(result, n = Inf, width = Inf)
  )

  expected <- capture.output(
    print(
      tibble::as_tibble(result),
      n = Inf,
      width = Inf
    )
  )

  expect_identical(actual, expected)
})


test_that("printing ffp_ens returns the original object invisibly", {
  result <- ffp_ens(make_ens_test_pool())

  capture.output(
    printed <- withVisible(print(result))
  )

  expect_false(printed$visible)
  expect_identical(printed$value, result)
})


test_that("printing ffp_ens does not emit informational messages", {
  result <- ffp_ens(make_ens_test_pool())

  expect_no_message(
    capture.output(print(result))
  )
})


# Tidyverse integration ---------------------------------------------------

test_that("filter works directly on ffp_ens objects", {
  result <- ffp_ens(make_ens_test_pool())

  actual <- result |>
    dplyr::filter(distribution == "posterior")

  expected <- tibble::as_tibble(result) |>
    dplyr::filter(distribution == "posterior")

  expect_identical(actual, expected)

  expect_identical(nrow(actual), 1L)
  expect_false(inherits(actual, "ffp_ens"))

  expect_null(attr(actual, "n_scenarios"))

  expect_identical(
    actual$distribution,
    "posterior"
  )
})


test_that("select works directly on ffp_ens objects", {
  result <- ffp_ens(make_ens_test_pool())

  actual <- result |>
    dplyr::select(distribution, ens)

  expected <- tibble::as_tibble(result) |>
    dplyr::select(distribution, ens)

  expect_identical(actual, expected)

  expect_false(inherits(actual, "ffp_ens"))

  expect_named(
    actual,
    c("distribution", "ens")
  )
})


test_that("mutate works directly on ffp_ens objects", {
  result <- ffp_ens(make_ens_test_pool())

  actual <- result |>
    dplyr::mutate(
      share_pct = 100 * scenario_share
    )

  expected <- tibble::as_tibble(result) |>
    dplyr::mutate(
      share_pct = 100 * scenario_share
    )

  expect_identical(actual, expected)

  expect_false(inherits(actual, "ffp_ens"))

  expect_equal(
    actual$share_pct,
    100 * result$scenario_share
  )
})


test_that("arrange works directly on ffp_ens objects", {
  result <- ffp_ens(make_ens_test_pool())

  actual <- result |>
    dplyr::arrange(dplyr::desc(ens))

  expected <- tibble::as_tibble(result) |>
    dplyr::arrange(dplyr::desc(ens))

  expect_identical(actual, expected)

  expect_false(inherits(actual, "ffp_ens"))
})


test_that("rename returns a conventional tibble", {
  result <- ffp_ens(make_ens_test_pool())

  actual <- result |>
    dplyr::rename(effective_scenarios = ens)

  expected <- tibble::as_tibble(result) |>
    dplyr::rename(effective_scenarios = ens)

  expect_identical(actual, expected)

  expect_false(inherits(actual, "ffp_ens"))
})


test_that("bind_rows combines ffp_ens objects without explicit coercion", {
  fit <- make_ens_test_fit()

  pooled <- ffp_opinion_pooling(
    fit,
    confidence = 0.50
  )

  fit_ens <- ffp_ens(fit)
  pooled_ens <- ffp_ens(pooled)

  actual <- dplyr::bind_rows(
    fit = fit_ens,
    pooled = pooled_ens,
    .id = "model"
  )

  expected <- dplyr::bind_rows(
    fit = tibble::as_tibble(fit_ens),
    pooled = tibble::as_tibble(pooled_ens),
    .id = "model"
  )

  expect_identical(actual, expected)

  expect_identical(nrow(actual), 6L)
  expect_false(inherits(actual, "ffp_ens"))

  expect_null(attr(actual, "n_scenarios"))
})


test_that("subsetting returns conventional tibble behavior", {
  result <- ffp_ens(make_ens_test_pool())

  out <- tibble::as_tibble(result)

  expect_identical(result[1, ], out[1, ])
  expect_identical(result[, 1], out[, 1])
  expect_identical(result[1:2, 1:3], out[1:2, 1:3])

  expect_identical(
    result[, 1, drop = TRUE],
    out$distribution
  )

  expect_false(inherits(result[1, ], "ffp_ens"))
  expect_false(inherits(result[, 1], "ffp_ens"))
})


test_that("ffp_ens supports confidence sensitivity analysis", {
  fit <- make_ens_test_fit()

  confidence_levels <- seq(0, 1, by = 0.10)

  path <- confidence_levels |>
    purrr::map(function(confidence) {
      ffp_opinion_pooling(fit, confidence = confidence) |>
        ffp_ens() |>
        dplyr::filter(distribution == "posterior") |>
        dplyr::mutate(
          confidence = confidence,
          .before = 1
        )
    }) |>
    purrr::list_rbind()

  expect_identical(nrow(path), 11L)

  expect_equal(
    path$confidence,
    confidence_levels
  )

  expect_true(all(path$distribution == "posterior"))

  expect_true(all(diff(path$ens) > 0))

  expect_equal(
    path$ens[11L],
    4,
    tolerance = 1e-7
  )
})


# Validation --------------------------------------------------------------

test_that("ffp_ens requires a realized prior", {
  model <- ffp_model(make_ens_test_scenarios())

  expect_error(
    ffp_ens(model),
    class = "ffp_error_missing_prior"
  )
})


test_that("ffp_ens rejects unsupported objects", {
  expect_error(
    ffp_ens(list()),
    class = "ffp_error_invalid_ens"
  )

  expect_error(
    ffp_ens(1:5),
    class = "ffp_error_invalid_ens"
  )

  expect_error(
    ffp_ens(data.frame(x = 1:5)),
    class = "ffp_error_invalid_ens"
  )

  expect_error(
    ffp_ens(as_ffp(c(0.50, 0.50))),
    class = "ffp_error_invalid_ens"
  )
})


test_that("ffp_ens rejects unused arguments", {
  model <- make_ens_test_model()
  fit <- make_ens_test_fit()

  pooled <- ffp_opinion_pooling(
    fit,
    confidence = 0.50
  )

  expect_error(ffp_ens(model, unknown = TRUE))
  expect_error(ffp_ens(fit, unknown = TRUE))
  expect_error(ffp_ens(pooled, unknown = TRUE))
})

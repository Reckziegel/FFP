make_probability_path_test_fit <- function(with_index = FALSE) {
  scenarios <- data.frame(x = c(-1, 0, 1, 2))

  if (with_index) {
    scenarios$date <- as.Date("2026-01-01") + 0:3
  }

  ffp_model(scenarios) |>
    ffp_prior(prior_uniform()) |>
    ffp_view(view_mean(x, target = 1)) |>
    ffp_fit()
}


test_that("pooling fills the posterior without changing the table structure", {
  fit <- make_probability_path_test_fit()
  before <- ffp_probabilities(fit = fit)

  pooled <- ffp_opinion_pooling(fit, confidence = 0.40)
  after <- ffp_probabilities(fit = pooled)

  columns <- c("scenario", "index", "prior", "full_confidence", "posterior")
  unchanged <- c("scenario", "index", "prior", "full_confidence")

  expect_s3_class(before, "tbl_df")
  expect_s3_class(after, "tbl_df")
  expect_named(before, columns)
  expect_named(after, columns)
  expect_identical(dim(before), c(4L, 5L))
  expect_identical(dim(after), dim(before))

  expect_identical(before$scenario, 1:4)
  expect_identical(before$index, rep(NA_real_, 4L))
  expect_identical(before$prior, as.double(fit$prior))
  expect_identical(before$full_confidence, as.double(fit$posterior))
  expect_identical(before$posterior, rep(NA_real_, 4L))

  expect_identical(after[unchanged], before[unchanged])
  expect_identical(after$posterior, as.double(pooled$posterior))
  expect_false(anyNA(after$posterior))

  expect_identical(ffp_probabilities(fit), before)
  expect_identical(pooled$fit, fit)
})


test_that("pooling preserves the original dates in scenario order", {
  fit <- make_probability_path_test_fit(with_index = TRUE)
  pooled <- ffp_opinion_pooling(fit, confidence = 0.60)

  dates <- as.Date("2026-01-01") + 0:3

  expect_identical(ffp_probabilities(fit)$index, dates)
  expect_identical(ffp_probabilities(pooled)$index, dates)
})


test_that("confidence limits recover the prior and full-confidence probabilities", {
  fit <- make_probability_path_test_fit()
  before <- ffp_probabilities(fit)

  zero <- ffp_opinion_pooling(fit, confidence = 0) |>
    ffp_probabilities()

  one <- ffp_opinion_pooling(fit, confidence = 1) |>
    ffp_probabilities()

  expect_identical(zero$posterior, before$prior)
  expect_identical(zero$full_confidence, before$full_confidence)
  expect_identical(one$posterior, before$full_confidence)
  expect_identical(one$prior, before$prior)
})


test_that("confidence scales each scenario's probability change", {
  fit <- make_probability_path_test_fit()
  before <- ffp_probabilities(fit)
  confidence <- 0.35

  after <- ffp_opinion_pooling(fit, confidence = confidence) |>
    ffp_probabilities()

  full_change <- before$full_confidence - before$prior
  pooled_change <- after$posterior - before$prior

  expect_true(any(abs(full_change) > 1e-8))
  expect_equal(pooled_change, confidence * full_change, tolerance = 1e-12)
})


test_that("ffp_probabilities() rejects a partially missing pooled posterior", {
  fit <- make_probability_path_test_fit()
  pooled <- ffp_opinion_pooling(fit, confidence = 0.40)
  pooled$posterior[1] <- NA_real_

  expect_error(ffp_probabilities(pooled), class = "ffp_error_invalid_opinion_pool")
})


test_that("ffp_probabilities() rejects unsupported objects", {
  expect_error(ffp_probabilities(list()), class = "ffp_error_invalid_fit")
})

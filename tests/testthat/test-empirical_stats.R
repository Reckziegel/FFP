ret_ts <- diff(log(EuStockMarkets))
ret_mtx <- matrix(ret_ts, ncol = 4L, dimnames = list(NULL, colnames(ret_ts)))
p_mtx <- exp_decay(ret_mtx, lambda = 0.001)


test_that("empirical_stats returns one row per variable", {
  result <- empirical_stats(ret_mtx, p_mtx, level = 0.05)

  expect_s3_class(result, "tbl_df")
  expect_identical(dim(result), c(4L, 7L))

  expect_named(
    result,
    c(
      "variable", "mean", "sd", "skewness", "excess_kurtosis",
      "value_at_risk", "expected_shortfall"
    )
  )

  expect_identical(result$variable, colnames(ret_mtx))
})


test_that("legacy input classes give the same statistics", {
  inputs <- list(
    ret_ts,
    as.data.frame(ret_ts),
    tibble::as_tibble(ret_ts)
  )

  expected <- empirical_stats(ret_mtx, p_mtx)

  purrr::walk(inputs, function(x) {
    p <- exp_decay(x, lambda = 0.001)

    expect_equal(
      empirical_stats(x, p),
      expected
    )
  })
})


test_that("empirical_stats supports xts inputs", {
  skip_if_not_installed("xts")

  dates <- as.Date("2000-01-01") + seq_len(nrow(ret_mtx))
  x <- xts::xts(ret_mtx, order.by = dates)
  p <- exp_decay(x, lambda = 0.001)

  expect_equal(
    empirical_stats(x, p),
    empirical_stats(ret_mtx, p_mtx)
  )
})


test_that("empirical_stats agrees with the modern statistics and risk APIs", {
  result <- empirical_stats(ret_mtx, p_mtx, level = 0.05)

  stats <- ffp_stats(
    ret_mtx,
    p = p_mtx
  )

  risk <- ffp_risk(
    ret_mtx,
    p = p_mtx,
    tail_prob = 0.05
  )

  expect_equal(result$mean, stats$mean)
  expect_equal(result$sd, stats$sd)
  expect_equal(result$skewness, stats$skewness)
  expect_equal(result$excess_kurtosis, stats$excess_kurtosis)
  expect_equal(result$value_at_risk, risk$value_at_risk)
  expect_equal(result$expected_shortfall, risk$expected_shortfall)
})


test_that("weighted moments ignore zero mass and preserve excess kurtosis", {
  x <- c(-100, -1, 3)
  p <- as_ffp(c(0, 0.75, 0.25))

  result <- empirical_stats(x, p)

  expect_identical(result$variable, "x")
  expect_equal(result$mean, 0)
  expect_equal(result$sd, sqrt(3))
  expect_equal(result$skewness, 2 / sqrt(3))
  expect_equal(result$excess_kurtosis, -2 / 3)
  expect_equal(result$value_at_risk, 1)
  expect_equal(result$expected_shortfall, 1)
})


test_that("a point mass has undefined standardized moments", {
  result <- empirical_stats(
    c(-5, 2),
    as_ffp(c(0, 1))
  )

  expect_equal(result$mean, 2)
  expect_equal(result$sd, 0)
  expect_identical(result$skewness, NA_real_)
  expect_identical(result$excess_kurtosis, NA_real_)
  expect_equal(result$value_at_risk, -2)
  expect_equal(result$expected_shortfall, -2)
})


test_that("expected shortfall uses only the required mass at the quantile", {
  x <- c(-10, -2, 1, 3)
  p <- as_ffp(c(0.05, 0.35, 0.30, 0.30))

  result <- empirical_stats(x, p, level = 0.20)

  expect_equal(result$value_at_risk, 2)
  expect_equal(result$expected_shortfall, 4)
})


test_that("level controls lower-tail risk and defaults to one percent", {
  x <- c(-10, -2, 1)
  p <- as_ffp(c(0.01, 0.04, 0.95))

  expect_equal(
    empirical_stats(x, p),
    empirical_stats(x, p, level = 0.01)
  )

  expect_equal(empirical_stats(x, p)$value_at_risk, 10)
  expect_equal(empirical_stats(x, p, level = 0.05)$value_at_risk, 2)
  expect_equal(empirical_stats(x, p, level = 0.10)$value_at_risk, -1)
})


test_that("empirical_stats requires matching ffp probabilities", {
  expect_error(
    empirical_stats(ret_mtx, as.double(p_mtx)),
    "must be an"
  )

  expect_error(
    empirical_stats(EuStockMarkets, p_mtx),
    "same number"
  )
})


test_that("empirical_stats validates the lower-tail probability", {
  x <- c(-1, 1)
  p <- as_ffp(c(0.5, 0.5))

  expect_error(
    empirical_stats(x, p, level = 0),
    "strictly between 0 and 1"
  )

  expect_error(
    empirical_stats(x, p, level = 1),
    "strictly between 0 and 1"
  )

  purrr::walk(list(NA_real_, Inf, c(0.02, 0.05), matrix(0.01)), function(level) {
    expect_error(
      empirical_stats(x, p, level = level),
      "single finite number"
    )
  })
})

test_that("a standardized fourth moment of three gives zero excess kurtosis", {
  p <- as_ffp(c(1, 4, 1) / 6)
  result <- empirical_stats(c(-1, 0, 1), p)
  expect_equal(result$excess_kurtosis, 0, tolerance = 1e-12)
})

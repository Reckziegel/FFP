# Helpers -----------------------------------------------------------------

make_stats_test_scenarios <- function() {
  data.frame(
    equity = c(-0.08, -0.03, 0.01, 0.04, 0.06),
    bonds = c(0.03, 0.02, 0.01, 0.00, -0.01)
  )
}


make_stats_test_model <- function() {
  make_stats_test_scenarios() |>
    ffp_model() |>
    ffp_prior(prior_uniform())
}


make_stats_test_fit <- function() {
  make_stats_test_model() |>
    ffp_view(
      view_mean(equity, target = 0.02)
    ) |>
    ffp_fit()
}


make_stats_test_pool <- function(confidence = 0.40) {
  make_stats_test_fit() |>
    ffp_opinion_pooling(confidence = confidence)
}


# Output contract ---------------------------------------------------------

test_that("ffp_stats returns a tibble subclass", {
  stats <- ffp_stats(make_stats_test_scenarios())

  expect_s3_class(stats, "ffp_stats")
  expect_s3_class(stats, "tbl_df")
  expect_s3_class(stats, "data.frame")

  expect_true(tibble::is_tibble(stats))

  expect_identical(
    class(stats),
    c("ffp_stats", "tbl_df", "tbl", "data.frame")
  )
})


test_that("ffp_stats returns a stable schema for scenario data", {
  stats <- ffp_stats(make_stats_test_scenarios())

  expect_named(
    stats,
    c(
      "variable",
      "mean",
      "sd",
      "skewness",
      "excess_kurtosis"
    )
  )

  expect_identical(nrow(stats), 2L)
  expect_identical(ncol(stats), 5L)

  expect_identical(
    stats$variable,
    c("equity", "bonds")
  )

  expect_type(stats$variable, "character")
  expect_type(stats$mean, "double")
  expect_type(stats$sd, "double")
  expect_type(stats$skewness, "double")
  expect_type(stats$excess_kurtosis, "double")
})


test_that("fitted models and opinion pools share the same schema", {
  fit <- make_stats_test_fit()

  pooled <- ffp_opinion_pooling(
    fit,
    confidence = 0.40
  )

  fit_stats <- ffp_stats(fit)
  pooled_stats <- ffp_stats(pooled)

  expected_names <- c(
    "variable",
    "distribution",
    "mean",
    "sd",
    "skewness",
    "excess_kurtosis"
  )

  expect_named(fit_stats, expected_names)
  expect_named(pooled_stats, expected_names)

  expect_identical(nrow(fit_stats), 6L)
  expect_identical(nrow(pooled_stats), 6L)

  expect_identical(
    fit_stats$variable,
    pooled_stats$variable
  )

  expect_identical(
    fit_stats$distribution,
    pooled_stats$distribution
  )

  expect_identical(
    fit_stats$distribution,
    rep(
      c("prior", "full_confidence", "posterior"),
      each = 2L
    )
  )

  expect_identical(
    fit_stats$variable,
    rep(c("equity", "bonds"), 3L)
  )
})


test_that("ffp_stats stores metadata as attributes", {
  scenarios <- make_stats_test_scenarios()
  fit <- make_stats_test_fit()

  pooled <- ffp_opinion_pooling(
    fit,
    confidence = 0.40
  )

  single_stats <- ffp_stats(scenarios)
  fit_stats <- ffp_stats(fit)
  pooled_stats <- ffp_stats(pooled)

  expect_identical(attr(single_stats, "n_scenarios"), 5L)
  expect_identical(attr(fit_stats, "n_scenarios"), 5L)
  expect_identical(attr(pooled_stats, "n_scenarios"), 5L)

  expect_null(attr(single_stats, "confidence"))
  expect_null(attr(fit_stats, "confidence"))

  expect_equal(
    attr(pooled_stats, "confidence"),
    0.40
  )
})


test_that("ffp_stats excludes tail risk and ENS measures", {
  stats <- ffp_stats(make_stats_test_pool())

  excluded <- c(
    "quantile",
    "value_at_risk",
    "expected_shortfall",
    "kurtosis",
    "ens",
    "effective_scenarios",
    "scenario_share",
    "ens_retained",
    "ens_change"
  )

  expect_false(any(excluded %in% names(stats)))
})


# Statistical properties --------------------------------------------------

test_that("ffp_stats computes equal-weight population statistics", {
  x <- c(-2, -1, 0, 1, 2)

  stats <- ffp_stats(x)

  expect_identical(stats$variable, "x")

  expect_equal(stats$mean, 0)
  expect_equal(stats$sd, sqrt(2))
  expect_equal(stats$skewness, 0)
  expect_equal(stats$excess_kurtosis, -1.30)
})


test_that("ffp_stats computes weighted population statistics", {
  x <- c(0, 1)

  p <- c(0.75, 0.25)

  stats <- ffp_stats(x, p = p)

  expect_equal(stats$mean, 0.25)
  expect_equal(stats$sd, sqrt(3) / 4)
  expect_equal(stats$skewness, 2 / sqrt(3))
  expect_equal(stats$excess_kurtosis, -2 / 3)
})


test_that("numeric and ffp probabilities produce identical results", {
  x <- c(-3, -1, 2)

  p <- c(0.10, 0.40, 0.50)

  numeric_stats <- ffp_stats(x, p = p)
  flexible_stats <- ffp_stats(x, p = as_ffp(p))

  expect_identical(
    numeric_stats,
    flexible_stats
  )
})


test_that("uniform probabilities reproduce the default behavior", {
  scenarios <- make_stats_test_scenarios()

  implicit <- ffp_stats(scenarios)

  explicit <- ffp_stats(
    scenarios,
    p = rep(0.20, 5L)
  )

  expect_equal(implicit, explicit)
})


test_that("excess kurtosis is centered at zero", {
  x <- c(-1, 0, 1)

  p <- c(1, 4, 1) / 6

  stats <- ffp_stats(x, p = p)

  expect_equal(stats$mean, 0)
  expect_equal(stats$sd, sqrt(1 / 3))
  expect_equal(stats$skewness, 0)
  expect_equal(stats$excess_kurtosis, 0, tolerance = 1e-12)
})


test_that("symmetric two-point distributions have excess kurtosis of -2", {
  stats <- ffp_stats(c(-1, 1))

  expect_equal(stats$mean, 0)
  expect_equal(stats$sd, 1)
  expect_equal(stats$skewness, 0)
  expect_equal(stats$excess_kurtosis, -2)
})


test_that("translation affects only the mean", {
  x <- c(-3, -1, 0, 2, 7)

  p <- c(0.10, 0.20, 0.30, 0.25, 0.15)

  original <- ffp_stats(x, p = p)
  translated <- ffp_stats(x + 10, p = p)

  expect_equal(translated$mean, original$mean + 10)
  expect_equal(translated$sd, original$sd)
  expect_equal(translated$skewness, original$skewness)
  expect_equal(
    translated$excess_kurtosis,
    original$excess_kurtosis
  )
})


test_that("positive scaling preserves standardized moments", {
  x <- c(-3, -1, 0, 2, 7)

  p <- c(0.10, 0.20, 0.30, 0.25, 0.15)

  original <- ffp_stats(x, p = p)
  scaled <- ffp_stats(100 * x, p = p)

  expect_equal(scaled$mean, 100 * original$mean)
  expect_equal(scaled$sd, 100 * original$sd)
  expect_equal(scaled$skewness, original$skewness)

  expect_equal(
    scaled$excess_kurtosis,
    original$excess_kurtosis
  )
})


test_that("reflection reverses skewness and preserves excess kurtosis", {
  x <- c(-3, -1, 0, 2, 7)

  original <- ffp_stats(x)
  reflected <- ffp_stats(-x)

  expect_equal(reflected$mean, -original$mean)
  expect_equal(reflected$sd, original$sd)
  expect_equal(reflected$skewness, -original$skewness)

  expect_equal(
    reflected$excess_kurtosis,
    original$excess_kurtosis
  )
})


test_that("joint permutations of scenarios and probabilities preserve statistics", {
  x <- c(-3, -1, 0, 2, 7)

  p <- c(0.10, 0.20, 0.30, 0.25, 0.15)

  index <- c(5L, 2L, 4L, 1L, 3L)

  original <- ffp_stats(x, p = p)

  permuted <- ffp_stats(
    x[index],
    p = p[index]
  )

  expect_equal(original, permuted)
})


# Degenerate distributions ------------------------------------------------

test_that("constant variables have undefined standardized moments", {
  stats <- ffp_stats(rep(0.02, 100L))

  expect_equal(stats$mean, 0.02)
  expect_identical(stats$sd, 0)

  expect_identical(stats$skewness, NA_real_)
  expect_identical(stats$excess_kurtosis, NA_real_)
})


test_that("a single scenario defines a degenerate distribution", {
  stats <- ffp_stats(0.05)

  expect_equal(stats$mean, 0.05)
  expect_identical(stats$sd, 0)

  expect_identical(stats$skewness, NA_real_)
  expect_identical(stats$excess_kurtosis, NA_real_)
})


test_that("zero-probability scenarios do not affect statistics", {
  x <- c(-1000, -1, 0, 1, 1000)

  p <- c(0, 0.25, 0.50, 0.25, 0)

  actual <- ffp_stats(x, p = p)

  expected <- ffp_stats(
    c(-1, 0, 1),
    p = c(0.25, 0.50, 0.25)
  )

  expect_equal(actual$mean, expected$mean)
  expect_equal(actual$sd, expected$sd)
  expect_equal(actual$skewness, expected$skewness)

  expect_equal(
    actual$excess_kurtosis,
    expected$excess_kurtosis
  )
})


test_that("concentrated probabilities can produce zero variance", {
  x <- c(-0.10, 0.02, 0.15)

  p <- c(0, 1, 0)

  stats <- ffp_stats(x, p = p)

  expect_equal(stats$mean, 0.02)
  expect_identical(stats$sd, 0)

  expect_identical(stats$skewness, NA_real_)
  expect_identical(stats$excess_kurtosis, NA_real_)
})


test_that("small return magnitudes preserve standardized moments", {
  x <- c(-3, -1, 0, 2, 7)

  original <- ffp_stats(x)
  scaled <- ffp_stats(x * 1e-10)

  expect_gt(scaled$sd, 0)

  expect_equal(
    scaled$sd / 1e-10,
    original$sd
  )

  expect_equal(
    scaled$skewness,
    original$skewness
  )

  expect_equal(
    scaled$excess_kurtosis,
    original$excess_kurtosis
  )
})


# Input preparation -------------------------------------------------------

test_that("ffp_stats preserves matrix column names", {
  x <- matrix(
    c(1, 4, 2, 5, 3, 6),
    nrow = 3L,
    byrow = TRUE,
    dimnames = list(
      NULL,
      c("asset_a", "asset_b")
    )
  )

  stats <- ffp_stats(x)

  expect_identical(
    stats$variable,
    c("asset_a", "asset_b")
  )

  expect_equal(stats$mean, c(2, 5))
})


test_that("ffp_stats assigns names to unnamed matrices", {
  x <- matrix(1:12, ncol = 3L)

  stats <- ffp_stats(x)

  expect_identical(
    stats$variable,
    c("variable_1", "variable_2", "variable_3")
  )
})


test_that("ffp_stats uses numeric columns from data frames", {
  scenarios <- data.frame(
    date = as.Date("2026-01-01") + 0:4,
    regime = c("A", "A", "B", "B", "B"),
    equity = c(-0.08, -0.03, 0.01, 0.04, 0.06),
    bonds = c(0.03, 0.02, 0.01, 0.00, -0.01)
  )

  actual <- ffp_stats(scenarios)

  expected <- ffp_stats(
    scenarios[c("equity", "bonds")]
  )

  expect_identical(actual, expected)
})


test_that("matrix and data frame inputs produce equivalent statistics", {
  scenarios <- make_stats_test_scenarios()

  expect_equal(
    ffp_stats(scenarios),
    ffp_stats(as.matrix(scenarios))
  )
})


# Fitted models -----------------------------------------------------------

test_that("ffp_stats preserves the prior in the absence of views", {
  fit <- make_stats_test_model() |>
    ffp_fit()

  stats <- ffp_stats(fit)

  prior <- stats |>
    dplyr::filter(distribution == "prior") |>
    dplyr::select(-distribution)

  full_confidence <- stats |>
    dplyr::filter(distribution == "full_confidence") |>
    dplyr::select(-distribution)

  expect_equal(prior, full_confidence)
})


test_that("ffp_stats returns missing posterior statistics before pooling", {
  stats <- ffp_stats(make_stats_test_fit())

  posterior <- stats |>
    dplyr::filter(distribution == "posterior")

  expect_identical(nrow(posterior), 2L)

  expect_identical(posterior$mean, rep(NA_real_, 2L))
  expect_identical(posterior$sd, rep(NA_real_, 2L))
  expect_identical(posterior$skewness, rep(NA_real_, 2L))

  expect_identical(
    posterior$excess_kurtosis,
    rep(NA_real_, 2L)
  )
})


test_that("ffp_stats reflects the mean imposed by a view", {
  fit <- make_stats_test_fit()

  stats <- ffp_stats(fit)

  equity <- stats |>
    dplyr::filter(variable == "equity")

  expect_equal(
    equity$mean[equity$distribution == "prior"],
    0,
    tolerance = 1e-12
  )

  expect_equal(
    equity$mean[equity$distribution == "full_confidence"],
    0.02,
    tolerance = 1e-7
  )
})


test_that("fitted statistics agree with direct probability-weighted calculations", {
  fit <- make_stats_test_fit()

  stats <- ffp_stats(fit)

  prior <- stats |>
    dplyr::filter(distribution == "prior") |>
    dplyr::select(-distribution)

  full_confidence <- stats |>
    dplyr::filter(distribution == "full_confidence") |>
    dplyr::select(-distribution)

  expected_prior <- ffp_stats(
    fit$model$scenarios,
    p = fit$prior
  )

  expected_full_confidence <- ffp_stats(
    fit$model$scenarios,
    p = fit$posterior
  )

  expect_equal(
    prior,
    tibble::as_tibble(expected_prior)
  )

  expect_equal(
    full_confidence,
    tibble::as_tibble(expected_full_confidence)
  )
})


# Opinion pooling ---------------------------------------------------------

test_that("opinion pooling preserves prior and full-confidence statistics", {
  pooled <- make_stats_test_pool()

  fit_stats <- ffp_stats(pooled$fit)
  pooled_stats <- ffp_stats(pooled)

  expect_equal(
    dplyr::filter(fit_stats, distribution != "posterior"),
    dplyr::filter(pooled_stats, distribution != "posterior")
  )
})


test_that("posterior statistics use confidence-weighted probabilities", {
  pooled <- make_stats_test_pool()

  actual <- ffp_stats(pooled) |>
    dplyr::filter(distribution == "posterior") |>
    dplyr::select(-distribution)

  expected <- ffp_stats(
    pooled$fit$model$scenarios,
    p = pooled$posterior
  )

  expect_equal(
    actual,
    tibble::as_tibble(expected)
  )
})


test_that("zero confidence recovers prior statistics", {
  stats <- make_stats_test_pool(confidence = 0) |>
    ffp_stats()

  prior <- stats |>
    dplyr::filter(distribution == "prior") |>
    dplyr::select(-distribution)

  posterior <- stats |>
    dplyr::filter(distribution == "posterior") |>
    dplyr::select(-distribution)

  expect_equal(prior, posterior)
})


test_that("full confidence recovers full-confidence statistics", {
  stats <- make_stats_test_pool(confidence = 1) |>
    ffp_stats()

  full_confidence <- stats |>
    dplyr::filter(distribution == "full_confidence") |>
    dplyr::select(-distribution)

  posterior <- stats |>
    dplyr::filter(distribution == "posterior") |>
    dplyr::select(-distribution)

  expect_equal(full_confidence, posterior)
})


test_that("posterior means are linear in confidence", {
  confidence <- 0.40

  stats <- make_stats_test_pool(
    confidence = confidence
  ) |>
    ffp_stats()

  prior <- stats$mean[stats$distribution == "prior"]

  full_confidence <- stats$mean[
    stats$distribution == "full_confidence"
  ]

  posterior <- stats$mean[
    stats$distribution == "posterior"
  ]

  expected <- (1 - confidence) * prior +
    confidence * full_confidence

  expect_equal(
    posterior,
    expected,
    tolerance = 1e-12
  )
})


# Analytical benchmark ----------------------------------------------------

test_that("Bernoulli moments match analytical values after opinion pooling", {
  scenarios <- data.frame(
    outage = c(1, 0, 0, 0),
    utility = c(-0.12, 0.01, 0.02, 0.03)
  )

  fit <- ffp_model(scenarios) |>
    ffp_prior(prior_uniform()) |>
    ffp_view(
      view_probability(outage == 1, target = 0.75)
    ) |>
    ffp_fit()

  pooled <- ffp_opinion_pooling(
    fit,
    confidence = 0.40
  )

  stats <- ffp_stats(pooled) |>
    dplyr::filter(variable == "outage")

  q <- c(0.25, 0.75, 0.45)

  expected_sd <- sqrt(q * (1 - q))

  expected_skewness <- (1 - 2 * q) /
    sqrt(q * (1 - q))

  expected_excess_kurtosis <- 1 / (q * (1 - q)) - 6

  expect_identical(
    stats$distribution,
    c("prior", "full_confidence", "posterior")
  )

  expect_equal(
    stats$mean,
    q,
    tolerance = 1e-7
  )

  expect_equal(
    stats$sd,
    expected_sd,
    tolerance = 1e-7
  )

  expect_equal(
    stats$skewness,
    expected_skewness,
    tolerance = 1e-7
  )

  expect_equal(
    stats$excess_kurtosis,
    expected_excess_kurtosis,
    tolerance = 1e-7
  )

  expect_gt(
    stats$sd[stats$distribution == "posterior"],
    max(stats$sd[stats$distribution != "posterior"])
  )
})


# Tibble coercion ---------------------------------------------------------

test_that("as_tibble returns a conventional tibble", {
  stats <- ffp_stats(make_stats_test_pool())

  out <- tibble::as_tibble(stats)

  expect_s3_class(out, "tbl_df")
  expect_false(inherits(out, "ffp_stats"))

  expect_identical(
    class(out),
    c("tbl_df", "tbl", "data.frame")
  )

  expect_identical(names(out), names(stats))
  expect_identical(nrow(out), nrow(stats))

  expect_null(attr(out, "n_scenarios"))
  expect_null(attr(out, "confidence"))

  expect_identical(out$variable, stats$variable)
  expect_identical(out$distribution, stats$distribution)
  expect_identical(out$mean, stats$mean)
  expect_identical(out$sd, stats$sd)
  expect_identical(out$skewness, stats$skewness)

  expect_identical(
    out$excess_kurtosis,
    stats$excess_kurtosis
  )
})


# Printing ----------------------------------------------------------------

test_that("printing ffp_stats displays only the underlying tibble", {
  stats <- ffp_stats(make_stats_test_pool())

  actual <- capture.output(
    print(stats, n = Inf, width = Inf)
  )

  expected <- capture.output(
    print(
      tibble::as_tibble(stats),
      n = Inf,
      width = Inf
    )
  )

  expect_identical(actual, expected)
})


test_that("printing ffp_stats returns the original object invisibly", {
  stats <- ffp_stats(make_stats_test_scenarios())

  capture.output(
    result <- withVisible(print(stats))
  )

  expect_false(result$visible)
  expect_identical(result$value, stats)
})


test_that("printing ffp_stats does not emit informational messages", {
  stats <- ffp_stats(make_stats_test_pool())

  expect_no_message(
    capture.output(print(stats))
  )
})


# Tidyverse integration ---------------------------------------------------

test_that("filter works directly on ffp_stats objects", {
  stats <- ffp_stats(make_stats_test_pool())

  actual <- stats |>
    dplyr::filter(distribution == "posterior")

  expected <- tibble::as_tibble(stats) |>
    dplyr::filter(distribution == "posterior")

  expect_identical(actual, expected)

  expect_identical(nrow(actual), 2L)
  expect_false(inherits(actual, "ffp_stats"))

  expect_true(all(actual$distribution == "posterior"))

  expect_null(attr(actual, "n_scenarios"))
  expect_null(attr(actual, "confidence"))
})


test_that("select works directly on ffp_stats objects", {
  stats <- ffp_stats(make_stats_test_pool())

  actual <- stats |>
    dplyr::select(variable, distribution, mean, sd)

  expected <- tibble::as_tibble(stats) |>
    dplyr::select(variable, distribution, mean, sd)

  expect_identical(actual, expected)

  expect_false(inherits(actual, "ffp_stats"))

  expect_named(
    actual,
    c("variable", "distribution", "mean", "sd")
  )
})


test_that("mutate works directly on ffp_stats objects", {
  stats <- ffp_stats(make_stats_test_pool())

  actual <- stats |>
    dplyr::mutate(ratio = mean / sd)

  expected <- tibble::as_tibble(stats) |>
    dplyr::mutate(ratio = mean / sd)

  expect_identical(actual, expected)
  expect_false(inherits(actual, "ffp_stats"))

  expect_equal(
    actual$ratio,
    stats$mean / stats$sd
  )
})


test_that("arrange works directly on ffp_stats objects", {
  stats <- ffp_stats(make_stats_test_pool())

  actual <- stats |>
    dplyr::arrange(dplyr::desc(excess_kurtosis))

  expected <- tibble::as_tibble(stats) |>
    dplyr::arrange(dplyr::desc(excess_kurtosis))

  expect_identical(actual, expected)
  expect_false(inherits(actual, "ffp_stats"))
})


test_that("rename returns a conventional tibble", {
  stats <- ffp_stats(make_stats_test_pool())

  actual <- stats |>
    dplyr::rename(volatility = sd)

  expected <- tibble::as_tibble(stats) |>
    dplyr::rename(volatility = sd)

  expect_identical(actual, expected)
  expect_false(inherits(actual, "ffp_stats"))

  expect_true("volatility" %in% names(actual))
  expect_false("sd" %in% names(actual))
})


test_that("ffp_stats supports direct reshaping with tidyr", {
  stats <- ffp_stats(make_stats_test_pool())

  wide <- stats |>
    dplyr::select(variable, distribution, mean) |>
    tidyr::pivot_wider(
      names_from = distribution,
      values_from = mean
    )

  expect_s3_class(wide, "tbl_df")

  expect_named(
    wide,
    c("variable", "prior", "full_confidence", "posterior")
  )

  expect_identical(nrow(wide), 2L)

  expect_equal(
    wide$prior,
    stats$mean[stats$distribution == "prior"]
  )

  expect_equal(
    wide$posterior,
    stats$mean[stats$distribution == "posterior"]
  )
})


test_that("subsetting returns conventional tibble behavior", {
  stats <- ffp_stats(make_stats_test_pool())

  out <- tibble::as_tibble(stats)

  expect_identical(stats[1, ], out[1, ])
  expect_identical(stats[, 1], out[, 1])
  expect_identical(stats[1:2, 1:3], out[1:2, 1:3])

  expect_identical(
    stats[, 1, drop = TRUE],
    out$variable
  )

  expect_false(inherits(stats[1, ], "ffp_stats"))
  expect_false(inherits(stats[, 1], "ffp_stats"))
})


test_that("data manipulation preserves the original ffp_stats object", {
  stats <- ffp_stats(make_stats_test_pool())

  original <- stats

  transformed <- stats |>
    dplyr::filter(distribution == "posterior") |>
    dplyr::select(variable, mean) |>
    dplyr::mutate(mean = 100 * mean)

  expect_false(inherits(transformed, "ffp_stats"))

  expect_identical(stats, original)
  expect_s3_class(stats, "ffp_stats")

  expect_s3_class(
    summary(stats, statistic = "mean"),
    "summary_ffp_stats"
  )
})


# Summary methods ---------------------------------------------------------

test_that("summary extracts all statistics for a single variable", {
  stats <- ffp_stats(make_stats_test_scenarios())

  result <- summary(
    stats,
    variable = "equity"
  )

  out <- tibble::as_tibble(result)

  expect_s3_class(result, "summary_ffp_stats")

  expect_identical(result$view, "variable")
  expect_identical(result$label, "equity")

  expect_named(out, c("statistic", "value"))

  expect_identical(
    out$statistic,
    c("mean", "sd", "skewness", "excess_kurtosis")
  )

  expect_equal(
    out$value,
    c(
      stats$mean[1L],
      stats$sd[1L],
      stats$skewness[1L],
      stats$excess_kurtosis[1L]
    )
  )
})


test_that("summary compares one statistic across variables", {
  stats <- ffp_stats(make_stats_test_scenarios())

  result <- summary(
    stats,
    statistic = "sd"
  )

  out <- tibble::as_tibble(result)

  expect_s3_class(result, "summary_ffp_stats")

  expect_identical(result$view, "statistic")
  expect_identical(result$label, "sd")

  expect_named(out, c("variable", "value"))

  expect_identical(out$variable, stats$variable)
  expect_identical(out$value, stats$sd)
})


test_that("summary supports all four descriptive statistics", {
  stats <- ffp_stats(make_stats_test_pool())

  statistics <- c(
    "mean",
    "sd",
    "skewness",
    "excess_kurtosis"
  )

  purrr::walk(statistics, function(statistic) {
    result <- summary(
      stats,
      statistic = statistic
    )

    out <- tibble::as_tibble(result)

    expect_s3_class(result, "summary_ffp_stats")

    expect_identical(result$label, statistic)

    expect_equal(
      out$prior,
      stats[[statistic]][stats$distribution == "prior"]
    )

    expect_equal(
      out$full_confidence,
      stats[[statistic]][stats$distribution == "full_confidence"]
    )

    expect_equal(
      out$posterior,
      stats[[statistic]][stats$distribution == "posterior"]
    )
  })
})


test_that("summary preserves missing posterior statistics before pooling", {
  stats <- ffp_stats(make_stats_test_fit())

  out <- summary(
    stats,
    variable = "equity"
  ) |>
    tibble::as_tibble()

  expect_named(
    out,
    c(
      "statistic",
      "prior",
      "full_confidence",
      "posterior",
      "full_confidence_change",
      "posterior_change"
    )
  )

  expect_identical(out$posterior, rep(NA_real_, 4L))

  expect_identical(
    out$posterior_change,
    rep(NA_real_, 4L)
  )

  expect_equal(
    out$full_confidence_change,
    out$full_confidence - out$prior
  )
})


test_that("summary measures changes relative to the prior", {
  stats <- ffp_stats(make_stats_test_pool())

  by_variable <- summary(
    stats,
    variable = "equity"
  ) |>
    tibble::as_tibble()

  by_statistic <- summary(
    stats,
    statistic = "excess_kurtosis"
  ) |>
    tibble::as_tibble()

  expect_equal(
    by_variable$full_confidence_change,
    by_variable$full_confidence - by_variable$prior
  )

  expect_equal(
    by_variable$posterior_change,
    by_variable$posterior - by_variable$prior
  )

  expect_equal(
    by_statistic$full_confidence_change,
    by_statistic$full_confidence - by_statistic$prior
  )

  expect_equal(
    by_statistic$posterior_change,
    by_statistic$posterior - by_statistic$prior
  )
})


test_that("summary printing returns the original object invisibly", {
  stats <- ffp_stats(make_stats_test_pool())

  result <- summary(
    stats,
    variable = "equity"
  )

  capture.output(
    printed <- withVisible(print(result))
  )

  expect_false(printed$visible)
  expect_identical(printed$value, result)
})


# Validation --------------------------------------------------------------

test_that("ffp_stats rejects incompatible probability sizes", {
  expect_error(
    ffp_stats(
      c(1, 2, 3),
      p = c(0.50, 0.50)
    )
  )
})


test_that("ffp_stats rejects invalid probabilities", {
  x <- c(1, 2, 3)

  expect_error(
    ffp_stats(x, p = c(-0.10, 0.50, 0.60))
  )

  expect_error(
    ffp_stats(x, p = c(0.10, 0.20, 0.30))
  )
})


test_that("ffp_stats rejects non-finite scenarios", {
  expect_error(ffp_stats(c(1, NA_real_, 3)))
  expect_error(ffp_stats(c(1, NaN, 3)))
  expect_error(ffp_stats(c(1, Inf, 3)))
  expect_error(ffp_stats(c(1, -Inf, 3)))
})


test_that("ffp_stats rejects empty inputs", {
  expect_error(ffp_stats(numeric()))

  expect_error(
    ffp_stats(matrix(numeric(), nrow = 0L, ncol = 2L))
  )

  expect_error(
    ffp_stats(matrix(numeric(), nrow = 2L, ncol = 0L))
  )
})


test_that("ffp_stats rejects non-numeric scenario data", {
  expect_error(
    ffp_stats(c("a", "b", "c"))
  )

  expect_error(
    ffp_stats(
      data.frame(regime = c("low", "high"))
    )
  )
})


test_that("ffp_stats rejects invalid variable names", {
  x <- matrix(1:6, ncol = 2L)

  colnames(x) <- c("asset", "asset")

  expect_error(ffp_stats(x))

  colnames(x) <- c("asset", "")

  expect_error(ffp_stats(x))

  colnames(x) <- c("asset", NA_character_)

  expect_error(ffp_stats(x))
})


test_that("ffp_stats rejects discontinued tail arguments", {
  x <- c(-1, 0, 1)

  expect_error(ffp_stats(x, prob = 0.05))
  expect_error(ffp_stats(x, tail_prob = 0.05))
  expect_error(ffp_stats(x, confidence = 0.95))
})


test_that("fitted objects reject externally supplied probabilities", {
  fit <- make_stats_test_fit()

  pooled <- ffp_opinion_pooling(
    fit,
    confidence = 0.40
  )

  p <- rep(0.20, 5L)

  expect_error(ffp_stats(fit, p = p))
  expect_error(ffp_stats(pooled, p = p))
})


test_that("summary requires exactly one selector", {
  stats <- ffp_stats(make_stats_test_scenarios())

  expect_error(summary(stats))

  expect_error(
    summary(
      stats,
      variable = "equity",
      statistic = "mean"
    )
  )
})


test_that("summary rejects invalid variables", {
  stats <- ffp_stats(make_stats_test_scenarios())

  expect_error(summary(stats, variable = "unknown"))
  expect_error(summary(stats, variable = ""))
  expect_error(summary(stats, variable = NA_character_))
  expect_error(summary(stats, variable = 1))

  expect_error(
    summary(stats, variable = c("equity", "bonds"))
  )
})


test_that("summary rejects invalid or discontinued statistics", {
  stats <- ffp_stats(make_stats_test_scenarios())

  expect_error(summary(stats, statistic = "unknown"))
  expect_error(summary(stats, statistic = ""))
  expect_error(summary(stats, statistic = NA_character_))
  expect_error(summary(stats, statistic = "kurtosis"))
  expect_error(summary(stats, statistic = "quantile"))
  expect_error(summary(stats, statistic = "expected_shortfall"))
  expect_error(summary(stats, statistic = "ens"))

  expect_error(
    summary(stats, statistic = c("mean", "sd"))
  )
})

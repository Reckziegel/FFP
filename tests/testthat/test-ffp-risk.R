# Helpers -----------------------------------------------------------------

make_risk_test_scenarios <- function() {
  data.frame(
    equity = c(-0.08, -0.03, 0.01, 0.04, 0.06),
    bonds = c(0.03, 0.02, 0.01, 0.00, -0.01)
  )
}


make_risk_test_model <- function() {
  make_risk_test_scenarios() |>
    ffp_model() |>
    ffp_prior(prior_uniform())
}


make_risk_test_fit <- function() {
  make_risk_test_model() |>
    ffp_view(
      view_mean(equity, target = 0.02)
    ) |>
    ffp_fit()
}


make_risk_test_pool <- function(confidence = 0.40) {
  make_risk_test_fit() |>
    ffp_opinion_pooling(confidence = confidence)
}


make_risk_regime_scenarios <- function() {
  data.frame(
    hawkish = rep(c(1, 0), each = 10),
    equities = c(
      -0.09, -0.05, -0.03, -0.01, 0.00,
      0.02,  0.03,  0.04,  0.05, 0.06,
      -0.16, -0.10, -0.04,  0.00, 0.02,
      0.04,  0.05,  0.07,  0.08, 0.10
    ),
    bonds = c(
      -0.08, -0.06, -0.05, -0.04, -0.02,
      0.01, -0.01,  0.03,  0.00,  0.02,
      0.08,  0.06,  0.05,  0.04,  0.03,
      0.02,  0.01,  0.00, -0.01, -0.03
    )
  )
}


make_risk_regime_pool <- function() {
  make_risk_regime_scenarios() |>
    ffp_model() |>
    ffp_prior(prior_uniform()) |>
    ffp_view(
      view_probability(hawkish == 1, target = 0.80)
    ) |>
    ffp_fit() |>
    ffp_opinion_pooling(confidence = 0.50)
}


# Output contract ---------------------------------------------------------

test_that("ffp_risk returns a tibble subclass", {
  risk <- ffp_risk(make_risk_test_scenarios())

  expect_s3_class(risk, "ffp_risk")
  expect_s3_class(risk, "tbl_df")
  expect_s3_class(risk, "data.frame")

  expect_true(tibble::is_tibble(risk))

  expect_identical(
    class(risk),
    c("ffp_risk", "tbl_df", "tbl", "data.frame")
  )
})


test_that("ffp_risk returns a stable schema for scenario data", {
  risk <- ffp_risk(make_risk_test_scenarios())

  expect_named(
    risk,
    c(
      "variable",
      "value_at_risk",
      "expected_shortfall"
    )
  )

  expect_identical(nrow(risk), 2L)
  expect_identical(ncol(risk), 3L)

  expect_identical(
    risk$variable,
    c("equity", "bonds")
  )

  expect_type(risk$variable, "character")
  expect_type(risk$value_at_risk, "double")
  expect_type(risk$expected_shortfall, "double")
})


test_that("fitted models and opinion pools share the same schema", {
  fit <- make_risk_test_fit()

  pooled <- ffp_opinion_pooling(
    fit,
    confidence = 0.40
  )

  fit_risk <- ffp_risk(fit)
  pooled_risk <- ffp_risk(pooled)

  expected_names <- c(
    "variable",
    "distribution",
    "value_at_risk",
    "expected_shortfall"
  )

  expect_named(fit_risk, expected_names)
  expect_named(pooled_risk, expected_names)

  expect_identical(nrow(fit_risk), 6L)
  expect_identical(nrow(pooled_risk), 6L)

  expect_identical(
    fit_risk$variable,
    pooled_risk$variable
  )

  expect_identical(
    fit_risk$distribution,
    pooled_risk$distribution
  )

  expect_identical(
    fit_risk$distribution,
    rep(
      c("prior", "full_confidence", "posterior"),
      each = 2L
    )
  )

  expect_identical(
    fit_risk$variable,
    rep(c("equity", "bonds"), 3L)
  )
})


test_that("ffp_risk stores metadata as attributes", {
  scenarios <- make_risk_test_scenarios()
  fit <- make_risk_test_fit()

  pooled <- ffp_opinion_pooling(
    fit,
    confidence = 0.40
  )

  single_risk <- ffp_risk(scenarios, tail_prob = 0.05)
  fit_risk <- ffp_risk(fit, tail_prob = 0.05)
  pooled_risk <- ffp_risk(pooled, tail_prob = 0.05)

  expect_identical(attr(single_risk, "n_scenarios"), 5L)
  expect_identical(attr(fit_risk, "n_scenarios"), 5L)
  expect_identical(attr(pooled_risk, "n_scenarios"), 5L)

  expect_equal(attr(single_risk, "tail_prob"), 0.05)
  expect_equal(attr(fit_risk, "tail_prob"), 0.05)
  expect_equal(attr(pooled_risk, "tail_prob"), 0.05)

  expect_null(attr(single_risk, "confidence"))
  expect_null(attr(fit_risk, "confidence"))

  expect_equal(
    attr(pooled_risk, "confidence"),
    0.40
  )
})


test_that("ffp_risk uses a default tail probability of 1%", {
  scenarios <- make_risk_test_scenarios()

  implicit <- ffp_risk(scenarios)
  explicit <- ffp_risk(scenarios, tail_prob = 0.01)

  expect_identical(implicit, explicit)

  expect_equal(
    attr(implicit, "tail_prob"),
    0.01
  )
})


test_that("ffp_risk excludes descriptive statistics and ENS measures", {
  risk <- ffp_risk(make_risk_test_pool())

  excluded <- c(
    "mean",
    "sd",
    "skewness",
    "kurtosis",
    "excess_kurtosis",
    "quantile",
    "ens",
    "effective_scenarios",
    "scenario_share",
    "ens_change",
    "ens_retained"
  )

  expect_false(any(excluded %in% names(risk)))
})


# Value at Risk -----------------------------------------------------------

test_that("ffp_risk computes loss-oriented risk measures", {
  x <- c(-0.10, -0.05, 0.00, 0.05, 0.10)

  risk <- ffp_risk(x, tail_prob = 0.20)

  expect_identical(risk$variable, "x")

  expect_equal(risk$value_at_risk, 0.10)
  expect_equal(risk$expected_shortfall, 0.10)
})


test_that("ffp_risk uses flexible probabilities", {
  x <- c(-3, -1, 2)

  p <- as_ffp(c(0.10, 0.40, 0.50))

  risk <- ffp_risk(
    x,
    p = p,
    tail_prob = 0.25
  )

  expect_equal(risk$value_at_risk, 1)
  expect_equal(risk$expected_shortfall, 1.80)
})


test_that("numeric and ffp probabilities produce identical results", {
  x <- c(-3, -1, 2)

  p <- c(0.10, 0.40, 0.50)

  numeric_risk <- ffp_risk(
    x,
    p = p,
    tail_prob = 0.25
  )

  flexible_risk <- ffp_risk(
    x,
    p = as_ffp(p),
    tail_prob = 0.25
  )

  expect_identical(
    numeric_risk,
    flexible_risk
  )
})


test_that("uniform probabilities reproduce the default behavior", {
  scenarios <- make_risk_test_scenarios()

  implicit <- ffp_risk(
    scenarios,
    tail_prob = 0.30
  )

  explicit <- ffp_risk(
    scenarios,
    p = rep(0.20, 5L),
    tail_prob = 0.30
  )

  expect_equal(implicit, explicit)
})


test_that("VaR uses the lower generalized inverse of the CDF", {
  x <- c(-0.20, -0.10, 0.00, 0.10)

  p <- c(0.05, 0.15, 0.30, 0.50)

  risk_05 <- ffp_risk(x, p = p, tail_prob = 0.05)
  risk_20 <- ffp_risk(x, p = p, tail_prob = 0.20)
  risk_50 <- ffp_risk(x, p = p, tail_prob = 0.50)

  expect_equal(risk_05$value_at_risk, 0.20)
  expect_equal(risk_20$value_at_risk, 0.10)
  expect_equal(risk_50$value_at_risk, 0)
})


test_that("VaR does not interpolate between discrete scenarios", {
  x <- c(-0.20, -0.04, 0.01)

  p <- c(0.05, 0.10, 0.85)

  risk <- ffp_risk(
    x,
    p = p,
    tail_prob = 0.10
  )

  expect_equal(risk$value_at_risk, 0.04)
})


# Expected Shortfall ------------------------------------------------------

test_that("Expected Shortfall uses exactly the requested tail mass", {
  x <- c(-10, -2, 1, 3)

  p <- c(0.05, 0.35, 0.30, 0.30)

  risk <- ffp_risk(
    x,
    p = p,
    tail_prob = 0.20
  )

  expected <- (10 * 0.05 + 2 * 0.15) / 0.20

  expect_equal(risk$value_at_risk, 2)
  expect_equal(risk$expected_shortfall, expected)
  expect_equal(risk$expected_shortfall, 4)
})


test_that("Expected Shortfall handles partial mass at the quantile", {
  x <- c(-0.20, -0.04, 0.01)

  p <- c(0.05, 0.10, 0.85)

  risk <- ffp_risk(
    x,
    p = p,
    tail_prob = 0.10
  )

  expect_equal(risk$value_at_risk, 0.04)
  expect_equal(risk$expected_shortfall, 0.12)
})


test_that("Expected Shortfall handles repeated values at the quantile", {
  x <- c(-10, -2, -2, 3)

  p <- c(0.05, 0.10, 0.25, 0.60)

  risk <- ffp_risk(
    x,
    p = p,
    tail_prob = 0.20
  )

  expect_equal(risk$value_at_risk, 2)
  expect_equal(risk$expected_shortfall, 4)
})


test_that("splitting a scenario preserves both risk measures", {
  original <- ffp_risk(
    x = c(-0.20, -0.04, 0.01),
    p = c(0.05, 0.10, 0.85),
    tail_prob = 0.10
  )

  split <- ffp_risk(
    x = c(-0.20, -0.04, -0.04, 0.01),
    p = c(0.05, 0.03, 0.07, 0.85),
    tail_prob = 0.10
  )

  expect_equal(
    original$value_at_risk,
    split$value_at_risk
  )

  expect_equal(
    original$expected_shortfall,
    split$expected_shortfall
  )
})


test_that("Expected Shortfall cannot be smaller than VaR", {
  x <- c(-0.20, -0.08, -0.02, 0.01, 0.05)

  p <- c(0.03, 0.07, 0.20, 0.30, 0.40)

  tail_probs <- c(0.01, 0.05, 0.10, 0.20, 0.50, 0.90)

  purrr::walk(tail_probs, function(alpha) {
    risk <- ffp_risk(
      x,
      p = p,
      tail_prob = alpha
    )

    expect_gte(
      risk$expected_shortfall + 1e-12,
      risk$value_at_risk
    )
  })
})


# Numerical precision -----------------------------------------------------

test_that("equivalent tail probabilities produce equivalent risk measures", {
  x <- c(-0.18, -0.02, 0.01)

  p <- c(0.05, 0.15, 0.80)

  direct <- ffp_risk(
    x,
    p = p,
    tail_prob = 0.05
  )

  complement <- ffp_risk(
    x,
    p = p,
    tail_prob = 1 - 0.95
  )

  expect_equal(direct$value_at_risk, 0.18)
  expect_equal(direct$expected_shortfall, 0.18)

  expect_equal(
    direct$value_at_risk,
    complement$value_at_risk,
    tolerance = 1e-12
  )

  expect_equal(
    direct$expected_shortfall,
    complement$expected_shortfall,
    tolerance = 1e-12
  )
})


test_that("numerical tolerance preserves genuine quantile transitions", {
  x <- c(-0.18, -0.02, 0.01)

  p <- c(0.05, 0.15, 0.80)

  below <- ffp_risk(
    x,
    p = p,
    tail_prob = 0.05 - 1e-8
  )

  boundary <- ffp_risk(
    x,
    p = p,
    tail_prob = 0.05
  )

  above <- ffp_risk(
    x,
    p = p,
    tail_prob = 0.05 + 1e-8
  )

  expect_equal(below$value_at_risk, 0.18)
  expect_equal(boundary$value_at_risk, 0.18)
  expect_equal(above$value_at_risk, 0.02)

  expect_lt(
    above$expected_shortfall,
    boundary$expected_shortfall
  )
})


test_that("very small tail probabilities select the worst supported outcome", {
  x <- c(-0.50, -0.10, 0.02)

  p <- c(0.001, 0.099, 0.900)

  risk <- ffp_risk(
    x,
    p = p,
    tail_prob = 1e-10
  )

  expect_equal(risk$value_at_risk, 0.50)
  expect_equal(risk$expected_shortfall, 0.50)
})


# Mathematical properties -------------------------------------------------

test_that("risk measures are positively homogeneous", {
  x <- c(-0.20, -0.04, 0.01)

  p <- c(0.05, 0.10, 0.85)

  original <- ffp_risk(
    x,
    p = p,
    tail_prob = 0.10
  )

  scaled <- ffp_risk(
    100 * x,
    p = p,
    tail_prob = 0.10
  )

  expect_equal(
    scaled$value_at_risk,
    100 * original$value_at_risk
  )

  expect_equal(
    scaled$expected_shortfall,
    100 * original$expected_shortfall
  )
})


test_that("adding a constant return reduces both risk measures", {
  x <- c(-0.20, -0.04, 0.01)

  p <- c(0.05, 0.10, 0.85)

  shift <- 0.03

  original <- ffp_risk(
    x,
    p = p,
    tail_prob = 0.10
  )

  translated <- ffp_risk(
    x + shift,
    p = p,
    tail_prob = 0.10
  )

  expect_equal(
    translated$value_at_risk,
    original$value_at_risk - shift
  )

  expect_equal(
    translated$expected_shortfall,
    original$expected_shortfall - shift
  )
})


test_that("larger tail probabilities produce non-increasing risk measures", {
  x <- c(-0.20, -0.08, -0.02, 0.01, 0.05)

  p <- c(0.03, 0.07, 0.20, 0.30, 0.40)

  tail_probs <- c(0.01, 0.05, 0.10, 0.20, 0.50, 0.90)

  measures <- vapply(
    tail_probs,
    function(alpha) {
      risk <- ffp_risk(
        x,
        p = p,
        tail_prob = alpha
      )

      c(
        risk$value_at_risk,
        risk$expected_shortfall
      )
    },
    FUN.VALUE = numeric(2L)
  )

  expect_true(all(diff(measures[1L, ]) <= 1e-12))
  expect_true(all(diff(measures[2L, ]) <= 1e-12))
})


test_that("joint permutations preserve risk measures", {
  x <- c(-0.20, -0.08, -0.02, 0.01, 0.05)

  p <- c(0.03, 0.07, 0.20, 0.30, 0.40)

  index <- c(5L, 2L, 4L, 1L, 3L)

  original <- ffp_risk(
    x,
    p = p,
    tail_prob = 0.15
  )

  permuted <- ffp_risk(
    x[index],
    p = p[index],
    tail_prob = 0.15
  )

  expect_equal(original, permuted)
})


test_that("Expected Shortfall is subadditive", {
  x <- c(-0.20, 0.01, 0.01, 0.01, 0.01)

  y <- c(0.01, -0.20, 0.01, 0.01, 0.01)

  risk_x <- ffp_risk(x, tail_prob = 0.30)
  risk_y <- ffp_risk(y, tail_prob = 0.30)

  portfolio <- ffp_risk(
    x + y,
    tail_prob = 0.30
  )

  expect_lte(
    portfolio$expected_shortfall,
    risk_x$expected_shortfall +
      risk_y$expected_shortfall + 1e-12
  )
})


# Special cases -----------------------------------------------------------

test_that("profitable tails are not truncated at zero", {
  x <- c(0.01, 0.02, 0.03, 0.04)

  risk <- ffp_risk(x, tail_prob = 0.50)

  expect_equal(risk$value_at_risk, -0.02)
  expect_equal(risk$expected_shortfall, -0.015)
})


test_that("constant positive returns produce negative risk measures", {
  risk <- ffp_risk(
    rep(0.02, 100L),
    tail_prob = 0.05
  )

  expect_equal(risk$value_at_risk, -0.02)
  expect_equal(risk$expected_shortfall, -0.02)
})


test_that("constant negative returns produce positive risk measures", {
  risk <- ffp_risk(
    rep(-0.02, 100L),
    tail_prob = 0.05
  )

  expect_equal(risk$value_at_risk, 0.02)
  expect_equal(risk$expected_shortfall, 0.02)
})


test_that("a single scenario defines both risk measures", {
  risk <- ffp_risk(
    -0.15,
    tail_prob = 0.01
  )

  expect_equal(risk$value_at_risk, 0.15)
  expect_equal(risk$expected_shortfall, 0.15)
})


test_that("zero-probability scenarios are excluded from the tail", {
  x <- c(-1000, -0.10, 0.02, 1000)

  p <- c(0, 0.20, 0.80, 0)

  actual <- ffp_risk(
    x,
    p = p,
    tail_prob = 0.10
  )

  expected <- ffp_risk(
    c(-0.10, 0.02),
    p = c(0.20, 0.80),
    tail_prob = 0.10
  )

  expect_equal(actual$value_at_risk, 0.10)
  expect_equal(actual$expected_shortfall, 0.10)

  expect_equal(
    actual$value_at_risk,
    expected$value_at_risk
  )

  expect_equal(
    actual$expected_shortfall,
    expected$expected_shortfall
  )
})


test_that("concentrated probabilities select the supported scenario", {
  x <- c(-0.50, 0.02, 0.15)

  p <- c(0, 1, 0)

  risk <- ffp_risk(
    x,
    p = p,
    tail_prob = 0.05
  )

  expect_equal(risk$value_at_risk, -0.02)
  expect_equal(risk$expected_shortfall, -0.02)
})


# Input preparation -------------------------------------------------------

test_that("ffp_risk preserves matrix column names", {
  scenarios <- as.matrix(make_risk_test_scenarios())

  risk <- ffp_risk(scenarios)

  expect_identical(
    risk$variable,
    c("equity", "bonds")
  )
})


test_that("ffp_risk ignores non-numeric data frame columns", {
  scenarios <- make_risk_test_scenarios()

  extended <- data.frame(
    date = as.Date("2026-01-01") + 0:4,
    regime = c("A", "A", "B", "B", "B"),
    scenarios
  )

  expect_identical(
    ffp_risk(extended),
    ffp_risk(scenarios)
  )
})


test_that("matrix and data frame inputs produce equivalent risk measures", {
  scenarios <- make_risk_test_scenarios()

  expect_equal(
    ffp_risk(scenarios, tail_prob = 0.30),
    ffp_risk(as.matrix(scenarios), tail_prob = 0.30)
  )
})


# Fitted models -----------------------------------------------------------

test_that("risk measures are unchanged in the absence of views", {
  fit <- make_risk_test_model() |>
    ffp_fit()

  risk <- ffp_risk(fit, tail_prob = 0.30)

  prior <- risk |>
    dplyr::filter(distribution == "prior") |>
    dplyr::select(-distribution)

  full_confidence <- risk |>
    dplyr::filter(distribution == "full_confidence") |>
    dplyr::select(-distribution)

  expect_equal(prior, full_confidence)
})


test_that("posterior risk measures are missing before pooling", {
  risk <- ffp_risk(
    make_risk_test_fit(),
    tail_prob = 0.30
  )

  posterior <- risk |>
    dplyr::filter(distribution == "posterior")

  expect_identical(nrow(posterior), 2L)

  expect_identical(
    posterior$value_at_risk,
    rep(NA_real_, 2L)
  )

  expect_identical(
    posterior$expected_shortfall,
    rep(NA_real_, 2L)
  )
})


test_that("fitted risk measures agree with direct weighted calculations", {
  fit <- make_risk_test_fit()

  risk <- ffp_risk(fit, tail_prob = 0.30)

  prior <- risk |>
    dplyr::filter(distribution == "prior") |>
    dplyr::select(-distribution)

  full_confidence <- risk |>
    dplyr::filter(distribution == "full_confidence") |>
    dplyr::select(-distribution)

  expected_prior <- ffp_risk(
    fit$model$scenarios,
    p = fit$prior,
    tail_prob = 0.30
  )

  expected_full_confidence <- ffp_risk(
    fit$model$scenarios,
    p = fit$posterior,
    tail_prob = 0.30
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

test_that("opinion pooling preserves prior and full-confidence risk measures", {
  pooled <- make_risk_test_pool()

  fit_risk <- ffp_risk(
    pooled$fit,
    tail_prob = 0.30
  )

  pooled_risk <- ffp_risk(
    pooled,
    tail_prob = 0.30
  )

  expect_equal(
    dplyr::filter(fit_risk, distribution != "posterior"),
    dplyr::filter(pooled_risk, distribution != "posterior")
  )
})


test_that("posterior risk uses confidence-weighted probabilities", {
  pooled <- make_risk_test_pool()

  actual <- ffp_risk(
    pooled,
    tail_prob = 0.30
  ) |>
    dplyr::filter(distribution == "posterior") |>
    dplyr::select(-distribution)

  expected <- ffp_risk(
    pooled$fit$model$scenarios,
    p = pooled$posterior,
    tail_prob = 0.30
  )

  expect_equal(
    actual,
    tibble::as_tibble(expected)
  )
})


test_that("zero confidence recovers prior risk measures", {
  risk <- make_risk_test_pool(confidence = 0) |>
    ffp_risk(tail_prob = 0.30)

  prior <- risk |>
    dplyr::filter(distribution == "prior") |>
    dplyr::select(-distribution)

  posterior <- risk |>
    dplyr::filter(distribution == "posterior") |>
    dplyr::select(-distribution)

  expect_equal(prior, posterior)
})


test_that("full confidence recovers full-confidence risk measures", {
  risk <- make_risk_test_pool(confidence = 1) |>
    ffp_risk(tail_prob = 0.30)

  full_confidence <- risk |>
    dplyr::filter(distribution == "full_confidence") |>
    dplyr::select(-distribution)

  posterior <- risk |>
    dplyr::filter(distribution == "posterior") |>
    dplyr::select(-distribution)

  expect_equal(full_confidence, posterior)
})


# Monetary policy regimes -------------------------------------------------

test_that("conditional risk measures match the monetary policy example", {
  scenarios <- make_risk_regime_scenarios()

  returns <- scenarios[c("equities", "bonds")]

  hawkish <- scenarios$hawkish == 1
  dovish <- scenarios$hawkish == 0

  p_hawkish <- hawkish / sum(hawkish)
  p_dovish <- dovish / sum(dovish)

  hawkish_risk <- ffp_risk(
    returns,
    p = p_hawkish,
    tail_prob = 0.20
  )

  dovish_risk <- ffp_risk(
    returns,
    p = p_dovish,
    tail_prob = 0.20
  )

  expect_equal(
    hawkish_risk$value_at_risk,
    c(0.05, 0.06)
  )

  expect_equal(
    hawkish_risk$expected_shortfall,
    c(0.07, 0.07)
  )

  expect_equal(
    dovish_risk$value_at_risk,
    c(0.10, 0.01)
  )

  expect_equal(
    dovish_risk$expected_shortfall,
    c(0.13, 0.02)
  )
})


test_that("conditional probabilities reproduce scenario subsets", {
  scenarios <- make_risk_regime_scenarios()

  returns <- scenarios[c("equities", "bonds")]

  hawkish <- scenarios$hawkish == 1

  weighted <- ffp_risk(
    returns,
    p = hawkish / sum(hawkish),
    tail_prob = 0.20
  )

  subset <- ffp_risk(
    returns[hawkish, ],
    tail_prob = 0.20
  )

  expect_equal(
    tibble::as_tibble(weighted),
    tibble::as_tibble(subset)
  )
})


test_that("equity risk matches analytical regime-mixture values", {
  pooled <- make_risk_regime_pool()

  risk <- ffp_risk(
    pooled,
    tail_prob = 0.20
  ) |>
    dplyr::filter(variable == "equities")

  expect_identical(
    risk$distribution,
    c("prior", "full_confidence", "posterior")
  )

  expect_equal(
    risk$value_at_risk,
    c(0.05, 0.05, 0.05),
    tolerance = 1e-7
  )

  expect_equal(
    risk$expected_shortfall,
    c(0.100, 0.082, 0.091),
    tolerance = 1e-7
  )
})


test_that("bond risk matches analytical regime-mixture values", {
  pooled <- make_risk_regime_pool()

  risk <- ffp_risk(
    pooled,
    tail_prob = 0.20
  ) |>
    dplyr::filter(variable == "bonds")

  expect_equal(
    risk$value_at_risk,
    c(0.04, 0.05, 0.04),
    tolerance = 1e-7
  )

  expect_equal(
    risk$expected_shortfall,
    c(0.05750, 0.06600, 0.06275),
    tolerance = 1e-7
  )
})


test_that("posterior risk measures need not be linear in confidence", {
  pooled <- make_risk_regime_pool()

  risk <- ffp_risk(
    pooled,
    tail_prob = 0.20
  ) |>
    dplyr::filter(variable == "bonds")

  confidence <- pooled$confidence

  prior <- risk$value_at_risk[
    risk$distribution == "prior"
  ]

  full_confidence <- risk$value_at_risk[
    risk$distribution == "full_confidence"
  ]

  posterior <- risk$value_at_risk[
    risk$distribution == "posterior"
  ]

  interpolated <- (1 - confidence) * prior +
    confidence * full_confidence

  expect_equal(posterior, 0.04, tolerance = 1e-7)
  expect_equal(interpolated, 0.045, tolerance = 1e-7)

  expect_gt(
    abs(posterior - interpolated),
    1e-4
  )
})


# Tibble coercion ---------------------------------------------------------

test_that("as_tibble returns a conventional tibble", {
  risk <- ffp_risk(make_risk_test_pool())

  out <- tibble::as_tibble(risk)

  expect_identical(
    class(out),
    c("tbl_df", "tbl", "data.frame")
  )

  expect_false(inherits(out, "ffp_risk"))

  expect_identical(names(out), names(risk))
  expect_identical(nrow(out), nrow(risk))

  expect_null(attr(out, "n_scenarios"))
  expect_null(attr(out, "tail_prob"))
  expect_null(attr(out, "confidence"))

  expect_identical(out$variable, risk$variable)
  expect_identical(out$distribution, risk$distribution)
  expect_identical(out$value_at_risk, risk$value_at_risk)

  expect_identical(
    out$expected_shortfall,
    risk$expected_shortfall
  )
})


# Printing ----------------------------------------------------------------

test_that("printing ffp_risk displays only the underlying tibble", {
  risk <- ffp_risk(make_risk_test_pool())

  actual <- capture.output(
    print(risk, n = Inf, width = Inf)
  )

  expected <- capture.output(
    print(
      tibble::as_tibble(risk),
      n = Inf,
      width = Inf
    )
  )

  expect_identical(actual, expected)
})


test_that("printing ffp_risk returns the original object invisibly", {
  risk <- ffp_risk(make_risk_test_scenarios())

  capture.output(
    result <- withVisible(print(risk))
  )

  expect_false(result$visible)
  expect_identical(result$value, risk)
})


test_that("printing ffp_risk does not emit informational messages", {
  risk <- ffp_risk(make_risk_test_pool())

  expect_no_message(
    capture.output(print(risk))
  )
})


# Tidyverse integration ---------------------------------------------------

test_that("filter works directly on ffp_risk objects", {
  risk <- ffp_risk(make_risk_test_pool())

  actual <- risk |>
    dplyr::filter(distribution == "posterior")

  expected <- tibble::as_tibble(risk) |>
    dplyr::filter(distribution == "posterior")

  expect_identical(actual, expected)

  expect_identical(nrow(actual), 2L)
  expect_false(inherits(actual, "ffp_risk"))

  expect_null(attr(actual, "n_scenarios"))
  expect_null(attr(actual, "tail_prob"))
  expect_null(attr(actual, "confidence"))
})


test_that("select works directly on ffp_risk objects", {
  risk <- ffp_risk(make_risk_test_pool())

  actual <- risk |>
    dplyr::select(variable, distribution, expected_shortfall)

  expected <- tibble::as_tibble(risk) |>
    dplyr::select(variable, distribution, expected_shortfall)

  expect_identical(actual, expected)

  expect_false(inherits(actual, "ffp_risk"))
})


test_that("mutate works directly on ffp_risk objects", {
  risk <- ffp_risk(
    make_risk_test_pool(),
    tail_prob = 0.30
  )

  actual <- risk |>
    dplyr::mutate(
      tail_gap = expected_shortfall - value_at_risk
    )

  expected <- tibble::as_tibble(risk) |>
    dplyr::mutate(
      tail_gap = expected_shortfall - value_at_risk
    )

  expect_identical(actual, expected)
  expect_false(inherits(actual, "ffp_risk"))

  expect_true(all(actual$tail_gap >= -1e-12))
})


test_that("arrange works directly on ffp_risk objects", {
  risk <- ffp_risk(make_risk_test_pool())

  actual <- risk |>
    dplyr::arrange(dplyr::desc(expected_shortfall))

  expected <- tibble::as_tibble(risk) |>
    dplyr::arrange(dplyr::desc(expected_shortfall))

  expect_identical(actual, expected)
  expect_false(inherits(actual, "ffp_risk"))
})


test_that("rename returns a conventional tibble", {
  risk <- ffp_risk(make_risk_test_pool())

  actual <- risk |>
    dplyr::rename(var = value_at_risk)

  expected <- tibble::as_tibble(risk) |>
    dplyr::rename(var = value_at_risk)

  expect_identical(actual, expected)
  expect_false(inherits(actual, "ffp_risk"))
})


test_that("bind_rows combines ffp_risk objects without explicit coercion", {
  scenarios <- make_risk_regime_scenarios()

  returns <- scenarios[c("equities", "bonds")]

  hawkish <- scenarios$hawkish == 1
  dovish <- scenarios$hawkish == 0

  p_hawkish <- hawkish / sum(hawkish)
  p_dovish <- dovish / sum(dovish)

  actual <- dplyr::bind_rows(
    hawkish = ffp_risk(
      returns,
      p = p_hawkish,
      tail_prob = 0.20
    ),
    dovish = ffp_risk(
      returns,
      p = p_dovish,
      tail_prob = 0.20
    ),
    .id = "regime"
  ) |>
    dplyr::arrange(variable, regime)

  expected <- tibble::tibble(
    regime = c("dovish", "hawkish", "dovish", "hawkish"),
    variable = c("bonds", "bonds", "equities", "equities"),
    value_at_risk = c(0.01, 0.06, 0.10, 0.05),
    expected_shortfall = c(0.02, 0.07, 0.13, 0.07)
  )

  expect_equal(actual, expected)

  expect_s3_class(actual, "tbl_df")
  expect_false(inherits(actual, "ffp_risk"))

  expect_null(attr(actual, "tail_prob"))
  expect_null(attr(actual, "n_scenarios"))
})


test_that("ffp_risk supports reshaping with tidyr", {
  risk <- ffp_risk(
    make_risk_test_pool(),
    tail_prob = 0.30
  )

  wide <- risk |>
    dplyr::select(variable, distribution, expected_shortfall) |>
    tidyr::pivot_wider(
      names_from = distribution,
      values_from = expected_shortfall
    )

  expect_s3_class(wide, "tbl_df")

  expect_named(
    wide,
    c("variable", "prior", "full_confidence", "posterior")
  )

  expect_identical(nrow(wide), 2L)

  expect_equal(
    wide$prior,
    risk$expected_shortfall[risk$distribution == "prior"]
  )

  expect_equal(
    wide$posterior,
    risk$expected_shortfall[risk$distribution == "posterior"]
  )
})


test_that("subsetting returns conventional tibble behavior", {
  risk <- ffp_risk(make_risk_test_pool())

  out <- tibble::as_tibble(risk)

  expect_identical(risk[1, ], out[1, ])
  expect_identical(risk[, 1], out[, 1])
  expect_identical(risk[1:2, 1:3], out[1:2, 1:3])

  expect_identical(
    risk[, 1, drop = TRUE],
    out$variable
  )

  expect_false(inherits(risk[1, ], "ffp_risk"))
  expect_false(inherits(risk[, 1], "ffp_risk"))
})


# Summary methods ---------------------------------------------------------

test_that("summary extracts both risk measures for a single variable", {
  risk <- ffp_risk(
    make_risk_test_scenarios(),
    tail_prob = 0.30
  )

  result <- summary(
    risk,
    variable = "equity"
  )

  out <- tibble::as_tibble(result)

  expect_s3_class(result, "summary_ffp_risk")

  expect_identical(result$view, "variable")
  expect_identical(result$label, "equity")
  expect_equal(result$tail_prob, 0.30)

  expect_named(out, c("statistic", "value"))

  expect_identical(
    out$statistic,
    c("value_at_risk", "expected_shortfall")
  )

  expect_equal(
    out$value,
    c(
      risk$value_at_risk[1L],
      risk$expected_shortfall[1L]
    )
  )
})


test_that("summary compares a risk measure across variables", {
  risk <- ffp_risk(
    make_risk_test_scenarios(),
    tail_prob = 0.30
  )

  result <- summary(
    risk,
    statistic = "expected_shortfall"
  )

  out <- tibble::as_tibble(result)

  expect_s3_class(result, "summary_ffp_risk")

  expect_identical(result$view, "statistic")
  expect_identical(result$label, "expected_shortfall")

  expect_named(out, c("variable", "value"))

  expect_identical(out$variable, risk$variable)
  expect_identical(out$value, risk$expected_shortfall)
})


test_that("summary supports both risk measures after opinion pooling", {
  risk <- ffp_risk(
    make_risk_test_pool(),
    tail_prob = 0.30
  )

  statistics <- c(
    "value_at_risk",
    "expected_shortfall"
  )

  purrr::walk(statistics, function(statistic) {
    result <- summary(
      risk,
      statistic = statistic
    )

    out <- tibble::as_tibble(result)

    expect_s3_class(result, "summary_ffp_risk")

    expect_equal(
      out$prior,
      risk[[statistic]][risk$distribution == "prior"]
    )

    expect_equal(
      out$full_confidence,
      risk[[statistic]][risk$distribution == "full_confidence"]
    )

    expect_equal(
      out$posterior,
      risk[[statistic]][risk$distribution == "posterior"]
    )
  })
})


test_that("summary preserves missing posterior risk before pooling", {
  risk <- ffp_risk(
    make_risk_test_fit(),
    tail_prob = 0.30
  )

  out <- summary(
    risk,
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

  expect_identical(out$posterior, rep(NA_real_, 2L))
  expect_identical(out$posterior_change, rep(NA_real_, 2L))

  expect_equal(
    out$full_confidence_change,
    out$full_confidence - out$prior
  )
})


test_that("summary measures risk changes relative to the prior", {
  risk <- ffp_risk(
    make_risk_regime_pool(),
    tail_prob = 0.20
  )

  out <- summary(
    risk,
    variable = "bonds"
  ) |>
    tibble::as_tibble()

  expect_equal(
    out$full_confidence_change,
    out$full_confidence - out$prior
  )

  expect_equal(
    out$posterior_change,
    out$posterior - out$prior
  )

  expect_equal(
    out$full_confidence_change,
    c(0.01, 0.0085),
    tolerance = 1e-7
  )

  expect_equal(
    out$posterior_change,
    c(0, 0.00525),
    tolerance = 1e-7
  )
})


test_that("summary printing returns the original object invisibly", {
  risk <- ffp_risk(make_risk_test_pool())

  result <- summary(
    risk,
    variable = "equity"
  )

  capture.output(
    printed <- withVisible(print(result))
  )

  expect_false(printed$visible)
  expect_identical(printed$value, result)
})


# Validation --------------------------------------------------------------

test_that("ffp_risk rejects tail probabilities outside the open unit interval", {
  x <- c(-1, 0, 1)

  invalid <- c(-1, -0.01, 0, 1, 1.01, 2)

  purrr::walk(invalid, function(alpha) {
    expect_error(
      ffp_risk(x, tail_prob = alpha),
      "strictly between 0 and 1"
    )
  })
})


test_that("ffp_risk rejects invalid tail probability types", {
  x <- c(-1, 0, 1)

  invalid <- list(
    NULL,
    numeric(),
    NA_real_,
    NaN,
    Inf,
    -Inf,
    TRUE,
    "0.05",
    c(0.01, 0.05),
    matrix(0.05, nrow = 1L),
    array(0.05, dim = c(1L, 1L, 1L))
  )

  purrr::walk(invalid, function(alpha) {
    expect_error(
      ffp_risk(x, tail_prob = alpha),
      "single finite number"
    )
  })
})


test_that("tail probability validation applies to fitted objects", {
  fit <- make_risk_test_fit()

  pooled <- ffp_opinion_pooling(
    fit,
    confidence = 0.40
  )

  expect_error(ffp_risk(fit, tail_prob = 0))
  expect_error(ffp_risk(fit, tail_prob = 1))

  expect_error(ffp_risk(pooled, tail_prob = 0))
  expect_error(ffp_risk(pooled, tail_prob = 1))
})


test_that("ffp_risk rejects incompatible probability sizes", {
  expect_error(
    ffp_risk(
      c(1, 2, 3),
      p = c(0.50, 0.50)
    )
  )
})


test_that("ffp_risk rejects invalid probabilities", {
  x <- c(1, 2, 3)

  expect_error(
    ffp_risk(x, p = c(-0.10, 0.50, 0.60))
  )

  expect_error(
    ffp_risk(x, p = c(0.10, 0.20, 0.30))
  )
})


test_that("ffp_risk rejects non-finite scenarios", {
  expect_error(ffp_risk(c(1, NA_real_, 3)))
  expect_error(ffp_risk(c(1, NaN, 3)))
  expect_error(ffp_risk(c(1, Inf, 3)))
  expect_error(ffp_risk(c(1, -Inf, 3)))
})


test_that("ffp_risk rejects empty and non-numeric inputs", {
  expect_error(ffp_risk(numeric()))
  expect_error(ffp_risk(c("a", "b", "c")))

  expect_error(
    ffp_risk(matrix(numeric(), nrow = 0L, ncol = 2L))
  )

  expect_error(
    ffp_risk(data.frame(regime = c("low", "high")))
  )
})


test_that("ffp_risk rejects discontinued arguments", {
  x <- c(-1, 0, 1)

  expect_error(ffp_risk(x, confidence = 0.95))
  expect_error(ffp_risk(x, prob = 0.05))

  fit <- make_risk_test_fit()

  expect_error(ffp_risk(fit, confidence = 0.95))
  expect_error(ffp_risk(fit, prob = 0.05))
})


test_that("fitted objects reject externally supplied probabilities", {
  fit <- make_risk_test_fit()

  pooled <- ffp_opinion_pooling(
    fit,
    confidence = 0.40
  )

  p <- rep(0.20, 5L)

  expect_error(ffp_risk(fit, p = p))
  expect_error(ffp_risk(pooled, p = p))
})


test_that("summary requires exactly one selector", {
  risk <- ffp_risk(make_risk_test_scenarios())

  expect_error(summary(risk))

  expect_error(
    summary(
      risk,
      variable = "equity",
      statistic = "value_at_risk"
    )
  )
})


test_that("summary rejects invalid variables", {
  risk <- ffp_risk(make_risk_test_scenarios())

  expect_error(summary(risk, variable = "unknown"))
  expect_error(summary(risk, variable = ""))
  expect_error(summary(risk, variable = NA_character_))
  expect_error(summary(risk, variable = 1))

  expect_error(
    summary(risk, variable = c("equity", "bonds"))
  )
})


test_that("summary rejects invalid risk measures", {
  risk <- ffp_risk(make_risk_test_scenarios())

  expect_error(summary(risk, statistic = "unknown"))
  expect_error(summary(risk, statistic = ""))
  expect_error(summary(risk, statistic = NA_character_))
  expect_error(summary(risk, statistic = "mean"))
  expect_error(summary(risk, statistic = "sd"))
  expect_error(summary(risk, statistic = "quantile"))
  expect_error(summary(risk, statistic = "ens"))

  expect_error(
    summary(
      risk,
      statistic = c("value_at_risk", "expected_shortfall")
    )
  )
})

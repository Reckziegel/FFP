# Helpers -----------------------------------------------------------------

make_probability_plot_scenarios <- function() {
  data.frame(
    date = as.Date("2025-01-01") + 0:9,
    fx = c(
      -0.015, 0.008, 0.012, 0.035, -0.006,
      0.018, 0.042, 0.003, -0.010, 0.005
    )
  )
}


make_probability_plot_model <- function() {
  make_probability_plot_scenarios() |>
    ffp_model() |>
    ffp_prior(
      prior_exp_decay(half_life = 5)
    )
}


make_probability_plot_fit <- function() {
  make_probability_plot_model() |>
    ffp_view(
      view_probability(fx > 0.02, target = 0.40)
    ) |>
    ffp_fit()
}


make_probability_plot_pool <- function(confidence = 0.60) {
  make_probability_plot_fit() |>
    ffp_opinion_pooling(confidence = confidence)
}


# Output contract ---------------------------------------------------------

test_that("ffp_plot_probabilities returns ggplot objects", {
  model <- make_probability_plot_model()
  fit <- make_probability_plot_fit()

  pooled <- ffp_opinion_pooling(
    fit,
    confidence = 0.60
  )

  objects <- list(model, fit, pooled)

  purrr::walk(objects, function(object) {
    plot <- ffp_plot_probabilities(object)

    expect_true(inherits(plot, "ggplot"))

    expect_no_error(
      ggplot2::ggplot_build(plot)
    )
  })
})


test_that("probability plots use line geometries", {
  plot <- ffp_plot_probabilities(
    make_probability_plot_pool()
  )

  expect_length(plot$layers, 1L)

  expect_true(
    inherits(plot$layers[[1L]]$geom, "GeomLine")
  )
})


test_that("plot data contains one observation per scenario and distribution", {
  model <- make_probability_plot_model()
  fit <- make_probability_plot_fit()

  pooled <- ffp_opinion_pooling(
    fit,
    confidence = 0.60
  )

  model_plot <- ffp_plot_probabilities(model)
  fit_plot <- ffp_plot_probabilities(fit)
  pooled_plot <- ffp_plot_probabilities(pooled)

  expect_identical(nrow(model_plot$data), 10L)
  expect_identical(nrow(fit_plot$data), 20L)
  expect_identical(nrow(pooled_plot$data), 30L)
})


test_that("plot data contains the expected variables", {
  plot <- ffp_plot_probabilities(
    make_probability_plot_pool()
  )

  expect_true(
    all(
      c(
        "scenario",
        "position",
        "distribution",
        "probability"
      ) %in% names(plot$data)
    )
  )

  expect_type(plot$data$probability, "double")
  expect_true(is.factor(plot$data$distribution))
})


# Automatic distribution selection ---------------------------------------

test_that("models display only the prior distribution", {
  plot <- ffp_plot_probabilities(
    make_probability_plot_model()
  )

  expect_identical(
    levels(plot$data$distribution),
    "prior"
  )

  expect_true(
    all(plot$data$distribution == "prior")
  )
})


test_that("fitted models display prior and full-confidence distributions", {
  plot <- ffp_plot_probabilities(
    make_probability_plot_fit()
  )

  expect_identical(
    levels(plot$data$distribution),
    c("prior", "full_confidence")
  )

  expect_false(
    any(plot$data$distribution == "posterior")
  )
})


test_that("opinion pools display all available distributions", {
  plot <- ffp_plot_probabilities(
    make_probability_plot_pool()
  )

  expect_identical(
    levels(plot$data$distribution),
    c("prior", "full_confidence", "posterior")
  )
})


test_that("pending views do not introduce unavailable distributions", {
  model <- make_probability_plot_model() |>
    ffp_view(
      view_probability(fx > 0.02, target = 0.40)
    )

  plot <- ffp_plot_probabilities(model)

  expect_identical(
    levels(plot$data$distribution),
    "prior"
  )
})


test_that("unavailable probabilities are excluded from plot data", {
  model <- make_probability_plot_model()
  fit <- make_probability_plot_fit()
  pooled <- make_probability_plot_pool()

  objects <- list(model, fit, pooled)

  purrr::walk(objects, function(object) {
    plot <- ffp_plot_probabilities(object)

    expect_false(anyNA(plot$data$probability))

    expect_true(
      all(is.finite(plot$data$probability))
    )
  })
})


# Probability integrity ---------------------------------------------------

test_that("plotted probabilities agree with ffp_probabilities", {
  pooled <- make_probability_plot_pool()

  probabilities <- ffp_probabilities(pooled)

  plot <- ffp_plot_probabilities(pooled)

  distributions <- c(
    "prior",
    "full_confidence",
    "posterior"
  )

  purrr::walk(distributions, function(distribution) {
    selected <- plot$data$distribution == distribution

    expect_identical(
      plot$data$scenario[selected],
      probabilities$scenario
    )

    expect_equal(
      plot$data$probability[selected],
      probabilities[[distribution]],
      tolerance = 1e-12
    )
  })
})


test_that("each plotted distribution sums to one", {
  plot <- ffp_plot_probabilities(
    make_probability_plot_pool()
  )

  totals <- plot$data |>
    dplyr::group_by(distribution) |>
    dplyr::summarise(
      total = sum(probability),
      .groups = "drop"
    )

  expect_equal(
    totals$total,
    rep(1, 3L),
    tolerance = 1e-10
  )
})


test_that("plotted probabilities respect probability bounds", {
  plot <- ffp_plot_probabilities(
    make_probability_plot_pool()
  )

  expect_true(all(plot$data$probability >= 0))
  expect_true(all(plot$data$probability <= 1))
})


test_that("uniform priors produce horizontal probability lines", {
  model <- make_probability_plot_scenarios() |>
    ffp_model() |>
    ffp_prior(prior_uniform())

  plot <- ffp_plot_probabilities(model)

  expect_equal(
    plot$data$probability,
    rep(0.10, 10L)
  )

  built <- ggplot2::ggplot_build(plot)

  expect_equal(
    built$data[[1L]]$y,
    rep(0.10, 10L)
  )
})


test_that("exponential decay assigns greater weight to recent observations", {
  plot <- ffp_plot_probabilities(
    make_probability_plot_model()
  )

  expect_true(
    all(diff(plot$data$probability) > 0)
  )
})


test_that("zero probabilities are preserved in plot data", {
  scenarios <- data.frame(
    x = seq_len(5L)
  )

  p <- c(0, 0, 0.20, 0.30, 0.50)

  model <- ffp_model(scenarios) |>
    ffp_prior(prior_custom(p))

  plot <- ffp_plot_probabilities(model)

  expect_identical(
    plot$data$probability,
    p
  )

  built <- ggplot2::ggplot_build(plot)

  expect_equal(
    built$data[[1L]]$y,
    p
  )
})


test_that("the probability plot preserves the event probability imposed by a view", {
  scenarios <- make_probability_plot_scenarios()

  fit <- make_probability_plot_fit()

  plot <- ffp_plot_probabilities(
    fit,
    distributions = "full_confidence"
  )

  event <- scenarios$fx > 0.02

  expect_equal(
    sum(plot$data$probability[event]),
    0.40,
    tolerance = 1e-7
  )
})


test_that("posterior probability lines respect opinion pooling", {
  confidence <- 0.60

  pooled <- make_probability_plot_pool(
    confidence = confidence
  )

  plot <- ffp_plot_probabilities(pooled)

  data <- plot$data

  prior <- data$probability[
    data$distribution == "prior"
  ]

  full_confidence <- data$probability[
    data$distribution == "full_confidence"
  ]

  posterior <- data$probability[
    data$distribution == "posterior"
  ]

  expected <- (1 - confidence) * prior +
    confidence * full_confidence

  expect_equal(
    posterior,
    expected,
    tolerance = 1e-12
  )
})


# Explicit distribution selection -----------------------------------------

test_that("users can select a single distribution", {
  pooled <- make_probability_plot_pool()

  plot <- ffp_plot_probabilities(
    pooled,
    distributions = "posterior"
  )

  expect_identical(
    levels(plot$data$distribution),
    "posterior"
  )

  expect_identical(nrow(plot$data), 10L)

  expect_equal(
    plot$data$probability,
    ffp_probabilities(pooled)$posterior
  )
})


test_that("users can select multiple distributions", {
  pooled <- make_probability_plot_pool()

  plot <- ffp_plot_probabilities(
    pooled,
    distributions = c("prior", "posterior")
  )

  expect_identical(
    levels(plot$data$distribution),
    c("prior", "posterior")
  )

  expect_identical(nrow(plot$data), 20L)

  expect_false(
    any(plot$data$distribution == "full_confidence")
  )
})


test_that("distribution selection preserves the requested order", {
  pooled <- make_probability_plot_pool()

  selected <- c(
    "posterior",
    "prior",
    "full_confidence"
  )

  plot <- ffp_plot_probabilities(
    pooled,
    distributions = selected
  )

  expect_identical(
    levels(plot$data$distribution),
    selected
  )

  built <- ggplot2::ggplot_build(plot)

  expect_identical(
    as.character(built$layout$layout$distribution),
    selected
  )
})


test_that("explicit selection of all distributions matches automatic selection", {
  pooled <- make_probability_plot_pool()

  automatic <- ffp_plot_probabilities(pooled)

  explicit <- ffp_plot_probabilities(
    pooled,
    distributions = c(
      "prior",
      "full_confidence",
      "posterior"
    )
  )

  expect_identical(
    automatic$data,
    explicit$data
  )
})


# Temporal and scenario indices -------------------------------------------

test_that("probability plots preserve Date indices", {
  scenarios <- make_probability_plot_scenarios()

  plot <- ffp_plot_probabilities(
    make_probability_plot_model()
  )

  expect_s3_class(plot$data$position, "Date")

  expect_identical(
    plot$data$position,
    scenarios$date
  )

  expect_identical(plot$labels$x, "Date")
})


test_that("temporal indices are preserved across distributions", {
  scenarios <- make_probability_plot_scenarios()

  plot <- ffp_plot_probabilities(
    make_probability_plot_pool()
  )

  distributions <- levels(plot$data$distribution)

  purrr::walk(distributions, function(distribution) {
    selected <- plot$data$distribution == distribution

    expect_identical(
      plot$data$position[selected],
      scenarios$date
    )
  })
})


test_that("scenario positions are used when no temporal index exists", {
  scenarios <- data.frame(
    x = c(-2, -1, 0, 1, 2)
  )

  model <- ffp_model(scenarios) |>
    ffp_prior(prior_uniform())

  plot <- ffp_plot_probabilities(model)

  expect_identical(
    plot$data$position,
    seq_len(5L)
  )

  expect_identical(plot$labels$x, "Scenario")
})


test_that("character indices preserve numerical scenario positions", {
  scenarios <- matrix(
    c(-2, -1, 0, 1, 2),
    ncol = 1L,
    dimnames = list(
      paste0("scenario_", 1:5),
      "x"
    )
  )

  model <- ffp_model(scenarios) |>
    ffp_prior(prior_uniform())

  plot <- ffp_plot_probabilities(model)

  expect_identical(
    plot$data$position,
    seq_len(5L)
  )

  expect_identical(plot$labels$x, "Scenario")
})


test_that("simulated scenarios retain line geometries", {
  scenarios <- data.frame(
    x = c(-2, -1, 0, 1, 2)
  )

  model <- ffp_model(scenarios) |>
    ffp_prior(prior_uniform())

  plot <- ffp_plot_probabilities(model)

  expect_true(
    inherits(plot$layers[[1L]]$geom, "GeomLine")
  )
})


# Faceting ---------------------------------------------------------------

test_that("a single distribution does not require facets", {
  plot <- ffp_plot_probabilities(
    make_probability_plot_model()
  )

  built <- ggplot2::ggplot_build(plot)

  expect_identical(
    nrow(built$layout$layout),
    1L
  )

  expect_true(
    inherits(plot$facet, "FacetNull")
  )
})


test_that("fitted models produce two panels by default", {
  plot <- ffp_plot_probabilities(
    make_probability_plot_fit()
  )

  built <- ggplot2::ggplot_build(plot)

  expect_identical(
    nrow(built$layout$layout),
    2L
  )
})


test_that("opinion pools produce three panels by default", {
  plot <- ffp_plot_probabilities(
    make_probability_plot_pool()
  )

  built <- ggplot2::ggplot_build(plot)

  expect_identical(
    nrow(built$layout$layout),
    3L
  )
})


test_that("facets are arranged vertically", {
  plot <- ffp_plot_probabilities(
    make_probability_plot_pool()
  )

  built <- ggplot2::ggplot_build(plot)

  layout <- built$layout$layout

  expect_equal(layout$ROW, 1:3)
  expect_equal(layout$COL, rep(1, 3L))
})


test_that("facets share horizontal and vertical scales", {
  plot <- ffp_plot_probabilities(
    make_probability_plot_pool()
  )

  built <- ggplot2::ggplot_build(plot)

  layout <- built$layout$layout

  expect_length(unique(layout$SCALE_X), 1L)
  expect_length(unique(layout$SCALE_Y), 1L)
})


test_that("selecting two distributions produces two panels", {
  plot <- ffp_plot_probabilities(
    make_probability_plot_pool(),
    distributions = c("prior", "posterior")
  )

  built <- ggplot2::ggplot_build(plot)

  expect_identical(
    nrow(built$layout$layout),
    2L
  )
})


test_that("selecting one distribution removes unnecessary facets", {
  plot <- ffp_plot_probabilities(
    make_probability_plot_pool(),
    distributions = "posterior"
  )

  expect_true(
    inherits(plot$facet, "FacetNull")
  )

  expect_identical(
    plot$labels$subtitle,
    "Posterior"
  )
})


# Overlaid distributions --------------------------------------------------

test_that("facet FALSE overlays distributions in a single panel", {
  plot <- ffp_plot_probabilities(
    make_probability_plot_pool(),
    facet = FALSE
  )

  built <- ggplot2::ggplot_build(plot)

  expect_identical(
    nrow(built$layout$layout),
    1L
  )

  expect_length(
    unique(built$data[[1L]]$group),
    3L
  )
})


test_that("overlaid lines preserve individual scenario probabilities", {
  pooled <- make_probability_plot_pool()

  probabilities <- ffp_probabilities(pooled)

  plot <- ffp_plot_probabilities(
    pooled,
    facet = FALSE
  )

  built <- ggplot2::ggplot_build(plot)

  layer <- built$data[[1L]]

  expected <- c(
    probabilities$prior,
    probabilities$full_confidence,
    probabilities$posterior
  )

  expect_equal(
    layer$y,
    expected,
    tolerance = 1e-12
  )

  expect_identical(nrow(layer), 30L)
})


test_that("faceting does not change the underlying probability data", {
  pooled <- make_probability_plot_pool()

  faceted <- ffp_plot_probabilities(
    pooled,
    facet = TRUE
  )

  overlaid <- ffp_plot_probabilities(
    pooled,
    facet = FALSE
  )

  expect_identical(
    faceted$data,
    overlaid$data
  )
})


# Colors and labels -------------------------------------------------------

test_that("each distribution has a distinct color", {
  plot <- ffp_plot_probabilities(
    make_probability_plot_pool(),
    facet = FALSE
  )

  built <- ggplot2::ggplot_build(plot)

  expect_length(
    unique(built$data[[1L]]$colour),
    3L
  )
})


test_that("distribution colors remain stable after selection", {
  pooled <- make_probability_plot_pool()

  complete <- ffp_plot_probabilities(
    pooled,
    facet = FALSE
  )

  selected <- ffp_plot_probabilities(
    pooled,
    distributions = "posterior"
  )

  complete_layer <- ggplot2::ggplot_build(
    complete
  )$data[[1L]]

  selected_layer <- ggplot2::ggplot_build(
    selected
  )$data[[1L]]

  posterior_group <- max(complete_layer$group)

  expected_color <- unique(
    complete_layer$colour[
      complete_layer$group == posterior_group
    ]
  )

  expect_identical(
    unique(selected_layer$colour),
    expected_color
  )
})


test_that("probability plots use a descriptive vertical axis label", {
  plot <- ffp_plot_probabilities(
    make_probability_plot_pool()
  )

  expect_identical(
    plot$labels$y,
    "Probability"
  )
})


test_that("individual distributions have descriptive subtitles", {
  pooled <- make_probability_plot_pool()

  labels <- c(
    prior = "Prior",
    full_confidence = "Full confidence",
    posterior = "Posterior"
  )

  purrr::walk(names(labels), function(distribution) {
    plot <- ffp_plot_probabilities(
      pooled,
      distributions = distribution
    )

    expect_identical(
      plot$labels$subtitle,
      unname(labels[[distribution]])
    )
  })
})


# ggplot2 customization ---------------------------------------------------

test_that("probability plots support additional ggplot2 layers", {
  plot <- ffp_plot_probabilities(
    make_probability_plot_pool()
  )

  customized <- plot +
    ggplot2::geom_hline(
      yintercept = 0.10,
      linetype = "dashed"
    )

  expect_true(inherits(customized, "ggplot"))

  expect_length(customized$layers, 2L)

  expect_no_error(
    ggplot2::ggplot_build(customized)
  )
})


test_that("probability plots support custom labels", {
  plot <- ffp_plot_probabilities(
    make_probability_plot_pool()
  ) +
    ggplot2::labs(
      title = "Currency depreciation risk",
      subtitle = "Scenario probabilities",
      x = "Observation date",
      y = "Scenario weight"
    )

  expect_identical(
    plot$labels$title,
    "Currency depreciation risk"
  )

  expect_identical(
    plot$labels$subtitle,
    "Scenario probabilities"
  )

  expect_identical(
    plot$labels$x,
    "Observation date"
  )

  expect_identical(
    plot$labels$y,
    "Scenario weight"
  )
})


test_that("probability plots support custom themes", {
  plot <- ffp_plot_probabilities(
    make_probability_plot_pool()
  ) +
    ggplot2::theme_classic()

  expect_true(inherits(plot, "ggplot"))

  expect_no_error(
    ggplot2::ggplot_build(plot)
  )
})


# Special cases -----------------------------------------------------------

test_that("a single scenario is represented by a point", {
  probabilities <- tibble::tibble(
    scenario = 1L,
    index = NA_real_,
    prior = 1,
    full_confidence = NA_real_,
    posterior = NA_real_
  )

  data <- ffp_probability_plot_data(
    probabilities = probabilities,
    distributions = "prior"
  )

  plot <- ffp_probability_plot(
    data = data,
    facet = TRUE
  )

  expect_true(
    inherits(plot$layers[[1L]]$geom, "GeomPoint")
  )

  expect_no_error(
    ggplot2::ggplot_build(plot)
  )
})


test_that("zero confidence preserves the prior probability line", {
  pooled <- make_probability_plot_pool(confidence = 0)

  plot <- ffp_plot_probabilities(pooled)

  data <- plot$data

  prior <- data$probability[
    data$distribution == "prior"
  ]

  posterior <- data$probability[
    data$distribution == "posterior"
  ]

  expect_equal(
    posterior,
    prior,
    tolerance = 1e-12
  )
})


test_that("full confidence preserves the full-confidence probability line", {
  pooled <- make_probability_plot_pool(confidence = 1)

  plot <- ffp_plot_probabilities(pooled)

  data <- plot$data

  full_confidence <- data$probability[
    data$distribution == "full_confidence"
  ]

  posterior <- data$probability[
    data$distribution == "posterior"
  ]

  expect_equal(
    posterior,
    full_confidence,
    tolerance = 1e-12
  )
})


# Validation --------------------------------------------------------------

test_that("models without a prior cannot be plotted", {
  model <- ffp_model(
    make_probability_plot_scenarios()
  )

  expect_error(
    ffp_plot_probabilities(model),
    class = "ffp_error_missing_prior"
  )
})


test_that("unsupported objects are rejected", {
  expect_error(
    ffp_plot_probabilities(list()),
    class = "ffp_error_invalid_fit"
  )

  expect_error(
    ffp_plot_probabilities(1:5),
    class = "ffp_error_invalid_fit"
  )

  expect_error(
    ffp_plot_probabilities(data.frame(x = 1:5)),
    class = "ffp_error_invalid_fit"
  )
})


test_that("unavailable distributions are rejected", {
  model <- make_probability_plot_model()
  fit <- make_probability_plot_fit()

  expect_error(
    ffp_plot_probabilities(
      model,
      distributions = "full_confidence"
    ),
    class = "ffp_error_invalid_plot_distributions"
  )

  expect_error(
    ffp_plot_probabilities(
      model,
      distributions = "posterior"
    ),
    class = "ffp_error_invalid_plot_distributions"
  )

  expect_error(
    ffp_plot_probabilities(
      fit,
      distributions = "posterior"
    ),
    class = "ffp_error_invalid_plot_distributions"
  )
})


test_that("unknown distributions are rejected", {
  pooled <- make_probability_plot_pool()

  expect_error(
    ffp_plot_probabilities(
      pooled,
      distributions = "unknown"
    ),
    class = "ffp_error_invalid_plot_distributions"
  )

  expect_error(
    ffp_plot_probabilities(
      pooled,
      distributions = c("prior", "invalid")
    ),
    class = "ffp_error_invalid_plot_distributions"
  )
})


test_that("duplicated distributions are rejected", {
  pooled <- make_probability_plot_pool()

  expect_error(
    ffp_plot_probabilities(
      pooled,
      distributions = c("prior", "prior")
    ),
    class = "ffp_error_invalid_plot_distributions"
  )
})


test_that("invalid distribution selectors are rejected", {
  pooled <- make_probability_plot_pool()

  invalid <- list(
    character(),
    "",
    NA_character_,
    1,
    TRUE,
    c("prior", NA_character_),
    matrix("prior", nrow = 1L)
  )

  purrr::walk(invalid, function(distributions) {
    expect_error(
      ffp_plot_probabilities(
        pooled,
        distributions = distributions
      ),
      class = "ffp_error_invalid_plot_distributions"
    )
  })
})


test_that("facet requires a single logical value", {
  pooled <- make_probability_plot_pool()

  invalid <- list(
    NULL,
    NA,
    1,
    0,
    "TRUE",
    logical(),
    c(TRUE, FALSE)
  )

  purrr::walk(invalid, function(facet) {
    expect_error(
      ffp_plot_probabilities(
        pooled,
        facet = facet
      )
    )
  })
})


test_that("unused arguments are rejected", {
  pooled <- make_probability_plot_pool()

  expect_error(
    ffp_plot_probabilities(
      pooled,
      unknown = TRUE
    )
  )
})

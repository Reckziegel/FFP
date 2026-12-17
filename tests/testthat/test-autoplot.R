# Helpers -----------------------------------------------------------------

make_autoplot_objects <- function() {
  scenarios <- data.frame(
    equity = c(
      -0.08, -0.05, -0.03, -0.01, 0.00,
      0.01, 0.02, 0.03, 0.04, 0.06, 0.08
    ),
    inflation = c(
      0.010, 0.015, 0.020, 0.025, 0.030,
      0.032, 0.035, 0.038, 0.040, 0.045, 0.050
    )
  )

  model <- ffp_model(scenarios) |>
    ffp_prior(prior_uniform())

  fit <- model |>
    ffp_view(
      view_mean(equity, target = 0.025)
    ) |>
    ffp_fit()

  pooled <- ffp_opinion_pooling(
    fit,
    confidence = 0.60
  )

  list(
    model = model,
    fit = fit,
    pooled = pooled
  )
}


expect_autoplot_matches <- function(actual, expected) {
  expect_true(
    inherits(actual, "ggplot")
  )

  expect_identical(
    actual$data,
    expected$data
  )

  for (label in c("x", "y", "subtitle")) {
    expect_identical(
      actual$labels[[label]],
      expected$labels[[label]]
    )
  }

  built <- ggplot2::ggplot_build(actual)

  reference <- ggplot2::ggplot_build(expected)

  expect_equal(
    built$data,
    reference$data
  )

  expect_identical(
    built$layout$layout,
    reference$layout$layout
  )
}


# Public API --------------------------------------------------------------

test_that("modern autoplot methods share the same interface", {
  methods <- list(
    autoplot.ffp_model,
    autoplot.ffp_fit,
    autoplot.ffp_opinion_pool
  )

  for (method in methods) {
    arguments <- formals(method)

    expect_identical(
      names(arguments),
      c("object", "feature", "bins", "...")
    )

    expect_null(arguments$feature)
    expect_null(arguments$bins)
  }
})


# Method dispatch ---------------------------------------------------------

test_that("autoplot dispatches to the public plotting functions", {
  objects <- make_autoplot_objects()

  keys <- c(
    "prior",
    "full_confidence",
    "posterior"
  )

  for (i in seq_along(objects)) {
    object <- objects[[i]]

    probabilities <- ggplot2::autoplot(object)

    histogram <- ggplot2::autoplot(
      object,
      feature = "equity"
    )

    expect_autoplot_matches(
      probabilities,
      ffp_plot_probabilities(object)
    )

    expect_autoplot_matches(
      histogram,
      ffp_plot_distribution(
        object,
        feature = "equity"
      )
    )

    expect_identical(
      levels(probabilities$data$distribution),
      keys[seq_len(i)]
    )

    expect_identical(
      levels(histogram$data$distribution),
      keys[seq_len(i)]
    )

    expect_true(
      inherits(
        probabilities$layers[[1L]]$geom,
        "GeomLine"
      )
    )

    expect_true(
      inherits(
        histogram$layers[[1L]]$geom,
        "GeomPath"
      )
    )

    expect_identical(
      histogram$labels$y,
      "Probability per bin"
    )

    expect_true(
      "mass" %in% names(histogram$data)
    )
  }
})


# Positional arguments ----------------------------------------------------

test_that("autoplot accepts positional feature and bins", {
  fit <- make_autoplot_objects()$fit

  plot <- ggplot2::autoplot(
    fit,
    "inflation",
    5L
  )

  direct <- ffp_plot_distribution(
    fit,
    feature = "inflation",
    bins = 5L
  )

  expect_autoplot_matches(
    plot,
    direct
  )

  expect_identical(
    plot$labels$x,
    "inflation"
  )

  paths <- split(
    plot$data,
    plot$data$distribution
  )

  for (path in paths) {
    expect_equal(
      nrow(path),
      12L
    )

    expect_equal(
      path$mass[c(1L, 12L)],
      c(0, 0)
    )

    expect_equal(
      sum(path$mass[seq(2L, 10L, 2L)]),
      1,
      tolerance = 1e-10
    )
  }
})


# Probability plots -------------------------------------------------------

test_that("autoplot forwards probability plot options", {
  pooled <- make_autoplot_objects()$pooled

  keys <- c(
    "posterior",
    "prior"
  )

  plot <- ggplot2::autoplot(
    pooled,
    distributions = keys,
    facet = FALSE,
    show_info = FALSE
  )

  direct <- ffp_plot_probabilities(
    pooled,
    distributions = keys,
    facet = FALSE,
    show_info = FALSE
  )

  expect_autoplot_matches(
    plot,
    direct
  )

  expect_identical(
    levels(plot$data$distribution),
    keys
  )

  expect_true(
    inherits(plot$facet, "FacetNull")
  )

  expect_null(
    plot$labels$subtitle
  )
})


# Density plots -----------------------------------------------------------

test_that("autoplot forwards density options and statistical markers", {
  pooled <- make_autoplot_objects()$pooled

  keys <- c(
    "prior",
    "posterior"
  )

  plot <- ggplot2::autoplot(
    pooled,
    feature = "equity",
    distributions = keys,
    type = "density",
    facet = TRUE,
    adjust = 1.5,
    statistics = "mean",
    quantiles = 0.95,
    show_info = FALSE
  )

  direct <- ffp_plot_distribution(
    pooled,
    feature = "equity",
    distributions = keys,
    type = "density",
    facet = TRUE,
    adjust = 1.5,
    statistics = "mean",
    quantiles = 0.95,
    show_info = FALSE
  )

  expect_autoplot_matches(
    plot,
    direct
  )

  expect_identical(
    plot$labels$y,
    "Density"
  )

  expect_true(
    inherits(
      plot$layers[[2L]]$geom,
      "GeomSegment"
    )
  )

  expect_equal(
    nrow(plot$layers[[2L]]$data),
    4L
  )

  expect_null(
    plot$labels$subtitle
  )
})


# Customization and side effects ------------------------------------------

test_that("autoplot preserves inputs and supports custom themes and scales", {
  fit <- make_autoplot_objects()$fit

  original <- fit

  before <- ggplot2::theme_get()

  for (feature in list(NULL, "equity")) {
    plot <- ggplot2::autoplot(
      fit,
      feature = feature,
      facet = FALSE
    )

    expect_null(
      plot$scales$get_scales("colour")
    )

    custom <- plot +
      theme_ffp() +
      scale_colour_ffp("institutional") +
      ggplot2::labs(
        subtitle = "Stress scenario"
      )

    tree <- grid::grid.force(
      ggplot2::ggplotGrob(custom)
    )

    expect_true(
      "ffp-info" %in% grid::grid.ls(
        tree,
        print = FALSE
      )$name
    )

    expect_identical(
      custom$labels$subtitle,
      "Stress scenario"
    )
  }

  expect_identical(
    fit,
    original
  )

  expect_identical(
    ggplot2::theme_get(),
    before
  )
})


# Input validation --------------------------------------------------------

test_that("autoplot preserves validation on both plotting paths", {
  fit <- make_autoplot_objects()$fit

  expect_error(
    ggplot2::autoplot(
      fit,
      bins = 5L
    ),
    "feature"
  )

  expect_error(
    ggplot2::autoplot(
      fit,
      feature = "equity",
      bins = 5L,
      type = "density"
    ),
    "bins"
  )

  expect_error(
    ggplot2::autoplot(
      fit,
      feature = "rates"
    ),
    class = "ffp_error_unknown_plot_feature"
  )

  for (bins in c(0, 2.5)) {
    expect_error(
      ggplot2::autoplot(
        fit,
        feature = "equity",
        bins = bins
      ),
      class = "ffp_error_invalid_histogram_bins"
    )
  }

  invalid_features <- list(
    character(),
    c("equity", "inflation"),
    NA_character_,
    "",
    1
  )

  for (feature in invalid_features) {
    expect_error(
      ggplot2::autoplot(
        fit,
        feature = feature
      ),
      class = "ffp_error_invalid_plot_feature"
    )
  }

  for (feature in list(NULL, "equity")) {
    expect_error(
      ggplot2::autoplot(
        fit,
        feature = feature,
        distributions = "posterior"
      ),
      class = "ffp_error_invalid_plot_distributions"
    )

    expect_error(
      ggplot2::autoplot(
        fit,
        feature = feature,
        unknown = TRUE
      )
    )

    expect_error(
      ggplot2::autoplot(
        fit,
        feature = feature,
        show_info = NA
      ),
      "show_info"
    )
  }
})

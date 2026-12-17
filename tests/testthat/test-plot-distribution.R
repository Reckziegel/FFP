# Helpers -----------------------------------------------------------------

make_plot_distribution_scenarios <- function() {
  data.frame(
    equity = c(
      -0.10, -0.07, -0.05, -0.03, -0.01,
      0.00,  0.01,  0.02,  0.03,  0.05, 0.08
    ),
    inflation = c(
      0.010, 0.015, 0.020, 0.025, 0.030,
      0.032, 0.035, 0.038, 0.040, 0.045, 0.050
    )
  )
}


make_plot_distribution_model <- function() {
  make_plot_distribution_scenarios() |>
    ffp_model() |>
    ffp_prior(prior_uniform())
}


make_plot_distribution_fit <- function() {
  make_plot_distribution_model() |>
    ffp_view(
      view_mean(equity, target = 0.025)
    ) |>
    ffp_fit()
}


make_plot_distribution_pool <- function(confidence = 0.60) {
  make_plot_distribution_fit() |>
    ffp_opinion_pooling(confidence = confidence)
}


make_plot_distribution_benchmark <- function() {
  scenarios <- data.frame(
    x = 0:4
  )

  ffp_model(scenarios) |>
    ffp_prior(
      prior_custom(c(1, 1, 3, 1, 2) / 8)
    )
}


# Public API --------------------------------------------------------------

test_that("ffp_plot_distribution has the expected public interface", {
  expect_identical(
    names(formals(ffp_plot_distribution)),
    c(
      "object",
      "feature",
      "distributions",
      "type",
      "facet",
      "bins",
      "adjust",
      "statistics",
      "quantiles",
      "show_info",
      "..."
    )
  )
})


test_that("ffp_plot_distribution uses the expected defaults", {
  arguments <- formals(ffp_plot_distribution)

  expect_null(arguments$feature)
  expect_null(arguments$distributions)
  expect_null(arguments$bins)
  expect_null(arguments$statistics)
  expect_null(arguments$quantiles)
  expect_identical(arguments$show_info, TRUE)

  expect_identical(arguments$facet, FALSE)
  expect_identical(arguments$adjust, 1)

  expect_identical(
    eval(arguments$type),
    c("histogram", "density")
  )
})


test_that("all supported objects produce ggplot objects", {
  model <- make_plot_distribution_model()
  fit <- make_plot_distribution_fit()

  pooled <- ffp_opinion_pooling(
    fit,
    confidence = 0.60
  )

  objects <- list(model, fit, pooled)
  types <- c("histogram", "density")

  purrr::walk(objects, function(object) {
    purrr::walk(types, function(type) {
      plot <- ffp_plot_distribution(
        object,
        feature = "equity",
        type = type
      )

      expect_true(inherits(plot, "ggplot"))

      expect_no_error(
        ggplot2::ggplot_build(plot)
      )
    })
  })
})


test_that("histograms are the default representation", {
  fit <- make_plot_distribution_fit()

  implicit <- ffp_plot_distribution(
    fit,
    feature = "equity"
  )

  explicit <- ffp_plot_distribution(
    fit,
    feature = "equity",
    type = "histogram"
  )

  expect_identical(
    implicit$data,
    explicit$data
  )

  expect_true(
    inherits(implicit$layers[[1L]]$geom, "GeomPath")
  )
})


test_that("statistics and quantiles are omitted by default", {
  pooled <- make_plot_distribution_pool()

  histogram <- ffp_plot_distribution(
    pooled,
    feature = "equity"
  )

  density <- ffp_plot_distribution(
    pooled,
    feature = "equity",
    type = "density"
  )

  expect_length(histogram$layers, 1L)
  expect_length(density$layers, 1L)
})


# Distribution availability -----------------------------------------------

test_that("models display only the prior distribution", {
  model <- make_plot_distribution_model()

  types <- c("histogram", "density")

  purrr::walk(types, function(type) {
    plot <- ffp_plot_distribution(
      model,
      feature = "equity",
      type = type
    )

    expect_identical(
      levels(plot$data$distribution),
      "prior"
    )
  })
})


test_that("fitted models display prior and full-confidence distributions", {
  fit <- make_plot_distribution_fit()

  types <- c("histogram", "density")

  purrr::walk(types, function(type) {
    plot <- ffp_plot_distribution(
      fit,
      feature = "equity",
      type = type
    )

    expect_identical(
      levels(plot$data$distribution),
      c("prior", "full_confidence")
    )
  })
})


test_that("opinion pools display all three distributions", {
  pooled <- make_plot_distribution_pool()

  types <- c("histogram", "density")

  purrr::walk(types, function(type) {
    plot <- ffp_plot_distribution(
      pooled,
      feature = "equity",
      type = type
    )

    expect_identical(
      levels(plot$data$distribution),
      c("prior", "full_confidence", "posterior")
    )
  })
})


test_that("users can select individual distributions", {
  pooled <- make_plot_distribution_pool()

  types <- c("histogram", "density")

  purrr::walk(types, function(type) {
    plot <- ffp_plot_distribution(
      pooled,
      feature = "equity",
      type = type,
      distributions = "posterior"
    )

    expect_identical(
      levels(plot$data$distribution),
      "posterior"
    )

    expect_true(
      all(plot$data$distribution == "posterior")
    )
  })
})


test_that("distribution selection preserves the requested order", {
  pooled <- make_plot_distribution_pool()

  selected <- c("posterior", "prior")

  types <- c("histogram", "density")

  purrr::walk(types, function(type) {
    plot <- ffp_plot_distribution(
      pooled,
      feature = "equity",
      type = type,
      distributions = selected,
      facet = TRUE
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
})


# Weighted histograms -----------------------------------------------------

test_that("histograms use path geometries", {
  plot <- ffp_plot_distribution(
    make_plot_distribution_pool(),
    feature = "equity"
  )

  expect_true(
    inherits(plot$layers[[1L]]$geom, "GeomPath")
  )

  expect_identical(
    plot$labels$y,
    "Probability per bin"
  )
})


test_that("histograms use the logarithmic rule for default bins", {
  scenarios <- data.frame(
    x = seq(-1, 1, length.out = 1000L)
  )

  model <- ffp_model(scenarios) |>
    ffp_prior(prior_uniform())

  plot <- ffp_plot_distribution(
    model,
    feature = "x"
  )

  expected_bins <- round(10 * log(1000))

  expect_equal(expected_bins, 69)

  expect_equal(
    nrow(plot$data),
    2 * expected_bins + 2
  )
})


test_that("histograms respect the requested number of bins", {
  model <- make_plot_distribution_model()

  bins <- c(1L, 5L, 10L, 25L, 50L)

  purrr::walk(bins, function(n_bins) {
    plot <- ffp_plot_distribution(
      model,
      feature = "equity",
      bins = n_bins
    )

    expect_equal(
      nrow(plot$data),
      2 * n_bins + 2
    )
  })
})


test_that("histograms display probability mass instead of density", {
  model <- make_plot_distribution_benchmark()

  plot <- ffp_plot_distribution(
    model,
    feature = "x",
    bins = 2
  )

  expect_equal(
    plot$data$x,
    c(0, 0, 2, 2, 4, 4)
  )

  expect_equal(
    plot$data$mass,
    c(0, 0.625, 0.625, 0.375, 0.375, 0)
  )
})


test_that("histogram paths begin and end at zero", {
  plot <- ffp_plot_distribution(
    make_plot_distribution_pool(),
    feature = "equity",
    bins = 10
  )

  paths <- split(
    plot$data,
    plot$data$distribution
  )

  purrr::walk(paths, function(path) {
    expect_equal(path$mass[1L], 0)

    expect_equal(
      path$mass[nrow(path)],
      0
    )
  })
})


test_that("histogram paths contain only horizontal and vertical segments", {
  plot <- ffp_plot_distribution(
    make_plot_distribution_pool(),
    feature = "equity",
    bins = 10
  )

  paths <- split(
    plot$data,
    plot$data$distribution
  )

  purrr::walk(paths, function(path) {
    dx <- diff(path$x)
    dy <- diff(path$mass)

    expect_true(
      all(dx == 0 | dy == 0)
    )
  })
})


test_that("each histogram preserves total probability mass", {
  plot <- ffp_plot_distribution(
    make_plot_distribution_pool(),
    feature = "equity",
    bins = 10
  )

  paths <- split(
    plot$data,
    plot$data$distribution
  )

  purrr::walk(paths, function(path) {
    horizontal <- which(diff(path$x) > 0)

    expect_equal(
      sum(path$mass[horizontal]),
      1,
      tolerance = 1e-10
    )
  })
})


test_that("histograms share exactly the same interval boundaries", {
  plot <- ffp_plot_distribution(
    make_plot_distribution_pool(),
    feature = "equity",
    bins = 12
  )

  paths <- split(
    plot$data,
    plot$data$distribution
  )

  expect_identical(
    paths$prior$x,
    paths$full_confidence$x
  )

  expect_identical(
    paths$prior$x,
    paths$posterior$x
  )
})


test_that("empty histogram intervals retain zero probability", {
  scenarios <- data.frame(
    x = c(0, 0.10, 0.90, 1)
  )

  model <- ffp_model(scenarios) |>
    ffp_prior(prior_uniform())

  plot <- ffp_plot_distribution(
    model,
    feature = "x",
    bins = 4
  )

  horizontal <- which(diff(plot$data$x) > 0)

  expect_equal(
    plot$data$mass[horizontal],
    c(0.50, 0, 0, 0.50)
  )
})


test_that("constant variables produce a single histogram interval", {
  scenarios <- data.frame(
    x = rep(0.02, 10L)
  )

  model <- ffp_model(scenarios) |>
    ffp_prior(prior_uniform())

  plot <- ffp_plot_distribution(
    model,
    feature = "x",
    bins = 20
  )

  expect_identical(nrow(plot$data), 4L)

  expect_equal(
    plot$data$mass,
    c(0, 1, 1, 0)
  )

  expect_no_error(
    ggplot2::ggplot_build(plot)
  )
})


# Weighted densities ------------------------------------------------------

test_that("density plots use line geometries", {
  plot <- ffp_plot_distribution(
    make_plot_distribution_pool(),
    feature = "equity",
    type = "density"
  )

  expect_true(
    inherits(plot$layers[[1L]]$geom, "GeomLine")
  )

  expect_identical(plot$labels$y, "Density")
})


test_that("density estimates are finite and non-negative", {
  plot <- ffp_plot_distribution(
    make_plot_distribution_pool(),
    feature = "equity",
    type = "density"
  )

  expect_true(
    all(is.finite(plot$data$density))
  )

  expect_true(
    all(plot$data$density >= 0)
  )
})


test_that("density estimates share a common evaluation grid", {
  plot <- ffp_plot_distribution(
    make_plot_distribution_pool(),
    feature = "equity",
    type = "density"
  )

  curves <- split(
    plot$data,
    plot$data$distribution
  )

  expect_identical(
    curves$prior$x,
    curves$full_confidence$x
  )

  expect_identical(
    curves$prior$x,
    curves$posterior$x
  )

  expect_identical(
    nrow(curves$prior),
    512L
  )
})


test_that("weighted densities integrate approximately to one", {
  plot <- ffp_plot_distribution(
    make_plot_distribution_pool(),
    feature = "equity",
    type = "density"
  )

  curves <- split(
    plot$data,
    plot$data$distribution
  )

  purrr::walk(curves, function(curve) {
    x <- curve$x
    y <- curve$density

    area <- sum(
      diff(x) *
        (head(y, -1L) + tail(y, -1L)) / 2
    )

    expect_equal(
      area,
      1,
      tolerance = 1e-4
    )
  })
})


test_that("adjust changes density smoothing", {
  model <- make_plot_distribution_model()

  narrow <- ffp_plot_distribution(
    model,
    feature = "equity",
    type = "density",
    adjust = 0.50
  )

  wide <- ffp_plot_distribution(
    model,
    feature = "equity",
    type = "density",
    adjust = 2
  )

  expect_false(
    isTRUE(
      all.equal(
        narrow$data$density,
        wide$data$density
      )
    )
  )
})


test_that("density estimates agree with the weighted Gaussian kernel", {
  model <- make_plot_distribution_benchmark()

  plot <- ffp_plot_distribution(
    model,
    feature = "x",
    type = "density"
  )

  values <- 0:4
  probabilities <- c(1, 1, 3, 1, 2) / 8

  bandwidth <- stats::bw.nrd0(values)

  expected <- vapply(
    plot$data$x,
    function(point) {
      sum(
        probabilities * stats::dnorm(
          point,
          mean = values,
          sd = bandwidth
        )
      )
    },
    FUN.VALUE = numeric(1L)
  )

  expect_equal(
    plot$data$density,
    expected,
    tolerance = 1e-12
  )
})


test_that("constant variables cannot produce kernel density estimates", {
  scenarios <- data.frame(
    x = rep(0.02, 10L)
  )

  model <- ffp_model(scenarios) |>
    ffp_prior(prior_uniform())

  expect_error(
    ffp_plot_distribution(
      model,
      feature = "x",
      type = "density"
    ),
    class = "ffp_error_degenerate_density"
  )
})


# Opinion pooling ---------------------------------------------------------

test_that("posterior histogram masses are linear in confidence", {
  confidence <- 0.60

  pooled <- make_plot_distribution_pool(
    confidence = confidence
  )

  plot <- ffp_plot_distribution(
    pooled,
    feature = "equity",
    bins = 10
  )

  paths <- split(
    plot$data,
    plot$data$distribution
  )

  expected <- (1 - confidence) * paths$prior$mass +
    confidence * paths$full_confidence$mass

  expect_equal(
    paths$posterior$mass,
    expected,
    tolerance = 1e-12
  )
})


test_that("posterior kernel densities are linear in confidence", {
  confidence <- 0.60

  pooled <- make_plot_distribution_pool(
    confidence = confidence
  )

  plot <- ffp_plot_distribution(
    pooled,
    feature = "equity",
    type = "density"
  )

  curves <- split(
    plot$data,
    plot$data$distribution
  )

  expected <- (1 - confidence) * curves$prior$density +
    confidence * curves$full_confidence$density

  expect_equal(
    curves$posterior$density,
    expected,
    tolerance = 1e-12
  )
})


test_that("zero confidence reproduces the prior distribution", {
  pooled <- make_plot_distribution_pool(confidence = 0)

  types <- c("histogram", "density")

  purrr::walk(types, function(type) {
    plot <- ffp_plot_distribution(
      pooled,
      feature = "equity",
      type = type
    )

    data <- split(
      plot$data,
      plot$data$distribution
    )

    measure <- if (type == "histogram") {
      "mass"
    } else {
      "density"
    }

    expect_equal(
      data$prior[[measure]],
      data$posterior[[measure]]
    )
  })
})


test_that("full confidence reproduces the full-confidence distribution", {
  pooled <- make_plot_distribution_pool(confidence = 1)

  types <- c("histogram", "density")

  purrr::walk(types, function(type) {
    plot <- ffp_plot_distribution(
      pooled,
      feature = "equity",
      type = type
    )

    data <- split(
      plot$data,
      plot$data$distribution
    )

    measure <- if (type == "histogram") {
      "mass"
    } else {
      "density"
    }

    expect_equal(
      data$full_confidence[[measure]],
      data$posterior[[measure]]
    )
  })
})


# Statistical markers -----------------------------------------------------

test_that("statistical markers use segment geometries", {
  model <- make_plot_distribution_benchmark()

  types <- c("histogram", "density")

  purrr::walk(types, function(type) {
    plot <- ffp_plot_distribution(
      model,
      feature = "x",
      type = type,
      statistics = c("mean", "median"),
      quantiles = c(0.05, 0.95)
    )

    expect_length(plot$layers, 2L)

    expect_true(
      inherits(plot$layers[[2L]]$geom, "GeomSegment")
    )
  })
})


test_that("statistical segments start at zero and remain vertical", {
  model <- make_plot_distribution_benchmark()

  types <- c("histogram", "density")

  purrr::walk(types, function(type) {
    plot <- ffp_plot_distribution(
      model,
      feature = "x",
      type = type,
      statistics = c("mean", "median"),
      quantiles = c(0.10, 0.95)
    )

    built <- ggplot2::ggplot_build(plot)

    markers <- built$data[[2L]]

    expect_equal(markers$y, rep(0, 4L))
    expect_equal(markers$x, markers$xend)

    expect_true(all(markers$yend >= 0))
  })
})


test_that("marker positions agree with analytical weighted statistics", {
  model <- make_plot_distribution_benchmark()

  types <- c("histogram", "density")

  purrr::walk(types, function(type) {
    plot <- ffp_plot_distribution(
      model,
      feature = "x",
      type = type,
      statistics = c("mean", "median"),
      quantiles = c(0.10, 0.25, 0.95)
    )

    markers <- plot$layers[[2L]]$data

    expect_equal(
      markers$value,
      c(2.25, 2, 0, 1, 4)
    )

    expect_identical(
      as.character(markers$statistic),
      c(
        "Mean",
        "Median",
        "10% quantile",
        "25% quantile",
        "95% quantile"
      )
    )
  })
})


test_that("histogram markers end at the corresponding bin mass", {
  model <- make_plot_distribution_benchmark()

  plot <- ffp_plot_distribution(
    model,
    feature = "x",
    bins = 4,
    statistics = c("mean", "median"),
    quantiles = c(0.10, 0.25, 0.95)
  )

  built <- ggplot2::ggplot_build(plot)

  markers <- built$data[[2L]]

  expect_equal(
    markers$x,
    c(2.25, 2, 0, 1, 4)
  )

  expect_equal(
    markers$yend,
    c(0.125, 0.375, 0.250, 0.250, 0.250)
  )
})


test_that("density markers end at the weighted density estimate", {
  model <- make_plot_distribution_benchmark()

  plot <- ffp_plot_distribution(
    model,
    feature = "x",
    type = "density",
    statistics = c("mean", "median"),
    quantiles = c(0.10, 0.25, 0.95)
  )

  values <- 0:4
  probabilities <- c(1, 1, 3, 1, 2) / 8

  bandwidth <- stats::bw.nrd0(values)

  built <- ggplot2::ggplot_build(plot)

  markers <- built$data[[2L]]

  expected <- vapply(
    markers$x,
    function(point) {
      sum(
        probabilities * stats::dnorm(
          point,
          mean = values,
          sd = bandwidth
        )
      )
    },
    FUN.VALUE = numeric(1L)
  )

  expect_equal(
    markers$yend,
    expected,
    tolerance = 1e-12
  )
})


test_that("histogram markers respect empty intervals", {
  scenarios <- data.frame(
    x = c(-2, -1, 1, 2)
  )

  model <- ffp_model(scenarios) |>
    ffp_prior(prior_uniform())

  plot <- ffp_plot_distribution(
    model,
    feature = "x",
    bins = 10,
    statistics = "mean"
  )

  markers <- plot$layers[[2L]]$data

  expect_equal(markers$value, 0)
  expect_equal(markers$height, 0)
})


test_that("changing bins preserves marker locations", {
  model <- make_plot_distribution_benchmark()

  coarse <- ffp_plot_distribution(
    model,
    feature = "x",
    bins = 2,
    statistics = c("mean", "median"),
    quantiles = c(0.10, 0.95)
  )

  fine <- ffp_plot_distribution(
    model,
    feature = "x",
    bins = 20,
    statistics = c("mean", "median"),
    quantiles = c(0.10, 0.95)
  )

  expect_equal(
    coarse$layers[[2L]]$data$value,
    fine$layers[[2L]]$data$value
  )
})


test_that("changing bandwidth preserves marker locations", {
  model <- make_plot_distribution_benchmark()

  narrow <- ffp_plot_distribution(
    model,
    feature = "x",
    type = "density",
    adjust = 0.50,
    statistics = c("mean", "median"),
    quantiles = c(0.10, 0.95)
  )

  wide <- ffp_plot_distribution(
    model,
    feature = "x",
    type = "density",
    adjust = 2,
    statistics = c("mean", "median"),
    quantiles = c(0.10, 0.95)
  )

  expect_equal(
    narrow$layers[[2L]]$data$value,
    wide$layers[[2L]]$data$value
  )

  expect_false(
    isTRUE(
      all.equal(
        narrow$layers[[2L]]$data$height,
        wide$layers[[2L]]$data$height
      )
    )
  )
})


test_that("marker positions agree across graphical representations", {
  pooled <- make_plot_distribution_pool()

  histogram <- ffp_plot_distribution(
    pooled,
    feature = "equity",
    statistics = c("mean", "median"),
    quantiles = c(0.05, 0.95)
  )

  density <- ffp_plot_distribution(
    pooled,
    feature = "equity",
    type = "density",
    statistics = c("mean", "median"),
    quantiles = c(0.05, 0.95)
  )

  expect_equal(
    histogram$layers[[2L]]$data$value,
    density$layers[[2L]]$data$value
  )
})


test_that("statistics and quantiles can be requested independently", {
  model <- make_plot_distribution_model()

  statistics_plot <- ffp_plot_distribution(
    model,
    feature = "equity",
    statistics = "mean"
  )

  quantile_plot <- ffp_plot_distribution(
    model,
    feature = "equity",
    quantiles = 0.05
  )

  expect_identical(
    nrow(statistics_plot$layers[[2L]]$data),
    1L
  )

  expect_identical(
    nrow(quantile_plot$layers[[2L]]$data),
    1L
  )
})


# Integration with descriptive statistics and risk -------------------------

test_that("mean markers agree with ffp_stats", {
  pooled <- make_plot_distribution_pool()

  stats <- ffp_stats(pooled) |>
    dplyr::filter(variable == "equity")

  plot <- ffp_plot_distribution(
    pooled,
    feature = "equity",
    statistics = "mean"
  )

  markers <- plot$layers[[2L]]$data

  expect_equal(
    markers$value,
    stats$mean,
    tolerance = 1e-10
  )
})


test_that("lower quantile markers agree with the loss convention in ffp_risk", {
  pooled <- make_plot_distribution_pool()

  risk <- ffp_risk(
    pooled,
    tail_prob = 0.05
  ) |>
    dplyr::filter(variable == "equity")

  plot <- ffp_plot_distribution(
    pooled,
    feature = "equity",
    quantiles = 0.05
  )

  markers <- plot$layers[[2L]]$data

  expect_equal(
    markers$value,
    -risk$value_at_risk,
    tolerance = 1e-10
  )
})


# Faceting ---------------------------------------------------------------

test_that("distributions are overlaid by default", {
  pooled <- make_plot_distribution_pool()

  types <- c("histogram", "density")

  purrr::walk(types, function(type) {
    plot <- ffp_plot_distribution(
      pooled,
      feature = "equity",
      type = type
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
})


test_that("facets produce one panel per distribution", {
  pooled <- make_plot_distribution_pool()

  types <- c("histogram", "density")

  purrr::walk(types, function(type) {
    plot <- ffp_plot_distribution(
      pooled,
      feature = "equity",
      type = type,
      facet = TRUE
    )

    built <- ggplot2::ggplot_build(plot)

    layout <- built$layout$layout

    expect_identical(nrow(layout), 3L)

    expect_equal(layout$ROW, 1:3)
    expect_equal(layout$COL, rep(1, 3L))

    expect_length(unique(layout$SCALE_X), 1L)
    expect_length(unique(layout$SCALE_Y), 1L)
  })
})


test_that("single distributions do not require facets", {
  pooled <- make_plot_distribution_pool()

  types <- c("histogram", "density")

  purrr::walk(types, function(type) {
    plot <- ffp_plot_distribution(
      pooled,
      feature = "equity",
      type = type,
      distributions = "posterior",
      facet = TRUE
    )

    expect_true(
      inherits(plot$facet, "FacetNull")
    )

    expect_match(
      plot$labels$subtitle,
      "^Posterior  [|]  11 scenarios"
    )
  })
})


test_that("statistical markers appear in their corresponding panels", {
  pooled <- make_plot_distribution_pool()

  types <- c("histogram", "density")

  purrr::walk(types, function(type) {
    plot <- ffp_plot_distribution(
      pooled,
      feature = "equity",
      type = type,
      facet = TRUE,
      statistics = "mean",
      quantiles = 0.95
    )

    built <- ggplot2::ggplot_build(plot)

    markers <- built$data[[2L]]

    expect_identical(nrow(markers), 6L)

    expect_equal(
      as.integer(table(markers$PANEL)),
      rep(2L, 3L)
    )
  })
})


# ggplot2 customization ---------------------------------------------------

test_that("distribution plots support additional ggplot2 layers", {
  plot <- ffp_plot_distribution(
    make_plot_distribution_pool(),
    feature = "equity"
  ) +
    ggplot2::geom_vline(
      xintercept = 0,
      linetype = "dashed"
    )

  expect_true(inherits(plot, "ggplot"))
  expect_length(plot$layers, 2L)

  expect_no_error(
    ggplot2::ggplot_build(plot)
  )
})


test_that("distribution plots support custom labels and themes", {
  plot <- ffp_plot_distribution(
    make_plot_distribution_pool(),
    feature = "inflation"
  ) +
    ggplot2::labs(
      title = "Inflation risk",
      x = "Twelve-month inflation",
      y = "Probability"
    ) +
    ggplot2::theme_classic()

  expect_identical(plot$labels$title, "Inflation risk")
  expect_identical(plot$labels$x, "Twelve-month inflation")
  expect_identical(plot$labels$y, "Probability")

  expect_no_error(
    ggplot2::ggplot_build(plot)
  )
})


test_that("custom percentage labels preserve density values", {
  plot <- ffp_plot_distribution(
    make_plot_distribution_fit(),
    feature = "equity",
    type = "density"
  )

  customized <- suppressMessages(
    plot +
      ggplot2::scale_y_continuous(
        labels = scales::label_percent(
          scale = 1,
          accuracy = 1
        )
      )
  )

  original_data <- ggplot2::ggplot_build(plot)$data[[1L]]

  customized_data <- ggplot2::ggplot_build(
    customized
  )$data[[1L]]

  expect_equal(
    original_data$y,
    customized_data$y
  )

  formatter <- customized$scales$get_scales("y")$labels

  expect_identical(
    formatter(c(0, 10, 20)),
    c("0%", "10%", "20%")
  )
})


test_that("distribution plots preserve the global theme", {
  original <- ggplot2::theme_get()

  plot <- ffp_plot_distribution(
    make_plot_distribution_pool(),
    feature = "equity"
  )

  expect_true(inherits(plot, "ggplot"))

  expect_identical(
    ggplot2::theme_get(),
    original
  )
})


test_that("distribution plots preserve the source object", {
  pooled <- make_plot_distribution_pool()

  original <- serialize(pooled, NULL)

  plot <- ffp_plot_distribution(
    pooled,
    feature = "equity",
    statistics = "mean",
    quantiles = 0.05
  )

  expect_true(inherits(plot, "ggplot"))

  expect_identical(
    serialize(pooled, NULL),
    original
  )
})


# Validation --------------------------------------------------------------

test_that("distribution plots require an assigned prior", {
  model <- ffp_model(
    make_plot_distribution_scenarios()
  )

  expect_error(
    ffp_plot_distribution(
      model,
      feature = "equity"
    ),
    class = "ffp_error_missing_prior"
  )
})


test_that("distribution plots require a valid feature", {
  fit <- make_plot_distribution_fit()

  expect_error(
    ffp_plot_distribution(fit),
    class = "ffp_error_invalid_plot_feature"
  )

  expect_error(
    ffp_plot_distribution(fit, feature = ""),
    class = "ffp_error_invalid_plot_feature"
  )

  expect_error(
    ffp_plot_distribution(fit, feature = 1),
    class = "ffp_error_invalid_plot_feature"
  )

  expect_error(
    ffp_plot_distribution(fit, feature = "unknown"),
    class = "ffp_error_unknown_plot_feature"
  )
})


test_that("distribution plots reject unavailable distributions", {
  model <- make_plot_distribution_model()
  fit <- make_plot_distribution_fit()

  expect_error(
    ffp_plot_distribution(
      model,
      feature = "equity",
      distributions = "posterior"
    ),
    class = "ffp_error_invalid_plot_distributions"
  )

  expect_error(
    ffp_plot_distribution(
      fit,
      feature = "equity",
      distributions = "posterior"
    ),
    class = "ffp_error_invalid_plot_distributions"
  )
})


test_that("distribution plots reject invalid distribution selectors", {
  pooled <- make_plot_distribution_pool()

  invalid <- list(
    character(),
    "",
    NA_character_,
    "unknown",
    c("prior", "prior"),
    1
  )

  purrr::walk(invalid, function(distributions) {
    expect_error(
      ffp_plot_distribution(
        pooled,
        feature = "equity",
        distributions = distributions
      ),
      class = "ffp_error_invalid_plot_distributions"
    )
  })
})


test_that("distribution plots reject invalid representation types", {
  fit <- make_plot_distribution_fit()

  expect_error(
    ffp_plot_distribution(
      fit,
      feature = "equity",
      type = "invalid"
    )
  )
})


test_that("distribution plots reject invalid facet values", {
  fit <- make_plot_distribution_fit()

  invalid <- list(
    NULL,
    NA,
    "TRUE",
    1,
    c(TRUE, FALSE)
  )

  purrr::walk(invalid, function(facet) {
    expect_error(
      ffp_plot_distribution(
        fit,
        feature = "equity",
        facet = facet
      )
    )
  })
})


test_that("distribution plots validate histogram bins", {
  fit <- make_plot_distribution_fit()

  invalid <- list(
    0,
    -1,
    1.5,
    NA_real_,
    Inf,
    c(1, 2)
  )

  purrr::walk(invalid, function(bins) {
    expect_error(
      ffp_plot_distribution(
        fit,
        feature = "equity",
        bins = bins
      ),
      class = "ffp_error_invalid_histogram_bins"
    )
  })
})


test_that("histogram bins are unavailable for density plots", {
  fit <- make_plot_distribution_fit()

  expect_error(
    ffp_plot_distribution(
      fit,
      feature = "equity",
      type = "density",
      bins = 30
    )
  )
})


test_that("density smoothing is unavailable for histograms", {
  fit <- make_plot_distribution_fit()

  expect_error(
    ffp_plot_distribution(
      fit,
      feature = "equity",
      type = "histogram",
      adjust = 2
    )
  )
})


test_that("density plots validate the bandwidth adjustment", {
  fit <- make_plot_distribution_fit()

  invalid <- list(
    0,
    -1,
    Inf,
    NA_real_,
    c(1, 2)
  )

  purrr::walk(invalid, function(adjust) {
    expect_error(
      ffp_plot_distribution(
        fit,
        feature = "equity",
        type = "density",
        adjust = adjust
      ),
      class = "ffp_error_invalid_density_adjust"
    )
  })
})


test_that("distribution plots validate statistics", {
  fit <- make_plot_distribution_fit()

  invalid <- list(
    "unknown",
    "sd",
    "variance",
    NA_character_,
    c("mean", "mean"),
    1
  )

  purrr::walk(invalid, function(statistics) {
    expect_error(
      ffp_plot_distribution(
        fit,
        feature = "equity",
        statistics = statistics
      ),
      class = "ffp_error_invalid_plot_statistics"
    )
  })
})


test_that("distribution plots validate quantiles", {
  fit <- make_plot_distribution_fit()

  invalid <- list(
    0,
    1,
    -0.01,
    1.01,
    NA_real_,
    Inf,
    c(0.05, 0.05),
    "0.05"
  )

  purrr::walk(invalid, function(quantiles) {
    expect_error(
      ffp_plot_distribution(
        fit,
        feature = "equity",
        quantiles = quantiles
      ),
      class = "ffp_error_invalid_plot_quantiles"
    )
  })
})


test_that("distribution plots reject unused arguments", {
  fit <- make_plot_distribution_fit()

  expect_error(
    ffp_plot_distribution(
      fit,
      feature = "equity",
      unknown = TRUE
    )
  )
})


# Distribution plot information -------------------------------------------

distribution_has_info <- function(plot) {
  tree <- grid::grid.force(
    ggplot2::ggplotGrob(plot)
  )

  "ffp-info" %in% grid::grid.ls(
    tree,
    print = FALSE
  )$name
}


test_that("single distributions show weighted moments on the original scale", {
  model <- make_plot_distribution_benchmark()

  for (type in c("histogram", "density")) {
    plot <- ffp_plot_distribution(
      model,
      feature = "x",
      type = type
    )

    plain <- ffp_plot_distribution(
      model,
      feature = "x",
      type = type,
      show_info = FALSE
    )

    expect_match(
      plot$labels$subtitle,
      "Prior  |  5 scenarios",
      fixed = TRUE
    )

    expect_match(
      plot$labels$subtitle,
      "Mean 2.25  |",
      fixed = TRUE
    )

    expect_match(
      plot$labels$subtitle,
      "Excess kurtosis",
      fixed = TRUE
    )

    expect_identical(
      plain$labels$subtitle,
      "Prior"
    )

    expect_identical(
      plot$data,
      plain$data
    )

    expect_false(
      distribution_has_info(plot)
    )
  }
})


test_that("show_info controls the guide independently of statistical markers", {
  pooled <- make_plot_distribution_pool()

  for (type in c("histogram", "density")) {
    make_plot <- function(show_info) {
      ffp_plot_distribution(
        pooled,
        feature = "equity",
        distributions = c("posterior", "prior"),
        type = type,
        statistics = c("mean", "median"),
        quantiles = 0.95,
        show_info = show_info
      )
    }

    visible <- make_plot(TRUE)
    hidden <- make_plot(FALSE)

    expect_identical(
      visible$labels$subtitle,
      "11 scenarios"
    )

    expect_null(hidden$labels$subtitle)

    expect_true(distribution_has_info(visible))
    expect_false(distribution_has_info(hidden))

    expect_identical(
      visible$data,
      hidden$data
    )

    expect_identical(
      visible$layers[[2L]]$data,
      hidden$layers[[2L]]$data
    )

    expect_equal(
      nrow(hidden$layers[[2L]]$data),
      6L
    )

    expect_true(
      inherits(hidden$layers[[2L]]$geom, "GeomSegment")
    )
  }
})


test_that("facets display moments for the selected distributions in order", {
  pooled <- make_plot_distribution_pool()

  keys <- c("posterior", "prior")

  input <- data.frame(
    distribution = keys
  )

  for (type in c("histogram", "density")) {
    plot <- ffp_plot_distribution(
      pooled,
      feature = "equity",
      distributions = keys,
      type = type,
      facet = TRUE
    )

    plain <- ffp_plot_distribution(
      pooled,
      feature = "equity",
      distributions = keys,
      type = type,
      facet = TRUE,
      show_info = FALSE
    )

    strips <- plot$facet$params$labeller(input)
    simple <- plain$facet$params$labeller(input)

    expect_identical(
      strips[[1L]][[1L]],
      quote(bold("Posterior"))
    )

    expect_identical(
      strips[[1L]][[2L]],
      quote(bold("Prior"))
    )

    expect_match(
      strips[[2L]][[1L]][[2L]],
      "Excess kurtosis",
      fixed = TRUE
    )

    expect_identical(
      simple[[1L]],
      c("Posterior", "Prior")
    )

    expect_false(distribution_has_info(plot))
    expect_false(distribution_has_info(plain))
  }
})


test_that("plot summaries are independent of binning and smoothing", {
  model <- make_plot_distribution_benchmark()

  coarse <- ffp_plot_distribution(
    model,
    feature = "x",
    bins = 2L
  )

  fine <- ffp_plot_distribution(
    model,
    feature = "x",
    bins = 20L
  )

  smooth <- ffp_plot_distribution(
    model,
    feature = "x",
    type = "density",
    adjust = 2
  )

  sharp <- ffp_plot_distribution(
    model,
    feature = "x",
    type = "density",
    adjust = 0.5
  )

  expect_identical(
    coarse$labels$subtitle,
    fine$labels$subtitle
  )

  expect_identical(
    coarse$labels$subtitle,
    smooth$labels$subtitle
  )

  expect_identical(
    smooth$labels$subtitle,
    sharp$labels$subtitle
  )
})


test_that("distribution plots accept custom themes, colours and subtitles", {
  pooled <- make_plot_distribution_pool()

  for (type in c("histogram", "density")) {
    plot <- ffp_plot_distribution(
      pooled,
      feature = "equity",
      type = type,
      statistics = "mean"
    )

    expect_null(
      plot$scales$get_scales("colour")
    )

    expect_null(
      plot$theme$legend.position
    )

    for (palette in c("classic", "institutional")) {
      custom <- plot +
        theme_ffp() +
        scale_colour_ffp(palette) +
        ggplot2::labs(
          subtitle = "Stress scenario"
        )

      expect_identical(
        custom$labels$subtitle,
        "Stress scenario"
      )

      expect_true(
        distribution_has_info(custom)
      )

      layers <- ggplot2::ggplot_build(custom)$data

      expected <- unname(
        ffp_colour_palette(palette)
      )

      expect_setequal(
        unique(layers[[1L]]$colour),
        expected
      )

      expect_setequal(
        unique(layers[[2L]]$colour),
        expected
      )
    }

    without <- custom +
      ggplot2::guides(
        ffp_info = "none"
      )

    expect_false(
      distribution_has_info(without)
    )

    expect_identical(
      without$data,
      plot$data
    )
  }
})


test_that("distribution plots reject invalid show_info values", {
  model <- make_plot_distribution_model()

  invalid <- list(
    NULL,
    NA,
    1,
    0,
    "TRUE",
    logical(),
    c(TRUE, FALSE)
  )

  for (flag in invalid) {
    expect_error(
      ffp_plot_distribution(
        model,
        feature = "equity",
        show_info = flag
      ),
      "show_info"
    )
  }
})

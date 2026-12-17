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


probability_grobs <- function(plot) {
  tree <- grid::grid.force(
    ggplot2::ggplotGrob(plot)
  )

  grid::grid.ls(
    tree,
    print = FALSE
  )$name
}


# Output contract ---------------------------------------------------------

test_that("probability plots return valid ggplot objects", {
  model <- make_probability_plot_model()
  fit <- make_probability_plot_fit()
  pooled <- ffp_opinion_pooling(fit, confidence = 0.60)

  objects <- list(model, fit, pooled)

  purrr::walk(objects, function(object) {
    plot <- ffp_plot_probabilities(object)

    expect_true(inherits(plot, "ggplot"))

    expect_length(plot$layers, 1L)

    expect_true(
      inherits(plot$layers[[1L]]$geom, "GeomLine")
    )

    expect_no_error(
      ggplot2::ggplot_build(plot)
    )

    expect_no_error(
      ggplot2::ggplotGrob(plot)
    )
  })
})


test_that("probability plots contain the expected variables", {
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

  expect_identical(
    plot$labels$title,
    "Scenario probabilities"
  )

  expect_identical(
    plot$labels$y,
    "Probability"
  )
})


# Automatic distribution selection ---------------------------------------

test_that("available distributions reflect the modeling stage", {
  model <- make_probability_plot_model()
  fit <- make_probability_plot_fit()
  pooled <- ffp_opinion_pooling(fit, confidence = 0.60)

  objects <- list(model, fit, pooled)

  expected <- list(
    "prior",
    c("prior", "full_confidence"),
    c("prior", "full_confidence", "posterior")
  )

  purrr::walk2(objects, expected, function(object, distributions) {
    plot <- ffp_plot_probabilities(object)

    expect_identical(
      levels(plot$data$distribution),
      distributions
    )

    expect_equal(
      nrow(plot$data),
      10L * length(distributions)
    )

    expect_false(anyNA(plot$data$probability))

    expect_true(
      all(is.finite(plot$data$probability))
    )
  })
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

    weights <- plot$data$probability[selected]

    expect_identical(
      plot$data$scenario[selected],
      probabilities$scenario
    )

    expect_equal(
      weights,
      probabilities[[distribution]],
      tolerance = 1e-12
    )

    expect_equal(
      sum(weights),
      1,
      tolerance = 1e-10
    )

    expect_true(all(weights >= 0))
    expect_true(all(weights <= 1))
  })
})


test_that("uniform priors produce horizontal probability lines", {
  model <- make_probability_plot_scenarios() |>
    ffp_model() |>
    ffp_prior(prior_uniform())

  plot <- ffp_plot_probabilities(model)

  built <- ggplot2::ggplot_build(plot)

  expect_equal(
    plot$data$probability,
    rep(0.10, 10)
  )

  expect_equal(
    built$data[[1L]]$y,
    rep(0.10, 10)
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

  built <- ggplot2::ggplot_build(plot)

  expect_identical(
    plot$data$probability,
    p
  )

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
  fit <- make_probability_plot_fit()

  purrr::walk(c(0, 0.25, 0.60, 1), function(confidence) {
    pooled <- ffp_opinion_pooling(
      fit,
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
})


# Explicit distribution selection ----------------------------------------

test_that("users can select a subset of distributions", {
  pooled <- make_probability_plot_pool()

  selected <- c("prior", "posterior")

  plot <- ffp_plot_probabilities(
    pooled,
    distributions = selected
  )

  expect_identical(
    levels(plot$data$distribution),
    selected
  )

  expect_identical(
    nrow(plot$data),
    20L
  )

  expect_false(
    "full_confidence" %in% plot$data$distribution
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


# Scenario indices --------------------------------------------------------

test_that("probability plots preserve Date indices across distributions", {
  scenarios <- make_probability_plot_scenarios()

  plot <- ffp_plot_probabilities(
    make_probability_plot_pool()
  )

  expect_s3_class(plot$data$position, "Date")

  expect_identical(
    plot$labels$x,
    "Date"
  )

  purrr::walk(levels(plot$data$distribution), function(distribution) {
    selected <- plot$data$distribution == distribution

    expect_identical(
      plot$data$position[selected],
      scenarios$date
    )
  })
})


test_that("scenario positions are used without a temporal index", {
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

  expect_identical(
    plot$labels$x,
    "Scenario"
  )

  expect_true(
    inherits(plot$layers[[1L]]$geom, "GeomLine")
  )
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

  expect_identical(
    plot$labels$x,
    "Scenario"
  )
})


test_that("temporal indices must be complete and unique", {
  date <- as.Date("2025-01-01") + 0:3

  time <- as.POSIXct(date, tz = "UTC")

  probabilities <- tibble::tibble(
    scenario = 1:4,
    index = date,
    prior = rep(0.25, 4)
  )

  for (index in list(date, time)) {
    probabilities$index <- index

    data <- ffp_probability_plot_data(
      probabilities,
      distributions = "prior"
    )

    expect_identical(
      data$position,
      index
    )
  }

  invalid <- list(
    as.character(date),
    date[c(1, 1, 3, 4)],
    time[c(1, NA, 3, 4)]
  )

  for (index in invalid) {
    probabilities$index <- index

    data <- ffp_probability_plot_data(
      probabilities,
      distributions = "prior"
    )

    expect_identical(
      data$position,
      1:4
    )
  }
})


# Facets ------------------------------------------------------------------

test_that("the number of panels reflects the selected distributions", {
  model <- make_probability_plot_model()
  fit <- make_probability_plot_fit()
  pooled <- ffp_opinion_pooling(fit, confidence = 0.60)

  objects <- list(model, fit, pooled)

  purrr::walk2(objects, 1:3, function(object, panels) {
    plot <- ffp_plot_probabilities(object)

    built <- ggplot2::ggplot_build(plot)

    expect_identical(
      nrow(built$layout$layout),
      panels
    )
  })
})


test_that("facets are arranged vertically and share both scales", {
  plot <- ffp_plot_probabilities(
    make_probability_plot_pool()
  )

  built <- ggplot2::ggplot_build(plot)

  layout <- built$layout$layout

  expect_identical(
    nrow(layout),
    3L
  )

  expect_length(unique(layout$COL), 1L)
  expect_length(unique(layout$ROW), 3L)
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

  expect_identical(
    nrow(layer),
    30L
  )
})


# Information and subtitles -----------------------------------------------

test_that("single distributions keep their names with and without statistics", {
  pooled <- make_probability_plot_pool()

  labels <- c(
    prior = "Prior",
    full_confidence = "Full confidence",
    posterior = "Posterior"
  )

  for (key in names(labels)) {
    plot <- ffp_plot_probabilities(
      pooled,
      distributions = key
    )

    plain <- ffp_plot_probabilities(
      pooled,
      distributions = key,
      show_info = FALSE
    )

    expect_true(
      inherits(plot$facet, "FacetNull")
    )

    expect_identical(
      levels(plot$data$distribution),
      key
    )

    expect_true(
      startsWith(
        plot$labels$subtitle,
        paste0(labels[[key]], "  |  10 scenarios")
      )
    )

    expect_match(
      plot$labels$subtitle,
      "ENS ",
      fixed = TRUE
    )

    expect_identical(
      plain$labels$subtitle,
      labels[[key]]
    )

    expect_identical(
      plot$data,
      plain$data
    )

    expect_false(
      "ffp-info" %in% probability_grobs(plot)
    )
  }
})


test_that("facet labels and the information guide follow show_info", {
  pooled <- make_probability_plot_pool()

  for (flag in c(TRUE, FALSE)) {
    panels <- ffp_plot_probabilities(
      pooled,
      show_info = flag
    )

    overlay <- ffp_plot_probabilities(
      pooled,
      facet = FALSE,
      show_info = flag
    )

    expected <- if (flag) "10 scenarios" else NULL

    expect_identical(
      panels$labels$subtitle,
      expected
    )

    expect_identical(
      overlay$labels$subtitle,
      expected
    )

    expect_identical(
      panels$data,
      overlay$data
    )

    expect_false(
      "ffp-info" %in% probability_grobs(panels)
    )

    expect_identical(
      "ffp-info" %in% probability_grobs(overlay),
      flag
    )

    strips <- panels$facet$params$labeller(
      data.frame(distribution = "prior")
    )

    expect_length(
      strips,
      if (flag) 2L else 1L
    )

    if (flag) {
      expect_match(
        strips[[2]][[1]][[2]],
        "ENS ",
        fixed = TRUE
      )
    } else {
      expect_identical(
        strips[[1]],
        "Prior"
      )
    }
  }
})


test_that("a custom subtitle leaves the information guide available and removable", {
  plot <- ffp_plot_probabilities(
    make_probability_plot_pool(),
    facet = FALSE
  ) +
    ggplot2::labs(
      subtitle = "FX stress"
    ) +
    theme_ffp() +
    scale_color_ffp()

  expect_identical(
    plot$labels$subtitle,
    "FX stress"
  )

  expect_true(
    "ffp-info" %in% probability_grobs(plot)
  )

  expect_identical(
    plot$theme$legend.justification.top,
    "left"
  )

  expect_identical(
    plot$theme$legend.position,
    "bottom"
  )

  without <- plot +
    ggplot2::guides(
      ffp_info = "none"
    )

  expect_false(
    "ffp-info" %in% probability_grobs(without)
  )

  expect_identical(
    without$data,
    plot$data
  )
})


# Themes and colour scales ------------------------------------------------

test_that("probability plots leave colour scales and themes to the user", {
  plot <- ffp_plot_probabilities(
    make_probability_plot_pool(),
    facet = FALSE
  )

  expect_null(
    plot$scales$get_scales("colour")
  )

  expect_null(
    plot$theme$legend.position
  )

  expect_null(
    plot$theme$panel.grid.minor
  )
})


test_that("probability plots support custom ggplot2 layers and labels", {
  plot <- ffp_plot_probabilities(
    make_probability_plot_pool(),
    facet = FALSE
  )

  customized <- plot +
    ggplot2::theme_classic() +
    ggplot2::scale_colour_manual(
      values = c("red", "blue", "green")
    ) +
    ggplot2::geom_hline(
      yintercept = 0.10,
      linetype = "dashed"
    ) +
    ggplot2::labs(
      title = "FX risk",
      subtitle = "Scenario probabilities",
      x = "Week",
      y = "Weight"
    )

  expect_identical(customized$labels$title, "FX risk")
  expect_identical(customized$labels$subtitle, "Scenario probabilities")
  expect_identical(customized$labels$x, "Week")
  expect_identical(customized$labels$y, "Weight")

  expect_length(customized$layers, 2L)

  expect_no_error(
    ggplot2::ggplot_build(customized)
  )

  expect_no_error(
    ggplot2::ggplotGrob(customized)
  )
})


test_that("FFP palettes preserve distribution colours after selection", {
  pooled <- make_probability_plot_pool()

  for (palette in c("classic", "institutional")) {
    complete <- ffp_plot_probabilities(
      pooled,
      facet = FALSE
    ) +
      scale_color_ffp(palette)

    selected <- ffp_plot_probabilities(
      pooled,
      distributions = "posterior"
    ) +
      scale_color_ffp(palette)

    layer <- ggplot2::ggplot_build(
      complete
    )$data[[1L]]

    single <- ggplot2::ggplot_build(
      selected
    )$data[[1L]]

    expect_length(
      unique(layer$colour),
      3L
    )

    expect_identical(
      unique(single$colour),
      ffp_colour_palette(palette)[["posterior"]]
    )

    expect_identical(
      unique(single$colour),
      unique(layer$colour[layer$group == 3L])
    )
  }
})


# Edge cases --------------------------------------------------------------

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

  expect_match(
    plot$labels$subtitle,
    "1 scenario",
    fixed = TRUE
  )

  expect_no_error(
    ggplot2::ggplot_build(plot)
  )
})


# Input validation --------------------------------------------------------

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
  invalid <- list(
    list(),
    1:5,
    data.frame(x = 1:5)
  )

  purrr::walk(invalid, function(object) {
    expect_error(
      ffp_plot_probabilities(object),
      class = "ffp_error_invalid_fit"
    )
  })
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


test_that("unknown and duplicated distributions are rejected", {
  pooled <- make_probability_plot_pool()

  invalid <- list(
    "unknown",
    c("prior", "invalid"),
    c("prior", "prior")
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


test_that("show_info requires a single logical value", {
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

  purrr::walk(invalid, function(show_info) {
    expect_error(
      ffp_plot_probabilities(
        pooled,
        show_info = show_info
      ),
      "show_info"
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

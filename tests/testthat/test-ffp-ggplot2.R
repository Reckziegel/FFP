# Helpers -----------------------------------------------------------------

make_legacy_plot_probabilities <- function() {
  as_ffp(c(0.10, 0.20, 0.70))
}


legacy_plot_has_info <- function(plot) {
  tree <- grid::grid.force(
    ggplot2::ggplotGrob(plot)
  )

  "ffp-info" %in% grid::grid.ls(
    tree,
    print = FALSE
  )$name
}


# Public interface --------------------------------------------------------

test_that("autoplot.ffp exposes the expected interface", {
  arguments <- formals(autoplot.ffp)

  expect_identical(
    names(arguments),
    c(
      "object",
      "color",
      "prior",
      "...",
      "facet",
      "show_info"
    )
  )

  expect_identical(arguments$color, TRUE)
  expect_null(arguments$prior)
  expect_identical(arguments$facet, FALSE)
  expect_identical(arguments$show_info, TRUE)
})


test_that("autoplot preserves scenario order, weights and the input", {
  p <- make_legacy_plot_probabilities()

  original <- vctrs::vec_data(p)

  plot <- ggplot2::autoplot(p)

  expect_true(inherits(plot, "ggplot"))

  expect_identical(
    plot$data$id,
    1:3
  )

  expect_equal(
    plot$data$probability,
    original
  )

  expect_identical(
    vctrs::vec_data(p),
    original
  )

  expect_length(plot$layers, 1L)

  expect_true(
    inherits(plot$layers[[1L]]$geom, "GeomLine")
  )

  expect_null(
    plot$scales$get_scales("colour")
  )

  expect_null(
    plot$theme$legend.position
  )
})


test_that("autoplot provides descriptive axis labels", {
  p <- make_legacy_plot_probabilities()

  plot <- ggplot2::autoplot(p)

  expect_identical(
    plot$labels$title,
    "Scenario probabilities"
  )

  expect_identical(
    plot$labels$x,
    "Scenario"
  )

  expect_identical(
    plot$labels$y,
    "Probability"
  )
})


test_that("positional arguments preserve the legacy interface", {
  p <- make_legacy_plot_probabilities()

  prior <- rep(1 / 3, 3)

  monochrome <- ggplot2::autoplot(p, FALSE)

  positional <- ggplot2::autoplot(
    p,
    TRUE,
    prior
  )

  named <- ggplot2::autoplot(
    p,
    prior = prior
  )

  expect_null(
    monochrome$mapping$colour
  )

  expect_identical(
    positional$data,
    named$data
  )
})


# Probability information ------------------------------------------------

test_that("autoplot displays the Shannon effective number of scenarios", {
  p <- make_legacy_plot_probabilities()

  plot <- ggplot2::autoplot(p)

  expected <- round(ens(p), 1)

  expect_equal(
    expected,
    2.2
  )

  expect_match(
    plot$labels$subtitle,
    paste("ENS", expected),
    fixed = TRUE
  )

  expect_match(
    plot$labels$subtitle,
    "3 scenarios",
    fixed = TRUE
  )
})


test_that("autoplot displays probability summary statistics", {
  p <- make_legacy_plot_probabilities()

  plot <- ggplot2::autoplot(p)

  subtitle <- plot$labels$subtitle

  expect_match(
    subtitle,
    "Mean 33.33%",
    fixed = TRUE
  )

  expect_match(
    subtitle,
    "Median 20.00%",
    fixed = TRUE
  )

  expect_match(
    subtitle,
    "SD 32.15%",
    fixed = TRUE
  )
})


test_that("show_info suppresses statistics without changing the data", {
  p <- make_legacy_plot_probabilities()

  visible <- ggplot2::autoplot(
    p,
    show_info = TRUE
  )

  hidden <- ggplot2::autoplot(
    p,
    show_info = FALSE
  )

  expect_false(
    is.null(visible$labels$subtitle)
  )

  expect_null(
    hidden$labels$subtitle
  )

  expect_identical(
    visible$data,
    hidden$data
  )

  expect_length(
    hidden$layers,
    1L
  )
})


# Colour mapping ----------------------------------------------------------

test_that("colour labels only appear when probability is mapped to colour", {
  p <- make_legacy_plot_probabilities()

  for (flag in c(TRUE, FALSE)) {
    plot <- ggplot2::autoplot(
      p,
      color = flag
    ) +
      theme_ffp()

    expected <- if (flag) {
      "Probability"
    } else {
      NULL
    }

    expect_identical(
      plot$labels$colour,
      expected
    )

    expect_silent(
      invisible(
        ggplot2::ggplotGrob(plot)
      )
    )
  }
})


test_that("a single vector supports gradients and monochrome lines", {
  p <- as_ffp(c(0, 0.20, 0.80))

  gradient <- ggplot2::autoplot(p) +
    theme_ffp() +
    scale_color_ffp_gradient()

  monochrome <- ggplot2::autoplot(
    p,
    color = FALSE,
    show_info = FALSE
  )

  built <- ggplot2::ggplot_build(gradient)

  expect_length(
    unique(built$data[[1L]]$colour),
    3L
  )

  expect_null(
    monochrome$mapping$colour
  )

  expect_null(
    monochrome$labels$subtitle
  )

  expect_no_error(
    ggplot2::ggplotGrob(gradient)
  )
})


test_that("monochrome plots render without unknown colour labels", {
  p <- make_legacy_plot_probabilities()

  plot <- ggplot2::autoplot(
    p,
    color = FALSE
  ) +
    theme_ffp()

  expect_null(plot$mapping$colour)
  expect_null(plot$labels$colour)

  expect_silent(
    invisible(
      ggplot2::ggplotGrob(plot)
    )
  )
})


# Edge cases --------------------------------------------------------------

test_that("a single probability is represented by a point", {
  p <- as_ffp(1)

  plot <- ggplot2::autoplot(p)

  expect_true(
    inherits(plot$layers[[1L]]$geom, "GeomPoint")
  )

  expect_equal(
    plot$data$probability,
    1
  )

  expect_match(
    plot$labels$subtitle,
    "1 scenario",
    fixed = TRUE
  )

  expect_no_error(
    ggplot2::ggplotGrob(plot)
  )
})


test_that("uniform probabilities produce a horizontal line", {
  p <- as_ffp(rep(0.25, 4))

  plot <- ggplot2::autoplot(p)

  built <- ggplot2::ggplot_build(plot)

  expect_length(plot$layers, 1L)

  expect_true(
    inherits(plot$layers[[1L]]$geom, "GeomLine")
  )

  expect_equal(
    built$data[[1L]]$y,
    rep(0.25, 4)
  )

  expect_match(
    plot$labels$subtitle,
    "ENS 4",
    fixed = TRUE
  )

  expect_match(
    plot$labels$subtitle,
    "SD 0.00%",
    fixed = TRUE
  )

  expect_no_error(
    ggplot2::ggplotGrob(plot)
  )
})


test_that("concentrated weights retain their original probabilities", {
  p <- as_ffp(c(0.99, 0.005, 0.005))

  plot <- ggplot2::autoplot(p)

  expect_equal(
    plot$data$probability,
    vctrs::vec_data(p)
  )

  expect_equal(
    sum(plot$data$probability),
    1
  )

  expect_silent(
    invisible(
      ggplot2::ggplotGrob(plot)
    )
  )
})


test_that("zero probabilities are preserved", {
  p <- as_ffp(c(0, 0, 0.25, 0.75))

  plot <- ggplot2::autoplot(p)

  expect_identical(
    plot$data$probability,
    c(0, 0, 0.25, 0.75)
  )

  expect_true(
    all(is.finite(plot$data$probability))
  )

  expect_true(
    all(plot$data$probability >= 0)
  )

  expect_no_error(
    ggplot2::ggplotGrob(plot)
  )
})


# Prior and posterior comparisons -----------------------------------------

test_that("comparisons accept numeric and ffp priors including zeros", {
  p <- as_ffp(c(0, 0.25, 0.75))

  prior <- c(0, 0.50, 0.50)

  plot <- ggplot2::autoplot(
    p,
    prior = prior
  )

  other <- ggplot2::autoplot(
    p,
    prior = as_ffp(prior)
  )

  expect_identical(
    plot$data,
    other$data
  )

  expect_identical(
    levels(plot$data$distribution),
    c("prior", "posterior")
  )

  expect_equal(
    plot$data$probability[
      plot$data$distribution == "prior"
    ],
    prior
  )

  expect_equal(
    plot$data$probability[
      plot$data$distribution == "posterior"
    ],
    vctrs::vec_data(p)
  )

  expect_true(
    inherits(plot$facet, "FacetNull")
  )

  expect_null(
    plot$scales$get_scales("colour")
  )

  custom <- plot +
    theme_ffp() +
    scale_color_ffp()

  expect_true(
    legacy_plot_has_info(custom)
  )
})


test_that("comparisons overlay both distributions by default", {
  p <- make_legacy_plot_probabilities()

  prior <- rep(1 / 3, 3)

  plot <- ggplot2::autoplot(
    p,
    prior = prior
  )

  built <- ggplot2::ggplot_build(plot)

  expect_true(inherits(plot, "ggplot"))

  expect_length(plot$layers, 1L)

  expect_identical(
    nrow(plot$data),
    6L
  )

  expect_identical(
    nrow(built$layout$layout),
    1L
  )

  expect_length(
    unique(built$data[[1L]]$group),
    2L
  )

  expect_identical(
    plot$labels$subtitle,
    "3 scenarios"
  )
})


test_that("comparisons support facets and optional information", {
  p <- make_legacy_plot_probabilities()

  prior <- rep(1 / 3, 3)

  plot <- ggplot2::autoplot(
    p,
    prior = prior,
    facet = TRUE
  )

  plain <- ggplot2::autoplot(
    p,
    prior = prior,
    show_info = FALSE
  )

  built <- ggplot2::ggplot_build(plot)

  expect_equal(
    nrow(built$layout$layout),
    2L
  )

  expect_length(
    unique(built$layout$layout$SCALE_Y),
    1L
  )

  expect_no_error(
    ggplot2::ggplotGrob(plot)
  )

  expect_null(
    plain$labels$subtitle
  )

  expect_identical(
    plain$data,
    plot$data
  )

  expect_false(
    legacy_plot_has_info(plain)
  )
})


test_that("comparisons support both FFP colour palettes", {
  p <- make_legacy_plot_probabilities()

  prior <- rep(1 / 3, 3)

  for (palette in c("classic", "institutional")) {
    plot <- ggplot2::autoplot(
      p,
      prior = prior
    ) +
      theme_ffp() +
      scale_color_ffp(palette)

    built <- ggplot2::ggplot_build(plot)

    expected <- ffp_colour_palette(palette)[
      c("prior", "posterior")
    ]

    expect_setequal(
      unique(built$data[[1L]]$colour),
      unname(expected)
    )

    expect_true(
      legacy_plot_has_info(plot)
    )
  }
})


# Customization ------------------------------------------------------------

test_that("autoplot supports custom labels, themes and layers", {
  p <- make_legacy_plot_probabilities()

  original_theme <- ggplot2::theme_get()

  plot <- ggplot2::autoplot(p) +
    ggplot2::labs(
      title = "Commodity market stress",
      subtitle = "Updated scenario probabilities",
      x = "Observation",
      y = "Weight"
    ) +
    ggplot2::geom_hline(
      yintercept = 1 / 3,
      linetype = "dashed"
    ) +
    ggplot2::theme_classic()

  expect_identical(
    plot$labels$title,
    "Commodity market stress"
  )

  expect_identical(
    plot$labels$subtitle,
    "Updated scenario probabilities"
  )

  expect_identical(
    plot$labels$x,
    "Observation"
  )

  expect_identical(
    plot$labels$y,
    "Weight"
  )

  expect_length(plot$layers, 2L)

  expect_identical(
    ggplot2::theme_get(),
    original_theme
  )

  expect_no_error(
    ggplot2::ggplotGrob(plot)
  )
})


# Legacy workflow integration ---------------------------------------------

test_that("autoplot accepts probabilities from entropy_pooling", {
  returns <- c(
    -0.12, -0.08, -0.05, -0.03,
    -0.01, 0.00, 0.01, 0.02,
    0.04, 0.06, 0.08, 0.10
  )

  n <- length(returns)

  prior <- as_ffp(
    rep(1 / n, n)
  )

  posterior <- entropy_pooling(
    p = prior,
    Aeq = rbind(
      rep(1, n),
      returns
    ),
    beq = c(1, -0.02)
  )

  plot <- ggplot2::autoplot(posterior)

  expect_true(
    inherits(plot, "ggplot")
  )

  expect_equal(
    plot$data$probability,
    vctrs::vec_data(posterior)
  )

  expect_equal(
    sum(plot$data$probability * returns),
    -0.02,
    tolerance = 1e-7
  )

  expect_no_error(
    ggplot2::ggplotGrob(plot)
  )
})


test_that("autoplot accepts probabilities from average_ffp", {
  p1 <- as_ffp(c(0.20, 0.30, 0.50))
  p2 <- as_ffp(c(0.10, 0.40, 0.50))

  p <- average_ffp(p1, p2)

  plot <- ggplot2::autoplot(p)

  expect_true(inherits(plot, "ggplot"))

  expect_equal(
    plot$data$probability,
    vctrs::vec_data(p)
  )
})


test_that("autoplot accepts probabilities from combine_ffp", {
  p1 <- as_ffp(c(0.20, 0.30, 0.50))
  p2 <- as_ffp(c(0.10, 0.40, 0.50))

  p <- combine_ffp(
    p1 = p1,
    p2 = p2,
    weights = c(0.70, 0.30)
  )

  plot <- ggplot2::autoplot(p)

  expect_true(inherits(plot, "ggplot"))

  expect_equal(
    plot$data$probability,
    vctrs::vec_data(p)
  )
})


test_that("autoplot accepts exponential decay and kernel probabilities", {
  returns <- diff(log(EuStockMarkets))

  probabilities <- list(
    exp_decay(returns[, 1], 0.001),
    kernel_entropy(
      returns,
      colMeans(returns),
      stats::cov(returns)
    )
  )

  purrr::walk(probabilities, function(p) {
    plot <- ggplot2::autoplot(p)

    expect_true(
      inherits(plot, "ggplot")
    )

    expect_equal(
      plot$data$probability,
      as.numeric(vctrs::vec_data(p))
    )

    expect_equal(
      sum(plot$data$probability),
      1,
      tolerance = 1e-10
    )
  })
})


# Base graphics integration -----------------------------------------------

test_that("plot.ffp displays the graph and returns it invisibly", {
  p <- make_legacy_plot_probabilities()

  grDevices::pdf(NULL)

  tryCatch(
    {
      result <- withVisible(
        graphics::plot(
          p,
          color = FALSE,
          show_info = FALSE
        )
      )

      expect_false(result$visible)

      expect_true(
        inherits(result$value, "ggplot")
      )

      expect_null(
        result$value$mapping$colour
      )

      expect_null(
        result$value$labels$subtitle
      )
    },
    finally = grDevices::dev.off()
  )
})


# Input validation --------------------------------------------------------

test_that("invalid prior probabilities are rejected", {
  p <- make_legacy_plot_probabilities()

  invalid <- list(
    c(0.50, 0.50),
    c(0, 0, 0),
    c(-1, 1, 1),
    c(NA, 0, 1),
    c(NaN, 0, 1),
    c(Inf, 0, 1),
    c(0.10, 0.20, 0.30),
    matrix(c(0.10, 0.20, 0.70), nrow = 1L),
    "prior"
  )

  purrr::walk(invalid, function(prior) {
    expect_error(
      ggplot2::autoplot(
        p,
        prior = prior
      ),
      "prior"
    )
  })
})


test_that("logical arguments require a single non-missing logical value", {
  p <- make_legacy_plot_probabilities()

  invalid <- list(
    NULL,
    NA,
    1,
    0,
    "TRUE",
    logical(),
    c(TRUE, FALSE)
  )

  purrr::walk(invalid, function(value) {
    expect_error(
      ggplot2::autoplot(
        p,
        color = value
      ),
      "color"
    )

    expect_error(
      ggplot2::autoplot(
        p,
        facet = value
      ),
      "facet"
    )

    expect_error(
      ggplot2::autoplot(
        p,
        show_info = value
      ),
      "show_info"
    )
  })
})


test_that("unsupported arguments are rejected", {
  p <- make_legacy_plot_probabilities()

  expect_error(
    ggplot2::autoplot(
      p,
      change = "absolute"
    ),
    "change"
  )

  expect_error(
    ggplot2::autoplot(
      p,
      n_highlight = 2L
    ),
    "n_highlight"
  )

  expect_error(
    ggplot2::autoplot(
      p,
      unknown = TRUE
    ),
    "unknown"
  )
})

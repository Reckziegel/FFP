# Helpers -----------------------------------------------------------------

build_colour_plot <- function(values, scale) {
  data <- data.frame(
    scenario = seq_along(values),
    value = values
  )

  plot <- ggplot2::ggplot(
    data,
    ggplot2::aes(scenario, 1, colour = value)
  ) +
    ggplot2::geom_point() +
    scale +
    theme_ffp()

  ggplot2::ggplot_build(plot)
}


# Theme -------------------------------------------------------------------

test_that("theme_ffp() respects typography and leaves the global theme unchanged", {
  original <- ggplot2::theme_get()

  theme <- theme_ffp(
    base_size = 14,
    base_family = "mono"
  )

  expect_identical(ggplot2::theme_get(), original)
  expect_equal(theme$text$size, 14)
  expect_identical(theme$text$family, "mono")
  expect_identical(theme$legend.position, "bottom")
  expect_true(inherits(theme$panel.grid.minor, "element_blank"))
})


test_that("theme_ffp() supports facets and local overrides", {
  plot <- ggplot2::ggplot(
    mtcars,
    ggplot2::aes(wt, mpg, colour = factor(cyl))
  ) +
    ggplot2::geom_point() +
    ggplot2::facet_wrap(~cyl) +
    theme_ffp() +
    ggplot2::theme(legend.position = "top")

  expect_identical(plot$theme$legend.position, "top")
  expect_s3_class(ggplot2::ggplotGrob(plot), "gtable")
})


# Discrete colour scales --------------------------------------------------

test_that("classic is the default palette and colours follow distribution names", {
  keys <- c("posterior", "prior", "full_confidence")

  expected <- c("#F2A900", "#737373", "#0068B5")

  default <- build_colour_plot(
    keys,
    scale_colour_ffp()
  )

  classic <- build_colour_plot(
    keys,
    scale_colour_ffp("classic")
  )

  expect_identical(default$data[[1]]$colour, expected)
  expect_identical(classic$data[[1]]$colour, expected)
})


test_that("institutional colours remain stable for subsets and single distributions", {
  keys <- c("prior", "full_confidence", "posterior")

  scale <- scale_color_ffp("institutional")

  all_three <- build_colour_plot(keys, scale)
  pair <- build_colour_plot(keys[c(3, 1)], scale)
  single <- build_colour_plot("posterior", scale)

  expect_identical(
    all_three$data[[1]]$colour,
    c("#737373", "#2980B9", "#16A085")
  )

  expect_identical(
    pair$data[[1]]$colour,
    c("#16A085", "#737373")
  )

  expect_identical(
    single$data[[1]]$colour,
    "#16A085"
  )
})


test_that("legend labels follow the requested break order", {
  keys <- c("posterior", "prior", "full_confidence")

  built <- build_colour_plot(
    keys,
    scale_colour_ffp(breaks = keys)
  )

  scale <- built$plot$scales$get_scales("colour")

  expect_identical(
    as.character(scale$get_labels()),
    c("Posterior", "Prior", "Full confidence")
  )
})


test_that("users can customise legend labels and title", {
  keys <- c("prior", "posterior")

  scale <- scale_colour_ffp(
    name = "Weights",
    labels = toupper
  )

  built <- build_colour_plot(keys, scale)

  trained <- built$plot$scales$get_scales("colour")

  expect_identical(trained$name, "Weights")

  expect_identical(
    as.character(trained$get_labels()),
    toupper(as.character(trained$get_breaks()))
  )
})


test_that("unknown palettes are rejected", {
  expect_error(
    scale_colour_ffp(palette = "unknown")
  )
})


# Continuous colour scales ------------------------------------------------

test_that("the gradient maps probabilities to the expected endpoints", {
  values <- c(0.6, 0.1, 0.3)

  built <- build_colour_plot(
    values,
    scale_colour_ffp_gradient()
  )

  colours <- built$data[[1]]$colour

  expect_identical(
    colours[1:2],
    c("#153E91", "#93C5FD")
  )

  expect_length(unique(colours), 3L)
})


test_that("the gradient accepts custom colours and limits", {
  scale <- scale_color_ffp_gradient(
    low = "#FFFFFF",
    high = "#000000",
    limits = c(0, 1)
  )

  built <- build_colour_plot(
    c(0, 0.5, 1),
    scale
  )

  colours <- built$data[[1]]$colour

  expect_identical(
    colours[c(1, 3)],
    c("#FFFFFF", "#000000")
  )

  expect_length(unique(colours), 3L)
})


# Aliases -----------------------------------------------------------------

test_that("American and British spellings are equivalent", {
  expect_identical(
    scale_color_ffp,
    scale_colour_ffp
  )

  expect_identical(
    scale_color_ffp_gradient,
    scale_colour_ffp_gradient
  )
})

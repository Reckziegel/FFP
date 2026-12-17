# Helpers -----------------------------------------------------------------

info_weights <- function() {
  list(
    prior = rep(0.25, 4),
    full_confidence = c(0.10, 0.20, 0.30, 0.40),
    posterior = c(0.175, 0.225, 0.275, 0.325)
  )
}


info_plot_data <- function() {
  weights <- info_weights()

  data.frame(
    scenario = rep(1:4, length(weights)),
    distribution = rep(names(weights), each = 4),
    probability = unlist(weights, use.names = FALSE)
  )
}


info_grobs <- function(plot) {
  tree <- grid::grid.force(
    ggplot2::ggplotGrob(plot)
  )

  grid::grid.ls(
    tree,
    print = FALSE
  )$name
}


# Single distribution -----------------------------------------------------

test_that("a single distribution summarises probabilities in the subtitle", {
  info <- ffp_plot_info(
    list(as_ffp(rep(0.25, 4)))
  )

  expect_identical(
    info$subtitle,
    "4 scenarios  |  ENS 4  |  Mean 25.00%  |  Median 25.00%  |  SD 0.00%"
  )

  expect_null(info$table)
  expect_null(ffp_info_guide(info))
})


test_that("one scenario has an undefined sample standard deviation", {
  info <- ffp_plot_info(
    list(prior = 1)
  )

  expect_match(info$subtitle, "^1 scenario  ")
  expect_match(info$subtitle, "SD NA$")
})


test_that("small positive weights remain distinguishable from zero", {
  small <- ffp_probability_info(
    as_ffp(c(0, 1e-6, 1 - 1e-6))
  )

  zero <- ffp_probability_info(
    as_ffp(c(0, 0, 1))
  )

  expect_identical(
    small[["median"]],
    "Median <0.01%"
  )

  expect_identical(
    zero[["median"]],
    "Median 0.00%"
  )
})


# Multiple distributions -------------------------------------------------

test_that("overlaid distributions preserve selection and order", {
  keys <- c("posterior", "prior")

  info <- ffp_plot_info(
    info_weights()[keys]
  )

  expect_identical(info$subtitle, "4 scenarios")

  expect_identical(
    rownames(info$table),
    keys
  )

  expect_identical(
    colnames(info$table),
    c("distribution", "ens", "mean", "median", "sd")
  )

  expect_identical(
    unname(info$table[, 1]),
    c("Posterior", "Prior")
  )

  expect_identical(
    info$table["posterior", "ens"],
    "ENS 3.9"
  )

  expect_identical(
    info$table["posterior", "sd"],
    "SD 6.45%"
  )
})


# Economic statistics ----------------------------------------------------

test_that("distribution summaries use the selected scenario weights", {
  values <- c(-0.75, -0.25, 0.25, 0.75)

  weights <- info_weights()

  info <- ffp_plot_info(
    probabilities = weights,
    values = values
  )

  expect_identical(
    colnames(info$table),
    c(
      "distribution",
      "mean",
      "sd",
      "skewness",
      "excess_kurtosis"
    )
  )

  expect_identical(
    info$table["prior", "mean"],
    "Mean 0"
  )

  expect_identical(
    info$table["full_confidence", "mean"],
    "Mean 0.25"
  )

  stats <- ffp_stats(
    values,
    p = as_ffp(weights$posterior)
  )

  expect_identical(
    unname(info$table["posterior", -1]),
    unname(ffp_distribution_info(stats))
  )
})


test_that("undefined moments are displayed as NA", {
  statistics <- data.frame(
    mean = 1,
    sd = 0,
    skewness = NA_real_,
    excess_kurtosis = NA_real_
  )

  fields <- ffp_distribution_info(statistics)

  expect_identical(
    fields[["skewness"]],
    "Skewness NA"
  )

  expect_identical(
    fields[["excess_kurtosis"]],
    "Excess kurtosis NA"
  )
})


# Facet labels ------------------------------------------------------------

test_that("facets use separate title and statistics lines", {
  info <- ffp_plot_info(
    info_weights(),
    facet = TRUE
  )

  labeller <- ffp_info_labeller(info$labels)

  strips <- labeller(
    data.frame(
      distribution = c("posterior", "prior")
    )
  )

  expect_null(info$table)
  expect_null(ffp_info_guide(info))

  expect_length(strips, 2L)

  expect_identical(
    strips[[1]][[1]],
    quote(bold("Posterior"))
  )

  expect_identical(
    strips[[2]][[1]][[1]],
    quote(plain)
  )

  expect_match(
    strips[[2]][[1]][[2]],
    "ENS 3.9",
    fixed = TRUE
  )
})


test_that("faceted plots render with and without statistics", {
  for (flag in c(TRUE, FALSE)) {
    info <- ffp_plot_info(
      info_weights(),
      facet = TRUE,
      show_info = flag
    )

    plot <- ggplot2::ggplot(
      info_plot_data(),
      ggplot2::aes(scenario, probability)
    ) +
      ggplot2::geom_line() +
      ggplot2::facet_wrap(
        ~distribution,
        labeller = ffp_info_labeller(info$labels)
      ) +
      theme_ffp()

    expect_s3_class(
      ggplot2::ggplotGrob(plot),
      "gtable"
    )
  }
})


# Disabled information ---------------------------------------------------

test_that("show_info = FALSE preserves plain facet labels", {
  info <- ffp_plot_info(
    info_weights(),
    show_info = FALSE
  )

  labeller <- ffp_info_labeller(info$labels)

  expect_null(info$subtitle)
  expect_null(info$table)
  expect_null(ffp_info_guide(info))

  expect_identical(
    labeller(data.frame(distribution = "full_confidence")),
    list("Full confidence")
  )
})


# Information guide ------------------------------------------------------

test_that("the information guide renders independently of the subtitle", {
  info <- ffp_plot_info(info_weights())

  data <- info_plot_data()

  plot <- ggplot2::ggplot(
    data,
    ggplot2::aes(
      scenario,
      probability,
      colour = distribution
    )
  ) +
    ggplot2::geom_line() +
    ffp_info_guide(info) +
    ggplot2::labs(
      subtitle = "Custom subtitle"
    ) +
    theme_ffp()

  expect_true(
    inherits(plot, "ggplot")
  )

  expect_true(
    "ffp-info" %in% info_grobs(plot)
  )

  without_info <- plot +
    ggplot2::guides(ffp_info = "none")

  expect_false(
    "ffp-info" %in% info_grobs(without_info)
  )
})


# Input validation --------------------------------------------------------

test_that("invalid information settings and inputs are rejected", {
  weights <- info_weights()

  for (flag in list(NULL, NA, 1, "TRUE", c(TRUE, FALSE))) {
    expect_error(
      ffp_plot_info(weights, show_info = flag),
      "show_info"
    )
  }

  expect_error(
    ffp_plot_info(list()),
    "non-empty"
  )

  expect_error(
    ffp_plot_info(unname(weights)),
    "one probability vector"
  )

  expect_error(
    ffp_plot_info(weights[c(1, 1)]),
    "one probability vector"
  )

  expect_error(
    ffp_plot_info(list(other = 1)),
    "one probability vector"
  )

  expect_error(
    ffp_plot_info(weights, values = 1:3),
    "same non-empty"
  )

  expect_error(
    ffp_plot_info(
      list(
        prior = 1,
        posterior = c(0.5, 0.5)
      )
    ),
    "same non-empty"
  )
})

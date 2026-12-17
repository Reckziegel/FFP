# Bandwidth ---------------------------------------------------------------

test_that("weighted_density_bandwidth() returns a positive finite bandwidth", {
  values <- c(-2, -1, 0, 1, 2)

  bandwidth <- weighted_density_bandwidth(values)

  expect_length(bandwidth, 1L)
  expect_true(is.finite(bandwidth))
  expect_gt(bandwidth, 0)
})


test_that("weighted_density_bandwidth() applies adjust multiplicatively", {
  values <- seq(-2, 2, length.out = 100)

  baseline <- weighted_density_bandwidth(
    values,
    adjust = 1
  )

  adjusted <- weighted_density_bandwidth(
    values,
    adjust = 1.5
  )

  expect_equal(
    adjusted,
    1.5 * baseline
  )
})


test_that("weighted density rejects constant features", {
  values <- rep(0.02, 100)

  expect_error(
    weighted_density_bandwidth(values),
    class = "ffp_error_degenerate_density"
  )
})


test_that("weighted density validates adjust", {
  values <- 1:10

  invalid_adjust <- list(
    0,
    -1,
    NA_real_,
    Inf,
    c(1, 2),
    "1",
    matrix(1)
  )

  purrr::walk(invalid_adjust, function(adjust) {
    expect_error(
      weighted_density_bandwidth(
        values,
        adjust = adjust
      ),
      class = "ffp_error_invalid_density_adjust"
    )
  })
})


# Evaluation grid ---------------------------------------------------------

test_that("weighted_density_grid() builds a finite increasing grid", {
  values <- seq(-2, 2, length.out = 100)

  bandwidth <- weighted_density_bandwidth(values)

  grid <- weighted_density_grid(
    values = values,
    bandwidth = bandwidth
  )

  expect_length(grid, 512L)
  expect_true(all(is.finite(grid)))
  expect_true(all(diff(grid) > 0))
  expect_lt(min(grid), min(values))
  expect_gt(max(grid), max(values))
})


test_that("weighted_density_grid() respects n", {
  values <- seq(-2, 2, length.out = 100)

  bandwidth <- weighted_density_bandwidth(values)

  grid <- weighted_density_grid(
    values = values,
    bandwidth = bandwidth,
    n = 128L
  )

  expect_length(grid, 128L)
})


test_that("weighted_density_grid() extends both tails by four bandwidths", {
  values <- c(-2, -1, 0, 1, 2)

  bandwidth <- 0.5

  grid <- weighted_density_grid(
    values = values,
    bandwidth = bandwidth
  )

  expect_equal(
    range(grid),
    range(values) + c(-4, 4) * bandwidth
  )
})


test_that("weighted_density_grid() produces equally spaced points", {
  values <- c(-3, -1, 0, 2, 5)

  grid <- weighted_density_grid(
    values = values,
    bandwidth = 0.5,
    n = 100L
  )

  spacing <- diff(grid)

  expect_equal(
    spacing,
    rep(spacing[[1L]], length(spacing))
  )
})


# Weighted density --------------------------------------------------------

test_that("weighted_density() returns density on the supplied grid", {
  values <- c(-2, -1, 0, 1, 2)
  probabilities <- rep(0.2, 5)

  bandwidth <- weighted_density_bandwidth(values)

  grid <- weighted_density_grid(
    values = values,
    bandwidth = bandwidth,
    n = 100L
  )

  result <- weighted_density(
    values = values,
    probabilities = probabilities,
    grid = grid,
    bandwidth = bandwidth
  )

  expect_s3_class(result, "tbl_df")
  expect_identical(names(result), c("x", "density"))
  expect_identical(result$x, grid)
  expect_true(all(result$density >= 0))
  expect_true(all(is.finite(result$density)))
})


test_that("weighted_density() agrees with the Gaussian kernel formula", {
  values <- c(-1, 0, 1)
  probabilities <- c(0.2, 0.3, 0.5)

  bandwidth <- 0.4

  grid <- seq(-3, 3, length.out = 100)

  result <- weighted_density(
    values = values,
    probabilities = probabilities,
    grid = grid,
    bandwidth = bandwidth
  )

  expected <- 0.2 * stats::dnorm(grid, mean = -1, sd = bandwidth) +
    0.3 * stats::dnorm(grid, mean = 0, sd = bandwidth) +
    0.5 * stats::dnorm(grid, mean = 1, sd = bandwidth)

  expect_equal(
    result$density,
    expected,
    tolerance = 1e-12
  )
})


test_that("weighted_density() integrates approximately to one", {
  values <- c(-2, -1, 0, 1, 2)
  probabilities <- c(0.10, 0.15, 0.20, 0.25, 0.30)

  bandwidth <- weighted_density_bandwidth(values)

  grid <- weighted_density_grid(
    values = values,
    bandwidth = bandwidth,
    n = 2048L
  )

  result <- weighted_density(
    values = values,
    probabilities = probabilities,
    grid = grid,
    bandwidth = bandwidth
  )

  density <- result$density

  integral <- sum(
    diff(grid) *
      (head(density, -1L) + tail(density, -1L)) / 2
  )

  expect_equal(
    integral,
    1,
    tolerance = 1e-4
  )
})


test_that("weighted_density() does not renormalize probabilities", {
  values <- c(-1, 0, 1)
  probabilities <- c(0.2, 0.3, 0.5)

  bandwidth <- weighted_density_bandwidth(values)

  grid <- weighted_density_grid(
    values = values,
    bandwidth = bandwidth,
    n = 100L
  )

  baseline <- weighted_density(
    values = values,
    probabilities = probabilities,
    grid = grid,
    bandwidth = bandwidth
  )

  scaled <- weighted_density(
    values = values,
    probabilities = 0.4 * probabilities,
    grid = grid,
    bandwidth = bandwidth
  )

  expect_equal(
    scaled$density,
    0.4 * baseline$density,
    tolerance = 1e-12
  )
})


test_that("weighted densities are linear in confidence", {
  values <- c(-2, -1, 0, 1, 2)

  prior <- rep(0.2, 5)

  full_confidence <- c(
    0.05,
    0.10,
    0.15,
    0.30,
    0.40
  )

  confidence <- 0.6

  posterior <- (1 - confidence) * prior +
    confidence * full_confidence

  bandwidth <- weighted_density_bandwidth(values)

  grid <- weighted_density_grid(
    values = values,
    bandwidth = bandwidth,
    n = 200L
  )

  estimate_density <- function(probabilities) {
    weighted_density(
      values = values,
      probabilities = probabilities,
      grid = grid,
      bandwidth = bandwidth
    )$density
  }

  prior_density <- estimate_density(prior)

  full_confidence_density <- estimate_density(full_confidence)

  posterior_density <- estimate_density(posterior)

  expected <- (1 - confidence) * prior_density +
    confidence * full_confidence_density

  expect_equal(
    posterior_density,
    expected,
    tolerance = 1e-12
  )
})


test_that("zero-probability scenarios do not contribute to the density", {
  values <- c(-2, -1, 0, 1, 2)

  probabilities <- c(0, 0.25, 0.50, 0.25, 0)

  bandwidth <- 0.5

  grid <- seq(-4, 4, length.out = 200)

  positive <- probabilities > 0

  complete <- weighted_density(
    values = values,
    probabilities = probabilities,
    grid = grid,
    bandwidth = bandwidth
  )

  reduced <- weighted_density(
    values = values[positive],
    probabilities = probabilities[positive],
    grid = grid,
    bandwidth = bandwidth
  )

  expect_equal(
    complete,
    reduced,
    tolerance = 1e-12
  )
})


test_that("repeated values contribute their combined probability", {
  values <- c(-1, 0, 0, 1)

  probabilities <- c(0.2, 0.1, 0.3, 0.4)

  bandwidth <- 0.5

  grid <- seq(-3, 3, length.out = 200)

  repeated <- weighted_density(
    values = values,
    probabilities = probabilities,
    grid = grid,
    bandwidth = bandwidth
  )

  aggregated <- weighted_density(
    values = c(-1, 0, 1),
    probabilities = c(0.2, 0.4, 0.4),
    grid = grid,
    bandwidth = bandwidth
  )

  expect_equal(
    repeated,
    aggregated,
    tolerance = 1e-12
  )
})


test_that("weighted densities are invariant to scenario ordering", {
  values <- c(-2, -1, 0, 1, 2)

  probabilities <- c(0.10, 0.15, 0.20, 0.25, 0.30)

  permutation <- c(3L, 1L, 5L, 2L, 4L)

  bandwidth <- weighted_density_bandwidth(values)

  grid <- weighted_density_grid(
    values = values,
    bandwidth = bandwidth
  )

  original <- weighted_density(
    values = values,
    probabilities = probabilities,
    grid = grid,
    bandwidth = bandwidth
  )

  reordered <- weighted_density(
    values = values[permutation],
    probabilities = probabilities[permutation],
    grid = grid,
    bandwidth = bandwidth
  )

  expect_equal(
    original,
    reordered,
    tolerance = 1e-12
  )
})


# Pointwise density evaluation --------------------------------------------

test_that("weighted_density_at() matches direct kernel evaluation", {
  values <- c(-1, 0, 1)
  probabilities <- c(0.2, 0.3, 0.5)

  bandwidth <- weighted_density_bandwidth(values)

  point <- 0.25

  result <- weighted_density_at(
    values = values,
    probabilities = probabilities,
    x = point,
    bandwidth = bandwidth
  )

  expected <- sum(
    probabilities *
      stats::dnorm(
        point,
        mean = values,
        sd = bandwidth
      )
  )

  expect_equal(
    result,
    expected,
    tolerance = 1e-12
  )
})


test_that("weighted_density_at() agrees with weighted_density()", {
  values <- c(-2, -1, 0, 1, 2)

  probabilities <- c(0.10, 0.15, 0.20, 0.25, 0.30)

  bandwidth <- weighted_density_bandwidth(values)

  grid <- weighted_density_grid(
    values = values,
    bandwidth = bandwidth,
    n = 100L
  )

  density <- weighted_density(
    values = values,
    probabilities = probabilities,
    grid = grid,
    bandwidth = bandwidth
  )

  pointwise <- weighted_density_at(
    values = values,
    probabilities = probabilities,
    x = grid,
    bandwidth = bandwidth
  )

  expect_equal(
    pointwise,
    density$density,
    tolerance = 1e-12
  )
})


test_that("weighted_density_at() preserves evaluation order", {
  values <- c(-1, 0, 1)
  probabilities <- c(0.2, 0.3, 0.5)

  points <- c(0.5, -0.5, 0, 0.5)

  bandwidth <- 0.4

  result <- weighted_density_at(
    values = values,
    probabilities = probabilities,
    x = points,
    bandwidth = bandwidth
  )

  expected <- vapply(
    points,
    function(point) {
      sum(
        probabilities *
          stats::dnorm(
            point,
            mean = values,
            sd = bandwidth
          )
      )
    },
    numeric(1L)
  )

  expect_length(result, length(points))

  expect_equal(
    result,
    expected,
    tolerance = 1e-12
  )

  expect_identical(
    result[[1L]],
    result[[4L]]
  )
})


# Input validation --------------------------------------------------------

test_that("weighted density rejects invalid values", {
  invalid_values <- list(
    numeric(),
    c(1, NA_real_, 3),
    c(1, Inf, 3),
    c(1, -Inf, 3),
    character()
  )

  purrr::walk(invalid_values, function(values) {
    expect_error(
      weighted_density_bandwidth(values),
      class = "ffp_error_invalid_density_values"
    )
  })
})


test_that("weighted density rejects invalid probabilities", {
  values <- 1:3

  bandwidth <- weighted_density_bandwidth(values)

  grid <- weighted_density_grid(
    values = values,
    bandwidth = bandwidth
  )

  invalid_probabilities <- list(
    numeric(),
    c(0.5, 0.5),
    c(0.5, -0.1, 0.6),
    c(0.5, NA_real_, 0.5),
    c(0.5, Inf, 0.5),
    c("0.2", "0.3", "0.5")
  )

  purrr::walk(invalid_probabilities, function(probabilities) {
    expect_error(
      weighted_density(
        values = values,
        probabilities = probabilities,
        grid = grid,
        bandwidth = bandwidth
      ),
      class = "ffp_error_invalid_density_probabilities"
    )

    expect_error(
      weighted_density_at(
        values = values,
        probabilities = probabilities,
        x = 1,
        bandwidth = bandwidth
      ),
      class = "ffp_error_invalid_density_probabilities"
    )
  })
})


test_that("weighted density validates bandwidth", {
  values <- 1:3
  probabilities <- rep(1 / 3, 3)

  invalid_bandwidths <- list(
    0,
    -1,
    NA_real_,
    Inf,
    c(1, 2),
    "1",
    matrix(1)
  )

  purrr::walk(invalid_bandwidths, function(bandwidth) {
    expect_error(
      weighted_density_grid(
        values = values,
        bandwidth = bandwidth
      ),
      class = "ffp_error_invalid_density_bandwidth"
    )

    expect_error(
      weighted_density(
        values = values,
        probabilities = probabilities,
        grid = c(0, 1, 2),
        bandwidth = bandwidth
      ),
      class = "ffp_error_invalid_density_bandwidth"
    )

    expect_error(
      weighted_density_at(
        values = values,
        probabilities = probabilities,
        x = 1,
        bandwidth = bandwidth
      ),
      class = "ffp_error_invalid_density_bandwidth"
    )
  })
})


test_that("weighted density validates n", {
  values <- 1:10

  bandwidth <- weighted_density_bandwidth(values)

  invalid_n <- list(
    1,
    0,
    -1,
    2.5,
    NA_real_,
    Inf,
    c(100, 200),
    "100",
    matrix(100)
  )

  purrr::walk(invalid_n, function(n) {
    expect_error(
      weighted_density_grid(
        values = values,
        bandwidth = bandwidth,
        n = n
      ),
      class = "ffp_error_invalid_density_n"
    )
  })
})


test_that("weighted_density() requires a strictly increasing finite grid", {
  values <- 1:3
  probabilities <- rep(1 / 3, 3)

  invalid_grids <- list(
    numeric(),
    1,
    c(1, 1, 2),
    c(3, 2, 1),
    c(1, 3, 2),
    c(1, NA_real_, 3),
    c(1, Inf, 3),
    c("1", "2"),
    matrix(1:3)
  )

  purrr::walk(invalid_grids, function(grid) {
    expect_error(
      weighted_density(
        values = values,
        probabilities = probabilities,
        grid = grid,
        bandwidth = 0.5
      ),
      class = "ffp_error_invalid_density_grid"
    )
  })
})


test_that("weighted_density_at() validates evaluation points", {
  values <- 1:3
  probabilities <- rep(1 / 3, 3)

  invalid_points <- list(
    numeric(),
    NA_real_,
    Inf,
    -Inf,
    c(1, NA_real_, 3),
    c("1", "2"),
    matrix(1:3)
  )

  purrr::walk(invalid_points, function(points) {
    expect_error(
      weighted_density_at(
        values = values,
        probabilities = probabilities,
        x = points,
        bandwidth = 0.5
      ),
      class = "ffp_error_invalid_density_points"
    )
  })
})

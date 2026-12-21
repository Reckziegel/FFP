# Column selection --------------------------------------------------------

test_that("cols preserves probabilities, order and dimensions", {
  x <- data.frame(
    date = as.Date("2025-01-01") + 0:3,
    a = 1:4,
    b = 4:1,
    c = 2:5
  )

  p <- c(0.1, 0.2, 0.3, 0.4)
  vars <- c("b", "a")

  ref <- ffp_moments(x[vars], p)

  expect_identical(
    ffp_moments(x, p, cols = c(b, a)),
    ref
  )

  expect_identical(
    ffp_moments(x, p, cols = all_of(vars)),
    ref
  )

  expect_identical(
    ffp_moments(x, p, cols = c(2, 1)),
    ref
  )

  expect_identical(
    ffp_moments(x, cols = everything()),
    ffp_moments(x)
  )

  expect_identical(
    dim(ffp_moments(x, cols = a)$sigma),
    c(1L, 1L)
  )

  expect_error(
    ffp_moments(x, cols = date)
  )

  expect_error(
    ffp_moments(x, cols = starts_with("z")),
    class = "ffp_error_empty_moment_selection"
  )

  m <- as.matrix(x[-1])

  for (data in list(
    m,
    stats::ts(m),
    tibble::as_tibble(x),
    xts::xts(m, x$date)
  )) {
    expect_equal(
      ffp_moments(data, p, cols = c(b, a)),
      ref
    )
  }

  expect_identical(
    ffp_moments(unname(m), p, cols = everything()),
    ffp_moments(unname(m), p)
  )

  expect_identical(
    ffp_moments(1:4, cols = 1),
    ffp_moments(1:4)
  )
})


# Fitted distributions ---------------------------------------------------

test_that("cols selects assets after fitting and pooling", {
  x <- data.frame(
    stocks = 1:4,
    bonds = 4:1,
    spread = c(100, 200, 350, 400)
  )

  fit <- x |>
    ffp_model() |>
    ffp_prior(prior_uniform()) |>
    ffp_view(
      view_probability(
        spread > 300,
        target = 0.25
      )
    ) |>
    ffp_fit()

  pool <- ffp_opinion_pooling(
    fit,
    confidence = 0.75
  )

  for (object in list(fit, pool)) {
    expected <- ffp_moments(
      x[1:2],
      object$posterior
    )

    expect_identical(
      ffp_moments(object, cols = -spread),
      expected
    )

    expect_error(
      ffp_moments(
        object,
        p = rep(0.25, 4),
        cols = stocks
      )
    )
  }
})

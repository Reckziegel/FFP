test_that("check_input converts numeric vectors to one-column matrices", {
  expect_identical(
    check_input(1:3),
    matrix(1:3, ncol = 1L)
  )

  x <- c(-0.02, 0.01, 0.03)

  expect_identical(
    check_input(x),
    matrix(x, ncol = 1L)
  )
})


test_that("check_input preserves matrix values and dimension names", {
  x <- cbind(
    equity = c(-2, 1, 3),
    bonds = c(1, 0, -1)
  )

  expect_identical(
    check_input(x),
    x
  )
})


test_that("check_input keeps numeric tibble columns in their original order", {
  x <- tibble::tibble(
    date = as.Date("2026-01-01") + 0:2,
    equity = c(-2, 1, 3),
    regime = c("stress", "neutral", "growth"),
    bonds = c(1, 0, -1)
  )

  expected <- cbind(
    equity = x$equity,
    bonds = x$bonds
  )

  expect_identical(
    check_input(x),
    expected
  )
})


test_that("check_input converts xts observations to a matrix", {
  skip_if_not_installed("xts")

  values <- cbind(
    equity = c(-2, 1, 3),
    bonds = c(1, 0, -1)
  )

  dates <- as.Date("2026-01-01") + 0:2

  x <- xts::xts(
    values,
    order.by = dates
  )

  expect_identical(
    check_input(x),
    as.matrix(x)
  )
})


test_that("check_input rejects unsupported classes", {
  expect_error(
    check_input(stats::ts(1:3)),
    "ts"
  )

  expect_error(
    check_input(list(1, 2)),
    "list"
  )
})


test_that("legacy marginal views accept integer target samples", {
  view <- view_on_marginal_distribution(
    x = matrix(0:4, ncol = 1L),
    simul = 1:3,
    p = c(0.25, 0.50, 0.25)
  )

  expect_equal(
    as.double(view$beq),
    c(2, 4.5)
  )
})

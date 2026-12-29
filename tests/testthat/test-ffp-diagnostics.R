make_diagnostics_test_model <- function() {
  ffp_model(data.frame(x = -2:2)) |>
    ffp_prior(prior_uniform())
}

test_that("diagnostics have a stable eight-column schema even without views", {
  empty <- make_diagnostics_test_model() |>
    ffp_fit() |>
    ffp_diagnostics()

  expect_identical(
    empty,
    tibble::tibble(
      view_id = integer(),
      method = character(),
      constraint = character(),
      constraint_type = character(),
      residual = double(),
      slack = double(),
      binding = logical(),
      satisfied = logical()
    )
  )

  fit <- make_diagnostics_test_model() |>
    ffp_view(view_mean(x, target = 0.2)) |>
    ffp_fit()

  result <- ffp_diagnostics(fit)
  expect_identical(result[0, ], empty)
  expect_identical(names(formals(ffp_diagnostics)), "fit")
  expect_error(ffp_diagnostics(fit, level = "constraint"))
  expect_error(ffp_diagnostics(list()), class = "ffp_error_invalid_fit")
})

test_that("equalities report absolute residuals and no binding status", {
  fit <- make_diagnostics_test_model() |>
    ffp_view(view_mean(x, target = 0.2)) |>
    ffp_fit()

  result <- ffp_diagnostics(fit)
  expected_mean <- sum((-2:2) * fit$posterior)

  expect_identical(result$method, "mean")
  expect_identical(result$constraint_type, "equality")
  expect_lt(abs(result$residual - abs(expected_mean - 0.2)), 1e-14)
  expect_identical(result$slack, NA_real_)
  expect_identical(result$binding, NA)
  expect_true(result$satisfied)
})

test_that("mixed constraints retain their original view and matrix order", {
  fit <- make_diagnostics_test_model() |>
    ffp_view(
      view_quantile(x, target = 0, level = 0.5),
      view_mean(x, target = 0),
      view_quantile(x, target = 1, level = 0.75)
    ) |>
    ffp_fit()

  result <- ffp_diagnostics(fit)
  expect_identical(result$view_id, c(1L, 1L, 2L, 3L, 3L))
  expect_identical(result$constraint, fit$constraints$metadata$label)
  expect_true(all(nzchar(result$constraint)))
  expect_identical(result$method, c("quantile", "quantile", "mean", "quantile", "quantile"))
  expect_identical(which(result$constraint_type == "equality"), 3L)
  expect_equal(result$slack, c(0.1, 0.1, NA, 0.15, 0.05), tolerance = 1e-8)
  expect_identical(result$binding, c(FALSE, FALSE, NA, FALSE, FALSE))
  expect_equal(result$residual, numeric(5), tolerance = 1e-10)
  expect_true(all(result$satisfied))
})

test_that("conditional probabilities use the compiled equality", {
  fit <- make_diagnostics_test_model() |>
    ffp_view(view_probability(x > 0, target = 2 / 3, given = x >= 0)) |>
    ffp_fit()

  result <- ffp_diagnostics(fit)
  p <- fit$posterior
  expect_identical(result$method, "probability")
  expect_identical(result$constraint_type, "equality")
  expect_equal(result$residual, abs(sum(p[4:5]) - 2 / 3 * sum(p[3:5])), tolerance = 1e-14)
  expect_true(result$satisfied)
})

test_that("binding uses the tolerance stored in each fit", {
  model <- make_diagnostics_test_model() |>
    ffp_view(view_quantile(x, target = 0, level = 0.4000005))

  loose <- ffp_fit(model, control = entropy_solver_control(constraint_tolerance = 1e-6))
  strict <- ffp_fit(model, control = entropy_solver_control(constraint_tolerance = 1e-8))

  a <- ffp_diagnostics(loose)
  b <- ffp_diagnostics(strict)
  expect_equal(a$slack, b$slack, tolerance = 1e-14)
  expect_gt(a$slack[1], 1e-8)
  expect_lt(a$slack[1], 1e-6)
  expect_true(a$binding[1])
  expect_false(b$binding[1])
  expect_true(all(a$satisfied & b$satisfied))
})

test_that("positive residuals are preserved on both sides of the tolerance", {
  fit <- make_diagnostics_test_model() |>
    ffp_view(
      view_mean(x, target = 0),
      view_quantile(x, target = 0, level = 0.5)
    ) |>
    ffp_fit()

  # Use exact binary fractions to exercise the boundary independently of solver noise.
  tol <- 2^-20
  fit$solver$control$constraint_tolerance <- tol
  fit$constraints$b_eq[1] <- drop(fit$constraints$a_eq %*% fit$posterior)[1] + tol
  lhs <- drop(fit$constraints$a_ineq %*% fit$posterior)
  fit$constraints$b_ineq <- lhs - c(tol / 2, 2 * tol)

  result <- ffp_diagnostics(fit)
  expect_equal(result$residual, c(tol, tol / 2, 2 * tol), tolerance = 1e-14)
  expect_identical(result$satisfied, c(TRUE, TRUE, FALSE))
  expect_identical(result$binding, c(NA, TRUE, FALSE))
  expect_equal(result$slack, c(NA, -tol / 2, -2 * tol), tolerance = 1e-14)
})

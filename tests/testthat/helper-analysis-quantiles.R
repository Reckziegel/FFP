# Quantile analysis fixtures ----------------------------------------------

make_quantile_analysis_data <- function() {
  tibble::tibble(
    date = as.Date("2025-01-01") + 0:3,
    stocks = c(-0.10, -0.02, 0.04, 0.12),
    bonds = c(0.04, 0.02, 0.00, -0.02),
    oil = c(0.30, 0.20, -0.05, 0.10),
    stress = c(TRUE, TRUE, FALSE, FALSE)
  )
}


make_quantile_analysis_model <- function() {
  ffp_model(make_quantile_analysis_data()) |>
    ffp_prior(prior_uniform())
}


make_quantile_analysis_fit <- function() {
  make_quantile_analysis_model() |>
    ffp_view(
      view_probability(stress, target = 0.75)
    ) |>
    ffp_fit()
}


make_quantile_analysis_pool <- function() {
  make_quantile_analysis_fit() |>
    ffp_opinion_pooling(confidence = 0.50)
}


quantile_analysis_weights <- function() {
  list(
    prior = rep(0.25, 4),
    full_confidence = c(0.375, 0.375, 0.125, 0.125),
    posterior = c(0.3125, 0.3125, 0.1875, 0.1875)
  )
}


# Independent numerical reference -----------------------------------------

quantile_analysis_reference <- function(x, p, level) {
  support <- sort(unique(x[p > 0]))

  cumulative_probability <- vapply(
    support,
    function(value) {
      sum(p[x <= value]) / sum(p)
    },
    numeric(1)
  )

  vapply(
    level,
    function(probability) {
      index <- which(cumulative_probability >= probability)[1L]

      as.double(support[index])
    },
    numeric(1),
    USE.NAMES = FALSE
  )
}

# Pairwise analysis fixtures ----------------------------------------------

make_pair_analysis_data <- function() {
  tibble::tibble(
    date = as.Date("2025-01-01") + 0:3,
    stocks = c(0.02, -0.01, 0.03, -0.05),
    bonds = c(0.01, 0.02, -0.01, 0.03),
    oil = c(0.04, -0.03, 0.08, 0.12),
    stress = c(FALSE, FALSE, TRUE, TRUE)
  )
}


make_pair_analysis_model <- function() {
  ffp_model(make_pair_analysis_data()) |>
    ffp_prior(prior_uniform())
}


make_pair_analysis_fit <- function() {
  make_pair_analysis_model() |>
    ffp_view(
      view_probability(stress, target = 0.75)
    ) |>
    ffp_fit()
}


make_pair_analysis_pool <- function() {
  make_pair_analysis_fit() |>
    ffp_opinion_pooling(confidence = 0.50)
}


# Independent numerical references ---------------------------------------

pair_analysis_weights <- function() {
  list(
    prior = rep(0.25, 4),
    full_confidence = c(0.125, 0.125, 0.375, 0.375),
    posterior = c(0.1875, 0.1875, 0.3125, 0.3125)
  )
}


pair_analysis_reference <- function(values, probabilities) {
  stats::cov.wt(
    x = as.matrix(values),
    wt = probabilities,
    cor = TRUE,
    method = "ML"
  )
}

# Simulated market scenarios ----------------------------------------------

simulate_market_scenarios <- function(
    n_scenarios = 360L,
    burn_in = 120L,
    seed = 2026L) {
  set.seed(
    seed,
    kind = "Mersenne-Twister",
    normal.kind = "Inversion"
  )

  n_total <- n_scenarios + burn_in

  # Independent credit and oil supply shocks -------------------------------

  credit_shock <- stats::runif(n_total) < 0.023
  supply_shock <- stats::runif(n_total) < 0.065

  # Factor innovations ----------------------------------------------------

  credit_innovation <- stats::rnorm(n_total)
  oil_innovation <- stats::rnorm(n_total)
  inflation_innovation <- stats::rnorm(n_total)
  equity_innovation <- stats::rnorm(n_total)
  bond_innovation <- stats::rnorm(n_total)
  rate_innovation <- stats::rnorm(n_total)

  # Persistent credit conditions -----------------------------------------

  credit_state <- stats::filter(
    x = 0.95 * credit_shock + 0.072 * credit_innovation,
    filter = 0.93,
    method = "recursive",
    init = 0
  ) |>
    as.numeric()

  credit_spread <- 160 * exp(credit_state)

  # Oil returns -----------------------------------------------------------

  oil <- -0.010 +
    0.078 * oil_innovation +
    0.270 * supply_shock -
    0.065 * credit_shock

  # Inflation -------------------------------------------------------------

  monthly_log_inflation <- 0.0020 +
    0.0017 * inflation_innovation +
    0.0240 * oil -
    0.0010 * credit_state

  inflation <- stats::filter(
    x = monthly_log_inflation,
    filter = rep(1, 12),
    sides = 1
  ) |>
    as.numeric() |>
    expm1()

  # Equity returns --------------------------------------------------------

  stocks <- 0.013 +
    0.041 * equity_innovation -
    0.095 * credit_shock -
    0.009 * credit_state -
    0.045 * supply_shock -
    0.013 * rate_innovation

  # Government bond returns ----------------------------------------------

  bonds <- 0.004 +
    0.012 * bond_innovation -
    0.005 * equity_innovation +
    0.024 * credit_shock +
    0.003 * credit_state -
    0.035 * supply_shock -
    0.010 * rate_innovation

  # Remove initialization effects ----------------------------------------

  keep <- seq.int(
    from = burn_in + 1L,
    to = n_total
  )

  tibble::tibble(
    date = seq.Date(
      from = as.Date("1995-01-01"),
      by = "month",
      length.out = n_scenarios
    ),
    stocks = stocks[keep],
    bonds = bonds[keep],
    oil = oil[keep],
    inflation = inflation[keep],
    credit_spread = credit_spread[keep]
  )
}


# Generate the distributed dataset ----------------------------------------

market_scenarios <- simulate_market_scenarios()


# Validate the simulated scenario support ---------------------------------

stopifnot(
  tibble::is_tibble(market_scenarios),
  nrow(market_scenarios) == 360L,
  ncol(market_scenarios) == 6L,
  !anyNA(market_scenarios),
  all(market_scenarios$credit_spread > 0),
  all(market_scenarios$stocks > -1),
  all(market_scenarios$bonds > -1),
  all(market_scenarios$oil > -1),
  all(market_scenarios$inflation > -1)
)


# Save package data -------------------------------------------------------

dir.create(
  "data",
  showWarnings = FALSE,
  recursive = TRUE
)

save(
  market_scenarios,
  file = "data/market_scenarios.rda",
  compress = "xz",
  version = 3
)

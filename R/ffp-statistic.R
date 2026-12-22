# Statistic table methods -------------------------------------------------


# Tibble coercion ---------------------------------------------------------

#' @importFrom tibble as_tibble
#' @export
as_tibble.ffp_statistic <- function(x, ...) {
  tibble::new_tibble(
    lapply(x, identity),
    nrow = nrow(x)
  )
}


# Subsetting --------------------------------------------------------------

#' @export
`[.ffp_statistic` <- function(x, ...) {
  x <- tibble::as_tibble(x)

  NextMethod("[")
}


# Column names ------------------------------------------------------------

#' @export
`names<-.ffp_statistic` <- function(x, value) {
  x <- tibble::as_tibble(x)

  names(x) <- value

  x
}


# dplyr reconstruction ----------------------------------------------------

#' @importFrom dplyr dplyr_reconstruct
#' @export
dplyr_reconstruct.ffp_statistic <- function(data, template) {
  tibble::new_tibble(
    lapply(data, identity),
    nrow = nrow(data)
  )
}

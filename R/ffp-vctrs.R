#' Manipulate the `ffp` Class
#'
#' Create, validate and inspect flexible probability vectors.
#'
#' An `ffp` object represents a complete probability distribution.
#' Its elements must be non-negative and sum to one.
#'
#' Operations that cannot guarantee preservation of these properties
#' either return a plain `double` vector or are explicitly rejected.
#'
#' @param x For `ffp()`, a numeric vector representing a probability
#'   distribution. For `as_ffp()`, an object to convert to an `ffp`
#'   vector. For `is_ffp()`, an object whose class should be tested.
#' @param ... Additional attributes passed to the internal constructor.
#'
#' @details
#' The constructors use different numerical tolerances when validating
#' the sum of the supplied probabilities:
#'
#' * `ffp()` uses a tolerance of `0.001`.
#' * `as_ffp()` uses a tolerance of `sqrt(.Machine$double.eps)` when
#'   converting numeric vectors.
#'
#' After successful validation, the supplied numeric probabilities
#' are normalized to sum to one.
#'
#' `is_ffp()` checks whether an object inherits from the `ffp` class
#' without performing additional numerical validation.
#'
#' @section Lifecycle:
#'
#' `r lifecycle::badge("superseded")`
#'
#' The vector-based workflow is retained for backward compatibility.
#' For new applications, use [ffp_model()] together with [ffp_prior()]
#' and [prior_custom()] to associate user-supplied probabilities with
#' scenario data.
#'
#' Use [ffp_probabilities()] to extract the resulting scenario
#' probabilities.
#'
#' @return
#' * `ffp()` and `as_ffp()` return an S3 vector of class `ffp`.
#' * `is_ffp()` returns a single logical value.
#'
#' @seealso
#' [ffp_model()], [ffp_prior()], [prior_custom()] and
#' [ffp_probabilities()].
#'
#' @export
#'
#' @examples
#' # Consider three scenarios representing a decline, an unchanged
#' # market and an increase in equity prices.
#'
#' p <- c(0.20, 0.30, 0.50)
#'
#' # Legacy API ----------------------------------------------------------
#'
#' probabilities <- ffp(p)
#'
#' probabilities
#'
#' is_ffp(p)
#' is_ffp(probabilities)
#'
#' # Convert a numeric vector using stricter numerical validation.
#' as_ffp(p)
#'
#' # Modern API ----------------------------------------------------------
#'
#' scenarios <- data.frame(
#'   equity = c(-0.05, 0.00, 0.04)
#' )
#'
#' # Associate the same probabilities with the underlying scenarios.
#' model <- ffp_model(scenarios) |>
#'   ffp_prior(prior_custom(p))
#'
#' ffp_probabilities(model)
ffp <- function(x = double(), ...) {
  x <- vctrs::vec_cast(x, double())
  validate_probabilities(x, tolerance = 0.001)
  x <- x / sum(x)
  new_ffp(x, ...)
}


#' @rdname ffp
#' @export
is_ffp <- function(x) {
  inherits(x, "ffp")
}


#' @rdname ffp
#' @export
as_ffp <- function(x) {
  UseMethod("as_ffp", x)
}


#' @rdname ffp
#' @export
as_ffp.default <- function(x) {
  x <- vctrs::vec_cast(x, double())
  tolerance <- sqrt(.Machine$double.eps)
  validate_probabilities(x, tolerance = tolerance)
  x <- x / sum(x)
  new_ffp(x)
}


#' @rdname ffp
#' @export
as_ffp.integer <- function(x) {
  as_ffp(as.double(x))
}


#' @rdname ffp
#' @export
as_ffp.ffp <- function(x) {
  x
}


#' Internal vctrs methods
#'
#' @param x A numeric vector.
#' @return No return value, called for side effects.
#' @importFrom vctrs new_vctr vec_assert vec_size
#' @keywords internal
#' @name ffp-vctrs
NULL


# Compatibility with the S4 system.
methods::setOldClass(c("ffp", "vctrs_vctr"))


#' Low-level constructor for ffp vectors
#'
#' @param x A double vector.
#' @param ... Additional attributes passed to `vctrs::new_vctr()`.
#'
#' @return An object of class `ffp`.
#'
#' @keywords internal
#' @noRd
new_ffp <- function(x = double(), ...) {
  vctrs::vec_assert(x, double())
  vctrs::new_vctr(x, class = "ffp",...)
}


#' @rdname ffp-vctrs
#' @export
vec_ptype_abbr.ffp <- function(x, ...) {
  "ffp"
}


# Concatenating probability distributions does not generally produce
# another probability distribution.
#' @rdname ffp-vctrs
#' @export
vec_ptype2.ffp.ffp <- function(x, y, ...) {
  double()
}


#' @rdname ffp-vctrs
#' @export
vec_ptype2.ffp.double <- function(x, y, ...) {
  double()
}


#' @rdname ffp-vctrs
#' @export
vec_ptype2.double.ffp <- function(x, y, ...) {
  double()
}


#' @rdname ffp-vctrs
#' @export
vec_cast.ffp.ffp <- function(x, to, ...) {
  x
}


#' @rdname ffp-vctrs
#' @export
vec_cast.ffp.double <- function(x, to, ...) {
  tolerance <- sqrt(.Machine$double.eps)
  validate_probabilities(x, tolerance = tolerance)
  x <- x / sum(x)
  new_ffp(x)
}


#' @rdname ffp-vctrs
#' @export
vec_cast.double.ffp <- function(x, to, ...) {
  vctrs::vec_data(x)
}


# Subsetting cannot guarantee preservation of the probability invariant.
#' @export
`[.ffp` <- function(x, i, ...) {
  vctrs::vec_data(x)[i]
}


#' @export
`[[.ffp` <- function(x, i, ...) {
  vctrs::vec_data(x)[[i]]
}


# Repetition changes total probability mass.
#' @export
rep.ffp <- function(x, ...) {
  rep(vctrs::vec_data(x), ...)
}


# Direct mutation could invalidate the probability distribution.
#' @export
`[<-.ffp` <- function(x, i, value) {
  cli::cli_abort(
    c(
      "Direct modification of {.cls ffp} vectors is not allowed.",
      "!" = "This preserves the probability distribution invariant.",
      "i" = "Create a new probability vector and convert it with {.fn ffp}."
    ),
    class = "ffp_error_assignment"
  )
}


#' @export
`[[<-.ffp` <- function(x, i, value) {
  cli::cli_abort(
    c(
      "Direct modification of {.cls ffp} vectors is not allowed.",
      "!" = "This preserves the probability distribution invariant.",
      "i" = "Create a new probability vector and convert it with {.fn ffp}."
    ),
    class = "ffp_error_assignment"
  )
}


#' @rdname ffp-vctrs
#' @export
obj_print_data.ffp <- function(x, ...) {
  data <- vctrs::vec_data(x)

  if (vctrs::vec_size(x) <= 5) {
    cat(data)
  } else {
    cat(utils::head(data, 5), "...", utils::tail(data, 1))
  }
}


#' @rdname ffp-vctrs
#' @export
vec_math.ffp <- function(.fn, .x, ...) {
  vctrs::vec_math_base(.fn, .x, ...)
}


# Arithmetic ---------------------------------------------------------------

abort_ffp_arithmetic <- function() {
  cli::cli_abort(
    c(
      "Arithmetic operations on {.cls ffp} vectors are not allowed.",
      "!" = "This preserves the probability distribution invariant.",
      "i" = paste0(
        "For valid combinations, use {.fn average_ffp} ",
        "or {.fn combine_ffp}."
      )
    ),
    class = "ffp_error_arithmetic"
  )
}


#' @rdname ffp-vctrs
#' @export
#' @method vec_arith ffp
#' @importFrom vctrs vec_arith
vec_arith.ffp <- function(op, x, y, ...) {
  abort_ffp_arithmetic()
}


#' @rdname ffp-vctrs
#' @export
#' @method vec_arith.numeric ffp
#' @importFrom vctrs vec_arith.numeric
vec_arith.numeric.ffp <- function(op, x, y, ...) {
  abort_ffp_arithmetic()
}

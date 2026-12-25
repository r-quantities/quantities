#' Handle Measurement Units on a Numeric Vector
#'
#' Set or retrieve measurement units to/from numeric vectors and convert units
#' (extensions to the \pkg{units} package for \code{quantities} and
#' \code{errors} objects).
#'
#' @param x a numeric object, or object of class \code{quantities}, \code{units}
#' or \code{errors}.
#' @inheritParams units::units
#' @inheritParams units::mixed_units
#'
#' @details For objects of class \code{quantities}, methods \code{`units<-`()}
#' and \code{set_units()} automatically convert the associated uncertainty to
#' the new unit (see examples below).
#'
#' Vectors with mixed units also have uncertainty (see \code{\link{errors}}).
#' They are obtained with \code{mixed_units()}, with \code{c()} and the argument
#' \code{allow_mixed=TRUE}, or by parsing (see \code{\link{parse_quantities}}).
#'
#' @seealso \code{\link[units]{units}}, \code{\link[units:units]{set_units}}.
#'
#' @examples
#' (x <- set_quantities(1:5, m, 0.01))
#' set_units(x, cm)
#'
#' # mixed units
#' (x <- c(x[1:2], set_quantities(3, s, 0.2), allow_mixed=TRUE))
#' x[[3]]
#' errors(x)
#'
#' @name units
#' @export
`units<-.quantities` <- function(x, value) {
  if (.is_mixed(x)) {
    if (is.null(value)) return(drop_units(x))
    xx <- .mixed_shift(x, attr(x, "errors"))
    x <- .mixed_values(x)
    units(x) <- value
    units(xx) <- value
    return(.mixed(x, as.numeric(xx) - as.numeric(x)))
  }
  xx <- errors_max(x)
  units(xx) <- value
  x <- unclass(NextMethod())
  e <- as.numeric(xx) - as.numeric(x)
  errors(x) <- e
  reclass(x)
}

#' @name units
#' @export
`units<-.errors` <- function(x, value) {
  x <- unclass(x)
  units(x) <- value
  class(x) <- "errors"
  reclass(x)
}

#' @name units
#' @export
set_units.errors <- getS3method("set_units", "units")

#' @export
as_units.quantities <- function(x, ...) {
  if (!.is_mixed(x)) return(NextMethod())
  units(x) <- if (length(x)) units(x)[[1]] else unitless
  xx <- as_units(.mixed_values(x))
  errors(xx) <- attr(x, "errors")
  xx
}

#' @name units
#' @export
mixed_units.quantities <- function(x, values, ...)
  if (.is_mixed(x)) x else set_errors(NextMethod(), errors(x))

#' @name units
#' @export
mixed_units.errors <- function(x, values, ...)
  set_errors(mixed_units(drop_errors(x), values, ...), errors(x))

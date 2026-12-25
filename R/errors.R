#' Handle Measurement Uncertainty on a Numeric Vector
#'
#' Set or retrieve measurement uncertainty to/from numeric vectors (extensions
#' to the \pkg{errors} package for \code{quantities} and \code{units} objects).
#'
#' @param x a numeric object, or object of class \code{quantities}, \code{units}
#' or \code{errors}.
#' @param value a numeric vector or \code{units} object of length 1, or the same
#' length as \code{x} (see details).
#'
#' @details For objects of class \code{quantities} or \code{units}, the
#' \code{errors()} method returns a \code{units} object that matches the units
#' of \code{x}. Methods \code{`errors<-`()} and \code{set_errors()} assume that
#' the provided uncertainty (\code{value}) has the same units as \code{x}.
#' However, it is a best practice to provide a \code{value} with explicit units.
#' In this way, uncertainty can be provided in different (but compatible) units,
#' and it will be automatically converted to the units of \code{x} (see examples
#' below).
#'
#' @seealso \code{\link[errors]{errors}}.
#'
#' @examples
#' x <- set_units(1:5, m)
#' errors(x) <- 0.01 # implicit units, same as x
#' errors(x)
#' errors(x) <- set_units(1, cm) # explicit units
#' errors(x)
#'
#' @name errors
#' @export
errors.units <- function(x) {
  xx <- if (inherits(x, "quantities"))
    NextMethod() else getS3method("errors", "numeric")(x)
  units(xx) <- units(x)
  xx
}

# Uncertainty as a number in the units of x. An uncertainty is a difference, not
# a point of the scale: 1 K is 1 degree Celsius.
.convert_errors <- function(value, x) {
  from <- units(value)
  to <- units(x)
  value <- as.numeric(value)
  number <- as.numeric(x)
  convert <- function(x, from, to) {
    x <- set_units(x, from, mode="standard")
    as.numeric(set_units(x, to, mode="standard"))
  }

  if (identical(from, to))
    return(value)

  # units of differences that cannot be converted, such as dB for dBm
  if (!ud_are_convertible(from, to)) {
    xx <- set_units(number, to, mode="standard") +
      set_units(value, from, mode="standard")
    return(as.numeric(set_units(xx, to, mode="standard")) - number)
  }

  # both units have the same zero
  if (convert(0, from, to) == 0)
    return(convert(value, from, to))

  # otherwise, move x by the uncertainty in the units of the latter
  convert(convert(number, to, from) + value, from, to) - number
}

#' @name errors
#' @export
errors.mixed_units <- function(x) {
  if (is.list(x)) # units < 2.0
    return(structure(lapply(x, errors), class=class(x)))
  xx <- if (.is_mixed(x)) attr(x, "errors") else ifelse(is.na(x), NA, 0)
  attributes(xx) <- attributes(.mixed_values(x))
  xx
}

#' @name errors
#' @export
`errors<-.units` <- function(x, value) {
  if (inherits(value, "units"))
    value <- .convert_errors(value, x)
  xx <- if (inherits(x, "quantities"))
    NextMethod() else getS3method("errors<-", "numeric")(x, value)
  reclass(xx)
}

#' @name errors
#' @export
`errors<-.mixed_units` <- function(x, value) {
  if (is.list(x)) # units < 2.0
    return(structure(mapply(set_errors, x, value, SIMPLIFY=FALSE), class=class(x)))
  x <- .mixed_values(x)
  if (is.null(value)) return(x)

  stopifnot(any(length(value) == c(length(x), 1L)))
  value <- rep(value, length.out=length(x))
  if (inherits(value, c("units", "mixed_units"))) {
    e <- rep(NA_real_, length(x))
    for (i in .mixed_groups(x, value))
      e[i] <- .convert_errors(as_units(value[i]), as_units(x[i]))
    value <- e
  }
  .mixed(x, value)
}

#' @name errors
#' @export
set_errors.units <- getS3method("set_errors", "numeric")

#' @name errors
#' @export
set_errors.mixed_units <- getS3method("set_errors", "numeric")

#' @name errors
#' @export
errors_max.units <- function(x)
  set_units(errors_max(drop_units(x)), units(x), mode="standard")

#' @export
errors_max.quantities <- function(x) {
  if (.is_mixed(x)) return(.mixed_shift(x, attr(x, "errors")))
  NextMethod()
}

#' @name errors
#' @export
errors_min.units <- function(x)
  set_units(errors_min(drop_units(x)), units(x), mode="standard")

#' @export
errors_min.quantities <- function(x) {
  if (.is_mixed(x)) return(.mixed_shift(x, -attr(x, "errors")))
  NextMethod()
}

#' Handle Correlations Between \code{quantities} Objects
#'
#' Methods to set or retrieve correlations or covariances between
#' \code{quantities} objects.
#'
#' @param x an object of class \code{quantities}.
#' @param y an object of class \code{quantities} of the same length as \code{x}.
#' @param value a compatible object of class \code{units} of length 1 or the
#' same length as \code{x}. For correlations, this means a unitless vector (a
#' numeric vector is also accepted in this case). For covariances, this means
#' the same magnitude as \code{x*y}.
#'
#' @seealso \code{\link[errors]{correl}}.
#'
#' @examples
#' x <- set_quantities(1:10, m/s, 0.1)
#' y <- set_quantities(10:1, km/h, 0.2)
#' correl(x, y) <- 0.1 # accepted
#' correl(x, y) <- set_units(0.1) # recommended
#' correl(x, y)
#' covar(x, y)
#'
#' @name correl
#' @export
correl.quantities <- function(x, y) {
  NextMethod()
}

#' @name correl
#' @export
`correl<-.quantities` <- function(x, y, value) {
  stopifnot(inherits(y, "quantities"))
  if (inherits(value, "units"))
    stopifnot(units(value) == units(as_units(1)))
  else units(value) <- 1
  NextMethod()
}

#' @name correl
#' @export
covar.quantities <- function(x, y) {
  if (!is.null(xy <- NextMethod()))
    units(xy) <- as_units(units(x)) * as_units(units(y))
  xy
}

#' @name correl
#' @export
`covar<-.quantities` <- function(x, y, value) {
  stopifnot(inherits(y, "quantities"))
  stopifnot(inherits(value, "units"))
  units(value) <- units(x*y)
  value <- drop_units(value)
  NextMethod()
}

#' Extract or Replace Parts of an Object
#'
#' S3 operators to extract or replace parts of \code{quantities} objects.
#'
#' @param x object from which to extract element(s) or in which to replace element(s).
#' @param ... additional arguments to be passed to base methods
#' (see \code{\link[base]{Extract}}).
#' @param value typically an array-like \R object of a similar class as \code{x}.
#' @name Extract.quantities
#'
#' @examples
#' x <- set_quantities(1:3, m/s, 0.1)
#' y <- set_quantities(4:6, m/s, 0.2)
#' (z <- rbind(x, y))
#' z[2, 2]
#' z[2, 2] <- -1
#' errors(z[[1, 2]]) <- 0.8 # assumes same unit
#' errors(z[[2, 2]]) <- set_units(80, cm/s)
#' z[, 2]
#'
#' @export
`[.quantities` <- function(x, ...) {
  if (.is_mixed(x)) return(.mixed_apply(x, `[`, ...))
  reclass(NextMethod())
}

#' @rdname Extract.quantities
#' @export
`[[.quantities` <- function(x, ...) {
  if (.is_mixed(x)) {
    xx <- .mixed_values(x)[[...]]
    if (inherits(xx, "units")) errors(xx) <- .mixed_errors(x)[[...]]
    return(xx)
  }
  reclass(NextMethod())
}

#' @rdname Extract.quantities
#' @export
`[<-.quantities` <- function(x, ..., value) {
  if (.is_mixed(x)) {
    value <- .as_mixed(value)
    return(.mixed(`[<-`(.mixed_values(x), ..., value=.mixed_values(value)),
                  `[<-`(.mixed_errors(x), ..., value=.mixed_errors(value))))
  }
  reclass(NextMethod())
}

#' @rdname Extract.quantities
#' @export
`[[<-.quantities` <- function(x, ..., value) {
  if (.is_mixed(x)) {
    stopifnot(length(..1) == 1, length(value) == 1)
    x[...] <- value
    return(x)
  }
  reclass(NextMethod())
}

#' Replicate Elements of Vectors and Lists
#'
#' S3 method for \code{quantities} objects (see \code{\link{rep}}).
#'
#' @inheritParams base::rep
#'
#' @examples
#' rep(set_quantities(1, m/s, 0.1), 4)
#'
#' @export
rep.quantities <- function(x, ...) {
  if (.is_mixed(x)) return(.mixed_apply(x, rep, ...))
  reclass(NextMethod())
}

#' Combine Values into a Vector or List
#'
#' S3 method for \code{quantities} objects (see \code{\link{c}}).
#'
#' @inheritParams base::c
#'
#' @examples
#' c(set_quantities(1, m/s, 0.2), set_quantities(30, km/h, 0.1))
#'
#' @export
c.quantities <- function(...) {
  if (.is_mixed(..1)) return(.mixed_c(...))
  reclass(NextMethod())
}

#' Lagged Differences
#'
#' S3 method for \code{quantities} objects (see \code{\link{diff}}).
#'
#' @inheritParams base::diff
#'
#' @examples
#' diff(set_quantities(1:10, m/s, 0.1), 2)
#' diff(set_quantities(1:10, m/s, 0.1), 2, 2)
#' x <- cumsum(cumsum(set_quantities(1:10, m/s, 0.1)))
#' diff(x, lag = 2)
#' diff(x, differences = 2)
#'
#' @export
diff.quantities <- function(x, lag = 1L, differences = 1L, ...) reclass(NextMethod())

#' Coerce to a Data Frame
#'
#' S3 method for \code{quantities} objects (see \code{\link{as.data.frame}}).
#'
#' @inheritParams base::as.data.frame
#'
#' @examples
#' x <- set_quantities(1:3, m/s, 0.1)
#' y <- set_quantities(4:6, m/s, 0.2)
#' (z <- cbind(x, y))
#' as.data.frame(z)
#'
#' @export
as.data.frame.quantities <- function(x, ...) {
  if (.is_mixed(x)) return(NextMethod())
  dfapply(as.data.frame(drop_units(x), ...), as_units, units(x))
}

#' Coerce to a List
#'
#' S3 method for \code{quantities} objects (see \code{\link{as.list}}).
#'
#' @inheritParams base::as.list
#'
#' @examples
#' x <- set_quantities(1:3, m/s, 0.1)
#' as.list(x)
#'
#' @export
as.list.quantities <- function(x, ...) {
  if (.is_mixed(x))
    return(setNames(lapply(seq_along(x), function(i) x[[i]]), names(x)))
  reclass(NextMethod())
}

#' Coerce to a Matrix
#'
#' S3 method for \code{quantities} objects (see \code{\link{as.matrix}}).
#'
#' @inheritParams base::matrix
#'
#' @examples
#' as.matrix(set_quantities(1:3, m/s, 0.1))
#'
#' @export
as.matrix.quantities <- function(x, ...) {
  value <- NextMethod()
  attr(value, "units") <- units(x)
  reclass(value)
}

#' Matrix Transpose
#'
#' S3 method for \code{quantities} objects (see \code{\link{t}}).
#'
#' @inheritParams base::t
#'
#' @examples
#' a <- matrix(1:30, 5, 6)
#' quantities(a) <- list("m/s", 1:30)
#' t(a)
#'
#' @export
t.quantities <- function(x) reclass(NextMethod())

#' Combine R Objects by Rows or Columns
#'
#' S3 methods for \code{quantities} objects (see \code{\link[base]{cbind}}).
#'
#' @inheritParams base::cbind
#' @name cbind.quantities
#'
#' @seealso \code{\link{c.quantities}}
#'
#' @examples
#' x <- set_quantities(1, m/s, 0.1)
#' y <- set_quantities(1:3, m/s, 0.2)
#' z <- set_quantities(8:10, m/s, 0.1)
#' (m <- cbind(x, y)) # the '1' (= shorter vector) is recycled
#' (m <- cbind(m, z)[, c(1, 3, 2)]) # insert a column
#' (m <- rbind(m, z)) # insert a row
#'
#' @export
cbind.quantities <- function(..., deparse.level = 1)
  .bind("cbind", list(...), substitute(list(...)), deparse.level)

#' @rdname cbind.quantities
#' @export
rbind.quantities <- function(..., deparse.level = 1)
  .bind("rbind", list(...), substitute(list(...)), deparse.level)

.bind <- function(call, dots, symarg, deparse.level) {
  dots <- .deparse(dots, symarg, deparse.level)
  stopifnot(all(sapply(dots, inherits, "units")))
  u <- units(dots[[1]])
  dots <- lapply(dots, set_units, u, mode="standard")
  # call by name, because errors <= 0.4.5 relies on the matched call
  assign(call, getS3method(call, "errors"))
  value <- do.call(call, c(dots, deparse.level=deparse.level))
  attr(value, "units") <- u
  reclass(value)
}

#' @export
str.quantities <- function(object, ...) {
  if (.is_mixed(object)) return(NextMethod())
  gr <- units_options("group")
  unit_string <- paste0(gr[1], as.character(attr(object, "units")), gr[2])
  err <- capture.output(str(drop_units(object), ...))
  cat(paste0(" Units+Errors: ", unit_string, sub("^\\s*[[:graph:]]*", "", err)[1]))
}

#' @export
duplicated.quantities <- function(x, incomparables = FALSE, ...) {
  if (.is_mixed(x))
    x <- data.frame(as.numeric(x), attr(x, "errors"), .mixed_text(x))
  else class(x) <- "errors"
  duplicated(x, incomparables, ...)
}

#' @export
anyDuplicated.quantities <- getS3method("anyDuplicated", "errors")

#' @export
unique.quantities <- function(x, incomparables = FALSE, ...)
  reclass(getS3method("unique", "errors")(x, incomparables, ...))

#' @export
format.quantities <- function(x, ...) {
  if (.is_mixed(x))
    return(vapply(as.list(x), format, "", ...))
  NextMethod()
}

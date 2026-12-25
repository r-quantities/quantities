#' @rdname groupGeneric.quantities
#'
#' @examples
#' a <- set_quantities(1:3, m/s, 0.1)
#' b <- set_quantities(1:3, m/s, 0.1)
#' a + b
#' a * b
#' a / b
#' a = set_quantities(1:5, m, 0.1)
#' a %/% a
#' a %/% set_quantities(2)
#' set_quantities(1:5, m^2, 0.1) %/% set_quantities(2, m, 0.1)
#' a %% a
#' a %% set_quantities(2)
#' @export
Ops.quantities <- function(e1, e2) {
  if (inherits(e1, "mixed_units") ||
      (!missing(e2) && inherits(e2, "mixed_units")))
    return(.mixed_ops(e1, e2, .Generic))

  simplify.old <- units_options("simplify")

  if (!.Generic %in% c("*", "/", "%/%") || isFALSE(simplify.old))
    return(reclass(NextMethod()))

  simplify.units <- units(NextMethod())
  on.exit(units_options(simplify=simplify.old))
  units_options(simplify=FALSE)

  set_units(reclass(NextMethod()), simplify.units, mode="standard")
}

# If the other operand has units or errors only, R finds different methods and
# operates with the numbers, unless one is chosen here (R >= 4.3.0). The vectors
# with mixed units of units < 2.0 are lists, not supported by Ops.quantities.
#' @exportS3Method NULL
#' @rawNamespace if (getRversion() >= "4.3.0") S3method(chooseOpsMethod,quantities)
chooseOpsMethod.quantities <- function(x, y, mx, my, cl, reverse) {
  inherits(y, c("units", "mixed_units", "errors")) && !is.list(y)
}

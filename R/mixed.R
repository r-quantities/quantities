# Quantities with mixed units combine classes mixed_units and errors, in the same
# way as quantities with a single unit combine units and errors. This needs
# mixed_units to be a numeric vector (units >= 2.0). In previous versions, it is
# a list of units, or of quantities, without the class of the latter.
.is_mixed <- function(x) inherits(x, "quantities") && inherits(x, "mixed_units")

# From two vectors of mixed_units, with the same units: values and errors
.mixed <- function(x, e) {
  nm <- names(x)
  x <- getS3method("errors<-", "numeric")(unclass(x), as.numeric(e))
  names(x) <- nm
  class(x) <- c("quantities", "mixed_units", "errors")
  x
}

.mixed_values <- function(x) if (.is_mixed(x)) drop_errors(x) else x
.mixed_errors <- function(x) if (inherits(x, "mixed_units")) errors(x) else x

# The values plus or minus the errors, as mixed_units
.mixed_shift <- function(x, e) {
  xx <- as.numeric(x) + e
  attributes(xx) <- attributes(.mixed_values(x))
  xx
}

# Apply a function that selects or repeats elements
.mixed_apply <- function(x, fun, ...)
  .mixed(fun(.mixed_values(x), ...), fun(.mixed_errors(x), ...))

# Missing values are kept, because they need no unit
.as_mixed <- function(x) if (inherits(x, "units")) mixed_units(x) else x

.mixed_c <- function(...) {
  args <- list(...)
  args$allow_mixed <- NULL
  args <- lapply(args, .as_mixed)
  .mixed(do.call(c, lapply(args, .mixed_values)),
         do.call(c, lapply(args, .mixed_errors)))
}

# Text of the unit of each element
.mixed_text <- function(x)
  if (inherits(x, "mixed_units")) unname(unclass(units(x))) else rep("", length(x))

# Quantities with a single unit from elements that have the same one
.mixed_single <- function(x, i) {
  if (!inherits(x, "mixed_units")) return(x[i])
  xx <- as_units(.mixed_values(x)[i])
  if (.is_mixed(x)) errors(xx) <- attr(x, "errors")[i]
  xx
}

# Positions of the elements with the same units in x and y, without those that
# have no unit (missing values)
.mixed_groups <- function(x, y) {
  x <- .mixed_text(x)
  y <- .mixed_text(y)
  key <- ifelse(is.na(x) | is.na(y), NA, paste(x, y, sep="\n"))
  unname(split(seq_along(key), factor(key, unique(key))))
}

# Operate as quantities on the elements with the same units
.mixed_ops <- function(e1, e2, op) {
  fun <- match.fun(op)
  if (missing(e2))
    return(.mixed(fun(.mixed_values(e1)), .mixed_errors(e1)))

  n1 <- length(e1)
  n2 <- length(e2)
  n <- if (n1 && n2) max(n1, n2) else 0L
  if (n && (n %% n1 || n %% n2))
    warning("longer object length is not a multiple of shorter object length")
  nm <- if (n1 == n && !is.null(names(e1))) names(e1) else if (n2 == n) names(e2)
  empty <- .mixed_c(if (inherits(e1, "mixed_units")) e1[0] else e2[0])

  # a selection of elements is a new variable, but not if both are the same one
  same <- !is.null(attr(e1, "id")) && identical(attr(e1, "id"), attr(e2, "id"))
  if (n1 != n) e1 <- e1[rep_len(seq_len(n1), n)]
  if (n2 != n) e2 <- e2[rep_len(seq_len(n2), n)]

  groups <- .mixed_groups(e1, e2)
  out <- lapply(groups, function(i) {
    x <- .mixed_single(e1, i)
    y <- .mixed_single(e2, i)
    if (same) attr(y, "id") <- attr(x, "id")
    fun(x, y)
  })

  known <- as.integer(unlist(groups))
  unknown <- setdiff(seq_len(n), known)
  back <- order(c(known, unknown))
  out <- if (op %in% c("==", "!=", "<", ">", "<=", ">="))
    c(as.logical(unlist(out)), rep(NA, length(unknown)))[back]
  else
    do.call(.mixed_c, c(list(empty), out, list(rep(NA_real_, length(unknown)))))[back]
  names(out) <- nm
  out
}

# units < 2.0: a list of quantities, with fewer methods
has_lists <- packageVersion("units") < "1.99"

expect_mixed <- function(x, xval, xunt, xerr) {
  expect_s3_class(x, "mixed_units")
  if (!has_lists)
    expect_equal(class(x), c("quantities", "mixed_units", "errors"))
  expect_equal(length(x), length(xval))
  for (i in seq_along(xval))
    expect_quantities(x[[i]], xval[i], xunt[i], xerr[i])
}

x <- set_quantities(1:2, "m", c(0.1, 0.2), mode="standard")
y <- set_quantities(3, "s", 0.3, mode="standard")
z <- c(x, y, allow_mixed=TRUE)

test_that("quantities with mixed units are created", {
  expect_mixed(z, 1:3, c("m", "m", "s"), 1:3/10)
  expect_mixed(mixed_units(x), 1:2, c("m", "m"), 1:2/10)
  expect_mixed(mixed_units(set_errors(1:2, 0.1), c("m", "s")),
               1:2, c("m", "s"), c(0.1, 0.1))
  expect_mixed(parse_quantities(c("1.0(1) m", "2.0(2) s")),
               1:2, c("m", "s"), 1:2/10)

  u <- mixed_units(1:2, c("m", "s"))
  expect_mixed(set_errors(u, 0.1), 1:2, c("m", "s"), c(0.1, 0.1))
  expect_mixed(set_errors(u, mixed_units(1:2, c("cm", "ms"))),
               1:2, c("m", "s"), c(0.01, 0.002))
  expect_equal(as.numeric(errors(u)[[2]]), 0)
})

test_that("errors of mixed units can be retrieved and changed", {
  e <- errors(z)
  expect_s3_class(e, "mixed_units")
  expect_units(e[[1]], 0.1, "m")
  expect_units(e[[3]], 0.3, "s")

  errors(z) <- 0.5
  expect_mixed(z, 1:3, c("m", "m", "s"), rep(0.5, 3))
})

test_that("mixed units are combined and extracted", {
  expect_mixed(z[2:3], 2:3, c("m", "s"), 2:3/10)
  expect_mixed(c(z, z[3]), c(1:3, 3), c("m", "m", "s", "s"), c(1:3, 3)/10)
})

test_that("mixed units operate element by element", {
  expect_mixed(z * 2, 1:3*2, c("m", "m", "s"), 1:3/5)
  expect_mixed(2 * z, 1:3*2, c("m", "m", "s"), 1:3/5)
  expect_mixed(z * z, (1:3)^2, c("m^2", "m^2", "s^2"), 2*(1:3)^2/10)
  w <- c(set_quantities(100, "cm", 10, mode="standard"),
         set_quantities(1:2, "s", 0.4, mode="standard"), allow_mixed=TRUE)
  expect_mixed(z[c(1, 3, 3)] + w, c(2, 4, 5), c("m", "s", "s"),
               c(sqrt(0.02), 0.5, 0.5))
  expect_equal(z == z, rep(TRUE, 3))
})

skip_if(has_lists)

test_that("errors are kept in any combination", {
  expect_mixed(c(z, y), c(1:3, 3), c("m", "m", "s", "s"), c(1:3, 3)/10)
  u <- mixed_units(1:2, c("m", "s"))
  expect_mixed(c(set_units(1, "kg"), x, allow_mixed=TRUE),
               c(1, 1:2), c("kg", "m", "m"), 0:2/10)
  expect_mixed(c(u, y), c(1:2, 3), c("m", "s", "s"), c(0, 0, 0.3))
  u[2] <- x[2]
  expect_mixed(u, 1:2, c("m", "m"), c(0, 0.2))
  z[1] <- y
  expect_mixed(z, c(3, 2, 3), c("s", "m", "s"), c(3, 2, 3)/10)
  expect_mixed(unique(z), 3:2, c("s", "m"), 3:2/10)
})

test_that("mixed units are converted with their errors", {
  expect_mixed(set_units(z, c("cm", "cm", "ms")),
               c(100, 200, 3000), c("cm", "cm", "ms"), c(10, 20, 300))
  units(z) <- c("m", "cm", "s")
  expect_mixed(z, c(1, 200, 3), c("m", "cm", "s"), c(0.1, 20, 0.3))
  expect_quantities(as_units(z[1:2]), 1:2, "m", 1:2/10)
  expect_error(as_units(z))
  expect_identical(as_units(x), x)
  expect_error(set_units(z, "m"))
  expect_equal(as.numeric(errors_max(z)), c(1.1, 220, 3.3))
  expect_equal(as.numeric(errors_min(z)), c(0.9, 180, 2.7))
})

test_that("units and errors of mixed units can be dropped", {
  expect_errors(drop_units(z), 1:3, 1:3/10)
  expect_errors(set_units(z, NULL), 1:3, 1:3/10)
  expect_identical(drop_errors(z), mixed_units(1:3, c("m", "m", "s")))
  expect_identical(set_errors(z, NULL), drop_errors(z))
  expect_equal(drop_quantities(z), 1:3)
  expect_equal(drop_quantities(data.frame(z=z)), data.frame(z=1:3))
})

test_that("mixed units follow the rules of quantities", {
  # the same variable, or independent ones
  expect_mixed(z - z, rep(0, 3), c("m", "m", "s"), rep(0, 3))
  expect_mixed(z^2, (1:3)^2, c("m^2", "m^2", "s^2"), 2*(1:3)^2/10)
  expect_mixed(-z, -(1:3), c("m", "m", "s"), 1:3/10)
  expect_mixed(z / x[1], 1:3, c("1", "1", "s/m"),
               c(sqrt(2)/10, sqrt(0.2^2+0.2^2), sqrt(0.3^2+0.3^2)))
  expect_equal(z[1:2] < x[2], c(TRUE, FALSE))
  expect_error(z + x[1])
  expect_error(sum(z))
  expect_warning(z * 1:2, "multiple")

  t <- c(set_quantities(10, "celsius", 3, mode="standard"), y, allow_mixed=TRUE)
  k <- c(set_quantities(1, "K", 4, mode="standard"), y, allow_mixed=TRUE)
  expect_quantities((t + k)[[1]], 11, "celsius", 5)
  expect_mixed(set_errors(t, mixed_units(1:2, c("K", "s"))),
               c(10, 3), c("celsius", "s"), 1:2)
})

test_that("mixed units operate with units, errors and other mixed units", {
  skip_if(getRversion() < "4.3.0") # chooseOpsMethod
  u <- mixed_units(1:3, c("m", "m", "s"))
  expect_mixed(z + u, 1:3*2, c("m", "m", "s"), 1:3/10)
  expect_mixed(u + z, 1:3*2, c("m", "m", "s"), 1:3/10)
  expect_equal(z == u, rep(TRUE, 3))
  expect_mixed(z * set_units(2, "m"), 1:3*2, c("m^2", "m^2", "m*s"), 1:3/5)
  expect_mixed(z * set_errors(2, 0), 1:3*2, c("m", "m", "s"), 1:3/5)
  expect_mixed(u * y, 1:3*3, c("m*s", "m*s", "s^2"), 1:3*0.3)
})

test_that("missing values need no unit", {
  z[2] <- NA
  expect_true(is.na(z[[2]]))
  expect_equal(is.na(as.numeric(z * z)), c(FALSE, TRUE, FALSE))
  expect_equal(as.numeric(errors(z + z)), c(0.2, NA, 0.6))
  expect_equal(z == z, c(TRUE, NA, TRUE))
  expect_equal(length(c(z, NA)), 4)
})

test_that("vectors with mixed units can be empty", {
  expect_mixed(z[0], numeric(0), character(0), numeric(0))
  expect_mixed(z[0] * 2, numeric(0), character(0), numeric(0))
  expect_mixed(z[0] * z, numeric(0), character(0), numeric(0))
  expect_equal(z[0] == z[0], logical(0))
  expect_quantities(as_units(z[0]), numeric(0), unitless, numeric(0))
})

test_that("names of mixed units are kept", {
  names(z) <- c("a", "b", "c")
  expect_named(z * 2, names(z))
  expect_named(z[2:3], c("b", "c"))
  expect_named(errors(z), names(z))
  expect_named(set_units(z, c("cm", "cm", "ms")), names(z))
  expect_quantities(z$c, 3, "s", 0.3)
  z[["b"]] <- y
  expect_quantities(z[["b"]], 3, "s", 0.3)
})

test_that("mixed units have other methods", {
  expect_mixed(rep(z, 2), rep(1:3, 2), rep(c("m", "m", "s"), 2), rep(1:3, 2)/10)
  expect_equal(duplicated(c(z, z)), rep(c(FALSE, TRUE), each=3))
  expect_equal(anyDuplicated(c(z, z)), 4)
  expect_quantities(as.list(z)[[3]], 3, "s", 0.3)
  expect_equal(format(z), c("1.0(1) [m]", "2.0(2) [m]", "3.0(3) [s]"))
  expect_output(print(z), "m (2), s (1)", fixed=TRUE)
  expect_output(str(z), "m (2), s (1)", fixed=TRUE)
  # quantiles of different units have no meaning
  expect_equal(summary(z), summary(drop_errors(z)))
  expect_mixed(data.frame(z=z)$z, 1:3, c("m", "m", "s"), 1:3/10)
})

test_that("mixed units can be used in tibbles", {
  skip_if_not_installed("dplyr", "1.0.0")
  skip_if_not_installed("pillar")
  tbl <- dplyr::tibble(z=z)
  expect_output(print(tbl), "3.0(3) [s]", fixed=TRUE)
  expect_mixed(dplyr::slice(tbl, 2:3)$z, 2:3, c("m", "s"), 2:3/10)
  expect_mixed(dplyr::bind_rows(tbl, tbl[1, ])$z,
               c(1:3, 1), c("m", "m", "s", "m"), c(1:3, 1)/10)
})

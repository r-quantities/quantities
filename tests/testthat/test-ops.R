test_that("arithmetic operators work properly", {
  xval <- 1.1:10.1/100
  yval <- xval - 0.001
  xerr <- seq(0.005, 0.05, 0.005)/100
  xunt <- "m/s"
  x <- set_quantities(xval, xunt, xerr, mode="standard")
  xu <- set_units(xval, xunt, mode="standard")
  xe <- set_errors(xval, xerr)
  y <- set_quantities(yval, xunt, xerr, mode="standard")
  yu <- set_units(yval, xunt, mode="standard")
  ye <- set_errors(yval, xerr)

  expect_quantities(+x, +xval, units(+xu), errors(+xe))
  expect_quantities(-x, -xval, units(-xu), errors(-xe))
  expect_quantities(x + y, xval + yval, units(xu + yu), errors(xe + ye))
  expect_quantities(x - y, xval - yval, units(xu - yu), errors(xe - ye))
  expect_quantities(x * y, xval * yval, units(xu * yu), errors(xe * ye))
  expect_quantities(x / y, xval / yval, units(xu / yu), errors(xe / ye))
  expect_error(x ^ y)
  expect_quantities(x %% y, xval %% yval, units(xu %% yu), errors(xe %% ye))
  expect_quantities(x %/% y, xval %/% yval, units(xu %/% yu), errors(xe %/% ye))
})

test_that("operands with different units are converted with their errors", {
  x <- set_quantities(1000, "m", 3)
  y <- set_quantities(2, "km", 0.004)

  expect_quantities(x + y, 3000, "m", 5)
  expect_quantities(x - y, -1000, "m", 5)
  expect_quantities(y + x, 3, "km", 0.005)
  expect_quantities(y - x, 1, "km", 0.005)

  z <- set_units(x, "km")
  expect_quantities(y %% x, 0, "km", as.numeric(errors(y %% z)))

  # the value depends on the version of units, but not the error
  x <- set_quantities(10, "celsius", 3)
  y <- set_quantities(50, "fahrenheit", 7.2)
  expect_equal(attr(x + set_quantities(1, "K", 4), "errors"), 5)
  expect_equal(attr(x - set_quantities(1, "K", 4), "errors"), 5)
  expect_equal(attr(x - y, "errors"), 5)

  compare.old <- options(errors.compare.probabilistic=TRUE)
  on.exit(options(compare.old))
  x <- set_quantities(1000, "m", 100)
  y <- set_quantities(1.05, "km", 0.1)
  expect_equal(x < y, x < set_units(y, "m"))
  expect_equal(y > x, y > set_units(x, "km"))
})

test_that("the other operand can have units or errors only", {
  skip_if(getRversion() < "4.3.0") # chooseOpsMethod
  x <- set_quantities(1000, "m", 3)
  y <- set_units(2, "km")
  e <- set_errors(2, 0.1)

  expect_quantities(x + y, 3000, "m", 3)
  expect_quantities(y + x, 3, "km", 0.003)
  expect_quantities(x - y, -1000, "m", 3)
  expect_quantities(x * y, 2000, "km*m", 6)
  expect_quantities(x / y, 0.5, unitless, 0.0015)
  expect_quantities(y / x, 2, unitless, 0.006)
  expect_true(x < y)
  expect_false(y < x)
  expect_true(x == set_units(1, "km"))
  expect_error(x + set_units(1, "s"))

  expect_quantities(x * e, 2000, "m", sqrt(6^2 + 100^2))
  expect_quantities(e * x, 2000, "m", sqrt(6^2 + 100^2))
  expect_error(x + e)
})

test_that("logical operators work as expected", {
  xval <- 1.1:10.1/100
  yval <- xval - 0.001
  xerr <- seq(0.005, 0.05, 0.005)/100
  xunt <- "m/s"
  x <- set_quantities(xval, xunt, xerr, mode="standard")
  xu <- set_units(xval, xunt, mode="standard")
  xe <- set_errors(xval, xerr)
  y <- set_quantities(yval, xunt, xerr, mode="standard")
  yu <- set_units(yval, xunt, mode="standard")
  ye <- set_errors(yval, xerr)

  expect_equal(!x, !xval)
  expect_error(x & y)
  expect_error(x | y)
  expect_equal(x == y, xval == yval)
  expect_equal(x != y, xval != yval)
  expect_equal(x < y, xval < yval)
  expect_equal(x <= y, xval <= yval)
  expect_equal(x >= y, xval >= yval)
  expect_equal(x > y, xval > yval)
})

test_that("simplification works as expected", {
  simplify.old <- units_options("simplify")
  on.exit(units_options(simplify=simplify.old))
  units_options(simplify=TRUE)

  xval <- 1100
  yval <- 1.1
  xerr <- 100
  yerr <- 0.1

  x <- set_quantities(xval, "mm", xerr) * set_quantities(yval, "m^-1", yerr)
  xu <- set_units(xval, "mm") * set_units(yval, "m^-1")
  xe <- set_errors(xval, xerr) * set_errors(yval, yerr) *
    set_errors(as.numeric(xu) / (xval*yval), 0)

  expect_quantities(x, as.numeric(xu), units(xu), errors(xe))

  x <- set_quantities(xval, "mm", xerr) / set_quantities(yval, "m", yerr)
  xu <- set_units(xval, "mm") / set_units(yval, "m")
  xe <- set_errors(xval, xerr) / set_errors(yval, yerr) *
    set_errors(as.numeric(xu) / (xval/yval), 0)

  expect_quantities(x, as.numeric(xu), units(xu), errors(xe))
})

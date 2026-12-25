# quantities 0.3.0

This version works with the current `units` and with the next major version
(2.0), which replaces the udunits2 library (#17). All the changes below apply to
both, unless otherwise stated.

## Compatibility with `units` 2.0

- Vectors with mixed units are numeric vectors in `units` 2.0 instead of lists.
  Thus, quantities with mixed units are now objects of class `quantities`,
  `mixed_units` and `errors`, in the same way as quantities with a single unit
  are `quantities`, `units` and `errors`. They are obtained as before, with
  `parse_quantities()`, `mixed_units()` or `c(..., allow_mixed=TRUE)`, and
  `x[[i]]` is still a `quantities` object. With previous versions of `units`,
  they are still a list. The new vectors are much faster and support more
  operations:
  - `set_units()` keeps the uncertainty, which was lost with lists.
  - `drop_units()` keeps the uncertainty too, and there are methods for
    `drop_errors()` and `drop_quantities()`, also in data frames.
  - They can be repeated with `rep()`, printed in tibbles, and combined with
    `dplyr` verbs.
  - They support powers, `%/%`, `%%`, the unary minus, all the comparison
    operators, and operands with a single unit.
  - Operations of a vector with itself take into account that it is the same
    variable: `x - x` has no uncertainty.
  - However, `cbind()` and `rbind()` do not support them.

- Uncertainties are no longer converted by adding two values with units, because
  temperatures in Celsius or Fahrenheit, and levels such as dBm, cannot be added
  in `units` 2.0. Units of differences are supported there: the uncertainty of a
  temperature can be provided in `delta_degC`, and that of a level in `dB`.

- `sqrt()` and other fractional powers are available for any unit in `units`
  2.0, and the uncertainty is propagated.

## Bug fixes

- Operations between `quantities` and objects of class `units` or `errors` now
  convert the units and propagate the uncertainty. Previously, they operated
  with the numbers only, with a warning about incompatible methods, so that
  `set_quantities(1000, m, 3) + set_units(2, km)` was 1002(3) m instead of
  3000(3) m. This requires R >= 4.3.0; nothing changes in previous versions.
  As a consequence, sums and comparisons with `errors` objects, which have no
  units, are now an error.

- `set_quantities()` and `quantities<-` convert uncertainties as differences, as
  `set_errors()` and `errors<-` do. Previously, an uncertainty of 1 K for a
  temperature in Celsius was converted to 272 degrees instead of 1.

- `mixed_units()` keeps the uncertainty of `errors` objects.

- Fix error in `cbind()`/`rbind()` methods with R-devel, where the matched call
  now contains the name of the method (#16).

# quantities 0.2.4

- Improve `cbind` arg name deparsing.
- Fix `str()` method, which now strips the 'errors' class tag whether or not the
  default method adds a leading space, so it works with R-devel r90805

# quantities 0.2.3

- Fixes for `covar` and `correl` implementations.

# quantities 0.2.2

- Performance improvements for `data.frame` methods.
- Update `ggplot2` tests (r-quantities/units#367).

# quantities 0.2.1

- Fix a couple of tests (r-quantities/units#324).

# quantities 0.2.0

- Add compatibility between `errors::geom_errors` (r-quantities/errors#52) and
  `units::scale_[x|y]_units` (r-quantities/units#294) (#13).
- Fix warning in `as.list.quantities`.
- Add plotting examples to introductory vignette.
- Add support for errors with units (#14). For objects of class `quantities` or
  `units`, the `errors()` method now returns a `units` object that matches the
  units of `x`. Methods `errors<-()` and `set_errors()` assume that the provided
  uncertainty (`value`) has the same units as `x` (for backwards compatibility).
  However, it is a best practice to provide a `value` with explicit units. In
  this way, uncertainty can be provided in different (but compatible) units,
  and it will be automatically converted to the units of `x` (see
  `help("errors", "quantities")`).
- Add support for correlations and covariances with units for objects of class
  `quantities` (as part of #14).
- Remove some superfluous `.quantities` methods (as part of #14).
- Implement methods for `duplicated`, `anyDuplicated` and `unique` (#12).

# quantities 0.1.6

- Fix compatibility with `units` 0.7-0.

# quantities 0.1.5

- Fix compatibility with `dplyr` 1.0.0 (#8), coordinated with units and errors.
- Fix uncertainty propagation for mixed scaling+offset unit conversion, such
  as Celsius to Fahrenheit (#9).

# quantities 0.1.4

- Add compatibility with upcoming tibble v3.0.0 (r-quantities/units#225).
- Implement prettier `str` print (#5).
- Implement drop method for data frames.
- Fix introduction vignette for `dplyr` >= 1.0.0.

# quantities 0.1.3

- Add CITATION to `units` and `errors` in the *R Journal*.
- Fix unit simplification in arithmetical operations (#3).

# quantities 0.1.2

- Add delayed S3 registration mechanism for R >= 3.6.0 (a9bb97e).

# quantities 0.1.1

- Initial CRAN release.

# Changelog

## 0.14.0.0

- Added `NumHask.Space.Convex` with planar convex hulls, support functions,
  projection widths and planar mean width.

## 0.13.3.0

- Fixed `Show`/`Read` mismatch for `Point`, `Rect` and `Range` by adding
  `showsPrec` implementations that parenthesise values when precedence is
  greater than function-application precedence.
- Added `Read` instances for `Point` and `Rect`.
- Relaxed the upper bound on `time` to `<1.17`.

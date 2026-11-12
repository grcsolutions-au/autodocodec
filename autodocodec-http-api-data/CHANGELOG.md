# Changelog

## Unreleased

### Changed

* A string codec with length bounds, like `textWithBoundsCodec`, now checks
  them when decoding.  They used to be ignored.
* A `Double`, `Float` or `Scientific` is now written in the canonical form of
  RFC 8785, as JSON's `toEncoding` writes it: see `canonicalNumberText`.  So
  `1.0` is `1`, `1.5e300` is `1.5e+300`, and `1e1000000000` is
  `1e+1000000000` rather than a billion zeros.

## [0.0.0.0] - 2026-08-24

First version

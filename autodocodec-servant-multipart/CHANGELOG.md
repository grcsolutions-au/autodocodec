# Changelog

## Unreleased

### Changed

* A string codec with length bounds, like `textWithBoundsCodec`, now checks
  them when decoding.  They used to be ignored.
* A `Double`, `Float` or `Scientific` is now written in the canonical form of
  RFC 8785, as JSON's `toEncoding` writes it: see `canonicalNumberText`.  So
  `1.0` is `1`, `1.5e300` is `1.5e+300`, and `1e1000000000` is
  `1e+1000000000` rather than a billion zeros.

## [0.0.0.4] - 2026-08-24

### Changed

* Decoding errors now name the key that failed, and say how many values were
  found when exactly one was expected.

## [0.0.0.3] - 2026-07-14

### Changed

* Lower bound on `autodocodec >=0.6`

## [0.0.0.2] - 2025-06-20

### Changed

* Support for `autodocodec >=0.5`

## [0.0.0.0] - 2022-07-27

First version

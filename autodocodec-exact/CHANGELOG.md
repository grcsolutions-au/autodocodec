# Changelog
## Unreleased
### Added
* `ExactParseErrorVoid`, for any value of a `VoidCodec`, like that of `Void`.
  Code that matches on every `ExactParseErrorMessage` needs a case for it.
* `ExactParseErrorArrayOutOfBounds`, for an array with more or fewer items than
  its `ArrayBounds` allow.
  Code that matches on every `ExactParseErrorMessage` needs a case for it.
* `ExactParseContextPieceTitle` and `ExactParseContextPieceExample`, so that a
  parse error shows the title and example of the codec it happened in, as it
  shows a comment.
  Code that matches on every `ExactParseContextPiece` needs cases for them.
### Changed
* Integers are now checked against the `multipleOf` of their
  `ScientificTypeIntegral`, and `Scientific` numbers against the minimum
  exponent of their `ScientificTypeScientific`.
* Integers are now read with aeson's instance for their type, which checks
  its range and refuses an exponent above 1024.  A number it refuses fails
  with `ExactParseErrorIntegerOutOfBounds` and aeson's message, instead of
  `ExactParseErrorUnsafeNumber` or `ExactParseErrorTypeMismatch`, so a
  number like `1.5` is out of bounds rather than not an integer.
  `ExactParseErrorUnsafeNumber` is no longer used.
* `Double` and `Float` are parsed as the finite numbers that fit in them:
  a number outside their range fails with `ExactParseErrorNumberOutOfBounds`.
* A named object doesn't say it is part of a schema referred to by its name,
  as well as named by it: errors say it once, as before.
* The labels of the null codec, `HashMapCodec` and `MapCodec` are shown, as the
  other labels are.

## [0.0.1.0] - 2026-10-07

### Added

* `ExactParseErrorMessage` and its constructors are now exported.
  `ExactParseError` already exposed the field that holds one, so there was no
  way to look at a parse error without them.

## [0.0.0.2] - 2026-07-14

### Changed

* Lower bound on `autodocodec >=0.6`

## [0.0.0.1] - 2025-06-20

### Changed

* Lower bound on `autodocodec >=0.5`

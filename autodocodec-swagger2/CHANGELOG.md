# Changelog

## Unreleased

### Added

* A codec that decodes no value, like that of `Void`, is documented as any
  value, with why as its description, because Swagger 2 has no `not`.
* A part of a codec that decodes nothing, like a `VoidCodec`, is left
  out of the documentation, so `Either Void Bool` is documented as `Bool`.
* Support for `Docs`: titles and examples are added to the generated
  schemas, as well as descriptions.
* The `multipleOf` of a `ScientificTypeIntegral` is added to the generated schemas as
  `multipleOf`, and so is the minimum exponent of a `ScientificTypeScientific`, as a power
  of ten.
  `ArrayBounds` are added as `minItems` and `maxItems`.
* `Double` and `Float` codecs are documented with the formats `double` and
  `float`, using `swaggerNumberFormat`, as the `swagger2` library does.
* The format of a `TimeType` is added to the generated schemas as
  `format`, using `swaggerTimeFormat`, when Swagger 2 defines one.
  Swagger 2 defines two time formats, `date` and `date-time`, so the time
  types are documented like this:
  * `Day` is a `date`, and `ZonedTime` and `UTCTime` are `date-time`s.
    aeson always writes a `UTCTime` with a `Z` offset, and parses any offset.
  * `LocalTime` and `TimeOfDay` have no format, because they have no offset,
    which a `date-time` must have.
    Their schemas still have their name and an example.
* A `UUID` is documented as the `swagger2` library does: a `uuid`, with the
  nil UUID as its example.

### Fixed

* A `discriminatedUnionCodec` without any choices decodes no object, so it is
  documented as any value, with why as its description, like other codecs
  that decode no value.  It used to have an empty `enum`, which isn't valid
  Swagger 2.
* The schema of a codec that refers to itself, like `Recursive`, now has its
  name, so it isn't declared a second time under another name.
* The default value of an optional field is on the field's schema.  It used
  to be on the object, as the default of the whole object, where only one of
  the fields' defaults was kept.

### Changed

* Schemas are now made from `documentCodec` from `autodocodec`, instead of by
  walking the codec here.
  The schemas haven't changed, apart from the changes below.
* The title and example of a field, from `withKeyTitle` and
  `withKeyExample`, are added to the field's schema.
* Every named schema of a codec is declared once, including the codec's own
  if it has a name, and every use of a named schema is a `$ref` to it.
  `declareNamedSchemaVia` used to leave the codec's own schema for its caller
  to declare, as the `swagger2` library's instances do, and the choices of a
  union, like `Recurse` in `Recursive`, weren't declared.
  Swagger 2 has no `oneOf`, so a union is still made from the contents of its
  choices, named or not.
* The discriminator property of a `discriminatedUnionCodec` is an `enum` of
  its values, sorted, instead of any string.
* The choices of a `discriminatedUnionCodec` are in the order of their
  discriminator values, instead of the order of a `HashMap`.
* No longer depends on `lens`.
* A `realCodec` that decodes `"NaN"` or the infinities is
  documented as its number, because Swagger 2 has no `oneOf`.
* A value that may be `null`, like `maybeCodec c`, is documented as `c` is,
  because Swagger 2 has no `nullable` and no `oneOf`.  This is stricter than
  the codec, which still accepts and writes `null`.  A field's key keeps its
  requirement.  It used to be documented as any value.  This is how the
  `swagger2` library documents a `Maybe`.

## [0.1.0.1] - 2026-07-14

### Changed

* Lower bound on `autodocodec >=0.6`

## [0.1.0.0] - 2024-07-29

* Dropped support for orphan instances.

## [0.0.1.4] - 2024-07-29

* Non-orphan version of the `ToSchema` deriving.

## [0.0.1.3] - 2024-07-26

* Support for `autodocodec >=0.4`.

## [0.0.1.1] - 2022-07-21

### Added

* Support for the `discriminatedUnionCodec` for discriminated unions in `autodocodec-0.2.0.0`

## [0.0.1.0] - 2021-11-19

### Added

* `disjointEitherCodec` now does not generate `additionalProperties = true`.

## [0.0.0.0] - 2021-11-19

First release.

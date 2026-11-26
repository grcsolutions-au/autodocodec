# Changelog

## Unreleased

### Added

* A codec that decodes no value, like that of `Void`, is documented as
  matching no value, with `not: {}`, and why as its description.
* A part of a codec that decodes nothing, like a `VoidCodec`, is left
  out of the documentation, so `Either Void Bool` is documented as `Bool`.
* Support for `Docs`: titles and examples are added to the generated
  schemas, as well as descriptions.
* The `multipleOf` of a `ScientificTypeIntegral` is added to the generated schemas as
  `multipleOf`, and so is the minimum exponent of a `ScientificTypeScientific`, as a power
  of ten.
  `ArrayBounds` are added as `minItems` and `maxItems`.
* `Double` and `Float` codecs are documented with the formats `double` and
  `float`, using `openAPINumberFormat`, as the `openapi3` library does.
* The format of a `TimeType` is added to the generated schemas as
  `format`, using `openAPITimeFormat`, when OpenAPI 3.0 defines one.
  OpenAPI 3.0 defines two time formats, `date` and `date-time`, so the time
  types are documented like this:
  * `Day` is a `date` and `ZonedTime` is a `date-time`, as in the `openapi3`
    library.
  * `UTCTime` is a `date-time`, because aeson writes it with a `Z` offset and
    parses any offset.
    The `openapi3` library gives it the format `yyyy-mm-ddThh:MM:ssZ`, which
    tools don't recognise.
  * `LocalTime` and `TimeOfDay` have no format, because they have no offset,
    which a `date-time` must have.
    The `openapi3` library gives them `yyyy-mm-ddThh:MM:ss` and `hh:MM:ss`.
* A `UUID` is documented as the `openapi3` library does: a `uuid`, with the
  nil UUID as its example.
    Their schemas still have their name and an example.

### Changed

* `declareSpecificNamedSchemaRef` now returns a `Referenced Schema` instead of a
  `Referenced NamedSchema`.
  An inline result never had a name, and a `$ref` only keeps the name as its
  reference, so the `NamedSchema` carried nothing that the `Schema` doesn't.
* Schemas are now made from `documentCodec` from `autodocodec`, instead of by
  walking the codec here.
  The schemas haven't changed, apart from the changes below.
* The title and example of a field, from `withKeyTitle` and
  `withKeyExample`, are added to the field's schema.
* Every named schema of a codec is declared once, including the codec's own
  if it has a name, and every use of a named schema is a `$ref` to it.
  `declareNamedSchemaVia` used to leave the codec's own schema for its caller
  to declare, as the `openapi3` library's instances do.  Callers that declare
  it, like `declareSchemaRef`, give the same result as before.
* A choice of a union that has a named schema is a `$ref` in its `oneOf` or
  `anyOf`, instead of a copy of the schema.
* A nullable value whose type has a named schema, like `maybeCodec` of a named
  codec, is an `allOf` around the `$ref`, which can be `nullable`:
  `{"allOf": [{"$ref": ...}], "nullable": true}`.  It used to be a nullable
  copy of the schema.
* The choices of a `discriminatedUnionCodec` and its discriminator `mapping` are in the order of their
  discriminator values, instead of the order of a `HashMap`.

### Fixed

* A `discriminatedUnionCodec` without any choices is documented as matching
  no value, with `not: {}`, as it decodes no object.  It used to be an empty
  `oneOf`, which JSON Schema, and so OpenAPI 3.0, doesn't allow.
* The documentation and default value of an object field whose type has a named
  schema are no longer dropped.
  Such a field's schema is a `$ref` to a definition that every use of the type
  shares, and OpenAPI 3.0 ignores anything next to a `$ref`, so they are put on an
  `allOf` around the `$ref` instead: `{"allOf": [{"$ref": ...}], "description": ...}`.
  Fields without documentation or a default, and fields of types without a name,
  are documented as before.
* A choice of a union that is itself a union or an enum is only combined
  with the other choices when it has nothing else: its docs and `nullable`
  used to be dropped.

## [0.3.0.2] - 2026-07-14

### Changed

* Lower bound on `autodocodec >=0.6`

## [0.3.0.1] - 2025-07-09

* Fix discriminated union OpenAPI schema generation (see #61 for more info)

## [0.3.0.0] - 2024-07-29

* Dropped support for orphan instances.

## [0.2.1.4] - 2024-07-29

* Non-orphan version of the `ToSchema` deriving.

## [0.2.1.3] - 2024-07-26

* Support for `autodocodec >=0.4`.

## [0.2.1.1] - 2022-07-21

### Added

* Support for the `discriminatedUnionCodec` for discriminated unions in `autodocodec-0.2.0.0`

## [0.2.1.0] - 2022-06-19

### Changed
* When combining alternative enum schemas, combine the enum values into one enum if they have the same type. (#17)
* Set default value on the property level instead of object level to fix generation of invalid schemas caused by the default value not matching the type of the object schema
* The generated schema for Maps and HashMaps now has a `type`` of `"object"` as well as `additionalProperties`

## [0.2.0.0] - 2022-04-05

### Changed
* Fixed an issue where, when using `named` and mutually recursive types, not all schemas would be declared when the top level type was declared with `declareSchemaRef` from openapi3 (#16)
* Fixed an issue where using `named` would declare a named schema, but would return an un-named schema, sometimes leading to duplicate schema definitions (#16)
* `declareSpecificNamedSchemaRef` and `declareSpecificSchemaRef` now work with any `MonadDeclare`, not just the `Declare` concrete monad (#16)
* Added a type field when generating enum schema from `EqCodec`. This is required so that enum values are shown in `swagger-ui`. (#15)

## [0.1.0.0] - 2021-12-23

### Added

* `disjointEitherCodec` now no longer generates `additionalProperties = true` and uses `oneOf` instead of `anyOf`.

### Changed

* Now uses `nullable: true` instead of `anyOf` for maybe codecs.

## [0.0.0.0] - 2021-11-19

First release.

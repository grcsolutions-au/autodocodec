# Changelog
## Unreleased
### Changed
* `JSONSchema` is redesigned so that it can only hold schemas that are valid
  JSON Schema.  This is a breaking change.
  * `jsonSchemaVia` and `jsonSchemaViaCodec` return a
    `JSONSchemaDocument JSONSchema`, and `jsonObjectSchemaVia` and
    `jsonObjectSchemaViaCodec` a `JSONSchemaDocument ObjectSchema`, or a
    `DocError` from `autodocodec` if the codec decodes nothing: see
    `jsonSchemaJSON` and `jsonObjectSchemaJSON` for JSON either way.  A
    document has the root schema and every definition, in one `$defs` at the
    root.  It is written with `"$schema"` set to the 2020-12 draft.
  * A `JSONSchema` is a record of its `Annotations` (`$comment`, `title`,
    `examples` and `default`) and its `Assertion`, which says which values
    are valid.
  * The names of definitions are `DefinitionName`s.  Their `$ref` is escaped
    as a JSON Pointer and for a URI fragment, so any name can be referred to.
  * The `multipleOf` of an integer or number schema is a `MultipleOf`, a
    positive number made with `multipleOf`.  Any positive number is
    supported, as JSON Schema allows.
  * An `ObjectSchema` of properties is an `ObjectProperties`, with a
    `PropertySchema` for each property, in the order of the codec.  Several
    of them are written as one schema, unless a name is in more than one:
    then they are an `allOf`.
  * `validateAccordingTo` and `validateObjectAccordingTo` take a document,
    and look up references in its definitions.

  | Before | After |
  | --- | --- |
  | `JSONSchema` constructors, like `StringSchema b` | `JSONSchema annotations (StringSchema b mFormat)`, with the constructor in `Assertion` |
  | `CommentSchema c s` | `annotationComment = Just c` |
  | `WithDefSchema defs s` | `JSONSchemaDocument defs s` |
  | `RefSchema name` | `RefSchema (DefinitionName name)` |
  | `IntegerSchema b` | `IntegerSchema b mMultipleOf` |
  | `NumberSchema b` | `NumberSchema b mMultipleOf` |
  | `ArraySchema s` | `ArraySchema arrayBounds s` |
  | `ObjectKeySchema k Required s mDoc` | `ObjectProperties` with `PropertySchema True s` for `k`, and the doc as its `annotationComment` |
  | `ObjectKeySchema k (Optional mDefault) s mDoc` | `ObjectProperties` with `PropertySchema False s` for `k`, and the default as its `annotationDefault` |
  | `ObjectAnySchema` | `ObjectProperties mempty` |
  | `KeyRequirement` | `propertyRequired` |

* The default value of an optional key is output as the `default` of its
  property.
* Reading a schema from JSON is strict: after the annotations, the other keys
  must be those of exactly one `Assertion`, or it fails and names the keys it
  doesn't support.
* A codec that decodes no value, like that of `Void`, has no schema.
  `jsonSchemaJSON` writes it as `{"not": {}}`, which matches no value, with
  why in its `$comment`.
  `jsonObjectSchemaJSON` writes an object codec that decodes no object as
  `{"type": "object", "not": {"type": "object"}}`.
* A part of a codec that decodes nothing, like a `VoidCodec`, is left
  out of the documentation, so `Either Void Bool` is documented as `Bool`.
* Array schemas have `minItems` and `maxItems`, and integer and number
  schemas have `multipleOf`.  They are output, parsed, and checked by
  `validateAccordingTo`.
* `validateAccordingTo` rejects a number that isn't an integer, like `1.5`,
  for an integer schema.
* `jsonSchemaVia` and `jsonObjectSchemaVia` are made from `documentCodec` and
  `documentObjectCodec` from `autodocodec`.
* A named object or time type, like `Example` or `Day`, is a definition, as a
  `named` codec is.  Its name used to be a `$comment`.  A codec's `Label`
  isn't documentation any more.
* The titles and examples of a codec's `Docs` are output as `title` and
  `examples`, and those of a field on the field's property.
* The `required` properties are in the order of the codec, instead of the
  reverse.
* The choices of a `discriminatedUnionCodec` are in the order of their
  discriminator values, instead of the order of a `HashMap`.
### Added
* `NotSchema` and `ObjectNotSchema`, the `not` keyword.
* `StringFormat`, the `format` of a string schema: `date`, `date-time` and
  `uuid`.  A `Day` is a `date`, and a `UTCTime` or `ZonedTime` a
  `date-time`.  A `LocalTime` or `TimeOfDay` has no format, because it has
  no offset from UTC, which every time format that JSON Schema defines has.
  A format is an annotation: `validateAccordingTo` doesn't check it.
* `JSONSchemaDocument`, `DefinitionName`, `Annotations`, `Assertion`,
  `MultipleOf`, `multipleOf`, `unMultipleOf` and `PropertySchema`.
* `jsonSchemaJSON` and `jsonObjectSchemaJSON`.
### Removed
* `CommentSchema`, `WithDefSchema`, `ObjectKeySchema`, `ObjectAnySchema` and `KeyRequirement`: see the table
  above.
* The `Ord` instances of `JSONSchema` and `ObjectSchema`.
* The dependency on `unordered-containers`.
### Fixed
* A `discriminatedUnionCodec` without any choices is documented as matching
  no object, as it decodes no object.  It used to be documented as any
  object.
## [0.2.0.2] - 2026-07-14

### Changed

* Lower bound on `autodocodec >=0.6`

## [0.2.0.1] - 2025-02-13

### Added

* `jsonObjectSchemaViaCodec`
* `jsonObjectSchemaVia`
* `validateObjectAccordingTo`

## [0.2.0.0] - 2024-07-26


### Added

* Support for `autodocodec >=0.4`.
* The `IntegerSchema` constructor

### Changed

* The `NumberSchema` now contains `Bounds Scientific`.

## [0.1.0.4] - 2024-06-23

### Added

* `Ord JSONSchema`
* `Ord ObjectSchema`
* `Ord KeyRequirement`

## [0.1.0.3] - 2023-01-18

### Changed

* Compatibility with `mtl-2.3.1`

## [0.1.0.2] - 2022-07-21

### Added

* Support for the `discriminatedUnionCodec` for discriminated unions in `autodocodec-0.2.0.0`

## [0.1.0.1] - 2022-04-26

### Added

* Compatibility with `aeson >= 2.0.0.0`

## [0.1.0.0] - 2021-12-21

### Added

* Support for `autodocodec-0.0.1.0`.

### Changed

* `ChoiceSchema` has been split into `OneOfSchema` and `AnyOfSchema`

## [0.0.0.0] - 2021-11-19

First release.

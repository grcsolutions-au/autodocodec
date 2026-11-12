# Changelog
## Unreleased
### Changed
* `NotSchema`, the `not` keyword: a schema that matches the values its
  subschema doesn't.  A `VoidCodec`, like that of `Void`, is documented as
  `NotSchema AnySchema`, `{"not": {}}`, which matches no value.
  This is a breaking change for code that matches on every `JSONSchema`.
* `ArraySchema` now holds the `ArrayBounds` of the array as well as the schema
  of its items.
  This is a breaking change.
* Array schemas now have `minItems` and `maxItems`, and integer and number
  schemas have `multipleOf`.
  They are output, parsed, and checked by `validateAccordingTo`.
  This is a breaking change: `IntegerSchema` has a new `Maybe Integer` field,
  the number it must be a multiple of, and `NumberSchema` a new `Maybe Int`
  field, the power of ten it must be a multiple of.
  The `multipleOf` of an integer schema must be an integer, and that of a
  number schema a power of ten, like `0.01` or `10`: parsing a schema with
  another one fails.
* `validateAccordingTo` now rejects a number that isn't an integer, like
  `1.5`, for an integer schema.
* `jsonSchemaVia` and `jsonObjectSchemaVia` are now made from
  `documentCodec` and `documentObjectCodec` from `autodocodec`.
* A named object or time type, like `Example` or `Day`, is now a definition,
  `$defs` and `$ref`, as a `named` codec is.  Its name used to be a
  `$comment`.  A codec's `Label` isn't documentation any more.
* The title and example of a field are output on the field's property.
* `jsonSchemaVia` puts every definition in one `$defs` at the root of the
  schema, instead of next to the first use of each one.
  `jsonObjectSchemaVia` still puts them next to their first use, because an
  `ObjectSchema` has no `$defs`.
* The choices of a `discriminatedUnionCodec` are in the order of their
  discriminator values, instead of the order of a `HashMap`.
* Parsing an integer schema with a `multipleOf` of `0` fails, and an
  `IntegerSchema` with one isn't valid: JSON Schema requires a `multipleOf`
  greater than `0`.
### Added
* `TitleSchema` and `ExampleSchema`, for the titles and examples of a codec's
  `Docs`.
  They are output as `title` and a one-element `examples`, and parsed back,
  keeping only the first example.
  They are annotations, so `validateAccordingTo` doesn't check them.
  Code that matches on every `JSONSchema` constructor needs cases for them.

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
